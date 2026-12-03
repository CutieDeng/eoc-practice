#lang racket/base

;; -O1 alignment: the plugin's -O1 GENERIC (<name>.<ver>.O1.dat) through the
;; same chain with GS-optimize = 1 must reproduce GCC's -O1 dumps of
;; gimplify / lower / cfg / ssa and then of every ported -O1 pass.  Functions are compared one by one (GCC
;; orders them by call-graph position when optimizing) with their SSA
;; versions and temporary numbers as printed: only the D.N uids are
;; renumbered (they start after GCC's builtin declarations).

(require rackunit racket/runtime-path racket/string racket/file racket/list
         "../../kernel/data/data.rkt"
         "../../kernel/ir/gimple/types.rkt"
         "../../kernel/ir/gccast/types.rkt"
         "../../frontend/gccast/reader.rkt"
         (only-in "gimplify-test.rkt" normalize-gimple-text first-diff)
         (only-in "dump-canon.rkt" canon-function-text)
         "state.rkt" "gimple.rkt" "import.rkt" "genericize.rkt" "gimplify.rkt" "lower.rkt" "lower-eh.rkt" "cfg.rkt" "ssa.rkt" "print.rkt"
         "opt/passes.rkt"
         "opt/ipa.rkt"
         "opt/inline.rkt"
         (only-in "opt/einline.rkt" early-bodies)
         (only-in "opt/addresses-taken.rkt" update-addresses-taken)
         "opt/fixup-cfg.rkt"
         "opt/cdtor.rkt")

(provide split-functions o1-stage-texts dump-loop-bounds)

(define-runtime-path fixtures "../../../test/integration/gccast")

;; Dumps are compared modulo numbering (dump-canon.rkt: SSA versions,
;; temporaries' ids, D.N and block indices renamed by first occurrence);
;; O1_STRICT_IDS=1 compares the numbers as printed (D.N still renamed).
(define strict-ids? (and (getenv "O1_STRICT_IDS") #t))
;; text -> hash name -> normalized function text (";;" lines dropped).  A
;; function's chunk ends at its closing "}" and starts after the previous
;; one, so the pass messages / succs lines printed before a signature stay
;; with the function they belong to.
(define (split-functions text #:canon? [canon? (not strict-ids?)])
  (define lines (for/list ([l (string-split text "\n" #:trim? #f)] #:unless (string-prefix? l ";;")) l))
  (define chunks
    (let loop ([ls lines] [cur '()] [acc '()])
      (cond
        [(null? ls) (reverse (if (null? cur) acc (cons (reverse cur) acc)))]
        [(string=? (car ls) "}") (loop (cdr ls) '() (cons (reverse (cons "}" cur)) acc))]
        [else (loop (cdr ls) (cons (car ls) cur) acc)])))
  ;; the function signature is the line before the body's opening brace
  (define (signature c)
    (let loop ([ls c] [prev #f])
      (cond
        [(null? ls) #f]
        [(string=? (car ls) "{") prev]
        [else (loop (cdr ls) (car ls))])))
  (for/hash ([c (in-list chunks)] #:when (let ([sig (signature c)]) (and sig (function-name-of sig))))
    (define t (normalize-gimple-text (string-join c "\n") #:rename-ssa? #f))
    (values (function-name-of (signature c)) (if canon? (canon-function-text t) t))))

;; the function name in a dump signature: the last identifier followed by
;; " (" outside any parentheses ("int (*<T67a>) (char *) getcb ()" is getcb,
;; "int apply (int (*<T680>) (int) fp, int x)" is apply)
(define (function-name-of sig)
  (define n (string-length sig))
  (let loop ([i 0] [depth 0] [last #f])
    (cond
      [(>= i n) last]
      [else
       (define ch (string-ref sig i))
       (cond
         [(char=? ch #\() (loop (add1 i) (add1 depth) last)]
         [(char=? ch #\)) (loop (add1 i) (sub1 depth) last)]
         [(and (= depth 0) (or (char-alphabetic? ch) (char=? ch #\_))
               (or (= i 0) (not (let ([p (string-ref sig (sub1 i))]) (or (char-alphabetic? p) (char-numeric? p) (char=? p #\_))))))
          (define m (regexp-match #px"^([A-Za-z_][A-Za-z0-9_]*) \\(" sig i))
          (if m
              (loop (+ i (string-length (cadr m))) depth (cadr m))
              (loop (add1 i) depth last))]
         [else (loop (add1 i) depth last)])])))

;; per-stage dump texts of a TU: hash stage -> text.  The lowering
;; stages print their own dump format; every optimizer pass prints the
;; SSA-form dump with the local-decl list TODO_remove_unused_locals left
;; at pass_build_ssa (the early passes do not prune it).
(define (o1-stage-texts tu)
  (define outs (make-hasheq))
  (define (out s) (hash-ref! outs s open-output-string))
  ;; the loop iteration bounds of every function at the start of each
  ;; pass (what GCC prints in the ";; Loop" headers of that pass's dump):
  ;; stage -> function name -> hash loop number -> lbnd
  (define bounds-log (make-hasheq))
  (define (log-bounds! stage st decl)
    (hash-set! (hash-ref! bounds-log stage make-hash) (tree-attr decl 'name #f)
               (decl-flag st decl 'loop-bounds (hasheqv))))
  ;; pass_build_ssa_passes runs for every function (callee first) before
  ;; pass_local_optimization_passes: a callee's pure/const result is not
  ;; known while its callers are gimplified and put into SSA
  ;; the front end parses and genericizes every function, then
  ;; pop_file_scope builds the TRANSLATION_UNIT_DECL (one decl uid), then
  ;; the cgraph analysis gimplifies and lowers
  (define-values (st-gen gens)
    (for/fold ([st (import-tu tu #:optimize 1)] [acc '()] #:result (values st (reverse acc))) ([fn (in-list (TU-fns tu))])
      (define-values (decl body st1) (import-fn st fn))
      (define-values (body* st2) (c-genericize st1 decl body))
      (values st2 (cons (cons decl body*) acc))))
  (define st-tu (let-values ([(_uid st) (fresh-uid st-gen)]) st))
  ;; one function through gimplification .. into-SSA: (values st cfg entry)
  (define (analyze-one st decl body*)
    (define-values (bind st3) (gimplify-function st decl body*))
    (print-function st3 decl bind (out 'gimple))
    (define-values (lowered locals st4a) (lower-function st3 decl bind))
    (for ([m (in-list (decl-flag st4a decl 'lower-messages '()))]) (fprintf (out 'lower) "~a\n" m))
    (print-lowered-function st4a decl locals lowered (out 'lower))
    (define-values (eh st4) (lower-eh st4a decl lowered))
    (print-lowered-function st4 decl locals eh (out 'eh))
    (define-values (cfg st5a) (build-cfg st4 decl eh #:cond->string print-cond-rhs))
    (define st5 (note-loops st5a decl cfg))
    (print-cfg-function st5 decl locals cfg (out 'cfg))
    ;; pass_build_ssa starts with execute_update_addresses_taken
    (define-values (cfg-at st5b)
      (update-addresses-taken (set-decl-flag st5 decl 'local-decls locals) decl (cfg-clear-messages cfg) #:into-ssa? #t))
    (define-values (cfg* st6a) (build-ssa st5b decl cfg-at #:clear-messages? #f))
    (define-values (locals-ssa st6 cfg**) (remove-unused-locals/clobbers st6a decl cfg* locals))
    (print-ssa-function st6 decl locals-ssa cfg** (out 'ssa))
    (values st6 cfg (vector decl cfg** locals-ssa (GS-ssa-version st6))))
  ;; cgraphunit.cc analyze_functions: only the needed symbols (needed?
  ;; below) and the functions reachable
  ;; from analyzed ones are gimplified, in the order of its LIFO queue:
  ;; the needed ones pushed newest symbol first (so the oldest is analyzed
  ;; first), then after each analysis (gimplification, lowering,
  ;; pass_build_cgraph_edges) its defined callees in the order of the
  ;; callees list (newest edge first) and its references in creation
  ;; order, each symbol enqueued once.  The rest of the pipeline keeps the
  ;; source order of the analyzed functions; an unreachable function (an
  ;; unused static inline from a header) is never compiled.
  (define by-uid (for/hash ([g (in-list gens)]) (values (decl-uid (car g)) g)))
  ;; symtab_node::needed_p (12.5 and 15.2) for a defined function that
  ;; is not DECL_EXTERNAL: force_output (DECL_PRESERVE_P, set by
  ;; __attribute__((used)); -fkeep-* flags are off), a static
  ;; constructor or destructor, or TREE_PUBLIC (C has no COMDAT)
  (define (needed? d)
    (define attrs (let ([a (tree-attr d 'attributes #f)]) (if (list? a) a '())))
    (and (not (tree-attr d 'external #f))
         (or (tree-attr d 'public #f)
             (ormap (lambda (a) (member a '("used" "constructor" "destructor"))) attrs))))
  (define needed
    (for/list ([g (in-list gens)] #:when (needed? (car g)))
      (decl-uid (car g))))
  (define-values (st-ssa entries)
    (let loop ([st st-tu] [stack needed] [seen (for/hasheqv ([u (in-list needed)]) (values u #t))] [acc (hasheqv)])
      (cond
        [(null? stack) (values st acc)]
        [else
         (define g (hash-ref by-uid (car stack)))
         (define-values (st* cfg entry) (analyze-one st (car g) (cdr g)))
         (define-values (callees refs) (cgraph-edges cfg))
         (define-values (stack* seen*)
           (for/fold ([stk (cdr stack)] [seen seen]) ([u (in-sequences (in-list (reverse callees)) (in-list refs))])
             (if (or (hash-ref seen u #f) (not (hash-has-key? by-uid u)))
                 (values stk seen)
                 (values (cons u stk) (hash-set seen u #t)))))
         (loop st* stack* seen* (hash-set acc (car stack) entry))])))
  (define fns-src
    (for/list ([g (in-list gens)] #:when (hash-ref entries (decl-uid (car g)) #f))
      (hash-ref entries (decl-uid (car g)))))
  ;; the early passes (pass_build_ssa_passes' and
  ;; pass_local_optimization_passes' GIMPLE passes) run per function in
  ;; do_per_function_toporder's order: callees first
  (define fns (toporder st-ssa fns-src))
  (define (early-passes st-in fs [done0 '()])
    (for/fold ([st st-in] [acc '()] #:result (values st (reverse acc))) ([f (in-list fs)])
      (define decl (vector-ref f 0))
      ;; the functions whose early passes finished (pass_early_inline's callee bodies)
      (define done (for/hasheqv ([d (in-sequences (in-list done0) (in-list acc))]) (values (decl-uid (vector-ref d 0)) d)))
      (define st0 (gs-set-ssa-version (gs-set-fndecl st decl) (vector-ref f 3)))
      (define-values (cfg* st* locals*)
        (for/fold ([cfg (vector-ref f 1)] [st st0] [locals (vector-ref f 2)]) ([p (in-list (o1-passes st0))])
          (log-bounds! (pass-name p) st decl)
          ;; TODO_remove_unused_locals in todo_flags_start ('start) or finish (#t)
          (define-values (locals0 st0b cfg0)
            (if (eq? (pass-prunes-locals? p) 'start) (remove-unused-locals/clobbers st decl cfg locals) (values locals st cfg)))
          (define-values (cfg1a st1b) (parameterize ([early-bodies done])
                                        (run-pass p (set-decl-flag st0b decl 'local-decls locals0) decl cfg0)))
          ;; pass_early_inline adds the inlined bodies' declarations
          (define-values (locals0* st1a) (take-added-locals st1b decl locals0))
          (define prune? (or (eq? (pass-prunes-locals? p) #t)
                             (and (eq? (pass-name p) 'einline) (decl-flag st1a decl 'einline-inlined #f))))
          (define-values (locals1 st1 cfg1)
            (if prune? (remove-unused-locals/clobbers st1a decl cfg1a locals0*) (values locals0* st1a cfg1a)))
          (print-ssa-function st1 decl locals1 cfg1 (out (pass-name p)))
          (values cfg1 st1 locals1)))
      (values st* (cons (vector decl cfg* locals* (GS-ssa-version st*)) acc))))
  (define-values (st-early0 fns-early0) (early-passes st-ssa fns))
  ;; pass_ipa_cdtor_merge (the first regular IPA pass that changes the
  ;; unit at -O1): the new functions are gimplified, lowered, put into SSA
  ;; and run through the early passes one after the other, after all
  ;; the others (process_new_functions)
  (define-values (st-cd new-fns) (ipa-cdtor-merge st-early0 (map (lambda (f) (vector-ref f 0)) fns-early0) (map (lambda (f) (vector-ref f 1)) fns-early0)))
  (define-values (st-early fns-early)
    (for/fold ([st st-cd] [acc fns-early0]) ([nf (in-list new-fns)])
      (define-values (st1 _cfg entry) (analyze-one st (car nf) (cdr nf)))
      (define-values (st2 done) (early-passes st1 (list entry) acc))
      ;; call_cgraph_insertion_hooks: modref_summaries::insert drops the
      ;; optimization summary the early modref left on the new node (the
      ;; IPA summary is analyzed again, as the early pass modelled it)
      (define st3 (set-decl-flag st2 (car nf) 'modref #f))
      (values st3 (append acc done))))
  ;; the IPA stage, then all_optimizations per remaining function: the
  ;; inline transform (with its fixup / cleanup / remove_unused_locals
  ;; TODOs) precedes the first late pass
  (define-values (st-ipa fns-late plan) (ipa-stage st-early fns-early))
  (for/fold ([st st-ipa]) ([f (in-list fns-late)])
    (define decl (vector-ref f 0))
    (define st0 (gs-set-ssa-version (gs-set-fndecl st decl) (vector-ref f 3)))
    (define my-plan (hash-ref plan (decl-uid decl) #f))
    (define-values (cfg-i locals-i st-i)
      (cond
        [my-plan
         (define-values (c l s) (inline-calls st0 decl (vector-ref f 1) (vector-ref f 2) my-plan))
         (print-ssa-function s decl l c (out 'inline))      ; not a GCC dump: the transform's result for debugging
         (define-values (c2 s2) (fixup-cfg-pass (note-loops s decl c) decl c))
         ;; optimize_inline_calls' TODO_update_address_taken (12.5 and 15.2),
         ;; before TODO_remove_unused_locals (execute_function_todo order);
         ;; the IPA pass has no dump, so its messages are dropped
         (define-values (c2a s2a) (update-addresses-taken (set-decl-flag s2 decl 'local-decls l) decl c2))
         (define-values (l2 s3 c3) (remove-unused-locals/clobbers s2a decl (cfg-clear-messages c2a) l))
         (values c3 l2 s3)]
        ;; inline_transform is queued for every function with a body: with
        ;; nothing inlined, optimize_inline_calls returns 0 and the transform
        ;; is execute_fixup_cfg (its CFG cleanup included).  The IPA inline
        ;; pass has no dump file under -fdump-tree-all, so its "Removing
        ;; basic block" lines are not printed; fixup_cfg3 then finds
        ;; nothing left to change
        [else
         (define-values (c2 s2) (fixup-cfg-pass st0 decl (vector-ref f 1)))
         (values (cfg-clear-messages c2) (vector-ref f 2) s2)]))
    (for/fold ([cfg cfg-i] [st st-i] [locals locals-i] #:result st)
              ([p (in-list (late-passes st-i))] #:when (pass-enabled? p st decl cfg))
      ;; the local decls, for passes that dump the function (dump_function_to_file)
      (log-bounds! (pass-name p) st decl)
      (define-values (localsS stS cfgS)
        (if (eq? (pass-prunes-locals? p) 'start) (remove-unused-locals/clobbers st decl cfg locals) (values locals st cfg)))
      (define-values (cfg1a st1a) (run-pass p (set-decl-flag stS decl 'local-decls localsS) decl cfgS))
      (define-values (locals0 st1) (take-added-locals st1a decl localsS))
      (define-values (locals1 st1b cfg1)
        (if (eq? (pass-prunes-locals? p) #t) (remove-unused-locals/clobbers st1 decl cfg1a locals0) (values locals0 st1 cfg1a)))
      (print-ssa-function st1b decl locals1 cfg1 (out (pass-name p)))
      (values cfg1 st1b locals1)))
  (hash-set (for/hash ([(k o) (in-hash outs)]) (values k (get-output-string o))) 'loop-bounds bounds-log))

;; pass_build_cgraph_edges over a lowered CFG, blocks and statements in
;; order: (values callees refs), the FUNCTION_DECL uids of direct calls
;; (one edge per call) and of the function addresses taken anywhere else
;; in a statement (walk_stmt_load_store_addr_ops: not the call's own
;; callee), both in creation order
;; do_per_function_toporder (passes.cc) over ipa_reverse_postorder
;; (ipa-utils.cc): FNS (vectors decl cfg ...) in the order the early
;; passes visit them.  The cgraph nodes are the defined functions and the
;; functions they call; FOR_EACH_FUNCTION visits them newest first (by
;; cgraph uid: the plugin records it on the declarations that had a node
;; when they were serialized; a callee without one counts as created
;; after those, in first-call order).  The callers lists are newest edge
;; first, edges created per caller in FNS order, statements in order.
;; Pass 0 starts a depth-first walk over the callers from every node that
;; is not address-taken and not only called directly (a defined public
;; function, or a constructor / destructor / `used' one); pass 1 from all
;; the rest.  Nodes are emitted in postorder and visited from the last.
;; GCC 12 ignores an edge from an always_inline caller to a callee that
;; is not always_inline.
(define (toporder st fns)
  (define major (gcc-major-version st))
  (define defined (for/hasheqv ([f (in-list fns)]) (values (decl-uid (vector-ref f 0)) f)))
  (define decls (make-hasheqv))                 ; uid -> a declaration tree
  (define edges '())                            ; (caller . callee) in creation order
  (define addr-taken (make-hasheqv))
  (for ([f (in-list fns)])
    (define d (vector-ref f 0))
    (hash-set! decls (decl-uid d) d)
    (define cfg (vector-ref f 1))
    (for* ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))])
      (define c (and (gcall? g) (gcall-fndecl g)))
      (when c
        (unless (hash-ref decls (decl-uid c) #f) (hash-set! decls (decl-uid c) c))
        (set! edges (cons (cons (decl-uid d) (decl-uid c)) edges))))
    (define-values (_c refs) (cgraph-edges cfg))
    (for ([u (in-list refs)]) (hash-set! addr-taken u #t)))
  (define edges* (reverse edges))
  ;; creation order
  (define known (for/hasheqv ([(u d) (in-hash decls)] #:when (tree-attr d 'cgraph-uid #f)) (values u (tree-attr d 'cgraph-uid))))
  (define top (for/fold ([m 0]) ([(u c) (in-hash known)]) (max m c)))
  (define cuid
    (let loop ([es edges*] [m known] [next (add1 top)])
      (cond
        [(null? es) m]
        [(hash-ref m (cdr (car es)) #f) (loop (cdr es) m next)]
        [else (loop (cdr es) (hash-set m (cdr (car es)) next) (add1 next))])))
  (define nodes (sort (hash-keys cuid) > #:key (lambda (u) (hash-ref cuid u))))
  (define (attrs d) (let ([a (tree-attr d 'attributes #f)]) (if (list? a) a '())))
  (define (always-inline? u) (and (member "always_inline" (attrs (hash-ref decls u))) #t))
  ;; callers lists, newest edge first
  (define callers
    (for/fold ([h (hasheqv)]) ([e (in-list edges*)])
      (hash-set h (cdr e) (cons (car e) (hash-ref h (cdr e) '())))))
  (define (root0? u)
    (define d (hash-ref decls u))
    (and (hash-ref defined u #f) (not (hash-ref addr-taken u #f))
         (or (tree-attr d 'public #f)
             (ormap (lambda (a) (member a '("used" "constructor" "destructor"))) (attrs d)))))
  (define seen (make-hasheqv))
  (define order '())                            ; newest emitted first
  (define (dfs! u)
    (hash-set! seen u #t)
    (for ([c (in-list (hash-ref callers u '()))])
      (unless (or (hash-ref seen c #f)
                  (and (< major 13) (always-inline? c) (not (always-inline? u))))
        (dfs! c)))
    (set! order (cons u order)))
  (for* ([pass (in-list '(0 1))] [u (in-list nodes)])
    (when (and (not (hash-ref seen u #f)) (or (= pass 1) (root0? u)))
      (dfs! u)))
  ;; visited from the last emitted
  (for/list ([u (in-list order)] #:when (hash-ref defined u #f)) (hash-ref defined u)))

(define (cgraph-edges cfg)
  (define callees '()) (define refs '())
  (define (walk! x)
    (cond
      [(Tree? x)
       (when (and (eq? (tree-code x) 'addr_expr) (Tree? (tree-operand x 0))
                  (eq? (tree-code (tree-operand x 0)) 'function_decl))
         (set! refs (cons (decl-uid (tree-operand x 0)) refs)))
       (for ([o (in-pvector (tree-ops x))]) (walk! o))]
      [(pvector? x) (for ([o (in-pvector x)]) (walk! o))]
      [else (void)]))
  (for* ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))])
    (define d (and (gcall? g) (gcall-fndecl g)))
    (when d (set! callees (cons (decl-uid d) callees)))
    (for ([x (in-vector (struct->vector g))] #:unless (and (gcall? g) (eq? x (gcall-fn g))))
      (walk! x)))
  (values (reverse callees) (reverse refs)))

;; the ";; Loop N" header bounds of a GCC dump: function -> loop -> (list upper likely estimate)
(define (dump-loop-bounds text)
  (for/fold ([acc (hash)] [fn #f] [loop #f] #:result acc) ([l (in-list (string-split text "\n"))])
    (cond
      [(regexp-match #px"^;; Function (\\w+)" l) => (lambda (m) (values acc (cadr m) #f))]
      [(regexp-match #px"^;; Loop (\\d+)" l) => (lambda (m) (values acc fn (string->number (cadr m))))]
      [(regexp-match #px"^;;\\s+(upper_bound|likely_upper_bound|estimate) (\\d+)" l)
       => (lambda (m)
            (define k (case (cadr m) [("upper_bound") 0] [("likely_upper_bound") 1] [else 2]))
            (define cur (hash-ref (hash-ref acc fn (hash)) loop (list #f #f #f)))
            (values (hash-set acc fn (hash-set (hash-ref acc fn (hash)) loop (list-set cur k (string->number (caddr m))))) fn loop))]
      [else (values acc fn loop)])))

;; the stages compared, in dump order; a stage without a GCC dump file
;; for that version (a pass GCC does not run there) is skipped
(define lowering-stages '(gimple lower eh cfg ssa))
;; ealias at GCC 12 dumps the points-to constraints and sets, which are not reproduced
;; waccess2 dumps pointer_query cache counters that depend on GCC internals
(define (stage-excluded? ver stage)
  (or (and (memq stage '(ealias alias)) (string=? ver "12.5.0"))
      (eq? stage 'waccess2)))

;; fixtures that reach an unported case: that pass runs as the identity
;; and only the stages before it are compared.  noret.c: a function
;; ending in a noreturn call; modref1 (GCC 15) prints "Always executed
;; bbbs" differently and local-pure-const2 needs the IPA pure-const
;; propagation (not ported).
(define fixture-stop '(("noret.c" . modref1)))
(define fixtures-o1 '("basic.c" "calls.c" "struct.c" "ccp.c" "thread.c" "sink.c" "audit.c" "nonnull.c" "slsr.c" "factor.c" "vnneg.c" "ethread.c" "lim.c" "reassoc.c" "subtract.c" "vnconv.c" "rpar.c" "rauid.c" "prange.c" "mneg.c" "vnshl.c" "xplusx.c" "mulrule.c" "cpsu.c" "ccpsu.c" "ccpcond.c" "ccpfga.c" "constagg.c" "ehlower.c" "noret.c" "addrtk.c" "sccopy.c" "domord.c" "domord2.c" "aexec.c" "divmod.c" "divrng.c" "nullret.c" "boolnot.c" "shared.c" "analyze.c" "used.c" "ipaloop.c" "callheur.c" "fnspec.c" "ptrquery.c" "latches.c" "phiopt.c" "phiminmax.c" "phiabs.c" "phifactor.c" "inlvop.c" "inltopo.c" "uselist.c" "ccpalloc.c" "inlparm.c" "chstatic.c" "inlcnt.c" "strlenrng.c" "initcond.c" "cdtor.c" "cdtor2.c" "cdtor3.c" "cdtor4.c" "cdtor5.c" "deadloop.c" "unrolldia.c" "ivfixed.c" "complit.c" "stdiofold.c" "stdiokeep.c" "einl.c" "fresz.c" "remuxpat.c" "ipainl.c" "chkfold.c" "vrphi.c" "objsize.c" "attrs.c" "userfmt.c" "swtree.c" "memfold.c" "constpool.c" "ctorclear.c" "fwaddr.c" "negsub.c" "domload.c" "strphi.c" "dom12thr.c" "useorder.c" "clobrm.c" "memchk.c" "memal.c" "objsz.c" "cmpmerge.c" "loopsib.c" "loopnum.c" "ivscale.c" "domrng.c" "ivexpand.c" "peeled.c" "lcvirt.c" "dcevuse.c" "thrrt.c" "accattr.c" "domhdr.c" "inlloop.c" "unionctor.c" "ivouter.c" "domrq.c" "finitep.c" "stackinl.c" "relorder.c" "ivspeed.c" "scevrange.c" "localalign.c" "profscale.c" "coldch.c" "vnskip.c" "escloc.c" "dsekill.c" "ipasum.c" "coldpred.c" "sracand.c" "icomb.c" "ctrlalt.c" "aggarg.c" "cpreeval.c" "cpreeval2.c" "inlunused.c" "dom12nn.c" "nitstep.c" "orpred.c" "muxflags.c" "sra2.c" "alwinl.c" "tcmain.c" "localext.c" "strchk.c" "shcount.c" "fnaddr.c" "inlcanon.c" "inlprob.c" "noexit.c" "ipapc.c" "nestinl.c" "memalias.c" "laddr.c" "ptrcmp.c" "nonnullthr.c" "chfold.c" "thrmerge.c" "reassocpd.c" "latchvop.c" "infloop.c" "ifcvar.c" "noretnd.c" "chuse.c" "ivptr.c" "modparm.c" "scevsplit.c" "ccpcap.c" "assocsub.c" "ivarr.c" "snpchk.c" "shmask.c" "inlstatic.c" "anonu.c" "einlpred.c" "vnpd.c" "phipred.c" "domsing.c" "mmcmp.c" "dommm.c" "loopord.c" "constagg.c" "swpre.c" "swdense.c" "dsetrim.c" "mcchk.c" "callclob.c" "notand.c" "swstr.c" "loopphi.c" "cstore.c" "ptrnn.c" "rtest.c" "callres.c" "nonneg.c" "batch3.c" "realcst.c" "frarith.c" "frgori.c" "hexcst.c" "lcall.c" "frunord.c" "phfloat.c" "mathfn.c" "powexp.c" "cdce.c" "sincos.c" "condexpr.c" "cdcen.c" "relation.c" "symvr.c" "thrsym.c" "pequiv.c" "castassert.c" "ovfrel.c" "maskrt.c" "erbasic.c" "ovfb.c" "fwgen.c" "ovfc.c" "fwgen2.c"))
(define (stop-of name) (let ([p (assoc name fixture-stop)]) (and p (cdr p))))
(define (stage-texts-for name tu)
  (define stop (stop-of name))
  (parameterize ([o1-skip-passes (if stop (list stop) '())]) (o1-stage-texts tu)))
;; the stages before STOP (all when #f)
(define (stages-before stages stop)
  (if stop (let loop ([ss stages]) (if (or (null? ss) (eq? (car ss) stop)) '() (cons (car ss) (loop (cdr ss))))) stages))

(module+ test
  ;; GCC 15 prints the loops' iteration bounds in the ";; Loop" headers
  ;; of every dump: they must equal ours at the start of that pass
  (for ([name fixtures-o1])
    (define tu (read-gccast-file (build-path fixtures (format "~a.15.2.0.O1.dat" name))))
    (define log (hash-ref (stage-texts-for name tu) 'loop-bounds))
    (define compared (stages-before (append lowering-stages (map pass-name (o1-passes (import-tu tu #:optimize 1)))
                                            (map pass-name (late-passes (import-tu tu #:optimize 1))))
                                    (stop-of name)))
    (test-case (format "~a 15.2.0 -O1: loop iteration bounds at every pass" name)
      (for ([(stage fns) (in-hash log)] #:when (memq stage compared))
        (define f (build-path fixtures (format "~a.15.2.0.O1.~a" name stage)))
        (when (file-exists? f)
          (for* ([(fn loops) (in-hash (dump-loop-bounds (file->string f)))] [(num g) (in-hash loops)])
            (define b (hash-ref (hash-ref fns fn (hasheqv)) num #f))
            (define ours (if b (list (vector-ref (struct->vector b) 1) (vector-ref (struct->vector b) 2) (vector-ref (struct->vector b) 3)) (list #f #f #f)))
            (check-equal? ours g (format "~a ~a loop ~a" stage fn num)))))))
  (for* ([ver '("15.2.0" "12.5.0")]
         [name fixtures-o1])
    (define tu (read-gccast-file (build-path fixtures (format "~a.~a.O1.dat" name ver))))
    (define texts (stage-texts-for name tu))
    (define stages (stages-before (append lowering-stages (map pass-name (o1-passes (import-tu tu #:optimize 1)))
                                          (map pass-name (late-passes (import-tu tu #:optimize 1))))
                                  (stop-of name)))
    (for ([stage stages]
          #:unless (stage-excluded? ver stage)
          #:when (file-exists? (build-path fixtures (format "~a.~a.O1.~a" name ver stage))))
      (test-case (format "~a ~a -O1: ~a dump aligns with GCC" name ver stage)
        (define ours (split-functions (hash-ref texts stage)))
        (define gcc (split-functions (file->string (build-path fixtures (format "~a.~a.O1.~a" name ver stage)))))
        (check-equal? (sort (hash-keys ours) string<?) (sort (hash-keys gcc) string<?))
        (for ([(fname g) (in-hash gcc)] #:when (hash-ref ours fname #f))
          (define o (hash-ref ours fname))
          (unless (string=? o g)
            (fail (format "mismatch (~a ~a -O1 ~a ~a)\n~a\n--- ours ---\n~a\n--- gcc ---\n~a" name ver stage fname (first-diff o g) o g))))))))
