#lang racket/base

;; ============================================================
;; opt: points-to for the call clobber / use sets of local variables
;; (gcc/tree-ssa-structalias.cc, non-IPA mode), computed by
;; pass_build_ealias ("ealias") and pass_build_alias ("alias")
;; ============================================================
;;
;; Only what decides whether a call may clobber or read an automatic
;; variable is modelled.  A points-to set is (flags . locals): flag ESC
;; stands for NONLOCAL and ESCAPED (global memory and every escaped
;; local), ANY for ANYTHING; locals are the automatic variables whose
;; address it may hold.  The solver iterates the statements to a fixed
;; point over
;;   - SSA names: copies, conversions, POINTER_PLUS, PHIs, and any other
;;     operation as the union of its operands (comparisons, POINTER_DIFF:
;;     nothing); a non-zero constant points to NONLOCAL, zero to nothing;
;;     an incoming parameter to NONLOCAL; a load to the contents of what
;;     the pointer points to (*ESC is ESC);
;;   - stores: the contents of the pointed-to locals; a store to global
;;     memory (a global declaration or through ESC) makes the value
;;     escape (make_escape_constraint);
;;   - calls (handle_rhs_call / handle_call_arg with gimple_call_arg_flags:
;;     the fnspec and the callee's modref summary): `*arg = callescape`
;;     unless EAF_NO_DIRECT_CLOBBER, the argument escapes when neither
;;     EAF_NO_DIRECT_ESCAPE nor EAF_NO_INDIRECT_ESCAPE is set and the call
;;     writes global memory (determine_global_memory_access), the result
;;     is callescape and the arguments returned directly / indirectly
;;     (ERF_RETURNS_ARG: that argument);
;;   - ESCAPED = *ESCAPED (the contents of escaped locals escape).
;; Returns do not make locals escape (12.5 filters them when
;; post-processing, 15.2 uses ESCAPED_RETURN).
;;
;; The result is the function's 'pta flag: the escaped locals, the
;; points-to set of each SSA name and the contents of each local.
;; Inlining resets ESCAPED (pt_solution_reset): inline.rkt clears the
;; flag.  The call clobber / use sets are formed when asked from the
;; recorded sets of the call's arguments (an SSA argument without one,
;; created after the analysis, counts as ANYTHING): ESCAPED when the call
;; writes (reads) global memory, the direct targets of an argument
;; without EAF_NO_DIRECT_CLOBBER (_READ) and the locals reachable from
;; them without EAF_NO_INDIRECT_CLOBBER (_READ).
;;
;; Not ported: field-sensitivity and offsets, heap variables (a
;; malloc result is ESC), builtins' own constraints
;; (find_func_aliases_for_builtin_call; their fnspec flags are used),
;; asm, IPA mode, points-to of pointers for MEM_REF bases.
;; ============================================================

(require "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "ssa-ops.rkt"
         "fnspec.rkt"
         (only-in "modref.rkt" modref-summary-info)
         (only-in "alias.rkt" pta-call-hooks))

(provide compute-pta pta-clear)

(define EAF-UNUSED 2) (define EAF-NDC 4) (define EAF-NIC 8) (define EAF-NDE 16) (define EAF-NIE 32)
(define EAF-NRD 64) (define EAF-NRI 128) (define EAF-NDR 256) (define EAF-NIR 512)
(define implicit-const-eaf (bitwise-ior EAF-NDC EAF-NIC EAF-NDE EAF-NIE EAF-NDR EAF-NIR EAF-NRI))
(define implicit-pure-eaf (bitwise-ior EAF-NDC EAF-NIC EAF-NDE EAF-NIE))
(define ECF-MALLOC 16) (define ECF-NOVOPS 512)
(define (f? flags b) (not (zero? (bitwise-and flags b))))

;; ---- points-to sets --------------------------------------------------
(define ESC 1) (define ANY 2)
(define empty-pts (cons 0 (hasheqv)))
(define esc-pts (cons ESC (hasheqv)))
(define any-pts (cons ANY (hasheqv)))
(define (pts-union a b)
  (cond [(eq? a b) a]
        [else (cons (bitwise-ior (car a) (car b))
                    (for/fold ([h (cdr a)]) ([(k v) (in-hash (cdr b))]) (hash-set h k v)))]))
(define (pts-subset? a b)
  (and (= (bitwise-ior (car a) (car b)) (car b))
       (for/and ([k (in-hash-keys (cdr a))]) (hash-has-key? (cdr b) k))))

;; auto_var_in_fn_p
(define (auto-var? d)
  (and (memq (tree-code d) '(var_decl parm_decl result_decl)) (not (tree-static d)) (not (decl-external d))))

(define (base-of t)
  (let loop ([t t])
    (cond
      [(handled-component-p t) (loop (tree-operand t 0))]
      [(and (memq (tree-code t) '(mem_ref target_mem_ref)) (eq? (tree-code (tree-operand t 0)) 'addr_expr))
       (loop (tree-operand (tree-operand t 0) 0))]
      [else t])))

;; gimple_call_arg_flags
(define (call-arg-flags st g i)
  (define spec (call-fnspec st g))
  (define info (modref-summary-info st (gcall-fndecl g)))
  (define af (and info (vector-ref info 0)))
  (bitwise-ior (if (fnspec-known? spec) (fnspec-arg-eaf-flags spec i) 0)
               (if (and af (< i (vector-length af))) (vector-ref af i) 0)))
;; determine_global_memory_access: (values writes reads)
(define (global-memory-access st g writes0 reads0)
  (define info (modref-summary-info st (gcall-fndecl g)))
  (define spec (call-fnspec st g))
  (define w1 (and writes0 (if info (vector-ref info 2) #t)))
  (define r1 (and reads0 (if info (vector-ref info 1) #t)))
  (define known? (and (or w1 r1) (fnspec-known? spec)))
  (values (and w1 (not (and known? (not (fnspec-global-memory-written? spec)))))
          (and r1 (not (and known? (not (fnspec-global-memory-read? spec)))))))
;; the implicit flags and global accesses of a call by its ECF flags
;; (find_func_aliases_for_call); #f when the call has no constraints
(define (call-kind st g)
  (define ecf (call-ecf st g))
  (cond
    [(f? ecf (bitwise-ior ECF-CONST ECF-NOVOPS)) (and (gcall-lhs g) (vector implicit-const-eaf #f #f))]
    [(f? ecf (bitwise-ior ECF-PURE ECF-LOOPING)) (vector implicit-pure-eaf #f #t)]
    [else (vector 0 #t #t)]))
;; gimple_call_return_flags: 'noalias, an argument index, or #f
(define (call-return st g)
  (define spec (call-fnspec st g))
  (cond
    [(f? (call-ecf st g) ECF-MALLOC) 'noalias]
    [(and (fnspec-known? spec) (fnspec-returns-arg spec)) => values]
    [(and (fnspec-known? spec) (fnspec-returns-noalias? spec)) 'noalias]
    [else #f]))

;; ---- the analysis ----------------------------------------------------
(struct pta-info (escaped names contents) #:prefab)

(define (pta-clear st fndecl) (set-decl-flag st fndecl 'pta #f))

(define (compute-pta st fndecl cfg)
  (define names (make-hasheqv))         ; version -> pts
  (define contents (make-hasheqv))      ; local uid -> pts
  (define escaped (make-hasheqv))       ; local uid -> decl
  (define changed? #t)
  (define (name-pts t)
    (cond
      [(hash-ref names (ssa-name-version t) #f) => values]
      [(and (ssa-default-def? t) (let ([v (ssa-name-var t)]) (and v (eq? (tree-code v) 'parm_decl)))) esc-pts]
      [else empty-pts]))
  (define (add-name! t p)
    (define old (name-pts t))
    (unless (pts-subset? p old)
      (set! changed? #t) (hash-set! names (ssa-name-version t) (pts-union old p))))
  (define (content-of d)
    (hash-ref contents (decl-uid d) (lambda () (if (eq? (tree-code d) 'parm_decl) esc-pts empty-pts))))
  (define (add-content! d p)
    (define old (content-of d))
    (unless (pts-subset? p old)
      (set! changed? #t) (hash-set! contents (decl-uid d) (pts-union old p))))
  (define (escape! p)
    (for ([(k d) (in-hash (cdr p))] #:unless (hash-has-key? escaped k))
      (set! changed? #t) (hash-set! escaped k d)))
  ;; *P
  (define (deref p)
    (for/fold ([acc (cons (car p) (hasheqv))]) ([d (in-hash-values (cdr p))]) (pts-union acc (content-of d))))
  ;; the locals reachable from P's targets (indirect accesses)
  (define (reach p)
    (let loop ([acc (deref p)] [todo (hash-values (cdr (deref p)))])
      (cond
        [(null? todo) acc]
        [else
         (define c (content-of (car todo)))
         (define new (for/list ([(k d) (in-hash (cdr c))] #:unless (hash-has-key? (cdr acc) k)) d))
         (loop (pts-union acc c) (append (cdr todo) new))])))
  (define (addr-of x)
    (define b (base-of x))
    (cond
      [(memq (tree-code b) '(mem_ref target_mem_ref)) (value (tree-operand b 0))]
      [(and (memq (tree-code b) '(var_decl parm_decl result_decl)) (auto-var? b)) (cons 0 (hasheqv (decl-uid b) b))]
      [(memq (tree-code b) '(string_cst const_decl)) empty-pts]
      [else esc-pts]))
  (define (load ref)
    (define b (base-of ref))
    (cond
      [(memq (tree-code b) '(mem_ref target_mem_ref)) (deref (value (tree-operand b 0)))]
      [(and (memq (tree-code b) '(var_decl parm_decl result_decl)) (auto-var? b)) (content-of b)]
      [(memq (tree-code b) '(var_decl parm_decl result_decl)) esc-pts]
      [(eq? (tree-code b) 'string_cst) empty-pts]
      [else any-pts]))
  ;; get_constraint_for_rhs
  (define (value t)
    (cond
      [(not t) empty-pts]
      [(ssa-name? t) (name-pts t)]
      [(and (eq? (tree-code t) 'integer_cst) (zero? (integer-cst-value t))) empty-pts]
      [(eq? (tree-code t) 'string_cst) empty-pts]
      [(constant-class-p st t) esc-pts]
      [(eq? (tree-code t) 'addr_expr) (addr-of (tree-operand t 0))]
      [(eq? (tree-code t) 'constructor)
       (for/fold ([acc empty-pts]) ([e (in-pvector (constructor-elts t))])
         (pts-union acc (value (if (pair? e) (cdr e) e))))]
      [(or (handled-component-p t) (memq (tree-code t) '(mem_ref target_mem_ref var_decl parm_decl result_decl)))
       (load t)]
      [else any-pts]))
  (define (store! lhs p)
    (define b (base-of lhs))
    (cond
      [(memq (tree-code b) '(mem_ref target_mem_ref))
       (define tgt (value (tree-operand b 0)))
       (for ([d (in-hash-values (cdr tgt))]) (add-content! d p))
       (unless (zero? (car tgt)) (escape! p))]
      [(and (memq (tree-code b) '(var_decl parm_decl result_decl)) (auto-var? b)) (add-content! b p)]
      [else (escape! p)]))
  (define (assign-value g)
    (define code (gassign-code g))
    (cond
      [(gassign-single-p st g) (value (gassign-rhs1 g))]
      [(memq code '(pointer_plus_expr nop_expr convert_expr view_convert_expr)) (value (gassign-rhs1 g))]
      [(or (eq? (tree-code-class st code) 'tcc_comparison) (memq code '(pointer_diff_expr truth_and_expr truth_or_expr truth_xor_expr truth_not_expr)))
       empty-pts]
      [(and (eq? code 'bit_and_expr) (gassign-rhs2 g) (eq? (tree-code (gassign-rhs2 g)) 'integer_cst)) (value (gassign-rhs1 g))]
      [else (for/fold ([acc (value (gassign-rhs1 g))]) ([o (list (gassign-rhs2 g) (gassign-rhs3 g))] #:when o)
              (pts-union acc (value o)))]))
  (define (visit-call! g)
    (define kind (call-kind st g))
    (when kind
      (define implicit (vector-ref kind 0))
      (define-values (writes _r) (global-memory-access st g (vector-ref kind 1) (vector-ref kind 2)))
      (define args (pvector->list (gcall-args g)))
      (define lhs (gcall-lhs g))
      (define flags (for/list ([a (in-list args)] [i (in-naturals)]) (bitwise-ior (call-arg-flags st g i) implicit)))
      ;; callescape: NONLOCAL and the arguments escaping into the call
      (define callescape
        (for/fold ([acc esc-pts]) ([a (in-list args)] [fl (in-list flags)] #:unless (f? fl EAF-UNUSED))
          (cond
            [(not (f? fl (bitwise-ior EAF-NDE EAF-NIE))) (pts-union acc (value a))]
            [(not (f? fl EAF-NIE)) (pts-union acc (deref (value a)))]
            [else acc])))
      (define result
        (for/fold ([acc callescape]) ([a (in-list args)] [fl (in-list flags)] #:unless (f? fl EAF-UNUSED))
          (define v (value a))
          (define fl* (if (and lhs (f? fl EAF-NDR)) (bitwise-ior fl EAF-NRI) fl))
          (let* ([acc (if (f? fl* EAF-NRD) acc (pts-union acc v))]
                 [acc (if (f? fl* EAF-NRI) acc (pts-union acc (reach v)))])
            acc)))
      (for ([a (in-list args)] [fl (in-list flags)] #:unless (f? fl EAF-UNUSED))
        (define v (value a))
        (unless (f? fl EAF-NDC) (for ([d (in-hash-values (cdr v))]) (add-content! d callescape)))
        (unless (f? fl EAF-NIC) (for ([d (in-hash-values (cdr (reach v)))]) (add-content! d callescape)))
        (when (and writes (not (f? fl (bitwise-ior EAF-NDE EAF-NIE)))) (escape! v)))
      (when lhs
        (define r (call-return st g))
        (define lv (cond [(eq? r 'noalias) esc-pts]
                         [(and (exact-integer? r) (< r (length args))) (value (list-ref args r))]
                         [else result]))
        (if (ssa-name? lhs) (add-name! lhs lv) (store! lhs lv)))))
  (let loop ()
    (set! changed? #f)
    (for ([bb (in-pvector (cfg-bbs cfg))])
      (define blk (cfg-block cfg bb))
      (for ([ph (in-pvector (GBlock-phis blk))] #:unless (ssa-virtual? (gphi-result ph)))
        (for ([a (in-pvector (gphi-args ph))]) (add-name! (gphi-result ph) (value (cdr a)))))
      (for ([g (in-pvector (GBlock-stmts blk))])
        (cond
          [(gassign? g)
           (define lhs (gassign-lhs g))
           (define v (assign-value g))
           (if (ssa-name? lhs) (add-name! lhs v) (store! lhs v))]
          [(gcall? g) (visit-call! g)]
          [else (void)])))
    ;; ESCAPED = *ESCAPED
    (for ([d (in-list (hash-values escaped))]) (escape! (content-of d)))
    (when changed? (loop)))
  ;; 'pta-ran: PTA has computed SSA_NAME_PTR_INFO solutions in this
  ;; function at least once (never cleared; inlining clears 'pta only)
  (set-decl-flag (set-decl-flag st fndecl 'pta-ran #t) fndecl 'pta
                 (pta-info (for/hasheqv ([(k d) (in-hash escaped)]) (values k #t))
                           (for/hasheqv ([(k v) (in-hash names)]) (values k v))
                           (for/hasheqv ([(k v) (in-hash contents)]) (values k v)))))

;; ---- queries (alias.rkt call clobber / use of a local declaration) ------
;; 'no when the call's clobber (use) set cannot include local DECL, #f
;; when unknown
(define (call-touches? st g decl clobber?)
  (define info (decl-flag st (GS-fndecl st) 'pta #f))
  (cond
    [(not (pta-info? info)) #f]
    [else
     (define kind (call-kind st g))
     (define uid (decl-uid decl))
     (define (content-of d) (hash-ref (pta-info-contents info) (decl-uid d) (lambda () (if (eq? (tree-code d) 'parm_decl) esc-pts empty-pts))))
     (define (value t)
       (cond
         [(ssa-name? t)
          (or (hash-ref (pta-info-names info) (ssa-name-version t) #f)
              (if (and (ssa-default-def? t) (let ([v (ssa-name-var t)]) (and v (memq (tree-code v) '(parm_decl var_decl result_decl)))))
                  (if (eq? (tree-code (ssa-name-var t)) 'parm_decl) esc-pts empty-pts)
                  any-pts))]
         [(eq? (tree-code t) 'addr_expr)
          (define b (base-of (tree-operand t 0)))
          (cond
            [(memq (tree-code b) '(mem_ref target_mem_ref)) (value (tree-operand b 0))]
            [(and (memq (tree-code b) '(var_decl parm_decl result_decl)) (auto-var? b)) (cons 0 (hasheqv (decl-uid b) b))]
            [else esc-pts])]
         [else empty-pts]))
     (define (reach p)
       (let loop ([acc (cons (car p) (hasheqv))] [todo (hash-values (cdr p))])
         (cond
           [(null? todo) acc]
           [else
            (define c (content-of (car todo)))
            (define new (for/list ([(k d) (in-hash (cdr c))] #:unless (hash-has-key? (cdr acc) k)) d))
            (loop (pts-union acc c) (append (cdr todo) new))])))
     (define (has? p) (or (f? (car p) ANY) (hash-has-key? (cdr p) uid)))
     (define implicit (if kind (vector-ref kind 0) 0))
     (define-values (writes reads)
       (if kind (global-memory-access st g (vector-ref kind 1) (vector-ref kind 2)) (values #f #f)))
     (define global? (if clobber? writes reads))
     (define touched?
       (or (and global? (hash-has-key? (pta-info-escaped info) uid))
           (and kind
                (for/or ([a (in-pvector (gcall-args g))] [i (in-naturals)])
                  (define fl (bitwise-ior (call-arg-flags st g i) implicit))
                  (define-values (dflag iflag) (if clobber? (values EAF-NDC EAF-NIC) (values EAF-NDR EAF-NIR)))
                  (and (not (f? fl EAF-UNUSED))
                       (let ([v (value a)])
                         (or (and (not (f? fl dflag)) (has? v))
                             (and (not (f? fl iflag)) (has? (reach v)))
                             ;; uses: callescape (escaping arguments)
                             (and (not clobber?) (not (f? fl (bitwise-ior EAF-NDE EAF-NIE))) (has? v)))))))))
     (if touched? #f 'no)]))

(set-box! pta-call-hooks
          (cons (lambda (st g decl) (call-touches? st g decl #t))
                (lambda (st g decl) (call-touches? st g decl #f))))
