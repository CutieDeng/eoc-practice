#lang racket/base

;; ============================================================
;; opt: pass_call_cdce (gcc/tree-call-cdce.cc), 12.5 and 15.2
;; ============================================================
;;
;; (cdce-pass st fndecl cfg) -> (values cfg st)
;;   The built-in math calls of the blocks optimized for speed, in block
;;   order: a call with a lhs when can_use_internal_fn (a VDEF, an
;;   internal function the target supports: IFN_SQRT for SF / DF on
;;   aarch64, and an argument range to test), a call without one when
;;   can_test_argument_range (get_no_error_domain's single domain, pow
;;   with a constant base in (1, 256] or a base converted from an 8, 16
;;   or 32 bit integer).
;;   gen_shrink_wrap_conditions builds, per bound, DCE_COND_LB / _UB = ARG
;;   and DCE_COND_LB_TEST / _UB_TEST = ARG u>= / u> / u<= / u< BOUND and a
;;   GIMPLE_COND on it (pow: the exponent bound, then DCE_COND1 = the
;;   integer base and if (DCE_COND1 > 0)); the last group is tested
;;   first.  shrink_wrap_one_built_in_call_with_conds splits the call's
;;   block after the call (the join) and after each condition, the call
;;   reached on a false condition with probability very_unlikely; with a
;;   lhs the call's value moves to .SQRT (ARGS) on the true path (a block
;;   split on the edge to the join), the library call gets a copy of the
;;   lhs and a PHI of the two replaces the uses.  The counts follow:
;;   the call block gets the sum of its incoming edge counts, a guard
;;   reached through the true edge its source's count less that sum.
;;   TODO_update_ssa (mark_virtual_operands_for_renaming): the join gets
;;   a virtual PHI of the call's VDEF and the VUSE reaching the guards,
;;   which takes over the VDEF's uses; the update messages are printed.
;;   The EDOM-only path (use_internal_fn with nconds == 0): a call with a
;;   lhs whose argument range cannot be tested (check_target_format fails
;;   for HFmode) but whose only errno is EDOM: .SQRT (ARGS) takes the
;;   lhs and the library call, without a lhs, runs when LHS == LHS is
;;   false (no TARGET_EDOM, so the call stays); the internal call stays
;;   before the condition and no PHI is built.  On aarch64 only sqrt has
;;   an internal function, for _Float16 only in 12.5 (optabs.rkt).
;;   The _FloatN variants follow CASE_FLT_FN_FLOATN_NX: 12.5 has them for
;;   sqrt only, 15.2 for every function of can_test_argument_range but
;;   exp10 / pow10 and of edom_only_function but significand; the domain
;;   bounds follow the argument's mode (HF, SF, DF, TF; long double is DF).
;; Not ported: a call ending its block (stmt_ends_bb_p: the join is the
;; fallthru successor, split when it has other predecessors).  Only a call
;; that may throw ends a block here; in C without -fexceptions every call
;; is nothrow, and the O1 pipeline has no EH (resx / eh_dispatch) support
;; for the C++ case (g++ -O1: a user-declared log inside try).
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         (only-in "../ssa.rkt" stmt-vuse stmt-vdef)
         "ssa-ops.rkt"
         "mfn.rkt"
         (only-in "fnspec.rkt" call-builtin-code)
         (only-in "hotness.rkt" optimize-bb-for-speed?)
         (only-in "optabs.rkt" ifn-supported?)
         (only-in "switchlower.rkt" update-ssa-vops-messages)
         (only-in "loop-pipeline.rkt" set-use-everywhere))
(provide cdce-pass)

(define PROB-BASE 134217728)
;; profile_probability::very_unlikely: guessed_always () / 2000, less one
(define VERY-UNLIKELY (sub1 (quotient (+ PROB-BASE 1000) 2000)))

(define (fn-in? code bases)
  (and code
       (for/or ([b (in-list bases)])
         (member code (list (string-append "BUILT_IN_" b) (string-append "BUILT_IN_" b "F") (string-append "BUILT_IN_" b "L"))))
       #t))
(define floatn-suffixes '("F16" "F32" "F64" "F128" "F32X" "F64X" "F128X"))
;; CODE as one of BASES with the suffix "", "F", "L" or a _FloatN one ->
;; (cons base suffix) or #f
(define (fn-split code bases)
  (and code
       (for*/first ([b (in-list bases)] [x (in-list (list* "" "F" "L" floatn-suffixes))]
                    #:when (equal? code (string-append "BUILT_IN_" b x)))
         (cons b x))))
;; CASE_FLT_FN for BASES, CASE_FLT_FN_FLOATN_NX for those of FLOATN-BASES
(define (fn-in/n? code bases floatn-bases)
  (define p (fn-split code bases))
  (and p (or (member (cdr p) '("" "F" "L")) (member (car p) floatn-bases)) #t))
(define (v15? st) (>= (gcc-major-version st) 15))
(define (mode-of st t) (type-attr st (tree-type t) 'mode #f))
;; check_target_format: IEEE single / double / quad
(define (target-format-ok? st t) (and (member (mode-of st t) '("SF" "DF" "TF")) #t))

;; check_pow
(define (check-pow st g)
  (define args (gcall-args g))
  (and (= 2 (pvector-length args))
       (let ([base (pvector-ref args 0)] [expn (pvector-ref args 1)])
         (and (target-format-ok? st expn)
              (not (and (eq? (tree-code expn) 'real_cst) (eq? (tree-code base) 'real_cst)))
              (cond
                [(eq? (tree-code base) 'real_cst)
                 (define v (tree-attr base 'real #f))
                 (define x (or (and (real? v) v) (real-cst-number base)))
                 (and x (> x 1) (<= x 256))]
                [(ssa-name? base) (and (pow-int-base st base) #t)]
                [else #f])))))
;; the integer of a FLOAT_EXPR base (8, 16 or 32 bits) or #f
(define int-base-def (make-parameter (lambda (n) #f)))
(define (pow-int-base st base)
  (define d ((int-base-def) base))
  (and d (gassign? d) (eq? (gassign-code d) 'float_expr)
       (let* ([v (gassign-rhs1 d)] [ty (tree-type v)])
         (and (eq? (type-code st ty) 'integer_type)
              (memv (type-attr st ty 'precision #f) '(8 16 32))
              v))))
(define (real-cst-number t)
  (define h (tree-attr t 'hex #f))
  (and (string? h)
       (let ([m (regexp-match #px"^(-?)0x([0-9a-fA-F]*)\\.([0-9a-fA-F]*)p([-+]?[0-9]+)$" h)])
         (and m (let* ([digits (string-append (caddr m) (cadddr m))]
                       [mant (if (string=? digits "") 0 (string->number digits 16))]
                       [e (string->number (list-ref m 4))]
                       [v (* mant (expt 2 (- e (* 4 (string-length (cadddr m))))))])
                  (if (string=? (cadr m) "-") (- v) v))))))

;; can_test_argument_range
(define range-bases '("ACOS" "ASIN" "ACOSH" "ATANH" "COSH" "SINH" "LOG" "LOG2" "LOG10" "LOG1P"
                      "EXP" "EXP2" "EXP10" "EXPM1" "POW10" "SQRT"))
(define (can-test-argument-range? st g code)
  (cond
    [(fn-in/n? code range-bases (if (v15? st) (remove* '("EXP10" "POW10") range-bases) '("SQRT")))
     (and (> (pvector-length (gcall-args g)) 0) (target-format-ok? st (pvector-ref (gcall-args g) 0)))]
    [(equal? code "BUILT_IN_POW") (check-pow st g)]
    [else #f]))
;; edom_only_function
(define edom-bases '("ACOS" "ASIN" "ATAN" "COS" "SIGNIFICAND" "SIN" "SQRT" "FMOD" "REMAINDER"))
(define (edom-only? st code)
  (fn-in/n? code edom-bases (if (v15? st) (remove "SIGNIFICAND" edom-bases) '("SQRT"))))
;; replacement_internal_fn: the internal function the target supports
(define (replacement-ifn st g code)
  (and (fn-in/n? code '("SQRT") '("SQRT"))
       (eq? #t (ifn-supported? st "SQRT" (mode-of st (gcall-lhs g))))
       "SQRT"))

;; get_no_error_domain -> (list lb has-lb lb-incl ub has-ub ub-incl); the
;; width-dependent bounds by the argument's mode (a long double is DFmode
;; here, emax 1024; _Float64x is TFmode)
(define (no-error-domain code mode)
  (define base (car (fn-split code range-bases)))
  (define (by-width h f d q) (case mode [("HF") h] [("SF") f] [("TF") q] [else d]))
  (case base
    [("ACOS" "ASIN") '(-1 #t #t 1 #t #t)]
    [("ACOSH") '(1 #t #t 1 #f #f)]
    [("ATANH") '(-1 #t #f 1 #t #f)]
    [("COSH" "SINH") (let ([n (by-width 11 89 710 11357)]) (list (- n) #t #f n #t #f))]
    [("LOG" "LOG2" "LOG10") '(0 #t #f 0 #f #f)]
    [("LOG1P") '(-1 #t #f 0 #f #f)]
    [("EXP" "EXPM1") (list -1 #f #f (by-width 11 88 709 11356) #t #f)]
    [("EXP2") (list -1 #f #f (by-width 16 128 1024 16384) #t #f)]
    [("EXP10" "POW10") (list -1 #f #f (by-width #f 38 308 4932) #t #f)]
    [("SQRT") '(0 #t #t 0 #f #f)]
    [else (error 'cdce "get_no_error_domain: ~a" code)]))

;; GCC edges as objects: a split moves the source of an edge to the new block
(struct ed ([src #:mutable] [dest #:mutable]))

(define (cdce-pass st0 fndecl cfg00)
  (define cfg0 (cfg-clear-messages cfg00))
  (define stb (box (gs-set-fndecl st0 fndecl)))
  (define (S) (unbox stb))
  (define (S! s) (set-box! stb s))
  (define bool (boolean-type (S)))
  ;; candidates in block order
  (define m0 (gcfg->mfn cfg0))
  (define candidates
    (parameterize ([int-base-def (lambda (n) (mfn-def-stmt m0 n))])
      (for*/list ([bb (in-pvector (cfg-bbs cfg0))]
                  #:when (optimize-bb-for-speed? (S) fndecl cfg0 bb)
                  [g (in-pvector (GBlock-stmts (cfg-block cfg0 bb)))]
                  #:when (and (gcall? g) (not (gcall-internal? g)) (gcall-fndecl g)
                              (not (gimple-call-noreturn-p g))
                              (let ([code (call-builtin-code (S) g)])
                                (and code
                                     (if (gcall-lhs g)
                                         (and (stmt-vdef g) (replacement-ifn (S) g code)
                                              (or (can-test-argument-range? (S) g code) (edom-only? (S) code)))
                                         (can-test-argument-range? (S) g code))))))
        g)))
  ;; ---- condition statements
  (define (new-tmp type prefix)
    (define-values (v s) (create-tmp-var-raw (S) type prefix))
    (S! (gimple-add-tmp-var s v))
    v)
  (define (new-name var)
    (define-values (n s) (make-ssa-name (S) var))
    (S! s)
    n)
  (define (copy-name x)
    (define-values (n s) (make-ssa-name (S) (or (ssa-name-var x) (tree-type x)) #:name (ssa-name-identifier x)))
    (S! s)
    n)
  (define (real-of type v) (make-tree 'real_cst #:type type #:attrs (list (cons 'real (exact->inexact v)) (cons 'constant #t))))
  ;; gen_one_condition: the call runs when TCODE <ARG, LBUB> is false
  (define (one-condition arg lbub tcode name1 name2)
    (define ftype (tree-type arg))
    (define temp (new-tmp ftype name1))
    (define tempn (new-name temp))
    (define tempc (new-tmp bool name2))
    (define tempcn (new-name tempc))
    (list (gassign #f (hasheq) tempn (tree-code arg) arg #f #f)
          (gassign #f (hasheq) tempcn tcode tempn (real-of ftype lbub) #f)
          (gcond #f (hasheq) 'ne_expr tempcn (build-int-cst (S) bool 0) #f #f)))
  ;; gen_conditions_for_domain: the groups in vector order
  (define (domain-groups arg dom)
    (define-values (lb has-lb lb-incl ub has-ub ub-incl) (apply values dom))
    (append (if has-lb (list (one-condition arg lb (if lb-incl 'unge_expr 'ungt_expr) "DCE_COND_LB" "DCE_COND_LB_TEST")) '())
            (if has-ub (list (one-condition arg ub (if ub-incl 'unle_expr 'unlt_expr) "DCE_COND_UB" "DCE_COND_UB_TEST")) '())))
  (define (pow-groups g)
    (define base (pvector-ref (gcall-args g) 0)) (define expn (pvector-ref (gcall-args g) 1))
    (cond
      [(eq? (tree-code base) 'real_cst) (domain-groups expn '(0 #f #f 127 #t #f))]
      [else
       (define v (pow-int-base (S) base))
       (define bits (type-attr (S) (tree-type v) 'precision #f))
       (define max-exp (case bits [(8) 128] [(16) 64] [else 32]))
       (define gs (domain-groups expn (list 0 #f #f max-exp #t #t)))
       (define temp (new-tmp (tree-type v) "DCE_COND1"))
       (define tempn (new-name temp))
       (append gs (list (list (gassign #f (hasheq) tempn (tree-code v) v #f #f)
                              (gcond #f (hasheq) 'gt_expr tempn (build-int-cst (S) (tree-type v) 0) #f #f))))]))
  (define (conditions g code)
    (if (equal? code "BUILT_IN_POW")
        (parameterize ([int-base-def (int-base-def)]) (pow-groups g))
        (let ([arg (pvector-ref (gcall-args g) 0)]) (domain-groups arg (no-error-domain code (mode-of (S) arg))))))

  ;; ---- block helpers
  (define (locate c obj)
    (define r (for*/first ([bb (in-pvector (cfg-bbs c))] [x (in-pvector (GBlock-stmts (cfg-block c bb)))] [k (in-value 0)] #:when (eq? x obj)) bb))
    (values r (and r (index-in c r obj))))
  (define (index-in c bb obj) (for/first ([x (in-pvector (GBlock-stmts (cfg-block c bb)))] [k (in-naturals)] #:when (eq? x obj)) k))
  (define (mfn-id m bb obj) (for/first ([id (in-list (mfn-stmts m bb))] #:when (eq? (mfn-stmt m id) obj)) id))
  ;; gsi_insert_before OBJ of each of STMTS: (values cfg inserted-objects)
  (define (insert-before c bb obj stmts)
    (define m (gcfg->mfn c))
    (define at (mfn-id m bb obj))
    (define ids (for/list ([x (in-list stmts)]) (mfn-insert-before! m at x)))
    (values (mfn->gcfg m) (for/list ([id (in-list ids)]) (mfn-stmt m id))))
  (define (replace-stmt c bb obj new)
    (define m (gcfg->mfn c))
    (define id (mfn-id m bb obj))
    (mfn-replace! m id new #:keep-stamp? #t)
    (values (mfn->gcfg m) (mfn-stmt m id)))
  (define (count-of c bb) (prof-count c bb))
  (define (set-count c bb v)
    (define pf (GCfg-profile c))
    (if (and pf v) (cfg-set-profile c (GProf (intmap-set (GProf-counts pf) bb v) (GProf-probs pf))) c))
  (define (set-prob c src dest v)
    (define pf (GCfg-profile c))
    (if pf (cfg-set-profile c (GProf (GProf-counts pf) (hash-set (GProf-probs pf) (cons src dest) v))) c))
  (define (edge-count c src dest)
    (define n (count-of c src)) (define p (prof-prob c src dest))
    (and n p (quotient (+ (* n p) (quotient PROB-BASE 2)) PROB-BASE)))

  ;; ---- shrink_wrap_one_built_in_call_with_conds (with use_internal_fn's new call)
  (define (wrap-call c0 g)
    (define code (call-builtin-code (S) g))
    (define lhs (gcall-lhs g))
    ;; use_internal_fn: the argument conditions, or (nconds == 0, the
    ;; EDOM-only path) LHS == LHS, the call skipped when it holds
    (define arg-conds? (or (not lhs) (can-test-argument-range? (S) g code)))
    (define groups
      (if arg-conds?
          (parameterize ([int-base-def (let ([m (gcfg->mfn c0)]) (lambda (n) (mfn-def-stmt m n)))]) (conditions g code))
          (list (list (gcond #f (hasheq) 'eq_expr lhs lhs #f #f)))))
    (define-values (bb0 _k) (locate c0 g))
    ;; use_internal_fn: .SQRT (ARGS) takes the lhs, inserted before the call
    (define-values (c1 newcall call1)
      (cond
        [lhs
         (define nc (gcall (gcall-loc g) (hasheq) lhs
                           (make-tree 'identifier_node #:attrs (list (cons 'id "SQRT") (cons 'internal-fn "SQRT")))
                           (gcall-args g) #f #t (bitwise-ior 1025 (bitwise-and (gcall-ecf g) 64))))
         (define-values (ca ins) (insert-before c0 bb0 g (list nc)))
         (define-values (cb call*) (replace-stmt ca bb0 g (gcall (gcall-loc g) (gcall-flags g) #f (gcall-fn g) (gcall-args g)
                                                               (gcall-fntype g) (gcall-internal? g) (gcall-ecf g))))
         (values cb (car ins) call*)]
        [else (values c0 #f g)]))
    ;; the join: the statements after the call
    (define-values (join c2) (split-block c1 bb0 (add1 (index-in c1 bb0 call1))))
    ;; the first group before the call, a split after its condition
    (define-values (c3 g0) (insert-before c2 bb0 call1 (car groups)))
    (define-values (call-bb c4) (split-block c3 bb0 (add1 (index-in c3 bb0 (last g0)))))
    (define c5 (set-edge-flags c4 bb0 call-bb EDGE-FALSE-VALUE))
    (define-values (_n c6) (make-edge c5 bb0 join EDGE-TRUE-VALUE))
    (define pairs (list (cons (ed bb0 call-bb) (ed bb0 join))))
    ;; the other groups, each before the start of the previous one
    (define-values (c7 pairs* first-group-bb)
      (for/fold ([c c6] [pairs pairs] [start (car g0)] #:result (values c (reverse pairs) (ed-src (cdr (last pairs)))))
                ([grp (in-list (cdr groups))])
        (define-values (ca ins) (insert-before c bb0 start grp))
        (define-values (nb cb) (split-block ca bb0 (add1 (index-in ca bb0 (last ins)))))
        ;; split_block moved BB0's successor edges to NB
        (for ([p (in-list pairs)])
          (when (= (ed-src (car p)) bb0) (set-ed-src! (car p) nb))
          (when (= (ed-src (cdr p)) bb0) (set-ed-src! (cdr p) nb)))
        (define cc (set-edge-flags cb bb0 nb EDGE-TRUE-VALUE))
        (define-values (_m cd) (make-edge cc bb0 call-bb EDGE-FALSE-VALUE))
        (values cd (cons (cons (ed bb0 call-bb) (ed bb0 nb)) pairs) (car ins))))
    ;; the new call in a block on the edge to the join, a PHI of the values
    (define-values (c8 call-final)
      (cond
        [(and newcall arg-conds?)
         (define fall (cdr (car pairs*)))
         (define src (ed-src fall))
         (define-values (nb ca) (split-edge c7 src join))
         (set-ed-dest! fall nb)
         ;; gsi_move_before: the statement keeps its operands (and stamp)
         (define k (index-in ca src newcall))
         (define sb (cfg-block ca src))
         (define cb (set-block (set-block ca (block-set-stmts sb (for/pvector ([x (in-pvector (GBlock-stmts sb))] [i (in-naturals)] #:unless (= i k)) x)))
                               (block-set-stmts (cfg-block ca nb) (pvector-cons-right (pvector-empty) newcall))))
         (define call-lhs (copy-name lhs))
         (define-values (cc call*) (replace-stmt cb call-bb call1 (gcall (gcall-loc call1) (gcall-flags call1) call-lhs (gcall-fn call1)
                                                                       (gcall-args call1) (gcall-fntype call1) (gcall-internal? call1) (gcall-ecf call1))))
         (define res (copy-name lhs))
         ;; the uses of LHS but the new PHI's take its result
         (define cd (set-use-everywhere (S) cc lhs res))
         (define m (gcfg->mfn cd))
         (mfn-add-phi! m join (gphi (gcall-loc g) (hasheq) (ssa-name-var res) res
                                    (for/pvector ([p (in-pvector (cfg-preds cd join))]) (cons p (if (= p call-bb) call-lhs lhs)))))
         (values (mfn->gcfg m) call*)]
        [else (values c7 call1)]))
    ;; probabilities and counts, the guards in execution order
    (define c9
      (for/fold ([c (set-count c8 call-bb 0)]) ([p (in-list (reverse pairs*))])
        (define ce (car p)) (define ne (cdr p))
        (define c* (set-prob (set-prob c (ed-src ce) (ed-dest ce) VERY-UNLIKELY) (ed-src ne) (ed-dest ne) (- PROB-BASE VERY-UNLIKELY)))
        (define cnt (edge-count c* (ed-src ce) (ed-dest ce)))
        (define c** (if cnt (set-count c* call-bb (+ (or (count-of c* call-bb) 0) cnt)) c*))
        (if (and (not (= (ed-dest ne) join)) (count-of c** (ed-src ne)))
            (set-count c** (ed-dest ne) (- (count-of c** (ed-src ne)) (count-of c** call-bb)))
            c**)))
    (values c9 (and (stmt-vdef call-final) (list join call-bb (stmt-vdef call-final) (stmt-vuse call-final)))))

  (cond
    [(null? candidates) (values cfg0 st0)]
    [else
     (define-values (c1 vops)
       (for/fold ([c cfg0] [vops '()] #:result (values c (reverse vops))) ([g (in-list candidates)])
         (define-values (c* vop) (wrap-call c g))
         (values c* (if vop (cons vop vops) vops))))
     ;; TODO_update_ssa (mark_virtual_operands_for_renaming): a PHI of the
     ;; virtual operand at each join takes over the call's VDEF uses
     (define c2
       (for/fold ([c c1]) ([v (in-list vops)])
         (define-values (join call-bb vdef vuse) (apply values v))
         (define name (new-name (ssa-name-var vdef)))
         (define c* (set-use-everywhere (S) c vdef name))
         (define m (gcfg->mfn c*))
         (mfn-add-phi! m join (gphi #f (hasheq) (ssa-name-var vdef) name
                                    (for/pvector ([p (in-pvector (cfg-preds c* join))]) (cons p (if (= p call-bb) vdef vuse)))))
         (mfn->gcfg m)))
     (values (update-ssa-vops-messages (S) fndecl c2) (S))]))
