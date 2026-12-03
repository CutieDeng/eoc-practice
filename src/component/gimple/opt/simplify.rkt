#lang racket/base

;; ============================================================
;; opt: fold_stmt (gimple-fold.cc fold_stmt_1) and the subset of
;; gimple_simplify (match.pd) the optimizers need, over an mfn
;; ============================================================
;;
;; (fold-stmt st m id valueize) -> changed?
;;    fold_stmt_1 with inplace = false on the statement ID of M:
;;      1. [TARGET_]MEM_REF address canonicalization
;;         (maybe_canonicalize_mem_ref_addr, the &DECL / &component
;;         cases), &MEM[ssa + cst] -> ssa p+ cst
;;      2. operand order of commutative / comparison codes
;;         (tree_swap_operands_p, swap_tree_comparison)
;;      3. gimple_simplify: operands valueized through VALUEIZE and
;;         the defining statements of SSA operands looked through
;;         (gimple_match_op); the rules below are the match.pd
;;         patterns ported so far, result re-simplified like
;;         gimple_resimplify
;;      4. the main computation of fold_stmt_1 (fold-assign-main):
;;         `_1 == 0/1` on same-typed operands (copy / BIT_NOT /
;;         BIT_XOR), otherwise fold_gimple_assign; the return value
;;         through VALUEIZE
;;
;; match.pd rules ported (fold.rkt holds the constant folding):
;;   x + 0, x - 0, x * 1, x * 0, x & 0, x & -1, x | 0, x | -1, x ^ 0,
;;   x / 1, x << 0, x >> 0, x - x, x ^ x, x & x, x | x, -(-x), ~~x,
;;   (x == 0) & (y == 0) and the -1 / | forms (bitop-cmp-pair),
;;   ~X & C -> X ^ C (nonzero bits), X ^ ~0 -> ~X, ~(A cmp B) for a 1-bit
;;   type, BIT_FIELD_REF of an
;;   INTEGER_CST,
;;   (T) x for a useless conversion,
;;   -(A + C) -> -C - A, -(A - B) -> B - A, -1 - A -> ~A, ~A + 1 -> -A,
;;   -A - 1 -> ~A, x == x / x != x, (a cmp b) != 0 / == 0 on booleans,
;;   bool_var != 0 -> bool_var and the other three fold_binary forms,
;;   (A * C) +- (B * C) -> (A +- B) * C, A +- A * C -> A * (1 +- C),
;;   A * C +- A -> A * (C +- 1), (>= 15) (A * B) + (-C) -> (B - C/A) * A,
;;   -(A * B) -> A * -B, the BIT_FIELD_REF canonicalizations
;;   (simplify-bit-field-ref),
;;   (bitop (convert @0) (convert? @1)) -> (convert (bitop @0 (convert @1)))
;;   (bitop-hoist-convert),
;;   X / C1 cmp C2 as a range test (div-compare-rule),
;;   comparisons (comparison-rules): the constant's magnitude reduced,
;;   X - Y ==/!= 0, X * C cmp 0, -A cmp -B / -A cmp CST, (X ^ Y) ==/!= 0,
;;   X +- C1 cmp C2.
;; (simplify-cond-at st m id valueize code a b) -> #f, (list 'cond code a b)
;;    or (list 'const true?): gimple_simplify of the condition of a
;;    GIMPLE_COND, taken as replace_stmt_with_simplification does.
;; A nested result operation becomes a new statement before the folded
;; one (gimple_build) only when fold-stmt runs with a state box
;; (forwprop); otherwise it must simplify to a value.
;; ============================================================

(require "addr-nonzero.rkt"
         (only-in "integer-valued.rkt" integer-valued-real?)
         (only-in "real-value.rkt" real-cst-rv rv->flonum rv-neg)
         racket/list
         racket/runtime-path
         (only-in racket/string string-prefix?)
         (only-in "../builtin-fold.rkt" fold-snprintf-chk fold-object-size-call object-size-value fold-memory-chk builtin-decl/types)
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../gimplify.rkt"
         "ssa-ops.rkt"
         (only-in "fnspec.rkt" call-builtin-code)
         (only-in "optabs.rkt" ifn-supported? ifn-ecf)
         (only-in "nonnegative.rkt" tree-expr-nonnegative nonneg-compare-fold)
         "fold.rkt"
         "irange.rkt"
         "range-info.rkt"
         "mfn.rkt"
         (only-in "../gimple-fold.rkt" get-addr-base-and-unit-offset maybe-fold-reference fold-gimple-assign-single
                  fold-const-aggregate-ref/valueized fold-build-mem-ref bool-compare-identity))

(provide generic-fold generic-fold-build simplify-builtin-call simplify-builtin-call-at simplify-builtin-call-lower genmatch-interp? genmatch-trace follow-ssa-edges? simplify-state-box def-operand-valueize ssa-def-stmt-oracle get-nonzero-bits current-range-query lookup-hook use-count-oracle materialize-hook tree-expr-nonzero? fold-stmt fold-stmt-no-follow simplify-assign-rhs simplify-assign-rhs-at simplify-cond-at fold-assign-main canonicalize-stmt-refs simplify-cond canonicalize-mem-ref-addr gimple-fold-stmt-to-constant
         commutative-code? swap-tree-comparison invert-tree-comparison
         get-addr-base-and-unit-offset mem-ref-offset build-fold-addr-expr
         negate-expr-p may-propagate-copy)

(define (icst? t) (and t (eq? (tree-code t) 'integer_cst)))

;; may_propagate_copy (no abnormal edges)
;; gimple_simplify's valueization of SSA operands for looking through
;; their definitions: #t = follow_all_ssa_edges, #f = no_follow_ssa_edges
;; (fold_stmt's default, gimple_fold_stmt_to_constant_1 in the threader),
;; 'single-use = follow_single_use_edges (substitute_and_fold's fold_stmt):
;; a definition is looked at only through a name with exactly one use
;; (has_single_use on the working copy's use lists, at that moment); the
;; operands themselves are not replaced (the callback returns the name or
;; NULL, get_def refuses on NULL)
(define follow-ssa-edges? (make-parameter #t))
(define (follow-def? m t)
  (case (follow-ssa-edges?)
    [(#f) #f]
    [(single-use) (or (procedure? m) (and m (= 1 (mfn-num-uses m t))))]
    [else #t]))

;; a box holding the GIMPLE state when a result may need new statements
;; (genmatch's gimple_build of a nested result operand, inserted before
;; the folded statement); #f: such results are not applied
(define simplify-state-box (make-parameter #f))
;; gimple_simplify's second valueization (the operands of a definition
;; that is looked through), when it differs from the first: CCP's
;; valueize_op_1 keeps a name whose definition is simulated again.
;; #f = the same as the first.  Used by combine-comparisons-rule.
(define def-operand-valueize (make-parameter #f))
;; get_range_query (cfun) for an SSA name without a statement: #f is the
;; global query (SSA range info); a pass that enables the ranger sets it
(define current-range-query (make-parameter #f))
;; set by fold-stmt: (code type op [op2]) -> the SSA name of a new
;; statement; #f inside a result that must not build statements (lseq
;; NULL)
(define materialize-hook (make-parameter #f))
;; the same for a call result: (cfn type args) -> the SSA name or #f
(define materialize-call-hook (make-parameter #f))
;; mprts_hook: (code type op [op2]) -> an existing value for a nested
;; result or #f; maybe_push_res_to_seq asks it before building, also
;; when no statement may be built (VN sets vn_lookup_simplify_result)
(define lookup-hook (make-parameter #f))

(define (may-propagate-copy st dest orig)
  (and (useless-type-conversion-p st (tree-type dest) (tree-type orig))
       (not (and (ssa-name? dest) (ssa-virtual? dest)))))

;; ------------------------------------------------------------
;; tree codes
;; ------------------------------------------------------------

(define commutative-codes
  '(plus_expr mult_expr mult_highpart_expr min_expr max_expr bit_ior_expr bit_xor_expr bit_and_expr
    ne_expr eq_expr unordered_expr ordered_expr uneq_expr ltgt_expr truth_and_expr truth_xor_expr truth_or_expr
    widen_mult_expr))
(define (commutative-code? code) (and (memq code commutative-codes) #t))
(define (comparison-code? st code) (eq? (tree-code-class st code) 'tcc_comparison))
(define (swap-tree-comparison code)
  (case code
    [(lt_expr) 'gt_expr] [(gt_expr) 'lt_expr] [(le_expr) 'ge_expr] [(ge_expr) 'le_expr]
    [(unlt_expr) 'ungt_expr] [(ungt_expr) 'unlt_expr] [(unle_expr) 'unge_expr] [(unge_expr) 'unle_expr]
    [else code]))
;; invert_tree_comparison for integral operands (no NaNs involved)
(define (invert-tree-comparison code)
  (case code
    [(eq_expr) 'ne_expr] [(ne_expr) 'eq_expr] [(lt_expr) 'ge_expr] [(ge_expr) 'lt_expr]
    [(gt_expr) 'le_expr] [(le_expr) 'gt_expr] [else #f]))

;; negate_expr_p (fold-const.cc), the INTEGER_CST and NEGATE_EXPR cases
(define (negate-expr-p st t)
  (cond
    [(not t) #f]
    [(icst? t)
     (define ty (tree-type t))
     (or (type-unsigned?* st ty)
         ;; not the most negative value
         (not (= (integer-cst-value t) (- (arithmetic-shift 1 (sub1 (type-precision* st ty)))))))]
    [(eq? (tree-code t) 'negate_expr) #t]
    [else #f]))

;; ------------------------------------------------------------
;; addresses
;; ------------------------------------------------------------

;; mem_ref_offset: the second MEM_REF operand as an integer
(define (mem-ref-offset t) (integer-cst-value (tree-operand t 1)))


;; build_fold_addr_expr: &t, looking through *p and MEM[p, 0]
(define (build-fold-addr-expr st t)
  (cond
    [(and (eq? (tree-code t) 'mem_ref) (integer-zerop (tree-operand t 1))) (tree-operand t 0)]
    [(eq? (tree-code t) 'indirect_ref) (tree-operand t 0)]
    [else
     (let-values ([(pt st*) (pointer-to st (tree-type t))])
       ;; the state grows only when the pointer type is new; the caller
       ;; does not thread it, so such a type is created afresh each time
       ;; (its uid is never printed)
       (make-tree 'addr_expr #:type pt #:ops (list t) #:attrs (list (cons 'constant #f))))]))

;; ------------------------------------------------------------
;; maybe_canonicalize_mem_ref_addr: (values t changed?)
;; ------------------------------------------------------------

(define (canonicalize-mem-ref-addr st t0)
  (define addr? (eq? (tree-code t0) 'addr_expr))
  (define t (if addr? (tree-operand t0 0) t0))
  ;; walk to the innermost base, remembering the path
  (define-values (base rebuild)
    (let loop ([x t] [k (lambda (y) y)])
      (if (handled-component-p x)
          (loop (tree-operand x 0) (lambda (y) (k (tree-set-operand x 0 y))))
          (values x k))))
  (define changed #f)
  (define base1
    (cond
      ;; MEM_REF and TARGET_MEM_REF alike (the base and the offset are
      ;; operands 0 and 1 of both); maybe_fold_tmr's other cases (an
      ;; INTEGER_CST base or index) are not ported
      [(and (memq (tree-code base) '(mem_ref target_mem_ref))
            (eq? (tree-code (tree-operand base 0)) 'addr_expr)
            (let ([a (tree-operand (tree-operand base 0) 0)])
              (or (eq? (tree-code a) 'mem_ref) (handled-component-p a))))
       (define-values (b off) (get-addr-base-and-unit-offset st (tree-operand (tree-operand base 0) 0)))
       (cond
         [b
          (set! changed #t)
          (tree-set-operand (tree-set-operand base 0 (build-fold-addr-expr st b))
                            1 (build-int-cst st (tree-type (tree-operand base 1)) (+ (mem-ref-offset base) off)))]
         [else base])]
      [else base]))
  ;; MEM[&decl, 0] -> decl
  (define base2
    (cond
      [(and (eq? (tree-code base1) 'mem_ref)
            (eq? (tree-code (tree-operand base1 0)) 'addr_expr)
            (integer-zerop (tree-operand base1 1))
            (let* ([decl (tree-operand (tree-operand base1 0) 0)]
                   [alias-type (tree-type (tree-operand base1 1))])
              (and (decl-p st decl)
                   (eq? (and (tree-this-volatile base1) #t) (and (tree-this-volatile decl) #t))
                   (eqv? (type-main-variant st (tree-type decl)) (type-main-variant st (type-type st alias-type)))
                   (eqv? (type-attr st (tree-type decl) 'align #f) (type-attr st (tree-type base1) 'align #f))
                   (types-compatible-p st (tree-type base1) (tree-type decl)))))
       (set! changed #t)
       (tree-operand (tree-operand base1 0) 0)]
      [else base1]))
  (define t1 (rebuild base2))
  (values (if addr? (tree-set-operand t0 0 t1) t1) changed))

;; ------------------------------------------------------------
;; gimple_simplify
;; ------------------------------------------------------------

;; an operand's defining assignment, looked through VALUEIZE: (values code op1 op2) or #f
(define (def-rhs m valueize t)
  (define v (if (ssa-name? t) (valueize t) t))
  (define g (and (ssa-name? v) (follow-def? m v) (mfn-def-stmt m v)))
  (and g (gassign? g) (values (gassign-code g) (gassign-rhs1 g) (gassign-rhs2 g))))

;; get_nonzero_bits (tree-ssanames.cc) as a bit pattern of X's precision:
;; a constant's bits, an integral SSA name's range-info nonzero bits, all
;; ones otherwise (SSA_NAME_PTR_INFO alignment is not modelled).  GCC >=
;; 15 also intersects the nonzero bits of the operands of a BIT_AND_EXPR
;; definition (SSA_NAME_DEF_STMT: M's definition, else the
;; ssa-def-stmt-oracle parameter)
(define ssa-def-stmt-oracle (make-parameter #f))
(define (get-nonzero-bits st x [m #f])
  (define prec (type-precision* st (tree-type x)))
  (define (nz1 t)
    (cond
      [(icst? t) (to-pattern (integer-cst-value t) prec)]
      [(and (ssa-name? t) (integral-type-p st (tree-type t)))
       (define info (range-info st (GS-fndecl st) t))
       (if (and info (not (ir-undefined? info))) (to-pattern (ir-nonzero-bits info) prec) (to-pattern -1 prec))]
      [else (to-pattern -1 prec)]))
  (define g
    (and (>= (gcc-major-version st) 15) (ssa-name? x)
         (cond [(and m (not (procedure? m))) (mfn-def-stmt m x)]
               [(ssa-def-stmt-oracle) => (lambda (f) (f x))]
               [else #f])))
  (if (and g (gassign? g) (eq? (gassign-code g) 'bit_and_expr))
      (bitwise-and (nz1 x) (nz1 (gassign-rhs1 g)) (nz1 (gassign-rhs2 g)))
      (nz1 x)))
(define (all-ones? st t)
  (and (icst? t)
       (let ([prec (type-precision* st (tree-type t))])
         (= (bitwise-and (integer-cst-value t) (sub1 (arithmetic-shift 1 prec))) (sub1 (arithmetic-shift 1 prec))))))

(define (same-operand? a b) (or (equal? a b) (and (ssa-name? a) (ssa-name? b) (ssa-name=? a b))))

;; ---- match.pd through gcc-match/interp.rkt (GPLv3, loaded at run time) ----
;; genmatch-call-results?: whether a result may be a call (list 'cfn
;; "CFN_..." op ...); only fold-stmt builds calls
(define genmatch-call-results? (make-parameter #f))
;; genmatch-interp?: #t uses the interpreter; genmatch-trace: #f or a
;; procedure called with (code type ops answer) for every query
(define genmatch-interp? (make-parameter (not (getenv "GENMATCH_OFF"))))
(define genmatch-trace (make-parameter #f))
(define-runtime-path interp-path "../../../../gcc-match/interp.rkt")
(define gimple-match-proc #f)
(define generic-match-proc #f)
(define (genmatch-step st m valueize type code a b c def-rhs* #:generic? [generic? #f])
  (and (genmatch-interp?)
       (let ()
         (unless gimple-match-proc (set! gimple-match-proc (dynamic-require interp-path 'gimple-match)))
         (unless generic-match-proc (set! generic-match-proc (dynamic-require interp-path 'generic-match)))
         (define (get-def t)
           (and (ssa-name? t) (follow-def? m t) (if (procedure? m) (m t) (mfn-def-stmt m t))))
         (define host
           (hasheq 'st st
                   'valueize (lambda (x) (valueize x))
                   'get-def get-def
                   'single-use? (lambda (t) (single-use? m t))
                   'seq? (and (materialize-hook) #t)
                   'build (lambda (type code ops lseq?)
                            (parameterize ([genmatch-call-results? #f])
                            (cond
                              ;; a nested call: maybe_push_res_to_seq needs a sequence
                              [(string? code)
                               (cond
                                 [(not (const-builtin-cfn? code)) 'unknown]
                                 [(not lseq?) #f]
                                 [(materialize-call-hook) => (lambda (h) (h code type ops))]
                                 [else 'unknown])]
                              [(> (length ops) 2) 'unknown]
                              [(eq? code 'view_convert_expr)
                                   (define x (car ops))
                                   (if (int-view-convert? st type x)
                                       (build-operand st m valueize lseq? type 'nop_expr x #f)
                                       'unknown)]
                              [(and (eq? (gimple-rhs-class st code) 'single) (not (eq? code (tree-code (car ops))))) 'unknown]
                              [else (build-operand st m valueize lseq? type code (car ops) (and (pair? (cdr ops)) (cadr ops)))])))
                   'force-leaf (lambda (type code ops)
                                 (if (> (length ops) 3) 'unknown
                                     (parameterize ([genmatch-call-results? #f])
                                     (force-leaf st m valueize type (append (list code) ops (make-list (- 3 (length ops)) #f))))))
                   'operand-equal? (lambda (x y) (operand-equal? st x y))
                   'nonzero-bits (lambda (x) (get-nonzero-bits st x m))
                   ;; SSA_NAME_RANGE_INFO and SSA_NAME_DEF_STMT (not through valueize)
                   'range-info (lambda (x) (range-info st (GS-fndecl st) x))
                   'nonzero? (lambda (x)
                               (tree-expr-nonzero?
                                st x
                                (lambda (n)
                                  (cond
                                    [(ssa-default-def? n) #f]
                                    [(and m (not (procedure? m))) (mfn-def-stmt m n)]
                                    [(ssa-def-stmt-oracle) => (lambda (f) (f n))]
                                    [else 'unknown]))))
                   ;; tree_expr_nonnegative_p: definitions by SSA_NAME_DEF_STMT
                   'nonnegative? (lambda (x)
                                   (tree-expr-nonnegative
                                    st x
                                    (lambda (n)
                                      (cond
                                        [(ssa-default-def? n) #f]
                                        [(and m (not (procedure? m))) (mfn-def-stmt m n)]
                                        [(ssa-def-stmt-oracle) => (lambda (f) (f n))]
                                        [else 'unknown]))))
                   ;; integer_valued_real_p: definitions by SSA_NAME_DEF_STMT
                   'integer-valued? (lambda (x)
                                      (integer-valued-real?
                                       st x
                                       (lambda (n)
                                         (cond
                                           [(ssa-default-def? n) #f]
                                           [(and m (not (procedure? m))) (mfn-def-stmt m n)]
                                           [(ssa-def-stmt-oracle) => (lambda (f) (f n))]
                                           [else 'unknown]))))
                   ;; gimple_call_combined_fn: internal calls are not modelled
                   'combined-fn (lambda (g)
                                  (cond [(gcall-internal? g)
                                         (define fn (gcall-fn g))
                                         (if (and fn (tree-attr fn 'internal-fn #f)) (string-append "CFN_" (tree-attr fn 'internal-fn)) 'unknown)]
                                        [(call-builtin-code st g) => (lambda (c) (string-append "CFN_" c))]
                                        [else #f]))
                   'call-args (lambda (g) (for/list ([x (in-pvector (gcall-args g))]) x))
                   ;; FOR_EACH_IMM_USE_FAST: the statements using X
                   'use-stmts (lambda (x)
                                (if (and m (not (procedure? m)) (ssa-name? x))
                                    (for/list ([u (in-list (mfn-use-ids m x))]) (mfn-stmt m u))
                                    'unknown))
                   'num-uses (lambda (x) (if (and m (not (procedure? m))) (mfn-num-uses m x) 'unknown))
                   'ssa-def (lambda (x)
                              (cond [(and m (not (procedure? m))) (mfn-def-stmt m x)]
                                    [(ssa-def-stmt-oracle) => (lambda (f) (f x))]
                                    [(procedure? m) 'unknown]
                                    [else #f]))
                   ;; range_of_expr without a statement: a constant's
                   ;; singleton; an SSA name's range from the active ranger
                   ;; (get_range_query (cfun)) or the global range
                   'range-of (lambda (t global?)
                               (cond
                                 [(icst? t) (ir-const (tinfo st (tree-type t)) (integer-cst-value t))]
                                 [(ssa-name? t)
                                  (or (and (not global?) (let ([q (current-range-query)]) (and q (q t))))
                                      (gimple-range-global st (GS-fndecl st) t))]
                                 [else #f]))))
         (define ops (cond [c (list a b c)] [b (list a b)] [else (list a)]))
         (define r
           (if generic?
               ;; generic_simplify: no SSA definition followed, single_use
               ;; always true, nested results folded trees (fold_build*)
               (let ([r (generic-match-proc
                         (hash-set* host
                                    'get-def (lambda (t) #f)
                                    'single-use? (lambda (t) #t)
                                    'seq? #f
                                    'build (lambda (type code ops lseq?)
                                             (if (or (string? code) (> (length ops) 3))
                                                 'unknown
                                                 (generic-fold-build st m type code ops)))
                                    'force-leaf (lambda (type code ops)
                                                  (if (> (length ops) 3) 'unknown
                                                      (append (list code) ops (make-list (- 3 (length ops)) #f)))))
                         code type ops)])
                 (if (and (pair? r) (eq? (car r) 'cfn)) 'unknown r))
               (genmatch-top-result st type (gimple-match-proc host code type ops))))
         ;; tracing also computes the hand-written rules' answer (no new
         ;; statements) for comparison
         (when (genmatch-trace)
           ((genmatch-trace) code type ops r
                             (parameterize ([genmatch-interp? #f] [materialize-hook #f] [genmatch-trace #f])
                               (simplify-step st m valueize type code a b c))))
         (and (pair? r) r))))

;; fold_const_call (GCC >= 13) for .ADD / SUB / MUL_OVERFLOW of two
;; INTEGER_CSTs (valueized): __complex__ (R, OVF) of the call's complex type,
;; R the wrapped result in the element type, OVF 1 when the exact result
;; does not fit
(define (fold-const-overflow-call st g valueize)
  (define fn (gcall-fn g))
  (define name (and (>= (gcc-major-version st) 13) (gcall-internal? g) fn (tree-attr fn 'internal-fn #f)))
  (define op (and name (cond [(equal? name "ADD_OVERFLOW") +] [(equal? name "SUB_OVERFLOW") -] [(equal? name "MUL_OVERFLOW") *] [else #f])))
  (define lhs (gcall-lhs g))
  (and op lhs (= 2 (pvector-length (gcall-args g)))
       (let* ([v (lambda (x) (if (ssa-name? x) (or (valueize x) x) x))]
              [a (v (pvector-ref (gcall-args g) 0))] [b (v (pvector-ref (gcall-args g) 1))])
         (and (icst? a) (icst? b)
              (let* ([ctype (tree-type lhs)] [itype (type-type st ctype)]
                     [prec (type-precision* st itype)] [uns? (type-unsigned?* st itype)]
                     [lo (if uns? 0 (- (arithmetic-shift 1 (sub1 prec))))]
                     [hi (if uns? (sub1 (arithmetic-shift 1 prec)) (sub1 (arithmetic-shift 1 (sub1 prec))))]
                     [x (op (integer-cst-value a) (integer-cst-value b))]
                     [m (bitwise-and x (sub1 (arithmetic-shift 1 prec)))]
                     [r (if (> m hi) (- m (arithmetic-shift 1 prec)) m)])
                (make-tree 'complex_cst #:type ctype
                           #:attrs (list (cons 'real (build-int-cst st itype r))
                                         (cons 'imag (build-int-cst st itype (if (<= lo x hi) 0 1))))))))))

;; fold_unary of REALPART_EXPR / IMAGPART_EXPR on a COMPLEX_CST: its part
(define (complex-part code x)
  (and (memq code '(realpart_expr imagpart_expr)) (Tree? x) (eq? (tree-code x) 'complex_cst)
       (tree-attr x (if (eq? code 'realpart_expr) 'real 'imag) #f)))

;; ---- fold_binary / fold_build2 on GENERIC trees through generic_simplify ----
;; (generic-fold st m code type ops) -> a folded tree or #f: integer
;; constant operands fold (const_binop), then generic_simplify; a result
;; operation is built with fold_build* (folded again, at most 8 deep)
(define generic-fold-depth (make-parameter 0))
(define (generic-fold st m code type ops)
  (parameterize ([generic-fold-depth (add1 (generic-fold-depth))])
    (generic-fold* st m code type ops)))
(define (generic-fold* st m code type ops)
  (define (pad l) (append l (make-list (- 3 (length l)) #f)))
  (cond
    [(> (generic-fold-depth) 16) #f]
    [(and (= (length ops) 2) (andmap icst? ops) (not (eq? (tree-code-class st code) 'tcc_comparison)))
     (fold-const-binop st code type (car ops) (cadr ops))]
    [(and (= (length ops) 2) (andmap icst? ops)) (fold-const-compare st code type (car ops) (cadr ops))]
    [else
     (define r (apply genmatch-step st m (lambda (x) #f) type code (append (pad ops) (list #f)) #:generic? #t))
     (define (def-of n) (cond [(ssa-default-def? n) #f]
                              [(and m (not (procedure? m))) (mfn-def-stmt m n)]
                              [else 'unknown]))
     (cond
       ;; fold_binary after generic_simplify: X < 0 / X >= 0 for a
       ;; non-negative X
       [(and (not (pair? r)) (= (length ops) 2) (nonneg-compare-fold st code (car ops) (cadr ops) def-of))
        => (lambda (v) (build-int-cst st type v))]
       [(not (pair? r)) #f]
       ;; a value result
       [(and (not (caddr r)) (Tree? (cadr r)) (eq? (car r) (tree-code (cadr r))))
        (define v (cadr r))
        (if (or (eqv? (tree-type v) type) (useless-type-conversion-p st type (tree-type v)))
            v
            (generic-fold-build st m type 'nop_expr (list v)))]
       [else
        (define rops (filter values (cdr r)))
        (generic-fold-build st m type (car r) rops)])]))
;; fold_build*: the folded tree, or the tree as built
(define (generic-fold-build st m type code ops)
  (or (generic-fold st m code type ops)
      (make-tree code #:type type #:ops ops)))

;; match.pd folds (view_convert X) of integral / pointer types of one
;; precision to (convert X) (12.5 and 15.2)
(define (int-view-convert? st type x)
  (define tx (tree-type x))
  (and tx (or (integral-type-p st type) (pointer-type-p st type))
       (or (integral-type-p st tx) (pointer-type-p st tx))
       (= (type-precision* st type) (type-precision* st tx))))
;; a top-level result whose code is a GIMPLE_SINGLE_RHS operation (not a
;; value): (view_convert X) as (convert X); others are left to the
;; hand-written rules
(define (genmatch-top-result st type r)
  (cond
    [(not (pair? r)) r]
    [(eq? (car r) 'cfn) (if (and (genmatch-call-results?)
                                 (or (const-builtin-cfn? (cadr r)) (member (substring (cadr r) 4) overflow-ifns)))
                            r 'unknown)]
    [(not (cadr r)) r]
    [(eq? (car r) (tree-code (cadr r))) r]
    [(eq? (car r) 'view_convert_expr)
     (if (int-view-convert? st type (cadr r)) (list 'nop_expr (cadr r) #f #f) 'unknown)]
    [(eq? (gimple-rhs-class st (car r)) 'single) 'unknown]
    [else r]))

;; ---- calls built from match.pd results --------------------------------
;; the built-in functions handled as call results and simplified calls:
;; ECF_CONST | ECF_NOTHROW | ECF_LEAF built-ins (no virtual operands)
(define const-builtin-codes
  (append
   (for*/list ([f '("POPCOUNT" "PARITY" "CTZ" "CLZ" "FFS" "CLRSB")] [s '("" "L" "LL" "IMAX")]) (string-append "BUILT_IN_" f s))
   '("BUILT_IN_BSWAP16" "BUILT_IN_BSWAP32" "BUILT_IN_BSWAP64" "BUILT_IN_BSWAP128"
     "BUILT_IN_FABS" "BUILT_IN_FABSF" "BUILT_IN_FABSL" "BUILT_IN_COPYSIGN" "BUILT_IN_COPYSIGNF" "BUILT_IN_COPYSIGNL")))
(define internal-const-fns '("POPCOUNT" "CLZ" "CTZ" "FFS" "PARITY" "CLRSB" "COPYSIGN"))
;; .ADD / SUB / MUL_OVERFLOW of __builtin_*_overflow (built by the front end)
(define overflow-ifns '("ADD_OVERFLOW" "SUB_OVERFLOW" "MUL_OVERFLOW"))
(define (const-builtin-cfn? name)
  (and (string-prefix? name "CFN_")
       (or (member (substring name 4) const-builtin-codes) (member (substring name 4) internal-const-fns))
       #t))
(define ECF-CONST-NOTHROW-LEAF 1089)
;; gimple_build_call of builtin_decl_implicit (CODE) defining LHS, or
;; build_call_internal when the optab exists for the argument's mode
;; (maybe_push_res_to_seq): -> (values gcall st) or (values #f st)
(define (build-cfn-call st cfn lhs args loc)
  (define code (substring cfn 4))
  (cond
    [(member code internal-const-fns)
     (define mode (type-attr st (tree-type (car args)) 'mode #f))
     (if (eq? (ifn-supported? st code mode) #t)
         (values (gcall loc (hasheq) lhs (make-tree 'identifier_node #:attrs (list (cons 'id code) (cons 'internal-fn code))) (list->pvector args) #f #t (ifn-ecf code))
                 st)
         (values #f st))]
    [else (build-builtin-cfn-call st cfn lhs args loc)]))
(define (build-builtin-cfn-call st cfn lhs args loc)
  (define code (substring cfn 4))
  (define name (string-append "__builtin_" (string-downcase (substring code 9))))
  (define tu-fn (hash-ref (hash-ref (GS-globals st) 'tu-builtin-fns (hash)) code #f))
  (let*-values ([(d st) (builtin-decl/types st code name (tree-type lhs) (map tree-type args) '("nothrow" "leaf" "const"))]
                [(fn st) (if tu-fn
                             (values tu-fn st)          ; the unit's own &DECL (value numbering compares it)
                             (let-values ([(fnptr st) (pointer-to st (tree-type d))])
                               (values (make-tree 'addr_expr #:type fnptr #:ops (list d) #:attrs (list (cons 'constant #t))) st)))])
    (values (gcall loc (hasheq) lhs fn (list->pvector args) (tree-type d) #f ECF-CONST-NOTHROW-LEAF)
            st)))
;; gimple_simplify of a call statement G with a left-hand side
;; (gimple_simplify (gimple *) on GIMPLE_CALL, replace_stmt_with_simplification):
;; a value or operation result becomes an assignment, the same function a
;; call with the new arguments, another function a new call.  Calls whose
;; arguments are all constants are left to fold_const_call (not ported).
;; -> the new statement or #f
(define (simplify-builtin-call st m valueize g #:lower? [lower? #f])
  (define lhs (gcall-lhs g))
  (define fn (gcall-fn g))
  ;; LOWER?: before SSA (pass_lower_cf): any BUILT_IN_NORMAL call with
  ;; compatible types and a lhs, no virtual operands to keep
  (define code (if (gcall-internal? g)
                   (let ([n (and fn (tree-attr fn 'internal-fn #f))]) (and n (or (member n internal-const-fns) (member n overflow-ifns)) n))
                   (let ([c (call-builtin-code st g)]) (and c (or lower? (member c const-builtin-codes)) c))))
  (cond
    [(not (and lhs (or lower? (ssa-name? lhs)) code (<= 1 (pvector-length (gcall-args g)) 3))) #f]
    [else
     (define cfn (string-append "CFN_" code))
     (define args (for/list ([a (in-pvector (gcall-args g))]) (if (ssa-name? a) (or (valueize a) a) a)))
     (cond
       [(andmap (lambda (a) (memq (tree-code a) '(integer_cst real_cst))) args) #f]
       [else
        (define (step args)
          (parameterize ([genmatch-call-results? #t])
            (genmatch-step st m valueize (tree-type lhs) cfn
                           (car args) (and (pair? (cdr args)) (cadr args)) (and (pair? (cdr args)) (pair? (cddr args)) (caddr args)) #f)))
        ;; gimple_resimplify: a result calling the same function with new
        ;; arguments is simplified again (at most 4 rounds, as for
        ;; assignments)
        (define r
          (let loop ([r (step args)] [n 1])
            (cond
              [(and r (< n 4) (eq? (car r) 'cfn) (equal? (cadr r) cfn) (= (length (cddr r)) (length args))
                    (not (equal? (cddr r) args)))
               (define r2 (step (cddr r)))
               (if r2 (loop r2 (add1 n)) r)]
              [else r])))
        (cond
          [(not r) #f]
          [(eq? (car r) 'cfn)
           (cond
             [(and (equal? (cadr r) cfn) (= (length (cddr r)) (length args)))
              (and (not (equal? (cddr r) args))
                   (gcall (gcall-loc g) (gcall-flags g) lhs (gcall-fn g) (list->pvector (cddr r)) (gcall-fntype g) (gcall-internal? g) (gcall-ecf g)))]
             [(simplify-state-box)
              (define-values (c st1) (build-cfn-call (unbox (simplify-state-box)) (cadr r) lhs (cddr r) (gcall-loc g)))
              (and c (begin (set-box! (simplify-state-box) st1) c))]
             [else #f])]
          [else
           (define rt (if (eq? (gimple-rhs-class st (car r)) 'single) (tree-type (cadr r)) (tree-type lhs)))
           (and (useless-type-conversion-p st (tree-type lhs) rt)
                (gassign (gcall-loc g) (hasheq) lhs (car r) (cadr r) (caddr r) (cadddr r)))])])]))

;; one simplification step on (code op1 op2 op3) with result TYPE:
;; #f, or (list code op1 op2 op3) with a GIMPLE rhs class (single rhs = a value)
(define (simplify-step st m valueize type code a b c)
  (define (val x) (list (tree-code x) x #f #f))
  (define (un code x) (list code x #f #f))
  (define (bin code x y) (list code x y #f))
  (define integral? (integral-type-p st type))
  (define cls (gimple-rhs-class st code))
  (define (defr t) (if (ssa-name? t) (let-values ([(dc d1 d2) (def-rhs* t)]) (values dc d1 d2)) (values #f #f #f)))
  ;; M: an mfn, or a procedure name -> defining statement / #f (the
  ;; caller's valueization of SSA edges, e.g. CCP's valueize_op_1)
  (define (def-rhs* t)
    (define g (and (ssa-name? t) (follow-def? m t) (if (procedure? m) (m t) (mfn-def-stmt m t))))
    (if (and g (gassign? g)) (values (gassign-code g) (gassign-rhs1 g) (gassign-rhs2 g)) (values #f #f #f)))
  (cond
    ;; constants
    [(and (eq? cls 'binary) (fold-const-binop st code type a b)) => val]
    [(and (eq? cls 'unary) (fold-const-unop st code type a)) => val]
    ;; match.pd through genmatch's decision tree (gcc-match/interp.rkt):
    ;; a result when the first applicable pattern in genmatch's order is
    ;; translated; otherwise the hand-written rules below
    [(and (memq cls '(binary unary)) (genmatch-step st m valueize type code a b c def-rhs*)) => values]
    [(eq? cls 'binary)
     (define-values (ac a1 a2) (defr a))
     (define-values (bc b1 b2) (defr b))
     (cond
       ;; x + 0, x - 0, x | 0, x ^ 0, x << 0, x >> 0
       [(and (memq code '(plus_expr pointer_plus_expr minus_expr bit_ior_expr bit_xor_expr lshift_expr rshift_expr))
             (integer-zerop b) (useless-type-conversion-p st type (tree-type a)))
        (val a)]
       ;; (pointer_plus (pointer_plus:s @0 @1) @3) -> (pointer_plus @0 (plus @1 @3))
       [(and (eq? code 'pointer_plus_expr) (eq? ac 'pointer_plus_expr) (pointer-plus-assoc st m valueize type a a1 a2 b))]
       ;; x * 1, x / 1
       [(and (memq code '(mult_expr trunc_div_expr exact_div_expr)) (integer-onep b)) (val a)]
       ;; match.pd 15.2:988 (GIMPLE, GCC >= 15): "Canonicalize unsigned
       ;; t / 4 to t >> 2" for every division code.  Not ported: the signed
       ;; case proved by tree_expr_nonnegative_p
       [(and (>= (gcc-major-version st) 15)
             (memq code '(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr))
             integral? (type-unsigned?* st type) (icst? b)
             (let ([v (integer-cst-value b)]) (and (> v 1) (= v (arithmetic-shift 1 (sub1 (integer-length v)))))))
        (list 'rshift_expr a (build-int-cst st (hash-ref (GS-globals st) (quote int)) (sub1 (integer-length (integer-cst-value b)))) #f)]
       ;; match.pd 15.2:1086 (GIMPLE, GCC >= 15): (X + C) / N and
       ;; (X + C) >> N
       [(and (>= (gcc-major-version st) 15) (memq code '(trunc_div_expr exact_div_expr rshift_expr))
             integral? (icst? b) (eq? ac 'plus_expr) (icst? a2)
             (div-plus-const st m valueize type code a (if (ssa-name? a1) (valueize a1) a1) a2 b))]
       ;; match.pd 12.5:1117 / 15.2:1582: (bit_and (bit_not SSA_NAME@0)
       ;; INTEGER_CST@1) -> (bit_xor @0 @1) when get_nonzero_bits (@0) &
       ;; ~@1 == 0.  Its first operand is an expression, which genmatch's
       ;; decision tree tries before the capture patterns (x & 0, x & -1)
       [(and (eq? code 'bit_and_expr) (eq? ac 'bit_not_expr) (icst? b) (ssa-name? a1)
             (integral-type-p st (tree-type a1))
             (zero? (bitwise-and (get-nonzero-bits st a1 m)
                                 (bitwise-not (to-pattern (integer-cst-value b) (type-precision* st (tree-type a1)))))))
        (bin 'bit_xor_expr a1 b)]
       ;; x * 0, x & 0
       [(and (memq code '(mult_expr bit_and_expr)) (integer-zerop b) integral?) (val (build-int-cst st type 0))]
       ;; (-A) * (-B) -> A * B
       [(and (eq? code 'mult_expr) (negate-negate-mult st m valueize type a b defr))]
       ;; x & -1
       [(and (eq? code 'bit_and_expr) (all-ones? st b)) (val a)]
       ;; x | -1
       [(and (eq? code 'bit_ior_expr) (all-ones? st b) integral?) (val (build-int-cst st type -1))]
       ;; match.pd 12.5:1233 / 15.2:1697 (GIMPLE): x & C -> x when
       ;; get_nonzero_bits (x) & ~C == 0
       [(and (eq? code 'bit_and_expr) (ssa-name? a) (icst? b) (integral-type-p st (tree-type a))
             (zero? (bitwise-and (get-nonzero-bits st a m)
                                 (bitwise-not (to-pattern (integer-cst-value b) (type-precision* st (tree-type a)))))))
        (val a)]
       ;; match.pd 15.2:1714 (GIMPLE, GCC >= 14): x | C -> C when
       ;; get_nonzero_bits (x) & ~C == 0
       [(and (>= (gcc-major-version st) 14) (eq? code 'bit_ior_expr) (ssa-name? a) (icst? b) (integral-type-p st (tree-type a))
             (zero? (bitwise-and (get-nonzero-bits st a m)
                                 (bitwise-not (to-pattern (integer-cst-value b) (type-precision* st (tree-type a)))))))
        (val b)]
       ;; (bit_xor (cmp @0 @1) integer_truep) -> the inverted comparison
       ;; (12.5 and 15.2; integral / pointer operands have no NaNs)
       [(and (eq? code 'bit_xor_expr) (integer-onep b) ac (comparison-code? st ac)
             (let ([t (tree-type a1)]) (or (integral-type-p st t) (pointer-type-p st t)))
             (invert-tree-comparison ac))
        (bin (invert-tree-comparison ac) a1 a2)]
       ;; x - x, x ^ x
       [(and (memq code '(minus_expr bit_xor_expr)) integral? (same-operand? a b)) (val (build-int-cst st type 0))]
       ;; x & x, x | x
       [(and (memq code '(bit_and_expr bit_ior_expr)) (same-operand? a b)) (val a)]
       ;; (bitop (convert @0) (convert? @1)) -> (convert (bitop @0 (convert @1)))
       [(and (memq code '(bit_and_expr bit_ior_expr bit_xor_expr)) (bitop-hoist-convert st m valueize type code a b defr))]
       ;; match.pd 12.5:1219 / 15.2:1683: X ^ ~0 -> ~X (after the patterns
       ;; whose first operand is an expression)
       [(and (eq? code 'bit_xor_expr) integral? (all-ones? st b)) (un 'bit_not_expr a)]
       ;; match.pd 12.5:998-1016 / 15.2:1398-1417 (the same text), before the
       ;; comparison combinations in file order: (x == 0 & y == 0) -> (x |
       ;; y) == 0, (x != 0 | y != 0) -> (x | y) != 0, and with -1 and bit_and
       [(and (memq code '(bit_and_expr bit_ior_expr)) (bitop-cmp-pair st m valueize type code a b defr))]
       ;; (X cmp1 C1) & / | (X cmp2 C2)
       [(and (memq code '(bit_and_expr bit_ior_expr)) (combine-comparisons-rule st valueize type code a b defr))]
       ;; (X << C1) & C2, (X >> C1) & C2 with the bits the shift zeroes
       [(and (eq? code 'bit_and_expr) integral? (icst? b) (shift-mask-rule st m valueize type a b defr))]
       ;; X / C1 cmp C2 as a range test
       [(and (comparison-code? st code) (div-compare-rule st m valueize type code a b defr))]
       ;; X op Z cmp Y op Z, Z - X cmp Z - Y (and their minus forms)
       [(and (or (comparison-code? st code) (eq? code 'minus_expr)) (common-operand-rules st type code a b defr valueize))]
       ;; comparisons with a constant or a defined operand
       [(and (comparison-code? st code) (comparison-rules st m valueize type code a b defr))]
       ;; x cmp x: (eq ge le) true, (ne gt lt) false for a non-floating
       ;; operand (integral or pointer)
       [(and (memq code '(eq_expr ne_expr ge_expr le_expr gt_expr lt_expr)) integral? (same-operand? a b)
             (or (integral-type-p st (tree-type a)) (pointer-type-p st (tree-type a))))
        (val (build-int-cst st type (if (memq code '(eq_expr ge_expr le_expr)) 1 0)))]
       ;; A + (-B) -> A - B, A - (-B) -> A + B
       [(and (memq code '(plus_expr minus_expr)) (contract-negate st m valueize type code a b defr))]
       ;; (A +- CST1) +- CST2 -> A + CST3, through a nop conversion
       [(and (memq code '(plus_expr minus_expr)) (icst? b) (assoc-constants st type code a b defr))]
       ;; ((T)(A)) + CST -> (T)(A + CST) (GIMPLE, 12.5:2717 / 15.2:4120)
       [(and (eq? code 'plus_expr) (icst? b) (convert-plus-cst st m valueize type a b defr))]
       ;; -1 - A -> ~A
       [(and (eq? code 'minus_expr) (all-ones? st a) integral?) (un 'bit_not_expr b)]
       ;; A - B -> A + (-B) if B is easily negatable (negate_expr_p)
       [(and (eq? code 'minus_expr) (icst? b) (negate-expr-p st b) integral?)
        (define nb (fold-const-unop st 'negate_expr type b))
        (and nb (bin 'plus_expr a nb))]
       ;; the same for an SSA B defined by a NEGATE_EXPR or by a MINUS_EXPR
       ;; in a wrapping type (12.5 and 15.2): the negation is a nested
       ;; result (-(X - Y) -> Y - X), the sum canonicalized and resimplified
       [(and (eq? code 'minus_expr) integral? (ssa-name? b)
             (or (eq? bc 'negate_expr)
                 (and (eq? bc 'minus_expr) (type-unsigned?* st (tree-type b))))
             (build-operand st m valueize #t type 'negate_expr b #f))
        => (lambda (nb)
             (define-values (c x y _sw) (canonicalize-binary st 'plus_expr a nb))
             (or (simplify-assign-rhs st m valueize type c x y #f) (bin c x y)))]
       ;; (ne (cmp@2 @0 @1) integer_zerop) -> (cmp @0 @1), (eq .. integer_truep)
       ;; likewise; (ne .. integer_truep) / (eq .. integer_zerop) -> the
       ;; inverted comparison (invert_tree_comparison (cmp, HONOR_NANS (@0)):
       ;; without NaNs for integral and pointer operands; with NaNs and
       ;; trapping math only == / != invert).  All four need
       ;; types_match (type, TREE_TYPE (@2)).  GCC >= 13 (commit 7f04b0d786e,
       ;; "Implement some of fold_binary_op_with_conditional_arg in
       ;; match.pd"; 12.5 has none of them: there the GENERIC fold_binary
       ;; of combine_cond_expr_cond does it, see forwprop.rkt)
       [(and (>= (gcc-major-version st) 13)
             (memq code '(eq_expr ne_expr)) (icst? b) (or (integer-zerop b) (integer-onep b))
             ac (comparison-code? st ac) (boolean-type-p st (tree-type a))
             (types-compatible-p st type (tree-type a)))
        (define keep? (eq? (eq? code 'ne_expr) (integer-zerop b)))
        (define opty (tree-type a1))
        (cond
          [keep? (bin ac a1 a2)]
          [(or (integral-type-p st opty) (pointer-type-p st opty))
           (let ([ic (invert-tree-comparison ac)]) (and ic (bin ic a1 a2)))]
          [(memq ac '(eq_expr ne_expr)) (bin (if (eq? ac 'eq_expr) 'ne_expr 'eq_expr) a1 a2)]
          [else #f])]
       ;; bool_var != 0 / bool_var == 1 -> bool_var (match.pd file order:
       ;; after the comparison rules above)
       [(bool-compare-identity st type code a b) => val]
       ;; ~A + 1 -> -A ; -A - 1 -> ~A
       [(and (eq? code 'plus_expr) (integer-onep b) (eq? ac 'bit_not_expr) (useless-type-conversion-p st type (tree-type a1)))
        (un 'negate_expr a1)]
       [(and (eq? code 'minus_expr) (integer-onep b) (eq? ac 'negate_expr) (useless-type-conversion-p st type (tree-type a1)))
        (un 'bit_not_expr a1)]
       ;; (A * C) +- (B * C), A +- A * C, A * C +- A
       [(and (memq code '(plus_expr minus_expr)) integral? (factor-plusminus-mult st m valueize type code a b defr))]
       ;; (A * B) + (-C) -> (B - C/A) * A
       [(and (eq? code 'plus_expr) integral? (icst? b) (>= (gcc-major-version st) 15)
             (factor-mult-plus-cst st m valueize type a b defr))]
       ;; x + x -> x * 2 (GCC >= 15: an integral type of precision above
       ;; 2 - TYPE_UNSIGNED only)
       [(and (eq? code 'plus_expr) (same-operand? a b) (scalar-float-type-p st type))
        (bin 'mult_expr a (build-real-cst type 2.0))]
       [(and (eq? code 'plus_expr) (same-operand? a b) integral?
             (or (< (gcc-major-version st) 15)
                 (> (type-precision* st type) (- 2 (if (type-unsigned?* st type) 1 0)))))
        (bin 'mult_expr a (build-int-cst st type 2))]
       ;; x * -1 -> -x
       [(and (eq? code 'mult_expr) (icst? b) (integer-minus-onep* st b)) (un 'negate_expr a)]
       ;; (X * CST) * Y -> (X * Y) * CST
       [(and (eq? code 'mult_expr) (reassoc-mult-cst st m valueize type a b defr))]
       ;; (bit_and (op:s (convert@2 @0) (convert@3 @1)) INTEGER_CST@4)
       [(and (eq? code 'bit_and_expr) integral? (icst? b) (memq ac '(plus_expr minus_expr)))
        (narrow-bit-and st m valueize type ac a a1 a2 b defr)]
       [else #f])]
    [(eq? cls 'unary)
     (define-values (ac a1 a2) (defr a))
     (cond
       ;; useless conversion
       [(and (memq code '(nop_expr convert_expr)) (useless-type-conversion-p st type (tree-type a))) (val a)]
       ;; (convert (convert@1 @0)): two conversions in a row
       [(and (memq code '(nop_expr convert_expr)) (memq ac '(nop_expr convert_expr))
             (two-conversions-foldable? st type (tree-type a) (tree-type a1)))
        (un 'nop_expr a1)]
       ;; -(-x), ~~x
       [(and (eq? code 'negate_expr) (eq? ac 'negate_expr) (useless-type-conversion-p st type (tree-type a1))) (val a1)]
       [(and (eq? code 'bit_not_expr) (eq? ac 'bit_not_expr) (useless-type-conversion-p st type (tree-type a1))) (val a1)]
       ;; match.pd 12.5:4674 / 15.2:6876: (bit_not (cmp @0 @1)) -> the
       ;; inverted comparison for a 1-bit integral type (integral / pointer
       ;; operands: no NaNs)
       [(and (eq? code 'bit_not_expr) ac (comparison-code? st ac) integral? (= 1 (type-precision* st type))
             (let ([t (tree-type a1)]) (or (integral-type-p st t) (pointer-type-p st t)))
             (invert-tree-comparison ac))
        (bin (invert-tree-comparison ac) a1 a2)]
       ;; -(A + C) -> -C - A   (negate_expr_p C)
       [(and (eq? code 'negate_expr) (eq? ac 'plus_expr) integral?
             (or (negate-expr-p st a2) (negate-expr-p st a1)))
        (define-values (x y) (if (negate-expr-p st a2) (values a1 a2) (values a2 a1)))
        (define ny (if (icst? y) (fold-const-unop st 'negate_expr type y) #f))
        (and ny (bin 'minus_expr ny x))]
       ;; -(A - B) -> B - A
       [(and (eq? code 'negate_expr) (eq? ac 'minus_expr) integral?) (bin 'minus_expr a2 a1)]
       ;; -(A * B) -> A * -B   (negate_expr_p B, single-use multiplication)
       [(and (eq? code 'negate_expr) (eq? ac 'mult_expr) integral? (not (type-unsigned?* st type)))
        (negate-mult st m valueize a a1 a2 defr)]
       [else #f])]
    [else #f]))

;; ------------------------------------------------------------
;; match.pd "(A * C) +- (B * C) -> (A+-B) * C and (A * C) +- A ->
;; A * (C+-1)" (modeled after fold_plusminus_mult_expr) and, GCC >= 15,
;; "(A * B) + (-C) -> (B - C/A) * A"
;; ------------------------------------------------------------

;; single_use: not an SSA name, or zero or one use.  M a procedure (no
;; use lists): the caller builds no statements; the use count comes from
;; use-count-oracle (name -> count) when the caller provides one (CCP's
;; propagation: the IL is unchanged, so the static counts are GCC's
;; has_single_use), else the name counts as single-use
(define use-count-oracle (make-parameter #f))
(define (single-use? m t)
  (or (not (ssa-name? t)) (not m)
      (if (procedure? m)
          (let ([o (use-count-oracle)]) (or (not o) (<= (o t) 1)))
          (<= (mfn-num-uses m t) 1))))

;; operand_equal_p (A, B, 0) on GIMPLE operands
(define (operand-equal? st a b)
  (cond
    [(and (icst? a) (icst? b))
     (and (= (integer-cst-value a) (integer-cst-value b))
          (eqv? (type-precision* st (tree-type a)) (type-precision* st (tree-type b)))
          (eq? (type-unsigned?* st (tree-type a)) (type-unsigned?* st (tree-type b))))]
    [else (same-operand? a b)]))

;; expr_not_equal_to (T, W), W a bit pattern of T's precision: a
;; constant compares its bits; an integral SSA name's global range
;; (get_range_query (cfun) is the global query outside ranger passes)
;; must not contain W, or W must have a bit outside its nonzero bits
(define (expr-not-equal-to? st t w [m #f])
  (cond
    [(icst? t) (not (= (to-pattern (integer-cst-value t) (type-precision* st (tree-type t))) w))]
    [(and (ssa-name? t) (integral-type-p st (tree-type t)))
     (define fn (GS-fndecl st))
     (define ti* (tinfo st (tree-type t)))
     (define prec (ti-prec ti*))
     (define r (let ([q (current-range-query)]) (or (and q (q t)) (gimple-range-global st fn t))))
     (define nz (get-nonzero-bits st t m))
     (or (and (not (ir-undefined? r)) (not (ir-contains? r (from-pattern w ti*))))
         (not (zero? (to-pattern (bitwise-and w (bitwise-not nz)) prec))))]
    [else #f]))

;; tree_expr_nonzero_p of a GIMPLE operand (tree_single_nonzero_warnv_p)
;; tree_expr_nonzero_warnv_p (fold-const.cc, 12.5 and 15.2 alike) with
;; tree_unary_ / tree_binary_ / tree_single_nonzero_warnv_p; DEF-OF gives
;; the SSA definitions tree_expr_nonnegative_p follows ('unknown: none)
(define (tree-expr-nonzero? st t [def-of (lambda (n) 'unknown)])
  (define (nn x) (eq? #t (tree-expr-nonnegative st x def-of)))
  (define (undef? ty) (and (integral-type-p st ty) (not (type-unsigned?* st ty))))
  (let nz ([t t])
    (define type (and (Tree? t) (tree-type t)))
    (cond
      [(not (and type (or (integral-type-p st type) (pointer-type-p st type)))) #f]
      [else
       (define (op i) (tree-operand t i))
       (case (tree-code t)
         [(integer_cst) (not (zero? (integer-cst-value t)))]
         [(addr_expr) (address-nonzero? st t)]
         [(ssa_name) (and (integral-type-p st type) (expr-not-equal-to? st t 0))]
         [(abs_expr non_lvalue_expr save_expr) (nz (op 0))]
         [(nop_expr) (and (>= (type-precision* st type) (type-precision* st (tree-type (op 0)))) (nz (op 0)))]
         ;; nonnegative operands, one of them nonzero
         [(plus_expr) (and (undef? type) (nn (op 0)) (nn (op 1)) (or (nz (op 0)) (nz (op 1))))]
         [(mult_expr) (and (undef? type) (nz (op 0)) (nz (op 1)))]
         [(max_expr) (if (nz (op 0)) (or (nz (op 1)) (nn (op 0))) (and (nz (op 1)) (nn (op 1))))]
         [(bit_ior_expr) (or (nz (op 1)) (nz (op 0)))]
         [(cond_expr) (and (nz (op 1)) (nz (op 2)))]
         [(compound_expr modify_expr) (nz (op 1))]
         [else #f])])))

;; a nested result operation (CODE X Y) of TYPE (genmatch's gimple_match_op
;; tem_op; resimplify; maybe_push_res_to_seq): its value when it
;; simplifies to one, else a new statement when BUILD? and fold-stmt can
;; build one, else #f
(define (build-operand st m valueize build? type code x y)
  (define hook (and build? (materialize-hook)))
  (parameterize ([materialize-hook hook])
    (define r (or (simplify-assign-rhs st m valueize type code x y #f) (list code x y #f)))
    (cond
      [(eq? (gimple-rhs-class st (car r)) 'single) (cadr r)]
      [(and (lookup-hook) ((lookup-hook) (car r) type (cadr r) (caddr r))) => values]
      [hook (hook (car r) type (cadr r) (caddr r))]
      [else #f])))

;; match.pd 12.5:2199 / 15.2 "Associate (p +p off1) +p off2 as
;; (p +p (off1 + off2))" (12.5 and 15.2 alike): the inner sum may become a
;; new statement only when the inner POINTER_PLUS has a single use (:s);
;; the result is resimplified (gimple_resimplify2: p +p 0 -> p)
(define (pointer-plus-assoc st m valueize type a p o1 o3)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define p* (v p))
  (define o1* (v o1))
  (define in (build-operand st m valueize (single-use? m a) (tree-type o1*) 'plus_expr o1* o3))
  (and in
       (or (simplify-assign-rhs st m valueize type 'pointer_plus_expr p* in #f)
           (list 'pointer_plus_expr p* in #f))))

;; match.pd 15.2:1086 (GIMPLE, GCC >= 15):
;;   (X + C) / N -> X / N + C / N where C is a multiple of N,
;;   (X + C) >> N -> X >> N + C >> N if the low N bits of C are 0,
;; when the ranges (get_range_query) show that X + C does not overflow
;; and X + C and X have the same sign, or, unsigned, X - (-C) does not
;; underflow.  The inner (op X N) may become a new statement (no :s).
;; A3 is the X + C name, X and C its valueized operands.
(define (div-plus-const st m valueize type code a3 x c-t n-t)
  (define ti* (tinfo st type))
  (define prec (ti-prec ti*))
  (define uns? (type-unsigned?* st type))
  (define shift? (eq? code 'rshift_expr))
  (define (pat v) (to-pattern v prec))
  (define (sval p) (from-pattern (pat p) ti*))             ; in TYPE's sign
  (define c (pat (integer-cst-value c-t)))
  (define n (integer-cst-value n-t))
  (define (ctz p) (if (zero? p) prec (let loop ([k 0]) (if (bitwise-bit-set? p k) k (loop (add1 k))))))
  (define (plus-op1 p)                                     ; wi::rshift / wi::div_trunc in TYPE_SIGN
    (pat (if shift? (arithmetic-shift (sval p) (- n)) (quotient (sval p) (sval n)))))
  (define (exact-mod p)
    (if shift? (>= (ctz p) n) (and (not (zero? (sval n))) (zero? (remainder (sval p) (sval n))))))
  (define (range-of t)
    (cond
      [(icst? t) (let ([v (sval (integer-cst-value t))]) (ir-set ti* v v))]
      [(ssa-name? t) (let ([q (current-range-query)]) (or (and q (q t)) (gimple-range-global st (GS-fndecl st) t)))]
      [else (ir-varying ti*)]))
  (define vr0 (range-of x))
  (define vr3 (range-of a3))
  ;; operator_plus::overflow_free_p
  (define (overflow-free?)
    (cond
      [(ir-undefined? vr0) #f]
      [(not uns?) #t]                                       ; TYPE_OVERFLOW_UNDEFINED
      [else (<= (+ (ir-upper vr0) c) (ti-max ti*))]))
  (define (result k)
    (define in (build-operand st m valueize #t type code x n-t))
    (and in
         (let ([cst (build-int-cst st type k)])
           (or (simplify-assign-rhs st m valueize type 'plus_expr in cst #f)
               (list 'plus_expr in cst #f)))))
  (cond
    [(and (exact-mod c) (overflow-free?) (not (ir-undefined? vr3))
          (or uns?
              (and (>= (ir-lower vr0) 0) (>= (ir-lower vr3) 0))
              (and (<= (ir-upper vr0) 0) (<= (ir-upper vr3) 0))))
     (result (plus-op1 c))]
    [(and (not (ir-undefined? vr0)) uns? (bitwise-bit-set? c (sub1 prec))
          (exact-mod (pat (- c)))
          (>= (ir-lower vr0) (pat (- c))))
     (result (pat (- (plus-op1 (pat (- c))))))]
    [else #f]))

;; a top-level result marked `!' (force_leaf): resimplified with lseq
;; NULL, kept only when it is a value
(define (force-leaf st m valueize type r)
  (parameterize ([materialize-hook #f])
    (define r1 (or (simplify-assign-rhs st m valueize type (car r) (cadr r) (caddr r) (cadddr r)) r))
    (and (eq? (gimple-rhs-class st (car r1)) 'single) r1)))

;; (plusminus A B) in integral TYPE.  The :c variants are tried in
;; genmatch's order (the cartesian product of the operand variants, the
;; first operand varying slowest); a variant whose condition or nested
;; build fails falls through to the next (next_after_fail).
(define (factor-plusminus-mult st m valueize type code a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define (mult-ops t)
    (define-values (dc d1 d2) (defr t))
    (if (eq? dc 'mult_expr) (values (v d1) (v d2)) (values #f #f)))
  (define prec (type-precision* st type))
  (define minus-one (to-pattern -1 prec))
  (define smax (sub1 (arithmetic-shift 1 (sub1 prec))))
  (define smin (arithmetic-shift 1 (sub1 prec)))
  (define wraps? (type-unsigned?* st type))     ; TYPE_OVERFLOW_WRAPS (no -fwrapv)
  (define plus? (eq? code 'plus_expr))
  (define (ne? t w) (expr-not-equal-to? st t w m))
  (define (nonzero? t) (tree-expr-nonzero? st t))
  (define one (build-int-cst st type 1))
  (define-values (a0 a1) (mult-ops a))
  (define-values (b0 b1) (mult-ops b))
  ;; (mult (plusminus X Y) C0), the inner operation in X's type
  (define (result build? x y c0 [ty (tree-type x)])
    (define in (build-operand st m valueize build? ty code x y))
    (and in (list 'mult_expr in c0 #f)))
  (or
   ;; (plusminus (mult:cs@3 @0 @1) (mult:cs@4 @0 @2)): (@0 @1 @0' @2)
   (and a0 b0
        (for/or ([vs (in-list (list (list a0 a1 b0 b1) (list a0 a1 b1 b0) (list a1 a0 b0 b1) (list a1 a0 b1 b0)))])
          (define c0 (car vs)) (define c1 (cadr vs)) (define c2 (cadddr vs))
          (and (operand-equal? st (caddr vs) c0)
               (or wraps? (and (nonzero? c0) (ne? c0 minus-one)))
               (let* ([su3 (single-use? m a)] [su4 (single-use? m b)]
                      ;; :s on both: lseq = NULL unless both are single-use
                      [lseq? (and su3 su4)])
                 (if (or su3 su4)
                     (result lseq? c1 c2 c0)
                     (let ([r (result #f c1 c2 c0)]) (and r (force-leaf st m valueize type r))))))))
   ;; (plusminus @0 (mult:c@3 @0 @2)) -> (mult (plusminus 1 @2) @0)
   (and b0
        (for/or ([vs (in-list (list (list b0 b1) (list b1 b0)))])
          (define c2 (cadr vs))
          (and (operand-equal? st (car vs) a)
               (or wraps?
                   (and (nonzero? a) (ne? a minus-one))
                   (if plus? (ne? c2 smax) (and (ne? c2 smin) (ne? c2 (+ smin 1)))))
               (single-use? m b)
               (result #t one c2 a type))))
   ;; (plusminus (mult:c@3 @0 @2) @0) -> (mult (plusminus @2 1) @0)
   (and a0
        (for/or ([vs (in-list (list (list a0 a1) (list a1 a0)))])
          (define c0 (car vs)) (define c2 (cadr vs))
          (and (operand-equal? st c0 b)
               (or wraps?
                   (and (nonzero? c0) (or (not plus?) (ne? c0 minus-one)))
                   (ne? c2 (if plus? smax smin)))
               (single-use? m a)
               (result #t c2 one c0))))))

;; match.pd 12.5:1666-1708 / 15.2:2179-2224 "(type) X op CST -> (type) (X op
;; ((type-x) CST)) when profitable": (bitop (convert@2 @0) (convert?@3 @1))
;; for bit_and / bit_ior / bit_xor -> (convert (bitop @0 (convert @1))) when
;; @1 is an INTEGER_CST and @0 integral with @1 fitting @0's type or the
;; conversion @0 -> TYPE a nop, or @0 and @1 of one type (types_match);
;; GCC 15 also excludes a pointer, vector or OFFSET_TYPE @0; profitable
;; when @0 is not wider than TYPE, TYPE's precision is not its mode's
;; (a bit-precision type such as _Bool), or, for a non-constant @1, TYPE
;; -> @0 is a nop conversion with @2 and @3 single-use.  The optional
;; conversion: the variant with it first (genmatch's lower_opt).
;; (for bitop (bit_and bit_ior) cmp (eq ne)
;;  (simplify (bitop (cmp @0 integer_zerop@2) (cmp @1 integer_zerop))
;;   (if (INTEGRAL_TYPE_P (TREE_TYPE (@0)) && INTEGRAL_TYPE_P (TREE_TYPE (@1))
;;        && TYPE_PRECISION (TREE_TYPE (@0)) == TYPE_PRECISION (TREE_TYPE (@1)))
;;    (cmp (bit_ior @0 (convert @1)) @2)))
;;  (simplify (bitop (cmp @0 integer_all_onesp@2) (cmp @1 integer_all_onesp))
;;   (if (...the same...)) (cmp (bit_and @0 (convert @1)) @2)))
(define (bitop-cmp-pair st m valueize type code a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define cmp (if (eq? code 'bit_and_expr) 'eq_expr 'ne_expr))
  (define-values (ac a0 a1) (defr a))
  (define-values (bc b0 b1) (defr b))
  (and (eq? ac cmp) (eq? bc cmp)
       (let ([x (v a0)] [c2 (v a1)] [y (v b0)] [c3 (v b1)])
         (define tx (tree-type x)) (define ty (tree-type y))
         (define inner
           (cond
             [(and (integer-zerop c2) (integer-zerop c3)) 'bit_ior_expr]
             [(and (all-ones? st c2) (all-ones? st c3)) 'bit_and_expr]
             [else #f]))
         (and inner (integral-type-p st tx) (integral-type-p st ty)
              (= (type-precision* st tx) (type-precision* st ty))
              (let* ([cy (build-operand st m valueize #t tx 'nop_expr y #f)]
                     [in (and cy (build-operand st m valueize #t tx inner x cy))])
                (and in (list cmp in c2 #f)))))))

(define (bitop-hoist-convert st m valueize type code a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define (conv? c) (memq c '(nop_expr convert_expr)))
  (define (mode-prec? t) (and (memv (type-precision* st t) '(8 16 32 64 128)) #t))
  (define (types-match? x y) (and x y (eqv? (type-main-variant st x) (type-main-variant st y))))
  ;; int_fits_type_p
  (define (fits? n t)
    (define p (type-precision* st t))
    (if (type-unsigned?* st t)
        (<= 0 n (sub1 (arithmetic-shift 1 p)))
        (<= (- (arithmetic-shift 1 (sub1 p))) n (sub1 (arithmetic-shift 1 (sub1 p))))))
  (define-values (ac a0 _a) (defr a))
  (define-values (bc b0 _b) (defr b))
  (and (conv? ac)
       (let* ([x0 (v a0)] [t0 (tree-type x0)])
         (for/or ([x1 (append (if (conv? bc) (list (v b0)) '()) (list b))])
           (define cst? (icst? x1))
           (and (or (and cst? (integral-type-p st t0)
                         (or (fits? (integer-cst-value x1) t0) (nop-conversion-types? st t0 type)))
                    (types-match? t0 (tree-type x1)))
                (or (< (gcc-major-version st) 15)
                    (not (or (pointer-type-p st t0) (vector-type-p st t0) (eq? (type-code st t0) 'offset_type))))
                (or (<= (type-precision* st t0) (type-precision* st type))
                    (not (mode-prec? type))
                    (and (not cst?) (nop-conversion-types? st type t0) (single-use? m a) (single-use? m b)))
                (let* ([y1 (if cst? (fold-const-unop st 'nop_expr t0 x1) x1)]
                       [in (and y1 (build-operand st m valueize #t t0 code x0 y1))])
                  (and in (list 'nop_expr in #f #f))))))))

;; match.pd 12.5:3494-3577 / 15.2:5151-5236 (12.5 and 15.2 alike):
;; (bit_and (convert?:s@4 (shift:s@5 (convert1?@3 @0) INTEGER_CST@1))
;; INTEGER_CST@2), "Fold (X << C1) & C2 into (X << C1) & (C2 | ((1 << C1)
;; - 1)), (X >> C1) & C2 into (X >> C1) & (C2 | ~((type) -1 >> C1))":
;; @4 -> @5 a nop conversion, 0 < C1 < TYPE's precision.  ZEROBITS are
;; the low C1 bits for a left shift; for a right shift in a mode-precision
;; type the high C1 bits of @3's precision, or of @0's when @3 zero-extends
;; a narrower unsigned mode-precision @0 (the shift then done in @0's type
;; when C1 is below its precision); a signed shift keeps them only when
;; C2 masks them all away (the shift becomes unsigned), else none.  C2
;; within ZEROBITS gives 0; otherwise NEWMASK = C2 | ZEROBITS must be a
;; mode mask (2^8-1, 2^16-1, 2^32-1, all ones) different from C2: the
;; result is (bit_and @4 NEWMASK), resimplified, or with a new shift type
;; (bit_and (convert (shift:shift_type (convert @3) @1)) NEWMASK).
;; Masks are the 64-bit TREE_INT_CST_LOW.  The optional conversions: the
;; variants with them first (genmatch's lower_opt).
(define (shift-mask-rule st m valueize type a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define (conv? c) (memq c '(nop_expr convert_expr)))
  (define m64 (sub1 (arithmetic-shift 1 64)))
  (define (mode-prec? t) (and (memv (type-precision* st t) '(8 16 32 64 128)) #t))
  (define tprec (type-precision* st type))
  (define mask (bitwise-and (integer-cst-value b) m64))
  ;; (values @4 @5) candidates: the conversion first, then @4 = @5
  (define-values (ac a0 _a) (defr a))
  (define c45 (append (if (conv? ac) (list (cons a (v a0))) '()) (list (cons a a))))
  (for/or ([p (in-list c45)])
    (define c4 (car p)) (define c5 (cdr p))
    (define-values (sc s3 s1) (defr c5))
    (and (memq sc '(lshift_expr rshift_expr))
         (let ([c3 (v s3)] [c1 (v s1)])
           (and (ssa-name? c3) (icst? c1)
                (nop-conversion-types? st (tree-type c4) (tree-type c5))
                (<= tprec 64)
                (let ([sh (integer-cst-value c1)])
                  (and (< 0 sh tprec)
                       (let-values ([(c3c c3a _c) (defr c3)])
                         (for/or ([c0 (in-list (append (if (conv? c3c) (list (v c3a)) '()) (list c3)))])
                           (shift-mask-1 st m valueize type b sc c4 c5 c3 c0 c1 sh mask m64 mode-prec?))))))))))
(define (shift-mask-1 st m valueize type b sc c4 c5 c3 c0 c1 sh mask m64 mode-prec?)
  (define t3 (tree-type c3))
  (define-values (zerobits shift-type)
    (cond
      [(eq? sc 'lshift_expr) (values (sub1 (arithmetic-shift 1 sh)) t3)]
      [(mode-prec? t3)
       (define inner (tree-type c0))
       (define narrow? (and (not (eq? c3 c0)) (type-unsigned?* st inner) (mode-prec? inner)
                            (< (type-precision* st inner) (type-precision* st t3))))
       (define prec (if narrow? (type-precision* st inner) (type-precision* st t3)))
       (define st0 (if (and narrow? (< sh prec)) inner t3))
       (define z (if (< sh prec)
                     (bitwise-and (arithmetic-shift (arithmetic-shift m64 (- (- 64 sh))) (- prec sh)) m64)
                     m64))
       (cond
         [(and (not (type-unsigned?* st t3)) (= prec (type-precision* st t3)))
          (if (zero? (bitwise-and mask z))
              (let-values ([(ut st1) (unsigned-type-for st t3)]) (values z (and (eq? st1 st) ut)))
              (values 0 st0))]
         [else (values z st0)])]
      [else (values 0 t3)]))
  (cond
    [(not shift-type) #f]
    [(= (bitwise-and mask zerobits) mask) (list 'integer_cst (build-int-cst st type 0) #f #f)]
    [else
     (define newmask (bitwise-ior mask zerobits))
     (define prec (for/first ([p (in-list '(8 16 32 64))] #:when (or (= p 64) (= newmask (sub1 (arithmetic-shift 1 p))))) p))
     (and (not (= newmask mask)) (zero? (bitwise-and newmask (bitwise-and (add1 newmask) m64)))
          (or (< prec 64) (= newmask m64))
          (let ([newmaskt (build-int-cst st (tree-type b) newmask)])
            (and (not (= (integer-cst-value newmaskt) (integer-cst-value b)))
                 (cond
                   [(eq? shift-type t3) (list 'bit_and_expr c4 newmaskt #f)]
                   [else
                    (define build? (and (single-use? m c4) (single-use? m c5)))
                    (let* ([x (build-operand st m valueize build? shift-type 'nop_expr c3 #f)]
                           [y (and x (build-operand st m valueize build? shift-type sc x c1))]
                           [z (and y (build-operand st m valueize build? type 'nop_expr y #f))])
                      (and z (list 'bit_and_expr z newmaskt #f)))]))))]))

;; match.pd 12.5:1947-1990 / 15.2:2673-2716 "X / C1 op C2 into a simple
;; range test" (12.5 and 15.2 alike): (cmp (trunc_div:s @0 INTEGER_CST@1)
;; INTEGER_CST@2) for an integral @0 and a nonzero @1, with fold-const.cc's
;; fold_div_compare (LO = C1 * C2 and HI = LO + (C1 - 1), shifted for a
;; negative C2, the comparison swapped for a negative C1; TREE_OVERFLOW
;; as the overflow flags of force_fit_type / int_const_binop):
;;   lt / ge -> @0 cmp LO, le / gt -> @0 cmp HI, the constant when that
;;   bound overflowed;  eq / ne: a bound that overflowed or is the type's
;;   extreme dropped, then the constant, a one-sided test, or
;;   ((etype) @0 - LO) le / gt (HI - LO) in range_check_type's unsigned
;;   type (several new statements: the division must be single-use).
(define (div-compare-rule st m valueize type code a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define-values (ac a1 a2) (defr a))
  (and (memq code '(lt_expr le_expr eq_expr ne_expr ge_expr gt_expr)) (icst? b) (eq? ac 'trunc_div_expr)
       (let* ([x0 (v a1)] [c1 (v a2)] [t0 (and x0 (tree-type x0))])
         (and (icst? c1) t0 (integral-type-p st t0) (not (zero? (integer-cst-value c1)))
              (let ()
                (define ct (tree-type c1))
                (define uns (type-unsigned?* st ct))
                (define prec (type-precision* st ct))
                (define tmin (if uns 0 (- (arithmetic-shift 1 (sub1 prec)))))
                (define tmax (if uns (sub1 (arithmetic-shift 1 prec)) (sub1 (arithmetic-shift 1 (sub1 prec)))))
                (define (wrap x) (let ([p (bitwise-and x (sub1 (arithmetic-shift 1 prec)))])
                                   (if (and (not uns) (bitwise-bit-set? p (sub1 prec))) (- p (arithmetic-shift 1 prec)) p)))
                ;; a constant: (cons value overflow?)
                (define (fit x ovf) (cons (wrap x) (or ovf (< x tmin) (> x tmax))))
                ;; int_const_binop: signed overflow, inherited flags
                (define (cplus x y) (let ([s (+ (car x) (car y))]) (cons (wrap s) (or (cdr x) (cdr y) (and (not uns) (or (< s tmin) (> s tmax)))))))
                (define (cminus x y) (cplus x (cons (- (car y)) (cdr y))))
                (define C1 (integer-cst-value c1)) (define C2 (integer-cst-value b))
                (define prod (fit (* C1 C2) #f))
                (define (sgn x) (cond [(zero? x) 0] [uns 1] [(< x 0) -1] [else 1]))
                (define-values (code* lo hi neg-ovf)
                  (cond
                    [uns
                     (define tmp (- C1 1))
                     (values code prod (fit (+ (car prod) tmp) (cdr prod)) #f)]
                    [(> C1 0)
                     (define tmp (cons (- C1 1) #f))
                     (case (sgn C2)
                       [(-1) (values code (cminus prod tmp) prod #t)]
                       [(0) (values code (cons (- (car tmp)) #f) tmp #f)]
                       [else (values code prod (cplus prod tmp) #f)])]
                    [else
                     (define tmp (cons (+ C1 1) #f))
                     (define sc (swap-tree-comparison code))
                     (case (sgn C2)
                       [(-1) (values sc prod (cminus prod tmp) #f)]
                       [(0) (values sc tmp (cons (- (car tmp)) #f) #f)]
                       [else (values sc (cplus prod tmp) prod #t)])]))
                (define (cst x) (build-int-cst st ct (car x)))
                (define (bool-cst t?) (let ([k (build-int-cst st type (if t? 1 0))]) (list (tree-code k) k #f #f)))
                (define (bin c x y) (list c x y #f))
                (case code*
                  [(lt_expr ge_expr)
                   (if (cdr lo) (bool-cst (not (eq? (eq? code* 'lt_expr) neg-ovf))) (bin code* x0 (cst lo)))]
                  [(le_expr gt_expr)
                   (if (cdr hi) (bool-cst (not (eq? (eq? code* 'le_expr) neg-ovf))) (bin code* x0 (cst hi)))]
                  [else
                   (define lo* (and (not (cdr lo)) (not (= (car lo) tmin)) lo))
                   (define hi* (and (not (cdr hi)) (not (= (car hi) tmax)) hi))
                   (cond
                     [(and (not lo*) (not hi*)) (bool-cst (eq? code* 'ne_expr))]
                     [(and (eq? code* 'eq_expr) (not hi*)) (bin 'ge_expr x0 (cst lo*))]
                     [(and (eq? code* 'eq_expr) (not lo*)) (bin 'le_expr x0 (cst hi*))]
                     [(and (eq? code* 'ne_expr) (not hi*)) (bin 'lt_expr x0 (cst lo*))]
                     [(and (eq? code* 'ne_expr) (not lo*)) (bin 'gt_expr x0 (cst hi*))]
                     [else
                      ;; range_check_type: the unsigned type for a signed INTEGER_TYPE
                      (define-values (et st1) (if (type-unsigned?* st t0) (values t0 st) (unsigned-type-for st t0)))
                      (and (eq? st1 st)
                           (let* ([eprec (type-precision* st et)]
                                  [emask (sub1 (arithmetic-shift 1 eprec))]
                                  [elo (bitwise-and (car lo*) emask)]
                                  [ehi (bitwise-and (- (car hi*) (car lo*)) emask)]
                                  [build? (single-use? m a)]
                                  [cx (if (eq? et t0) x0 (build-operand st m valueize build? et 'nop_expr x0 #f))]
                                  [mn (and cx (build-operand st m valueize build? et 'minus_expr cx (build-int-cst st et elo)))])
                             (and mn (bin (if (eq? code* 'eq_expr) 'le_expr 'gt_expr) mn (build-int-cst st et ehi)))))])]))))))

;; match.pd 12.5:1999-2066 / 15.2:2725-2800, in file order: both
;; operands defined by the same operation with an operand in common
;;   X + Z cmp Y + Z -> X cmp Y (plus:c both sides; lt / le / ge / gt for
;;     undefined overflow, eq / ne / minus also for wrapping overflow);
;;   (GCC 15) A p+ B eq / ne A p+ C -> B eq / ne C;
;;   X - Z cmp Y - Z -> X cmp Y, Z - X cmp Z - Y -> Y cmp X (the same
;;     overflow conditions);
;;   pointer_diff: (X - Z) cmp (Y - Z) -> X cmp Y and (Z - X) cmp (Z - Y)
;;     -> Y cmp X for any comparison; their difference -> pointer_diff
;;     X Y (resp. Y X) for undefined overflow of the difference type.
;; Not ported: GCC 15's X + C < Y + C with an unsigned sign-bit C (a
;; signed comparison) and pointer_diff (A p+ B, A p+ C); the following
;; X + Y < Y and X - Y < X rules.  -> #f or (list code a b c)
(define (common-operand-rules st type code a b defr valueize)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define-values (ac a1 a2) (defr a))
  (define-values (bc b1 b2) (defr b))
  (define ordered? (and (memq code '(lt_expr le_expr ge_expr gt_expr)) #t))
  (define cmp? (comparison-code? st code))
  ;; ANY_INTEGRAL_TYPE_P, and TYPE_OVERFLOW_UNDEFINED (ordered) or
  ;; TYPE_OVERFLOW_UNDEFINED || TYPE_OVERFLOW_WRAPS (eq / ne / minus)
  (define (int-ok? x)
    (define t (tree-type x))
    (and (integral-type-p st t) (or (not ordered?) (not (type-unsigned?* st t)))))
  (define (same? x y) (operand-equal? st x y))
  (define (res x y) (list code x y #f))
  (define simple? (and (memq code '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr)) #t))
  (or
   ;; (op (plus:c @0 @2) (plus:c @1 @2)): genmatch's variants, the left
   ;; operand's order outermost, the original order first
   (and (or ordered? (memq code '(eq_expr ne_expr minus_expr))) (eq? ac 'plus_expr) (eq? bc 'plus_expr)
        (let ([A1 (v a1)] [A2 (v a2)] [B1 (v b1)] [B2 (v b2)])
          (for*/or ([pa (list (cons A1 A2) (cons A2 A1))] [pb (list (cons B1 B2) (cons B2 B1))])
            (and (same? (cdr pa) (cdr pb)) (int-ok? (car pa)) (res (car pa) (car pb))))))
   ;; (GCC 15) (eq/ne (pointer_plus @0 @1) (pointer_plus @0 @2))
   (and (>= (gcc-major-version st) 15) (memq code '(eq_expr ne_expr))
        (eq? ac 'pointer_plus_expr) (eq? bc 'pointer_plus_expr) (same? (v a1) (v b1))
        (res (v a2) (v b2)))
   ;; (op (minus @0 @2) (minus @1 @2))
   (and (or ordered? (memq code '(eq_expr ne_expr minus_expr))) (eq? ac 'minus_expr) (eq? bc 'minus_expr)
        (same? (v a2) (v b2)) (int-ok? (v a1))
        (res (v a1) (v b1)))
   ;; pointer_diff with a common subtrahend
   (and (or simple? (eq? code 'minus_expr)) (eq? ac 'pointer_diff_expr) (eq? bc 'pointer_diff_expr) (same? (v a2) (v b2))
        (cond
          [cmp? (res (v a1) (v b1))]
          [(not (type-unsigned?* st (tree-type a))) (list 'pointer_diff_expr (v a1) (v b1) #f)]
          [else #f]))
   ;; (op (minus @2 @0) (minus @2 @1)) -> (op @1 @0)
   (and (or ordered? (memq code '(eq_expr ne_expr minus_expr))) (eq? ac 'minus_expr) (eq? bc 'minus_expr)
        (same? (v a1) (v b1)) (int-ok? (v a2))
        (res (v b2) (v a2)))
   ;; pointer_diff with a common minuend
   (and (or simple? (eq? code 'minus_expr)) (eq? ac 'pointer_diff_expr) (eq? bc 'pointer_diff_expr) (same? (v a1) (v b1))
        (cond
          [cmp? (res (v b2) (v a2))]
          [(not (type-unsigned?* st (tree-type a))) (list 'pointer_diff_expr (v b2) (v a2) #f)]
          [else #f]))))

;; match.pd's comparison simplifications, in file order (12.5 and 15.2
;; alike unless noted):
;;  - the constant's magnitude reduced: X <= C / X > C with C < 0 ->
;;    X < C+1 / X >= C+1, X >= C / X < C with C > 0 -> X > C-1 / X <= C-1;
;;  - (eq/ne (minus:s X Y) 0) -> X eq/ne Y (also pointer_diff);
;;  - (cmp (mult:s X C) 0) -> X cmp 0 (the comparison swapped when C < 0)
;;    for an integral X of undefined overflow; C = 0 -> 0 cmp 0;
;;  - -A cmp -B -> B scmp A, -A cmp CST -> A scmp -CST (no overflow) for a
;;    float or for an integral A of undefined overflow (GCC >= 14 also for
;;    eq / ne whatever the overflow);
;;  - (eq/ne (bit_xor X Y) 0) -> X eq/ne Y;
;;  - (cmp (op:s X C1) C2), op plus / minus: eq / ne -> X cmp C2 -+ C1 (an
;;    overflowing C2 -+ C1 of undefined overflow: the constant result);
;;    lt / le / gt / ge only for undefined overflow, an overflow giving
;;    the constant (lt/le) == (C1 < 0 != op is minus).
;;  Not ported: GCC 15's wrapping-type X +- C1 CMP C2 cases, x * C1 == C2.
;;  -> #f or (list code op1 op2 op3)
;; match.pd's MIN / MAX comparisons, in file order:
;; A "MIN (X, Y) == X -> X <= Y" (cmp:c (minmax:c @0 @1) @0) -> (out @0 @1)
;;   for an integral @0: GCC 12 eq / ne (min: le gt, max: ge lt); GCC 15
;;   adds min lt / ge (gt le) and max gt / le (lt ge);
;; B "MIN (X, 5) == 0 -> X == 0" (eq / ne of min / max @0 INTEGER_CST@1
;;   with INTEGER_CST@2): the constant when C1 is below (min) / above
;;   (max) C2, (cmp @0 @2) when on the other side;
;; D "X <= MAX (X, Y) -> true" (cmp @0 (minmax:c @0 @1)), cmp:c in GCC 15
;;   (in GCC 15's order before C, in GCC 12's after);
;; C "MIN (X, C1) < C2 -> X < C2 || C1 < C2": (comb (cmp @0 @2) (cmp @1
;;   @2)), the first comparison built as a statement before the second
;;   folds to a constant (gimple_build into the sequence), then the
;;   combination resimplified (an absorbing constant leaves the built
;;   statement unused).
(define (minmax-compare-rules st m valueize type code a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define major (gcc-major-version st))
  (define cmps '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr))
  (define (minmax-of t) (let-values ([(c x y) (defr t)]) (and (memq c '(min_expr max_expr)) (list c (v x) (v y)))))
  (define (same? x y) (or (and (ssa-name? x) (ssa-name? y) (ssa-name=? x y)) (and (icst? x) (icst? y) (= (integer-cst-value x) (integer-cst-value y)) (eqv? (tree-type x) (tree-type y)))))
  (define (bool-cst t?) (let ([k (build-int-cst st type (if t? 1 0))]) (list (tree-code k) k #f #f)))
  (define (sign-of t) (type-unsigned?* st (tree-type t)))
  (define (lt? x y) (< (integer-cst-value x) (integer-cst-value y)))
  (define (gt? x y) (> (integer-cst-value x) (integer-cst-value y)))
  (define ruleA
    (if (>= major 15)
        '((min_expr eq_expr le_expr) (min_expr ne_expr gt_expr) (min_expr lt_expr gt_expr) (min_expr ge_expr le_expr)
          (max_expr eq_expr ge_expr) (max_expr ne_expr lt_expr) (max_expr gt_expr lt_expr) (max_expr le_expr ge_expr))
        '((min_expr eq_expr le_expr) (min_expr ne_expr gt_expr) (max_expr eq_expr ge_expr) (max_expr ne_expr lt_expr))))
  ;; A: (cmp:c (minmax:c @0 @1) @0)
  (define (rule-a)
    (for*/or ([form (in-list (list (list code a b) (list (swap-tree-comparison code) b a)))])
      (define c (car form)) (define mm (minmax-of (cadr form))) (define z (caddr form))
      (and mm (memq c cmps)
           (let ([e (assoc (list (car mm) c) (map (lambda (r) (cons (list (car r) (cadr r)) (caddr r))) ruleA))])
             (and e
                  (for/or ([pq (in-list (list (cons (cadr mm) (caddr mm)) (cons (caddr mm) (cadr mm))))])
                    (and (same? (car pq) z) (integral-type-p st (tree-type z))
                         (list (cdr e) z (cdr pq) #f))))))))
  ;; B
  (define (rule-b)
    (define mm (minmax-of a))
    (and mm (memq code '(eq_expr ne_expr)) (icst? b) (icst? (caddr mm))
         (let ([c1 (caddr mm)] [ne? (eq? code 'ne_expr)])
           (if (eq? (car mm) 'min_expr)
               (cond [(lt? c1 b) (bool-cst ne?)] [(gt? c1 b) (list code (cadr mm) b #f)] [else #f])
               (cond [(gt? c1 b) (bool-cst ne?)] [(lt? c1 b) (list code (cadr mm) b #f)] [else #f])))))
  ;; D: (cmp @0 (minmax:c @0 @1)), cmp:c from GCC 15
  (define (rule-d)
    (define table '((min_expr ge_expr) (min_expr lt_expr) (max_expr le_expr) (max_expr gt_expr)))
    (for/or ([form (in-list (if (>= major 15) (list (list code a b) (list (swap-tree-comparison code) b a)) (list (list code a b))))])
      (define c (car form)) (define x (cadr form)) (define mm (minmax-of (caddr form)))
      (and mm (member (list (car mm) c) table)
           (or (same? x (cadr mm)) (same? x (caddr mm)))
           (bool-cst (memq c '(ge_expr le_expr))))))
  ;; C
  (define (rule-c)
    (define mm (minmax-of a))
    (define table '((min_expr lt_expr bit_ior_expr) (min_expr le_expr bit_ior_expr) (max_expr gt_expr bit_ior_expr) (max_expr ge_expr bit_ior_expr)
                    (min_expr gt_expr bit_and_expr) (min_expr ge_expr bit_and_expr) (max_expr lt_expr bit_and_expr) (max_expr le_expr bit_and_expr)))
    (define e (and mm (assoc (list (car mm) code) (map (lambda (r) (cons (list (car r) (cadr r)) (caddr r))) table))))
    (and e (icst? b) (icst? (caddr mm))
         (let* ([x0 (cadr mm)] [c1 (caddr mm)]
                [first (build-operand st m valueize #t type code x0 b)]
                [second (fold-const-compare st code type c1 b)])
           (and first second (icst? second)
                (let ([t? (not (integer-zerop second))])
                  (if (eq? (cdr e) 'bit_ior_expr)
                      (if t? (bool-cst #t) (list (tree-code first) first #f #f))
                      (if t? (list (tree-code first) first #f #f) (bool-cst #f))))))))
  (or (rule-a) (rule-b)
      (if (>= major 15) (or (rule-d) (rule-c)) (or (rule-c) (rule-d)))))

(define (comparison-rules st m valueize type code a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define (bin c x y) (list c x y #f))
  (define (bool-cst t?) (let ([k (build-int-cst st type (if t? 1 0))]) (list (tree-code k) k #f #f)))
  (define ta (and a (tree-type a)))
  (define (undef? t) (and t (integral-type-p st t) (not (type-unsigned?* st t))))
  (define (sgn c)
    (define x (integer-cst-value c))
    (cond [(zero? x) 0] [(type-unsigned?* st (tree-type c)) 1] [(< x 0) -1] [else 1]))
  (define-values (ac a1 a2) (defr a))
  (or
   ;; comparisons of MIN / MAX (match.pd 12.5:3252-3300, 15.2:4711-4762)
   (minmax-compare-rules st m valueize type code a b defr)
   ;; the constant's magnitude
   (and (icst? b) (memq code '(le_expr gt_expr)) (= (sgn b) -1)
        (bin (if (eq? code 'le_expr) 'lt_expr 'ge_expr) a (build-int-cst st (tree-type b) (add1 (integer-cst-value b)))))
   (and (icst? b) (memq code '(ge_expr lt_expr)) (= (sgn b) 1)
        (bin (if (eq? code 'ge_expr) 'gt_expr 'le_expr) a (build-int-cst st (tree-type b) (sub1 (integer-cst-value b)))))
   ;; X - Y eq/ne 0
   (and (memq code '(eq_expr ne_expr)) (icst? b) (integer-zerop b) (memq ac '(minus_expr pointer_diff_expr))
        (single-use? m a)
        (bin code (v a1) (v a2)))
   ;; X * C cmp 0
   (and (memq code '(lt_expr le_expr eq_expr ne_expr ge_expr gt_expr)) (icst? b) (integer-zerop b) (eq? ac 'mult_expr)
        (icst? (v a2))
        (let ([x0 (v a1)] [c (v a2)])
          (cond
            [(integer-zerop c) (bin code c b)]
            [(and (undef? (tree-type x0)) (single-use? m a))
             (bin (if (< (sgn c) 0) (swap-tree-comparison code) code) x0 b)]
            [else #f])))
   ;; ~X cmp C -> X scmp ~C
   (bit-not-compare-constant st m valueize code a b defr)
   ;; -A cmp -B, -A cmp CST
   (and (eq? ac 'negate_expr)
        (let* ([x0 (v a1)] [t0 (tree-type x0)])
          (and (or (scalar-float-type-p st t0)
                   (and (integral-type-p st t0)
                        (or (undef? t0)
                            (and (>= (gcc-major-version st) 14) (memq code '(eq_expr ne_expr))))))
               (let-values ([(bc b1 _b2) (defr b)])
                 (cond
                   [(eq? bc 'negate_expr) (bin (swap-tree-comparison code) x0 (v b1))]
                   [(icst? b)
                    (define x (integer-cst-value b))
                    (define prec (type-precision* st t0))
                    ;; const_unop (NEGATE_EXPR): TREE_OVERFLOW for the most negative signed value
                    (and (not (and (undef? t0) (= x (- (arithmetic-shift 1 (sub1 prec))))))
                         (bin (swap-tree-comparison code) x0 (build-int-cst st t0 (- x))))]
                   ;; const_unop (NEGATE_EXPR) of a REAL_CST
                   [(and (Tree? b) (eq? (tree-code b) 'real_cst) (real-cst-rv b) (rv->flonum (rv-neg (real-cst-rv b))))
                    => (lambda (fl) (bin (swap-tree-comparison code) x0 (build-real-cst t0 fl)))]
                   [else #f])))))
   ;; (cmp (convert X) (convert? Y)): sign-changed / widened comparison
   (widened-comparison st m valueize type code a b defr)
   ;; (X ^ Y) eq/ne 0
   (and (memq code '(eq_expr ne_expr)) (icst? b) (integer-zerop b) (eq? ac 'bit_xor_expr)
        (bin code (v a1) (v a2)))
   ;; (cmp (nop_convert? @0) integer_zerop) with tree_expr_nonzero_p (@0)
   ;; -> the constant (GCC >= 14; 12.5 and 13 have the form for an
   ;; ADDR_EXPR only)
;; GCC 12.5 / 13: (cmp (convert? addr@0) integer_zerop) with
   ;; tree_single_nonzero_warnv_p (@0)
   (and (< (gcc-major-version st) 14) (memq code '(eq_expr ne_expr)) (icst? b) (integer-zerop b)
        (let ([x (v a)])
          (or (and (Tree? x) (eq? (tree-code x) 'addr_expr) (tree-expr-nonzero? st x))
              (and (memq ac '(nop_expr convert_expr))
                   (let ([y (v a1)]) (and (Tree? y) (eq? (tree-code y) 'addr_expr) (tree-expr-nonzero? st y))))))
        (bool-cst (eq? code 'ne_expr)))
   (and (>= (gcc-major-version st) 14) (memq code '(eq_expr ne_expr)) (icst? b) (integer-zerop b)
        (or (tree-expr-nonzero? st (v a))
            (and (memq ac '(nop_expr convert_expr)) ta (nop-conversion-types? st ta (tree-type (v a1)))
                 (tree-expr-nonzero? st (v a1))))
        (bool-cst (eq? code 'ne_expr)))
   ;; PR70920 (12.5 and 15.2 alike): (cmp (convert @0) INTEGER_CST@1) for
   ;; cmp eq / ne, one of @0 and @1 a pointer (not to a function) and the
   ;; other integral, of the same precision -> (cmp @0 (convert @1))
   (and (memq code '(eq_expr ne_expr)) (icst? b) (memq ac '(nop_expr convert_expr))
        (let* ([x0 (v a1)] [t0 (tree-type x0)] [tb (tree-type b)])
          (define (ptr-not-fn? t) (and (pointer-type-p st t) (not (func-or-method-type-p st (type-type st t)))))
          (and (or (and (ptr-not-fn? t0) (integral-type-p st tb))
                   (and (integral-type-p st t0) (ptr-not-fn? tb)))
               (= (type-precision* st t0) (type-precision* st tb))
               (bin code x0 (fold-convert st t0 b)))))
   ;; comparisons with the type's extremes
   (extreme-compare st code a b bool-cst)
   ;; X +- C1 cmp C2
   (and (icst? b) (memq ac '(plus_expr minus_expr)) (icst? (v a2)) ta (integral-type-p st ta)
        (let* ([x0 (v a1)] [c1 (v a2)] [t0 (tree-type x0)]
               [raw ((if (eq? ac 'plus_expr) - +) (integer-cst-value b) (integer-cst-value c1))]
               [prec (type-precision* st t0)]
               ;; int_const_binop: TREE_OVERFLOW only for a signed type
               [ovf? (and (not (type-unsigned?* st t0))
                          (or (> raw (sub1 (arithmetic-shift 1 (sub1 prec)))) (< raw (- (arithmetic-shift 1 (sub1 prec))))))]
               [res (build-int-cst st (tree-type b) raw)])
          (cond
            [(memq code '(eq_expr ne_expr))
             (cond
               [(and ovf? (undef? t0)) (bool-cst (eq? code 'ne_expr))]
               [(single-use? m a) (bin code x0 res)]
               [else #f])]
            [(and (memq code '(lt_expr le_expr gt_expr ge_expr)) (undef? t0))
             (cond
               [ovf? (bool-cst (eq? (and (memq code '(le_expr lt_expr)) #t)
                                    (not (eq? (< (integer-cst-value c1) 0) (eq? ac 'minus_expr)))))]
               [(single-use? m a) (bin code x0 res)]
               [else #f])]
            [else #f])))))

;; match.pd "Comparisons with the highest or lowest possible integer of the
;; specified precision" (12.5:5675-5753, 15.2:7940-8020 alike for scalars):
;; (cmp (convert?@2 @0) INTEGER_CST@1), cmp lt / gt / le / ge, an integral or
;; pointer constant: C = max: gt false, ge ==, le true, lt !=; C = min: lt
;; false, le ==, ge true, gt !=; C = max - 1: gt == max, le != max;
;; C = min + 1: ge != min, lt == min.  Not ported: the unsigned
;; C = signed max case (a signed comparison with 0).  -> #f or a result
(define (extreme-compare st code a b bool-cst)
  (define t (and (icst? b) (tree-type b)))
  (and t (memq code '(lt_expr gt_expr le_expr ge_expr))
       (or (integral-type-p st t) (pointer-type-p st t))
       (let* ([prec (type-precision* st t)]
              [uns (or (type-unsigned?* st t) (pointer-type-p st t))]
              [mx (if uns (sub1 (arithmetic-shift 1 prec)) (sub1 (arithmetic-shift 1 (sub1 prec))))]
              [mn (if uns 0 (- (arithmetic-shift 1 (sub1 prec))))]
              [c (let ([x (integer-cst-value b)]) (if (and uns (< x 0)) (+ x (arithmetic-shift 1 prec)) x))]
              [bin* (lambda (c2 k) (list c2 a (build-int-cst st t k) #f))])
         (cond
           [(= c mx) (case code [(gt_expr) (bool-cst #f)] [(ge_expr) (bin* 'eq_expr c)] [(le_expr) (bool-cst #t)] [else (bin* 'ne_expr c)])]
           [(= c mn) (case code [(lt_expr) (bool-cst #f)] [(le_expr) (bin* 'eq_expr c)] [(ge_expr) (bool-cst #t)] [else (bin* 'ne_expr c)])]
           [(= c (sub1 mx)) (case code [(gt_expr) (bin* 'eq_expr mx)] [(le_expr) (bin* 'ne_expr mx)] [else #f])]
           [(= c (add1 mn)) (case code [(ge_expr) (bin* 'ne_expr mn)] [(lt_expr) (bin* 'eq_expr mn)] [else #f])]
           [else #f]))))

;; match.pd "Fold ~X op C as X op' ~C, where op' is the swapped comparison"
;; (12.5:4821-4828 (cmp (bit_not@2 @0) CONSTANT_CLASS_P@1) -> (scmp @0
;; (bit_not @1)); 15.2:7109-7117 (cmp (nop_convert? (bit_not@2 @0))
;; CONSTANT_CLASS_P@1) -> (scmp (convert:otype @0) (bit_not @1)), otype the
;; constant's type, the variant with the conversion first): @2 single-use,
;; @1 an INTEGER_CST.  -> #f or (list code op1 op2 op3)
(define (bit-not-compare-constant st m valueize code a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define (conv? c) (memq c '(nop_expr convert_expr)))
  (define-values (ac a1 _a2) (defr a))
  (and (memq code '(lt_expr le_expr eq_expr ne_expr ge_expr gt_expr)) (icst? b)
       (let ([otype (tree-type b)])
         (define (try at x2)                ; x2: the bit_not result @2
           (define-values (nc n1 _n2) (defr x2))
           (and (eq? nc 'bit_not_expr) (single-use? m x2)
                (let* ([x0 (v n1)]
                       [x0* (if (types-compatible-p st otype (tree-type x0)) x0
                                (build-operand st m valueize #t otype 'nop_expr x0 #f))]
                       [nb (fold-const-unop st 'bit_not_expr otype b)])
                  (and x0* nb (list (swap-tree-comparison code) x0* nb #f)))))
         (or (and (>= (gcc-major-version st) 15) (conv? ac) (ssa-name? (v a1))
                  (nop-conversion-types? st (tree-type a) (tree-type (v a1)))
                  (try a (v a1)))
             (try a a)))))

;; match.pd "From fold_sign_changed_comparison and fold_widened_comparison"
;; (12.5:5346-5407, 15.2:7596-7694), the integral branches:
;; (cmp (convert@0 @00) (convert?@1 @10)) for an integral @0 converted
;; single-use (aarch64 has no function-pointer canonicalization), the
;; variant with @1's conversion first:
;;  - same precision (a sign change), @10 a constant or @1 a conversion,
;;    the signedness equal or cmp eq / ne, @00 not a pointer (GCC 15: and
;;    @00 not a BOOLEAN_TYPE unless @10 is one): (cmp @00 @1') with @1' the
;;    constant fitted to @00's type (force_fit_type) or (convert @1);
;;  - @0 wider than @00: in @00's type when cmp is eq / ne or the
;;    signedness allows it, and @10 is of @00's type, no wider and of
;;    @00's signedness, or a constant fitting @00's type: (cmp @00 (convert
;;    @10)); a constant outside @00's range against lower_bound_in_type /
;;    upper_bound_in_type: the constant result.
;; Not ported: GCC 15's (double) float1 cmp (double) float2 branch.
(define (widened-comparison st m valueize type code a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define (conv? c) (memq c '(nop_expr convert_expr)))
  (define (prec t) (type-precision* st t))
  (define (uns? t) (and (type-unsigned?* st t) #t))
  (define (fits? n t)
    (define p (prec t))
    (if (uns? t) (<= 0 n (sub1 (arithmetic-shift 1 p))) (<= (- (arithmetic-shift 1 (sub1 p))) n (sub1 (arithmetic-shift 1 (sub1 p))))))
  (define (bool-cst t?) (let ([k (build-int-cst st type (if t? 1 0))]) (list (tree-code k) k #f #f)))
  (define (convert-to t x)
    (cond
      [(icst? x) (fold-const-unop st 'nop_expr t x)]
      [(types-compatible-p st t (tree-type x)) x]
      [else (build-operand st m valueize #t t 'nop_expr x #f)]))
  (define (as-value t n)                        ; an integer read in type T
    (define p (prec t)) (define w (bitwise-and n (sub1 (arithmetic-shift 1 p))))
    (if (and (not (uns? t)) (bitwise-bit-set? w (sub1 p))) (- w (arithmetic-shift 1 p)) w))
  ;; upper_bound_in_type / lower_bound_in_type (tree.cc, 12.5 and 15.2 alike)
  (define (upper-bound outer inner)
    (define op (prec outer)) (define ip (prec inner))
    (define p (case (+ (if (> op ip) 4 0) (if (uns? outer) 2 0) (if (uns? inner) 1 0))
                [(0 1) (sub1 op)] [(2 3) op] [(4) (sub1 ip)] [(5) ip] [(6) op] [(7) ip]))
    (as-value outer (sub1 (arithmetic-shift 1 p))))
  (define (lower-bound outer inner)
    (define op (prec outer)) (define ip (prec inner))
    (if (or (uns? outer) (and (> op ip) (uns? inner)))
        0
        (- (arithmetic-shift 1 (sub1 (min op ip))))))
  (define-values (ac a0 _a) (defr a))
  (define-values (bc b0 _b) (defr b))
  (and (memq code '(lt_expr le_expr eq_expr ne_expr ge_expr gt_expr))
       (conv? ac) (integral-type-p st (tree-type a)) (single-use? m a)
       (let* ([x00 (v a0)] [t00 (tree-type x00)] [t0 (tree-type a)] [b-cst? (icst? b)]
              [eqne? (memq code '(eq_expr ne_expr))])
         (for/or ([x10 (append (if (conv? bc) (list (v b0)) '()) (list b))])
           (define t10 (tree-type x10))
           (define b-converted? (not (eq? x10 b)))
           (cond
             [(and (= (prec t00) (prec t0))
                   (or (icst? x10) b-converted?)
                   (or (eq? (uns? t00) (uns? t0)) eqne?)
                   (not (pointer-type-p st t00))
                   (or (< (gcc-major-version st) 15)
                       (not (boolean-type-p st t00)) (boolean-type-p st t10)))
              (define y (if b-cst? (build-int-cst st t00 (integer-cst-value b)) (convert-to t00 b)))
              (and y (list code x00 y #f))]
             [(> (prec t0) (prec t00))
              (cond
                [(and (or eqne? (eq? (uns? t0) (uns? t00)) (and (not (uns? t0)) (uns? t00)))
                      (or (types-compatible-p st t10 t00)
                          (and (>= (prec t00) (prec t10)) (eq? (uns? t00) (uns? t10)))
                          (and b-cst? (integral-type-p st t00) (fits? (integer-cst-value b) t00))))
                 (define y (convert-to t00 x10))
                 (and y (list code x00 y #f))]
                [(and b-cst? (integral-type-p st t00) (not (fits? (integer-cst-value b) t00)))
                 (define c (integer-cst-value b))
                 (define above (< (upper-bound t10 t00) c))
                 (define below (< c (lower-bound t10 t00)))
                 (and (or above below)
                      (case code
                        [(eq_expr ne_expr) (bool-cst (eq? code 'ne_expr))]
                        [(lt_expr le_expr) (bool-cst above)]
                        [else (bool-cst (not above))]))]
                [else #f])]
             [else #f])))))

;; integer_minus_onep
(define (integer-minus-onep* st t)
  (define ty (tree-type t))
  (= (integer-cst-value t) (if (type-unsigned?* st ty) (sub1 (arithmetic-shift 1 (type-precision* st ty))) -1)))
;; tree_nop_conversion_p for integral / pointer types
(define (nop-conversion-types? st outer inner)
  (and (or (integral-type-p st outer) (pointer-type-p st outer))
       (or (integral-type-p st inner) (pointer-type-p st inner))
       (= (type-precision* st outer) (type-precision* st inner))))

;; match.pd "Contract negates" (12.5 and 15.2 alike, under !TYPE_SATURATING):
;; (plus:c @0 (convert? (negate @1))) -> (convert (minus (convert:t1 @0)
;; (convert:t1 @1))) and (minus @0 (convert? (negate @1))) -> the same
;; with plus, when the conversion to TYPE is a nop; t1 is TYPE unless
;; TYPE and @1's type differ in TYPE_OVERFLOW_WRAPS, then the wrapping
;; one.  Variants: the conversion kept before stripped, each operand
;; order before its swap
(define (contract-negate st m valueize type code a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define (def-op t codes) (let-values ([(dc d1 _d2) (defr t)]) (and (memq dc codes) (v d1))))
  (define (wraps? t) (and (integral-type-p st t) (type-unsigned?* st t)))
  (define rcode (if (eq? code 'plus_expr) 'minus_expr 'plus_expr))
  (define (to t1 x) (if (useless-type-conversion-p st t1 (tree-type x)) x (build-operand st m valueize #t t1 'nop_expr x #f)))
  (for*/or ([conv? (in-list '(#t #f))] [swap? (in-list (if (eq? code 'plus_expr) '(#f #t) '(#f)))])
    (define x (if swap? b a)) (define y (if swap? a b))
    (define y1 (if conv? (def-op y '(nop_expr convert_expr)) y))
    (define b1 (and y1 (def-op y1 '(negate_expr))))
    (and b1
         (or (useless-type-conversion-p st type (tree-type b1)) (nop-conversion-types? st type (tree-type b1)))
         (let* ([tb (tree-type b1)]
                [t1 (if (and (integral-type-p st type) (not (eq? (wraps? type) (wraps? tb)))) (if (wraps? type) type tb) type)]
                [cx (to t1 x)] [cy (and cx (to t1 b1))])
           ;; the inner operation is a nested result (a new statement
           ;; when one may be built); the outer conversion is useless when
           ;; t1 is TYPE, leaving its value
           (define in (and cy (build-operand st m valueize #t t1 rcode cx cy)))
           (and in
                (if (useless-type-conversion-p st type t1)
                    (list (tree-code in) in #f #f)
                    (list 'nop_expr in #f #f)))))))

;; match.pd "(-A) * (-B) -> A * B" (12.5 and 15.2 alike):
;; (mult:c (convert1? (negate @0)) (convert2? negate_expr_p@1)) with nop
;; conversions to TYPE -> (mult (convert @0) (convert (negate @1))).
;; negate_expr_p of a GIMPLE operand: an INTEGER_CST that negates
;; without overflow, an SSA name defined by a NEGATE_EXPR, or by a
;; MINUS_EXPR in a wrapping integral type.  The variants come in
;; genmatch's order: each optional conversion kept before it is
;; stripped, each operand order before its swap
(define (negate-negate-mult st m valueize type a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define (def-op t codes) (let-values ([(dc d1 _d2) (defr t)]) (and (memq dc codes) (v d1))))
  (define (negatable? t)
    (or (and (icst? t) (negate-expr-p st t))
        (and (ssa-name? t)
             (let-values ([(dc _1 _2) (defr t)])
               (or (eq? dc 'negate_expr)
                   (and (eq? dc 'minus_expr) (integral-type-p st (tree-type t)) (type-unsigned?* st (tree-type t))))))))
  (define (to-type x) (if (useless-type-conversion-p st type (tree-type x)) x (build-operand st m valueize #t type 'nop_expr x #f)))
  (for*/or ([c1? (in-list '(#t #f))] [c2? (in-list '(#t #f))] [swap? (in-list '(#f #t))])
    (define x (if swap? b a)) (define y (if swap? a b))
    (define x1 (if c1? (def-op x '(nop_expr convert_expr)) x))
    (define a0 (and x1 (def-op x1 '(negate_expr))))
    (define b1 (if c2? (def-op y '(nop_expr convert_expr)) y))
    (and a0 b1 (negatable? b1)
         (nop-conversion-types? st type (tree-type a0)) (nop-conversion-types? st type (tree-type b1))
         (let* ([n (build-operand st m valueize #t (tree-type b1) 'negate_expr b1 #f)]
                [cb (and n (to-type n))]
                [ca (to-type a0)])
           (and ca cb (list 'mult_expr ca cb #f))))))

;; match.pd "Reassociate (X * CST) * Y to (X * Y) * CST" (12.5 and 15.2
;; alike): (mult:c (mult:s@3 @0 INTEGER_CST@1) @2), @2 not a constant,
;; @3 single-use, CST neither 0 nor -1 -> (mult (mult @0 @2) @1)
(define (reassoc-mult-cst st m valueize type a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (for/or ([pr (in-list (list (cons a b) (cons b a)))])
    (define x (car pr)) (define y (cdr pr))
    (define-values (dc d1 d2) (defr x))
    (and (eq? dc 'mult_expr)
         (let ([x0 (v d1)] [c (v d2)])
           (and (icst? c) (not (icst? y)) (single-use? m x)
                (not (integer-zerop c)) (not (integer-minus-onep* st c))
                (let ([in (build-operand st m valueize #t (tree-type x0) 'mult_expr x0 y)])
                  (and in (list 'mult_expr in c #f))))))))

;; match.pd's second narrowing case (12.5 and 15.2 alike):
;; (bit_and (op:s (convert@2 @0) (convert@3 @1)) INTEGER_CST@4) for op
;; plus / minus, the inner conversions widening, @0 and @1 of one type
;; and the mask fitting @0's type -> (convert (bit_and (op @0 @1)
;; (convert @4))) in @0's type when it wraps, else in unsigned_type_for
;; it with @0 and @1 converted.  The nested results are built only when
;; the operation (A) is single-use (:s), otherwise only found through
;; lookup-hook
(define (narrow-bit-and st m valueize type op a p1 p2 c4 defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define (mode-prec? t) (and (memv (type-precision* st t) '(8 16 32 64 128)) #t))
  (define-values (k1 x0 _1) (defr p1))
  (define-values (k2 x1 _2) (defr p2))
  (and (memq k1 '(nop_expr convert_expr)) (memq k2 '(nop_expr convert_expr))
       (let* ([x0 (v x0)] [x1 (v x1)] [t0 (tree-type x0)] [t1 (tree-type x1)]
              [p0 (and t0 (integral-type-p st t0) (type-precision* st t0))]
              [prec (type-precision* st type)])
         (and p0
              (integral-type-p st (tree-type p1))
              (mode-prec? t0) (mode-prec? t1) (mode-prec? type)
              (> (type-precision* st (tree-type p1)) p0)
              (types-compatible-p st t0 t1)
              (<= (tree-int-cst-min-precision st c4 (type-unsigned?* st t0)) p0)
              (zero? (bitwise-and (to-pattern (integer-cst-value c4) prec)
                                  (- (arithmetic-shift 1 prec) (arithmetic-shift 1 p0))))
              (let*-values ([(build?) (single-use? m a)]
                            [(nt st1) (if (type-unsigned?* st t0) (values t0 st) (unsigned-type-for st t0))])
                ;; a synthesized unsigned type cannot be registered here
                (and (eq? st1 st)
                     (let* ([y0 (if (eq? nt t0) x0 (build-operand st m valueize build? nt 'nop_expr x0 #f))]
                            [y1 (and y0 (if (eq? nt t0) x1 (build-operand st m valueize build? nt 'nop_expr x1 #f)))]
                            [in (and y1 (build-operand st m valueize build? nt op y0 y1))]
                            [mask (fold-const-unop st 'nop_expr nt c4)]
                            [and* (and in mask (build-operand st m valueize build? nt 'bit_and_expr in mask))])
                       (and and* (list 'nop_expr and* #f #f)))))))))

;; tree_int_cst_min_precision (C, UNSIGNED? ? UNSIGNED : SIGNED): the bits
;; for C's value (negative values through their complement)
(define (tree-int-cst-min-precision st c unsigned?)
  (define x (integer-cst-value c))
  (define y (if (< x 0) (bitwise-not x) x))
  (if (zero? y) 1 (+ (integer-length y) (if unsigned? 0 1))))

;; match.pd "(negate (mult:c@0 @1 negate_expr_p@2))" (signed TYPE,
;; single_use (@0)) -> (mult @1 (negate @2)); the negate_expr_p
;; predicate on a GIMPLE operand: an INTEGER_CST that negates without
;; overflow, or an SSA name defined by a NEGATE_EXPR (its MINUS_EXPR
;; branch needs a wrapping type)
(define (negate-mult st m valueize a x y defr)
  (define (v t) (if (ssa-name? t) (valueize t) t))
  (define (negatable? t)
    (or (and (icst? t) (negate-expr-p st t))
        (and (ssa-name? t) (let-values ([(dc d1 d2) (defr t)]) (eq? dc 'negate_expr)))))
  (and (single-use? m a)
       (for/or ([vs (in-list (list (list (v x) (v y)) (list (v y) (v x))))])
         (define c1 (car vs)) (define c2 (cadr vs))
         (and (negatable? c2)
              (let ([n (build-operand st m valueize #t (tree-type c2) 'negate_expr c2 #f)])
                (and n (list 'mult_expr c1 n #f)))))))

;; (plus (mult:cs integer_nonzerop@0 @1) INTEGER_CST@2), C = -@2 a
;; multiple of @0 in TYPE_SIGN: (mult (plus @1 @2/@0) @0)
(define (factor-mult-plus-cst st m valueize type a b defr)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define-values (dc d1 d2) (defr a))
  (define prec (type-precision* st type))
  (define (signed x) (let ([p (to-pattern x prec)]) (if (bitwise-bit-set? p (sub1 prec)) (- p (arithmetic-shift 1 prec)) p)))
  (define uns? (type-unsigned?* st type))
  (define c2 (signed (integer-cst-value b)))
  (and (eq? dc 'mult_expr)
       (eq? (type-code st type) 'integer_type)
       (negative? c2)
       (not (= c2 (- (arithmetic-shift 1 (sub1 prec)))))
       (let ([x0 (v d1)] [x1 (v d2)])
         (for/or ([vs (in-list (list (list x0 x1) (list x1 x0)))])
           (define c0 (car vs)) (define c1 (cadr vs))
           (and (icst? c0) (not (zero? (integer-cst-value c0)))
                (let* ([c0s (signed (integer-cst-value c0))]
                       [c0d (if uns? (to-pattern c0s prec) c0s)])
                  (and (zero? (remainder (- c2) c0d))
                       (let* ([q (quotient c2 c0s)]
                              [div (build-int-cst st type (if uns? (to-pattern q prec) q))]
                              ;; :s -> lseq = NULL unless the multiplication is single-use
                              [in (build-operand st m valueize (single-use? m a) (tree-type c1) 'plus_expr c1 div)])
                         (and in (list 'mult_expr in c0 #f))))))))))

;; match.pd "Handle cases of two conversions in a row" for integral and
;; pointer types: FINAL <- INTER <- INSIDE
(define (two-conversions-foldable? st final inter inside)
  (define (int? t) (integral-type-p st t)) (define (ptr? t) (pointer-type-p st t))
  (define (prec t) (or (type-attr st t 'precision #f) 64))
  (define (uns? t) (or (ptr? t) (and (type-attr st t 'unsigned #f) #t)))
  (define inside-int (int? inside)) (define inside-ptr (ptr? inside))
  (define inter-int (int? inter)) (define inter-ptr (ptr? inter))
  (define final-int (int? final)) (define final-ptr (ptr? final))
  (define inside-prec (prec inside)) (define inter-prec (prec inter)) (define final-prec (prec final))
  (define inside-uns (uns? inside)) (define inter-uns (uns? inter)) (define final-uns (uns? final))
  (and (or inside-int inside-ptr) (or inter-int inter-ptr) (or final-int final-ptr)
       (or
        ;; converting to its own type through one at least as wide
        (and (useless-type-conversion-p st final inside) (or inter-int inter-ptr) final-int (>= inter-prec final-prec))
        ;; the middle conversion widens without changing the signedness
        (and inter-int inside-int final-int (>= inter-prec inside-prec) (eq? inter-uns inside-uns))
        ;; sign-extension of a zero-extension, or no precision change at the
        ;; end; GCC >= 14 also a truncation of a sign-extension
        (and inside-int inter-int final-int
             (or (and (< inside-prec inter-prec) (< inter-prec final-prec) inside-uns (not inter-uns))
                 (= final-prec inter-prec)
                 (and (>= (gcc-major-version st) 14)
                      (< inside-prec inter-prec) (> inter-prec final-prec) (not inside-uns) inter-uns)))
        ;; two conversions in a row are not needed unless ...
        (and (or (>= inter-prec inside-prec) (>= inter-prec final-prec))
             (not (and inside-int inter-int (not (eq? inter-uns inside-uns)) (< inter-prec final-prec)))
             (eq? (and inter-uns (> inter-prec inside-prec)) (and final-uns (> final-prec inter-prec)))
             (not (and inside-ptr (not (= inter-prec final-prec))))
             (not (and final-ptr (not (= inside-prec inter-prec)))))
        ;; GCC >= 14: (outer:M)(inter:N) a:O with M <= O and N >= O
        (and (>= (gcc-major-version st) 14) inside-int inter-int final-int
             (<= final-prec inside-prec) (>= inter-prec inside-prec)))))

;; match.pd "(A +- CST1) +- CST2 -> A + CST3": (outer (nop_convert?
;; (inner @0 @1)) @2) with constants @1 @2 and @0 not constant.  An
;; outer type that wraps gives (outer (view_convert @0) (inner! @2
;; (view_convert @1))) -- the view_convert is built as a statement
;; (materialize) unless it is useless; equal non-wrapping types fold the
;; constants when that does not overflow.  A step result or #f.
;; match.pd "((T)(A)) + CST -> (T)(A + CST)": (plus (convert:s SSA_NAME@0)
;; INTEGER_CST@1) with INTEGER_TYPEs, the outer one wider, @1 fitting
;; @0's type, and @0's global range (get_global_range_query: the stored
;; range info) not overflowing when @1 is added at either bound.  GCC 12
;; asks for a VR_RANGE (one range, not an anti-range), GCC 15 for any
;; range that is neither varying nor undefined (its bounds).  The inner
;; sum is a nested result
(define (convert-plus-cst st m valueize type a b defr)
  (define-values (ac a1 _a2) (defr a))
  (define x (and (memq ac '(nop_expr convert_expr)) a1 (if (ssa-name? a1) (valueize a1) a1)))
  (define it (and x (ssa-name? x) (tree-type x)))
  (and it (single-use? m a)
       (eq? (type-code st it) 'integer_type) (eq? (type-code st type) 'integer_type)
       (> (type-precision* st type) (type-precision* st it))
       (let* ([t (tinfo st it)]
              [k (integer-cst-value b)]
              [fits? (<= (ti-min t) k (ti-max t))]
              [r (and fits? (GS-fndecl st) (gimple-range-global st (GS-fndecl st) x))]
              [ok-range? (and r (not (ir-varying? r)) (not (ir-undefined? r))
                              (or (>= (gcc-major-version st) 13) (= 1 (ir-num-pairs r))))])
         (and ok-range?
              (<= (ti-min t) (+ (ir-lower r) k) (ti-max t))
              (<= (ti-min t) (+ (ir-upper r) k) (ti-max t))
              (let ([in (build-operand st m valueize #t it 'plus_expr x (build-int-cst st it k))])
                (and in (list 'nop_expr in #f #f)))))))

(define (assoc-constants st type outer a b defr)
  (define-values (ac a1 a2) (defr a))
  ;; nop_convert?: a conversion between types of the same precision
  (define-values (ic i0 i1)
    (cond
      [(memq ac '(plus_expr minus_expr)) (values ac a1 a2)]
      [(and (memq ac '(nop_expr convert_expr))
            (or (integral-type-p st (tree-type a1)) (pointer-type-p st (tree-type a1)))
            (= (type-precision* st type) (type-precision* st (tree-type a1))))
       (define-values (bc b1 b2) (defr a1))
       (if (memq bc '(plus_expr minus_expr)) (values bc b1 b2) (values #f #f #f))]
      [else (values #f #f #f)]))
  (define (wraps? t) (or (not (integral-type-p st t)) (type-unsigned?* st t)))
  (define neg-ic (and ic (if (eq? ic 'plus_expr) 'minus_expr 'plus_expr)))
  (cond
    [(not (and ic (icst? i1) (not (constant-class-p st i0)))) #f]
    [(wraps? type)
     ;; inner! / neg_inner!: C2 op (T) C1 must fold to a constant
     (define c1 (fold-const-unop st 'nop_expr type i1))
     (define c3 (and c1 (fold-const-binop st (if (eq? outer 'plus_expr) ic neg-ic) type b c1)))
     (define x (and c3 (view-convert-operand st type i0)))
     (and x (list outer x c3 #f))]
    [(and (not (wraps? (tree-type i0))) (equal? (type-main-variant st type) (type-main-variant st (tree-type i0))))
     (define v (+ (integer-cst-value i1) (if (eq? outer ic) (integer-cst-value b) (- (integer-cst-value b)))))
     (define prec (type-precision* st type))
     (define lo (- (arithmetic-shift 1 (sub1 prec)))) (define hi (sub1 (arithmetic-shift 1 (sub1 prec))))
     (cond
       [(<= lo v hi) (list ic i0 (build-int-cst st type v) #f)]
       [(= v (+ hi 1)) (list neg-ic i0 (build-int-cst st type lo) #f)]
       [else #f])]
    [else #f]))

;; (view_convert:TYPE X) as an operand: X when the conversion is useless,
;; else (convert X) (integral / pointer, same precision) as a new
;; statement; #f when no statement can be made
(define (view-convert-operand st type x)
  (cond
    [(useless-type-conversion-p st type (tree-type x)) x]
    [(and (or (integral-type-p st type) (pointer-type-p st type))
          (or (integral-type-p st (tree-type x)) (pointer-type-p st (tree-type x)))
          (= (type-precision* st type) (type-precision* st (tree-type x)))
          (materialize-hook))
     ((materialize-hook) 'nop_expr type x)]
    [else #f]))

;; canonical operand order for a binary rhs: (values code a b changed?)
(define (canonicalize-binary st code a b)
  (cond
    [(and (or (comparison-code? st code) (commutative-code? code)) (tree-swap-operands-p st a b))
     (values (swap-tree-comparison code) b a #t)]
    [else (values code a b #f)]))

;; gimple_simplify + gimple_resimplify on an assignment rhs:
;; #f or (list code op1 op2 op3), operands valueized
(define (simplify-assign-rhs st m valueize type code a b c)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (let loop ([code code] [a (v a)] [b (v b)] [c (v c)] [n 0] [changed #f])
    (define-values (code1 a1 b1 swapped?)
      (if (eq? (gimple-rhs-class st code) 'binary) (canonicalize-binary st code a b) (values code a b #f)))
    ;; gimple_simplify: the statement's operands take the top-level
    ;; valueization, the operands of followed definitions the SSA-edge one
    ;; (def-operand-valueize, e.g. CCP's valueize_op_1)
    (define r (and (< n 4) (simplify-step st m (or (def-operand-valueize) valueize) type code1 a1 b1 c)))
    (cond
      [(and r (eq? (car r) 'cfn)) r]
      [r (loop (car r) (v (cadr r)) (v (caddr r)) (v (cadddr r)) (add1 n) #t)]
      [(or changed swapped?) (list code1 a1 b1 c)]
      [else #f])))

;; GIMPLE_COND: #f or (list code lhs rhs) (a constant result is (list code 1 0) style INTEGER_CST compare)
(define (simplify-cond st m valueize code a b)
  (define (v x) (if (ssa-name? x) (valueize x) x))
  (define bool (boolean-type st))
  (let loop ([code code] [a (v a)] [b (v b)] [n 0] [changed #f])
    (define-values (code1 a1 b1 swapped?) (canonicalize-binary st code a b))
    (define r (and (< n 4) (simplify-step st m (or (def-operand-valueize) valueize) bool code1 a1 b1 #f)))
    (cond
      [(and r (eq? (gimple-rhs-class st (car r)) 'single))
       ;; a value: constant -> code (val != 0); an SSA bool -> (val != 0)
       (define x (cadr r))
       (cond
         [(icst? x) (list 'ne_expr x (build-int-cst st (tree-type x) 0))]
         [else (list 'ne_expr x (build-int-cst st (tree-type x) 0))])]
      [r (loop (car r) (v (cadr r)) (v (caddr r)) (add1 n) #t)]
      [(or changed swapped?) (list code1 a1 b1)]
      [else #f])))

;; match.pd: two comparisons of the same X combined by BIT_AND_EXPR /
;; BIT_IOR_EXPR (12.5 2398-2530, 15.2 3612-3860):
;;   (X ==/!= C1) & (X cmp2 C2), (X ==/!= C1) | (X cmp2 C2) (bit_and:c /
;;   bit_ior:c): a known value or one of the two comparisons, by
;;   C1 cmp2 C2;
;;   (X cmp1 C1) & (X cmp2 C2), (X cmp1 C1) | (X cmp2 C2) for cmp in
;;   < <= > >=: the more restrictive comparison, X == C / X != C for a
;;   singleton, false / true for disjoint ranges.
;; 12.5: INTEGER_CST C1 and C2.  15.2: also bitwise equal C1 / C2 of an
;; integral or pointer type (cmp = 0), comparisons matched commuted
;; (code1:c / code2:c), a conversion of X in the second ==/!= group
;; operand (convert?@c0), and C1 converted to C2's type
;; (allbits / one_before / one_after cases).  -> result or #f
(define (combine-comparisons-rule st valueize type code a b defr)
  (define v15? (>= (gcc-major-version st) 15))
  ;; the operands of a followed definition: do_valueize with the
  ;; simplifier's SSA-edge valueization (def-operand-valueize when the
  ;; caller has one)
  (define (v x) (if (ssa-name? x) (or ((or (def-operand-valueize) valueize) x) x) x))
  (define (cmp-of t)
    (define-values (c x y) (defr t))
    (and c (memq c '(eq_expr ne_expr lt_expr le_expr gt_expr ge_expr)) (list c (v x) (v y))))
  ;; the comparison and its commuted form (code:c)
  (define (forms t commute?)
    (define c (cmp-of t))
    (cond
      [(not c) '()]
      [commute? (list c (list (swap-tree-comparison (car c)) (caddr c) (cadr c)))]
      [else (list c)]))
  (define (consts-ok? c1 c2)
    (or (and (icst? c1) (icst? c2))
        (and v15? (let ([ty (tree-type c1)]) (or (integral-type-p st ty) (pointer-type-p st ty)))
             (same-operand? c1 c2))))
  (define (true-node) (list 'integer_cst (build-int-cst st type 1) #f #f))
  (define (false-node) (list 'integer_cst (build-int-cst st type 0) #f #f))
  (define (val x) (list (tree-code x) x #f #f))
  ;; X and the conversion-stripped operand of the second comparison
  (define (strip-convert t)
    (define-values (c x _y) (if (ssa-name? t) (defr t) (values #f #f #f)))
    (if (and v15? c (memq c '(nop_expr convert_expr))) (v x) t))
  (define (eqne-group a b)
    (for*/or ([f1 (in-list (forms a v15?))] [f2 (in-list (forms b v15?))])
      (define code1 (car f1)) (define x0 (cadr f1)) (define c1 (caddr f1))
      (define code2 (car f2)) (define c0 (cadr f2)) (define c2 (caddr f2))
      (and (memq code1 '(eq_expr ne_expr))
           (or (same-operand? c0 x0) (same-operand? (strip-convert c0) x0))
           (consts-ok? c1 c2)
           (let ()
             (define consts? (and (icst? c1) (icst? c2)))
             (define ty2 (and consts? (tree-type c2)))
             (define prec2 (and ty2 (type-precision* st ty2)))
             (define (wrap2 n)
               (define p (bitwise-and n (sub1 (arithmetic-shift 1 prec2))))
               (if (and (not (type-unsigned?* st ty2)) (bitwise-bit-set? p (sub1 prec2))) (- p (arithmetic-shift 1 prec2)) p))
             (define t1 (and consts? (if v15? (wrap2 (integer-cst-value c1)) (integer-cst-value c1))))
             (define t2 (and consts? (integer-cst-value c2)))
             (define cmp (if consts? (cond [(< t1 t2) -1] [(> t1 t2) 1] [else 0]) 0))
             (define allbits (or (not v15?) (not consts?) (<= (type-precision* st (tree-type c1)) prec2)))
             (define one-before (and consts? (< cmp 0) (= t1 (wrap2 (- t2 1)))))
             (define one-after (and consts? (> cmp 0) (= t1 (wrap2 (+ t2 1)))))
             (define value
               (case code2
                 [(eq_expr) (= cmp 0)] [(ne_expr) (not (= cmp 0))] [(lt_expr) (< cmp 0)]
                 [(gt_expr) (> cmp 0)] [(le_expr) (<= cmp 0)] [(ge_expr) (>= cmp 0)] [else #f]))
             (define eq1? (eq? code1 'eq_expr))
             (define (conv1) (fold-convert st (tree-type c0) c1))
             (cond
               [(eq? code 'bit_and_expr)
                (cond
                  [(and eq1? value) (val a)]
                  [(and eq1? (not value)) (false-node)]
                  [(and (not eq1?) (not value) allbits) (val b)]
                  [(not v15?) #f]
                  [(and (not eq1?) (eq? code2 'ge_expr) (= cmp 0) allbits) (list 'gt_expr c0 (conv1) #f)]
                  [(and (not eq1?) (eq? code2 'le_expr) (= cmp 0) allbits) (list 'lt_expr c0 (conv1) #f)]
                  [(and (not eq1?) (eq? code2 'gt_expr) one-after allbits) (list 'gt_expr c0 (conv1) #f)]
                  [(and (not eq1?) (eq? code2 'lt_expr) one-before allbits) (list 'lt_expr c0 (conv1) #f)]
                  [else #f])]
               [else
                (cond
                  [(and eq1? value) (val b)]
                  [(and (not eq1?) value allbits) (true-node)]
                  [(and (not eq1?) (not value) allbits) (val a)]
                  [(not v15?) #f]
                  [(and eq1? (eq? code2 'gt_expr) (= cmp 0) allbits) (list 'ge_expr c0 c2 #f)]
                  [(and eq1? (eq? code2 'lt_expr) (= cmp 0) allbits) (list 'le_expr c0 c2 #f)]
                  [(and eq1? (eq? code2 'ge_expr) one-before allbits) (list 'ge_expr c0 (conv1) #f)]
                  [(and eq1? (eq? code2 'le_expr) one-after allbits) (list 'le_expr c0 (conv1) #f)]
                  [else #f])])))))
  (define (order-group)
    ;; bit_and with code1:c / code2:c; bit_ior without
    (define commute? (eq? code 'bit_and_expr))
    (for*/or ([f1 (in-list (forms a commute?))] [f2 (in-list (forms b commute?))])
      (define code1 (car f1)) (define code2 (car f2))
      (define x1 (cadr f1)) (define x2 (cadr f2)) (define c1 (caddr f1)) (define c2 (caddr f2))
      (and (memq code1 '(lt_expr le_expr gt_expr ge_expr)) (memq code2 '(lt_expr le_expr gt_expr ge_expr))
           (same-operand? x1 x2)
           (if v15?
               (or (and (icst? c1) (icst? c2))
                   (and (let ([ty (tree-type c1)]) (or (integral-type-p st ty) (pointer-type-p st ty))) (same-operand? c1 c2)))
               (and (icst? c1) (icst? c2)))
           (let ()
             (define cmp (if (and (icst? c1) (icst? c2))
                             (let ([p (integer-cst-value c1)] [q (integer-cst-value c2)]) (cond [(< p q) -1] [(> p q) 1] [else 0]))
                             0))
             (define less1 (memq code1 '(lt_expr le_expr))) (define less2 (memq code2 '(lt_expr le_expr)))
             (define and? (eq? code 'bit_and_expr))
             (cond
               [(and less1 less2)
                (if (or (< cmp 0) (and (= cmp 0) (eq? code1 'lt_expr))) (val (if and? a b)) (val (if and? b a)))]
               [(and (not less1) (not less2))
                (if (or (> cmp 0) (and (= cmp 0) (eq? code1 'gt_expr))) (val (if and? a b)) (val (if and? b a)))]
               [and?
                (cond
                  [(and (= cmp 0) (or (and (eq? code1 'le_expr) (eq? code2 'ge_expr)) (and (eq? code1 'ge_expr) (eq? code2 'le_expr))))
                   (list 'eq_expr x1 c1 #f)]
                  [(and (<= cmp 0) less1 (not less2)) (false-node)]
                  [(and (>= cmp 0) (not less1) less2) (false-node)]
                  [else #f])]
               [else
                (cond
                  [(and (= cmp 0) (or (and (eq? code1 'lt_expr) (eq? code2 'gt_expr)) (and (eq? code1 'gt_expr) (eq? code2 'lt_expr))))
                   (list 'ne_expr x1 c2 #f)]
                  [(and (>= cmp 0) less1 (not less2)) (true-node)]
                  [(and (<= cmp 0) (not less1) less2) (true-node)]
                  [else #f])])))))
  (or (eqne-group a b) (eqne-group b a) (order-group)))

;; ------------------------------------------------------------
;; fold_stmt_1 (not in place)
;; ------------------------------------------------------------

(define (fold-stmt st m id valueize)
  (parameterize ([materialize-hook (and (simplify-state-box) (lambda (code type x [y #f]) (materialize! m id code type x y)))]
                 [materialize-call-hook (and (simplify-state-box) (lambda (cfn type args) (materialize-call! m id cfn type args)))])
    (fold-stmt* st m id valueize)))

;; lower_stmt's fold_stmt of a built-in call (gimple-low.cc, both
;; versions): gimple_simplify without following SSA edges
;; (no_follow_ssa_edges); a nested result operand becomes a new nameless
;; temporary (create_tmp_reg) assigned before the call.
;; -> (values stmts st new-decls) or (values #f st '())
(define (simplify-builtin-call-lower st g [def-of #f])
  (define b (box st))
  (define pre '()) (define decls '())
  (define r
    (parameterize ([simplify-state-box b]
                   [follow-ssa-edges? #f]
                   ;; SSA_NAME_DEF_STMT of the temporaries gimplified into SSA
                   [ssa-def-stmt-oracle (or def-of (ssa-def-stmt-oracle))]
                   [materialize-hook
                    (lambda (code type x [y #f])
                      (define-values (tmp st1) (create-tmp-var-raw (unbox b) type #f))
                      (set-box! b st1)
                      (set! decls (cons tmp decls))
                      (set! pre (cons (gassign (gcall-loc g) (hasheq) tmp code x y #f) pre))
                      tmp)]
                   [materialize-call-hook #f])
      (simplify-builtin-call (unbox b) (lambda (t) #f) values g #:lower? #t)))
  (if r
      (values (append (reverse pre) (list r)) (unbox b) (reverse decls))
      (values #f st '())))

;; simplify-builtin-call of call statement ID with a sequence (fold_stmt
;; not in place): inner operations of the result become new statements
;; before ID
(define (simplify-builtin-call-at st m id valueize g)
  (parameterize ([materialize-hook (and (simplify-state-box) (lambda (code type x [y #f]) (materialize! m id code type x y)))]
                 [materialize-call-hook (and (simplify-state-box) (lambda (cfn type args) (materialize-call! m id cfn type args)))])
    (simplify-builtin-call st m valueize g)))

;; gimple_simplify of the condition (CODE A B) of statement ID with a
;; sequence, taken as replace_stmt_with_simplification does for a
;; GIMPLE_COND (12.5 and 15.2 alike): a comparison becomes the condition,
;; an SSA name X becomes X != 0, a constant the canonical true / false, any
;; other result a new statement R before ID and R != 0.
;; -> #f, (list 'cond code a b) or (list 'const true?)
(define (simplify-cond-at st m id valueize code a b)
  (parameterize ([materialize-hook (and (simplify-state-box) (lambda (code type x [y #f]) (materialize! m id code type x y)))]
                 [materialize-call-hook (and (simplify-state-box) (lambda (cfn type args) (materialize-call! m id cfn type args)))])
    (define bool (boolean-type st))
    (define r (simplify-assign-rhs st m valueize bool code a b #f))
    (cond
      [(not r) #f]
      [(comparison-code? st (car r)) (list 'cond (car r) (cadr r) (caddr r))]
      [(eq? (gimple-rhs-class st (car r)) 'single)
       (define x (cadr r))
       (cond
         [(icst? x) (list 'const (not (integer-zerop x)))]
         [(ssa-name? x) (list 'cond 'ne_expr x (build-zero-cst st (tree-type x)))]
         [else #f])]
      [(materialize-hook)
       (define n ((materialize-hook) (car r) bool (cadr r) (caddr r)))
       (list 'cond 'ne_expr n (build-zero-cst st bool))]
      [else #f])))

;; gimple_simplify of statement ID's right-hand side with a sequence
;; (fold_stmt_1 not in place): nested results become statements before
;; ID when simplify-state-box holds the GIMPLE state
(define (simplify-assign-rhs-at st m id valueize type code a b c)
  (parameterize ([materialize-hook (and (simplify-state-box) (lambda (code type x [y #f]) (materialize! m id code type x y)))]
                 [materialize-call-hook (and (simplify-state-box) (lambda (cfn type args) (materialize-call! m id cfn type args)))])
    (simplify-assign-rhs st m valueize type code a b c)))

;; a nested call result: a new SSA name defined by the call before
;; statement ID, or #f when the call cannot be built
(define (materialize-call! m id cfn type args)
  (define b (simplify-state-box))
  (define-values (name st1) (make-ssa-name (unbox b) type))
  (define-values (c st2) (build-cfn-call st1 cfn name args (stmt-loc (mfn-stmt m id))))
  (cond
    [c (set-box! b st2) (mfn-insert-before! m id c) name]
    [else #f]))

;; gimple_build + maybe_push_res_to_seq: a new SSA name for CODE (X [Y])
;; in TYPE, defined right before statement ID
(define (materialize! m id code type x [y #f])
  (define b (simplify-state-box))
  (define-values (name st1) (make-ssa-name (unbox b) type))
  (set-box! b st1)
  (mfn-insert-before! m id (gassign #f (hasheq) name code x y #f))
  name)

;; gimple_simplify of the GIMPLE_SINGLE_RHS BIT_FIELD_REF <OBJ, SIZE, POS>
;; of TYPE (gimple_extract_op: a ternary operation on the valueized
;; object), match.pd's canonicalizations of BIT_FIELD_REFs in file order
;; (12.5 / 15.2):
;;   BIT_FIELD_REF <(BIT_FIELD_REF X S1 P1), S, P> -> BIT_FIELD_REF <X, S, P1 + P>;
;;   BIT_FIELD_REF <(VIEW_CONVERT_EXPR X), S, P> -> BIT_FIELD_REF <X, S, P>
;;     (GCC 15: X not integral, or of its mode's precision);
;;   BIT_FIELD_REF <X, TYPE_SIZE (X), 0> -> VIEW_CONVERT_EXPR <X>;
;;   an integral register X read in full precision at 0, or (once vectors
;;   are lowered, PROP_gimple_lvec; little-endian) a byte-multiple low part
;;   at 0 -> (TYPE) X.
;; The definitions are looked through as follow-ssa-edges? allows; the
;; complex-part case is not ported.  -> #f or (list code a b c)
(define (simplify-bit-field-ref st m valueize type op0 size pos)
  (define (v t) (if (ssa-name? t) (or (valueize t) t) t))
  (define x (v op0))
  (define xty (and (Tree? x) (tree-type x)))
  (define (def-of t)
    (define g (and (ssa-name? t) (follow-def? m t) (if (procedure? m) (m t) (mfn-def-stmt m t))))
    (and g (gassign? g) (gimple-assign-single-rhs g)))
  (define (gimple-assign-single-rhs g) (and (eq? (gimple-rhs-class st (gassign-code g)) 'single) (gassign-rhs1 g)))
  (define (as-value t) (list (tree-code t) t #f #f))
  (define (conv code t)
    (cond
      [(useless-type-conversion-p st type (tree-type t)) (as-value t)]
      [(eq? code 'view_convert_expr) (as-value (build1 st 'view_convert_expr type t))]
      [else (list 'nop_expr t #f #f)]))
  (define (bfr obj s p) (as-value (build3 st 'bit_field_ref type obj s p)))
  (define d (def-of x))
  (define (prec t) (type-attr st t 'precision #f))
  (cond
    [(not xty) #f]
    ;; gimple_resimplify3's constant folding: fold_ternary BIT_FIELD_REF
    ;; of a constant through native_encode_expr / native_interpret_expr
    ;; (little-endian), here for an INTEGER_CST read as an integral type:
    ;; byte-aligned, the bytes inside the constant's type and at least
    ;; the result type's size
    [(and (icst? x) (integral-type-p st xty) (integral-type-p st type) (icst? size) (icst? pos)
          (bit-field-ref-of-cst st type x (integer-cst-value size) (integer-cst-value pos)))
     => as-value]
    [(and d (eq? (tree-code d) 'bit_field_ref))
     (bfr (tree-operand d 0) size
          (build-int-cst st (tree-type (tree-operand d 2)) (+ (integer-cst-value (tree-operand d 2)) (integer-cst-value pos))))]
    [(and d (eq? (tree-code d) 'view_convert_expr)
          (let ([inner (tree-type (tree-operand d 0))])
            (or (< (gcc-major-version st) 15)
                (not (integral-type-p st inner))
                (eqv? (prec inner) (type-attr st inner 'size #f)))))
     (bfr (tree-operand d 0) size pos)]
    [(and (integer-zerop pos) (icst? size) (eqv? (integer-cst-value size) (and (icst? (type-attr st xty 'size #f)) (integer-cst-value (type-attr st xty 'size #f)))))
     (conv 'view_convert_expr x)]
    [(and (integral-type-p st xty) (integral-type-p st type)
          (or (ssa-name? x) (is-gimple-reg st x))
          (icst? size) (integer-zerop pos)
          (or (eqv? (integer-cst-value size) (prec xty))
              (and (decl-flag st (GS-fndecl st) 'gimple-lvec #f)
                   (zero? (remainder (prec xty) 8)) (zero? (remainder (prec type) 8)))))
     (conv 'nop_expr x)]
    [else #f]))

;; BITSIZE bits at BITPOS of the integer constant X as TYPE, or #f
(define (bit-field-ref-of-cst st type x bitsize bitpos)
  (define xbytes (let ([u (type-attr st (tree-type x) 'size-unit #f)]) (and (icst? u) (integer-cst-value u))))
  (define tbytes (let ([u (type-attr st type 'size-unit #f)]) (and (icst? u) (integer-cst-value u))))
  (and xbytes tbytes (zero? (remainder bitpos 8)) (zero? (remainder bitsize 8)) (<= bitsize 512)
       (let* ([off (quotient bitpos 8)]
              [len (min (quotient bitsize 8) (- xbytes off))])
         (and (> len 0) (>= (* 8 len) bitsize) (>= len tbytes)
              (let* ([xprec (type-precision* st (tree-type x))]
                     [bits (to-pattern (integer-cst-value x) (* 8 xbytes))]
                     [v (bitwise-and (arithmetic-shift bits (- bitpos)) (sub1 (arithmetic-shift 1 (* 8 tbytes))))])
                (and xprec (build-int-cst st type v)))))))

;; fold_stmt_1's first step (12.5 and 15.2 alike): maybe_canonicalize_
;; mem_ref_addr on a single assignment's rhs (a reference or an address)
;; and lhs (a reference), then &MEM[ssa, CST] -> ssa p+ CST (not in
;; place); on a call's reference arguments and reference lhs (the
;; commutative internal-function argument swap is not modelled).
;; -> (values g changed?)
(define (canonicalize-stmt-refs st g0)
  (define (ref? t) (and t (Tree? t) (eq? (tree-code-class st (tree-code t)) 'tcc_reference)))
  (cond
    [(and (gassign? g0) (gassign-single-p st g0))
     (define rhs (gassign-rhs1 g0)) (define lhs (gassign-lhs g0))
     (define-values (rhs1 ch1)
       (if (or (ref? rhs) (eq? (tree-code rhs) 'addr_expr)) (canonicalize-mem-ref-addr st rhs) (values rhs #f)))
     (define-values (lhs1 ch2) (if (ref? lhs) (canonicalize-mem-ref-addr st lhs) (values lhs #f)))
     (cond
       [(and (eq? (tree-code rhs1) 'addr_expr)
             (let ([inner (tree-operand rhs1 0)])
               (and (eq? (tree-code inner) 'mem_ref) (ssa-name? (tree-operand inner 0)) (icst? (tree-operand inner 1)))))
        (define inner (tree-operand rhs1 0))
        (values (gassign (gassign-loc g0) (gassign-flags g0) lhs1 'pointer_plus_expr (tree-operand inner 0)
                         (fold-convert st (sizetype st) (tree-operand inner 1)) #f)
                #t)]
       [(or ch1 ch2) (values (gassign (gassign-loc g0) (gassign-flags g0) lhs1 (tree-code rhs1) rhs1 #f #f) #t)]
       [else (values g0 #f)])]
    [(gcall? g0)
     (define-values (args ch1)
       (for/fold ([v (pvector-empty)] [ch #f]) ([a (in-pvector (gcall-args g0))])
         (if (ref? a)
             (let-values ([(a1 c) (canonicalize-mem-ref-addr st a)]) (values (pvector-cons-right v a1) (or ch c)))
             (values (pvector-cons-right v a) ch))))
     (define lhs (gcall-lhs g0))
     (define-values (lhs1 ch2) (if (ref? lhs) (canonicalize-mem-ref-addr st lhs) (values lhs #f)))
     (if (or ch1 ch2)
         (values (gcall (gcall-loc g0) (gcall-flags g0) lhs1 (gcall-fn g0) args (gcall-fntype g0) (gcall-internal? g0) (gcall-ecf g0)) #t)
         (values g0 #f))]
    [else (values g0 #f)]))

(define (fold-stmt* st m id valueize)
  (define g0 (mfn-stmt m id))
  (define changed #f)
  (define (note! g) (set! changed #t) g)
  ;; 1-2: references and operand order
  (define g1
    (cond
      [(gcall? g0)
       (define-values (g ch) (canonicalize-stmt-refs st g0))
       (if ch (note! g) g0)]
      [(gassign? g0)
       (cond
         [(gassign-single-p st g0)
          (define-values (g ch) (canonicalize-stmt-refs st g0))
          (if ch (note! g) g0)]
         [else
          (define code (gassign-code g0))
          (define-values (code1 a b swapped?)
            (if (eq? (gimple-rhs-class st code) 'binary)
                (canonicalize-binary st code (gassign-rhs1 g0) (gassign-rhs2 g0))
                (values code (gassign-rhs1 g0) (gassign-rhs2 g0) #f)))
          (if swapped?
              (note! (gassign (gassign-loc g0) (gassign-flags g0) (gassign-lhs g0) code1 a b (gassign-rhs3 g0)))
              g0)])]
      [(gcond? g0)
       (define-values (code1 a b swapped?) (canonicalize-binary st (gcond-code g0) (gcond-lhs g0) (gcond-rhs g0)))
       (if swapped?
           (note! (gcond (gcond-loc g0) (gcond-flags g0) code1 a b (gcond-true-label g0) (gcond-false-label g0)))
           g0)]
      [else g0]))
  ;; 3: gimple_simplify
  (define g2
    (cond
      ;; gimple_fold_call -> gimple_fold_builtin (the object size and
      ;; snprintf_chk cases)
      ;; gimple_fold_call: .ADD / SUB / MUL_OVERFLOW with a known result
      [(and (gcall? g1)
            (let-values ([(a st1) (fold-arith-overflow-call (let ([bx (simplify-state-box)]) (if bx (unbox bx) st)) g1)])
              (and a (begin (when (simplify-state-box) (set-box! (simplify-state-box) st1)) a))))
       => note!]
      [(and (gcall? g1) (simplify-builtin-call st m valueize g1)) => note!]
      [(fold-object-size-call st g1) => note!]
      [(and (gcall? g1) (simplify-state-box)
            (let-values ([(r1 st1) (fold-memory-chk (unbox (simplify-state-box)) g1 #:late? #t)])
              (and r1 (= (length r1) 1) (begin (set-box! (simplify-state-box) st1) (car r1)))))
       => note!]
      [(and (gcall? g1) (simplify-state-box))
       (define-values (r st1) (fold-snprintf-chk (unbox (simplify-state-box)) g1))
       (cond
         [r (when (simplify-state-box) (set-box! (simplify-state-box) st1)) (note! r)]
         [else g1])]
      [(gassign? g1)
       (define lhs (gassign-lhs g1))
       (define r (cond
                   [(eq? (gassign-code g1) 'bit_field_ref)
                     (let ([t (gassign-rhs1 g1)])
                       (simplify-bit-field-ref st m valueize (tree-type lhs) (tree-operand t 0) (tree-operand t 1) (tree-operand t 2)))]
                   ;; fold_gimple_assign: REALPART_EXPR / IMAGPART_EXPR of a
                   ;; COMPLEX_CST
                   [(complex-part (gassign-code g1) (tree-operand (gassign-rhs1 g1) 0))
                    => (lambda (v) (list (tree-code v) v #f #f))]
                   ;; gimple_simplify: REALPART_EXPR / IMAGPART_EXPR of an SSA
                   ;; name as a unary operation on the valueized name
                   [(and (memq (gassign-code g1) '(realpart_expr imagpart_expr))
                         (ssa-name? (tree-operand (gassign-rhs1 g1) 0)))
                    (define x (tree-operand (gassign-rhs1 g1) 0))
                    (genmatch-step st m valueize (tree-type lhs) (gassign-code g1) (or (valueize x) x) #f #f #f)]
                   [else
                     (and (not (eq? (gimple-rhs-class st (gassign-code g1)) 'single))
                      (parameterize ([genmatch-call-results? (and (simplify-state-box) #t)])
                        (simplify-assign-rhs st m valueize (tree-type lhs) (gassign-code g1)
                                             (gassign-rhs1 g1) (gassign-rhs2 g1) (gassign-rhs3 g1))))]))
       (cond
         ;; a call result: the assignment becomes the call (maybe_push_res_to_seq with LHS)
         [(and r (eq? (car r) 'cfn))
          (define-values (c st1) (build-cfn-call (unbox (simplify-state-box)) (cadr r) lhs (cddr r) (gassign-loc g1)))
          (cond [c (set-box! (simplify-state-box) st1) (note! c)] [else g1])]
         [(and r (let ([rt (if (eq? (gimple-rhs-class st (car r)) 'single) (tree-type (cadr r)) (tree-type lhs))])
                   (useless-type-conversion-p st (tree-type lhs) rt)))
          (note! (gassign (gassign-loc g1) (gassign-flags g1) lhs (car r) (cadr r) (caddr r) (cadddr r)))]
         [else g1])]
      [(gcond? g1)
       (define r (simplify-cond st m valueize (gcond-code g1) (gcond-lhs g1) (gcond-rhs g1)))
       (if r (note! (gcond (gcond-loc g1) (gcond-flags g1) (car r) (cadr r) (caddr r) (gcond-true-label g1) (gcond-false-label g1))) g1)]
      [else g1]))
  ;; 4: the main computation
  (define g3
    (cond
      [(and (gassign? g2) (fold-assign-main st g2)) => note!]
      [(and (greturn? g2) (ssa-name? (greturn-retval g2)))
       (define ret (greturn-retval g2))
       (define val (valueize ret))
       (if (and val (not (equal? val ret)) (may-propagate-copy st ret val))
           (note! (greturn (greturn-loc g2) (greturn-flags g2) val))
           g2)]
      [else g2]))
  (when changed (mfn-replace! m id g3))
  changed)

;; fold_stmt_1's main computation of a GIMPLE_ASSIGN G (12.5 and 15.2
;; alike; GCC 15's optimize_memcpy_to_memset for aggregate copies is not
;; ported): X == 0 / X != 1 -> ~X (one-bit precision) or X ^ 1, X == 1 /
;; X != 0 -> X, for X of the left-hand side's type; otherwise
;; fold_gimple_assign, the result converted to the left-hand side's type
;; when that is not a useless conversion.  -> #f or the new statement
(define (fold-assign-main st g)
  (define lhs (gassign-lhs g))
  (define (rhs code a [b #f] [c #f]) (gassign (gassign-loc g) (gassign-flags g) lhs code a b c))
  (define op2 (gassign-rhs2 g))
  (cond
    [(and (memq (gassign-code g) '(eq_expr ne_expr))
          (icst? op2) (or (integer-zerop op2) (integer-onep op2))
          (useless-type-conversion-p st (tree-type lhs) (tree-type (gassign-rhs1 g))))
     (define op1 (gassign-rhs1 g))
     (define type (tree-type op1))
     (cond
       [(not (or (and (eq? (gassign-code g) 'eq_expr) (integer-zerop op2))
                 (and (eq? (gassign-code g) 'ne_expr) (integer-onep op2))))
        (rhs (tree-code op1) op1)]
       [(eqv? (type-precision* st type) 1) (rhs 'bit_not_expr op1)]
       [else (rhs 'bit_xor_expr op1 (build-int-cst st type 1))])]
    [(fold-gimple-assign st g)
     => (lambda (r)
          (cond
            [(and (eq? (gimple-rhs-class st (car r)) 'single)
                  (not (useless-type-conversion-p st (tree-type lhs) (tree-type (cadr r)))))
             (define-values (code a b c) (extract-ops-from-tree st (fold-convert st (tree-type lhs) (cadr r))))
             (rhs code a b c)]
            [else (rhs (car r) (cadr r) (caddr r) (cadddr r))]))]
    [else #f]))

;; fold_gimple_assign (gimple-fold.cc, 12.5 and 15.2 alike) on G's
;; right-hand side -> #f or (list code a b c): the single-operand case in
;; gimple-fold.rkt (fold-gimple-assign-single), a COND_EXPR through
;; fold_ternary; the other ternary codes are not ported.
(define (fold-gimple-assign st g)
  (define code (gassign-code g))
  (define rhs (gassign-rhs1 g))
  (case (gimple-rhs-class st code)
    [(single)
     (define r (fold-gimple-assign-single st rhs))
     (and r (let-values ([(c a b d) (extract-ops-from-tree st r)]) (list c a b d)))]
    [(ternary)
     (and (eq? code 'cond_expr)
          (fold-cond-expr st (tree-type (gassign-lhs g)) rhs (gassign-rhs2 g) (gassign-rhs3 g)))]
    [else #f]))

;; fold_ternary_loc's COND_EXPR rules up to "A ? 0 : 1" (fold-const.cc,
;; 12.5 and 15.2 alike) on ARG0 ? OP1 : OP2 of TYPE -> #f or (list code
;; a b c): a constant condition picks its arm; A op B ? A : C and the
;; inverted form go to fold_cond_expr_with_comparison (not ported: no
;; folding); a truth-valued condition (a comparison inside the COND_EXPR,
;; GCC 12) is inverted and the arms swapped when tree_swap_operands_p
;; (OP1, OP2) (the result is folded again, fold_build3); A ? 1 : 0 -> A
;; when A has TYPE; A ? 0 : 1 -> !A
(define (fold-cond-expr st type arg0 op1 op2)
  (define (cmp? t) (and (Tree? t) (comparison-code? st (tree-code t))))
  (define (truth? t) (and (Tree? t) (or (cmp? t) (truth-value-p (tree-code t)))))
  ;; fold_invert_truthvalue (comparisons on integral / pointer operands)
  (define (invert t)
    (and (cmp? t)
         (let ([ic (invert-tree-comparison (tree-code t))]
               [ot (tree-type (tree-operand t 0))])
           (and ic (or (integral-type-p st ot) (pointer-type-p st ot))
                (build2 st ic (tree-type t) (tree-operand t 0) (tree-operand t 1))))))
  (define (as-rhs t)
    (if (cmp? t) (list (tree-code t) (tree-operand t 0) (tree-operand t 1) #f) (list (tree-code t) t #f #f)))
  (cond
    [(icst? arg0) (as-rhs (if (integer-zerop arg0) op2 op1))]
    [(and (cmp? arg0) (or (same-operand? (tree-operand arg0 0) op1) (same-operand? (tree-operand arg0 0) op2))) #f]
    [(and (truth? arg0) (tree-swap-operands-p st op1 op2) (invert arg0))
     => (lambda (inv) (or (fold-cond-expr st type inv op2 op1) (list 'cond_expr inv op2 op1)))]
    [(and (integer-onep op1) (integer-zerop op2) (eqv? type (tree-type arg0))) (as-rhs arg0)]
    [(and (integer-zerop op1) (integer-onep op2) (truth? arg0) (invert arg0))
     => (lambda (inv) (as-rhs (if (eqv? (tree-type inv) type) inv (build2 st (tree-code inv) type (tree-operand inv 0) (tree-operand inv 1)))))]
    [else #f]))

;; ------------------------------------------------------------
;; gimple_fold_stmt_to_constant_1 with one valueization function: a
;; constant, an SSA name, or #f
;; ------------------------------------------------------------

(define (gimple-fold-stmt-to-constant st m g valueize)
  (define (v t) (if (ssa-name? t) (valueize t) t))
  (cond
    [(gassign? g)
     (define lhs (gassign-lhs g))
     (define code (gassign-code g))
     (define r
       (cond
         ;; REALPART_EXPR / IMAGPART_EXPR of a COMPLEX_CST (fold_unary)
         [(complex-part code (let ([x (tree-operand (gassign-rhs1 g) 0)]) (if (ssa-name? x) (or (valueize x) x) x)))
          => (lambda (v) (list (tree-code v) v #f #f))]
         ;; gimple_simplify: REALPART_EXPR / IMAGPART_EXPR of an SSA name
         [(and (memq code '(realpart_expr imagpart_expr)) (ssa-name? (tree-operand (gassign-rhs1 g) 0)))
          (define x (tree-operand (gassign-rhs1 g) 0))
          (genmatch-step st m valueize (tree-type lhs) code (or (valueize x) x) #f #f #f)]
         [else
          (and (not (eq? (gimple-rhs-class st code) 'single))
               (simplify-assign-rhs st m valueize (tree-type lhs) code (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g)))]))
     (cond
       [(and r (eq? (gimple-rhs-class st (car r)) 'single)
             (let ([x (cadr r)]) (or (ssa-name? x) (is-gimple-min-invariant st x))))
        (cadr r)]
       [else
        (case (gimple-rhs-class st code)
          [(single)
           (define rhs (gassign-rhs1 g))
           (cond
             [(ssa-name? rhs) (v rhs)]
             [(eq? (tree-code rhs) 'constructor) #f]
             [(eq? (tree-code-class st (tree-code rhs)) 'tcc_reference) (fold-const-aggregate-ref/valueized st rhs v)]
             [(decl-p st rhs) (get-symbol-constant-value st rhs)]
             [(is-gimple-min-invariant st rhs) rhs]
             [else #f])]
          [(binary)
           (cond
             ;; &x + CST -> &MEM[&x, CST], an invariant for further propagation
             [(eq? code 'pointer_plus_expr)
              (define op0 (v (gassign-rhs1 g)))
              (define op1 (v (gassign-rhs2 g)))
              (and (Tree? op0) (eq? (tree-code op0) 'addr_expr) (icst? op1)
                   (make-tree 'addr_expr #:type (tree-type op0)
                              #:ops (list (fold-build-mem-ref st (type-type st (tree-type op0)) op0
                                                              (fold-convert st (ptr-type st) op1)))
                              #:attrs (list (cons 'constant #t))))]
             [(memq code '(eq_expr ne_expr))
              (define op0 (gassign-rhs1 g))
              (and (useless-type-conversion-p st (tree-type lhs) (tree-type op0))
                   (let* ([op1 (v (gassign-rhs2 g))] [op0* (v op0)])
                     (define-values (a b) (if (icst? op0*) (values op1 op0*) (values op0* op1)))
                     (and (icst? b)
                          (or (and (eq? code 'ne_expr) (integer-zerop b)) (and (eq? code 'eq_expr) (integer-onep b)))
                          a)))]
             [else #f])]
          [(ternary)
           (define op0 (v (gassign-rhs1 g)))
           (and (eq? code 'cond_expr) (icst? op0)
                (v (if (integer-zerop op0) (gassign-rhs3 g) (gassign-rhs2 g))))]
          [else #f])])]
    [(gcond? g)
     (define r (simplify-cond st m valueize (gcond-code g) (gcond-lhs g) (gcond-rhs g)))
     (and r (icst? (cadr r)) (icst? (caddr r))
          (fold-const-compare st (car r) (boolean-type st) (cadr r) (caddr r)))]
    ;; GIMPLE_CALL: gimple_simplify (no sequence) to a GIMPLE value, then
    ;; fold_builtin_call_array on the valueized arguments (only
    ;; __builtin_object_size)
    [(gcall? g)
     (or (fold-const-overflow-call st g valueize)
         (let ([r (parameterize ([materialize-hook #f] [simplify-state-box #f]) (simplify-builtin-call st m valueize g))])
           (and (gassign? r) (eq? (gimple-rhs-class st (gassign-code r)) 'single)
                (let ([x (gassign-rhs1 r)]) (and (or (ssa-name? x) (is-gimple-min-invariant st x)) x))))
         (object-size-value st g valueize))]
    [else #f]))

;; fold_stmt with no_follow_ssa_edges (replace_uses_by, the gimplifier's
;; maybe_fold_stmt): gimple_simplify
;; of an assignment's right-hand side or a condition, operands as they are
(define (fold-stmt-no-follow st g00)
  ;; fold_stmt_1's first steps: the references (maybe_canonicalize_mem_ref_addr)
  ;; and the operand order of commutative codes and comparisons
  (define g
    (cond
      [(or (gcall? g00) (and (gassign? g00) (gassign-single-p st g00)))
       (let-values ([(g1 _ch) (canonicalize-stmt-refs st g00)]) g1)]
      [(and (gassign? g00) (eq? (gimple-rhs-class st (gassign-code g00)) 'binary))
       (define-values (code1 a b swapped?) (canonicalize-binary st (gassign-code g00) (gassign-rhs1 g00) (gassign-rhs2 g00)))
       (if swapped? (gassign (gassign-loc g00) (gassign-flags g00) (gassign-lhs g00) code1 a b (gassign-rhs3 g00)) g00)]
      [(gcond? g00)
       (define-values (code1 a b swapped?) (canonicalize-binary st (gcond-code g00) (gcond-lhs g00) (gcond-rhs g00)))
       (if swapped? (gcond (gcond-loc g00) (gcond-flags g00) code1 a b (gcond-true-label g00) (gcond-false-label g00)) g00)]
      [else g00]))
  (parameterize ([follow-ssa-edges? #f])
    (cond
      [(gassign? g)
       (define r (and (not (eq? (gimple-rhs-class st (gassign-code g)) 'single))
                      (simplify-assign-rhs st #f values (tree-type (gassign-lhs g)) (gassign-code g)
                                           (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g))))
       (if r
           (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) (car r) (cadr r) (caddr r) (cadddr r))
           g)]
      [(gcond? g)
       (define r (simplify-cond st #f values (gcond-code g) (gcond-lhs g) (gcond-rhs g)))
       (if r
           (gcond (gcond-loc g) (gcond-flags g) (car r) (cadr r) (caddr r) (gcond-true-label g) (gcond-false-label g))
           g)]
      [else g])))
