#lang racket/base

;; ============================================================
;; opt: tree_expr_nonnegative_p (fold-const.cc) with
;; gimple_stmt_nonnegative_warnv_p (gimple-fold.cc), 12.5 and 15.2
;; ============================================================
;;
;; (tree-expr-nonnegative st t def-of) -> #t, #f or 'unknown
;;   DEF-OF: SSA name -> its defining statement (SSA_NAME_DEF_STMT), #f
;;   for a default definition, or 'unknown when the caller has no
;;   statements.  The functions follow fold-const.cc one to one
;;   (tree_expr_nonnegative_warnv_p, tree_unary_ / tree_binary_ /
;;   tree_single_ / tree_call_ / tree_invalid_ / tree_simple_), RECURSE
;;   adding one to the depth, an SSA name followed while the depth is
;;   below param_max_ssa_name_query_depth (3); a PHI's arguments at
;;   depth + 1.  The strict-overflow flag only feeds warnings and is not
;;   kept.  Differences of the versions: GCC 15 also asks the global frange
;;   of a floating-point statement first (modelled for a structural yes
;;   only, which no sound frange contradicts) and skips vector types in
;;   tree_simple_; tree_call_ lists: GCC 12 CLZ only for the built-ins
;;   (internal CLZ by its value at zero), CTZ not at all; GCC 15 CLZ / CTZ
;;   true, or the value-at-zero argument's sign.  'unknown: a NaN or
;;   signed-zero question on a floating-point operand, a floating-point
;;   call other than the always-non-negative ones, GENERIC-only trees.
;; ============================================================

(require racket/list
         (only-in "real-value.rkt" real-cst-rv rv-sign rv-cl rv-val)
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "ssa-ops.rkt"
         (only-in "fold.rkt" type-precision* type-unsigned?*)
         (only-in "fnspec.rkt" call-builtin-code))
(provide tree-expr-nonnegative nonneg-compare-fold real-cst-zero?)

;; fold_binary (fold-const.cc, 12.5 and 15.2 alike): ABS_EXPR<x> >= 0 to
;; true (a real zero only without NaNs), ABS_EXPR<x> < 0 to false, for any
;; non-negative X (omit_one_operand: X has no side effects); #f, 0 or 1
(define (nonneg-compare-fold st code op0 op1 def-of)
  (and (memq code '(lt_expr ge_expr))
       (Tree? op0) (Tree? op1)
       (or (integer-zerop op1)
           (and (eq? (tree-code op1) 'real_cst) (real-cst-zero? op1)
                (or (eq? code 'lt_expr) (not (scalar-float-type-p st (tree-type op0))))))
       (eq? #t (tree-expr-nonnegative st op0 def-of))
       (if (eq? code 'ge_expr) 1 0)))

;; real_zerop of a REAL_CST: +0.0 or -0.0
(define (real-cst-zero? t)
  (define v (real-cst-value t))
  (define h (real-cst-hex t))
  (cond [(flonum? v) (zero? v)]
        [(string? h) (and (regexp-match? #px"^-?0x0\\.0*p[-+]?[0-9]+$" h) #t)]
        [else #f]))

(define MAX-SSA-NAME-QUERY-DEPTH 3)

(define (tree-expr-nonnegative st t def-of)
  (define v15? (>= (gcc-major-version st) 15))
  (let/ec return
    (define (unknown) (return 'unknown))
    (define (unsigned? u) (and u (type-unsigned?* st u)))
    (define (float? u) (and u (or (scalar-float-type-p st u)
                                  (and (memq (type-code st u) '(complex_type vector_type)) (scalar-float-type-p st (type-type st u))))))
    (define (any-integral? u) (and u (or (integral-type-p st u)
                                         (and (memq (type-code st u) '(complex_type vector_type)) (integral-type-p st (type-type st u))))))
    (define (overflow-undefined? u)
      (cond [(pointer-type-p st u) #t]
            [(any-integral? u) (not (type-unsigned?* st (if (integral-type-p st u) u (type-type st u))))]
            [else #f]))
    (define (icst? x) (and (Tree? x) (eq? (tree-code x) 'integer_cst)))
    (define (truth-value-code? code)
      (or (memq code '(truth_and_expr truth_andif_expr truth_or_expr truth_orif_expr truth_xor_expr truth_not_expr))
          (eq? (tree-code-class st code) 'tcc_comparison)))
    ;; tree_simple_nonnegative_warnv_p
    (define (simple code u)
      (and (not (and v15? (eq? (type-code st u) 'vector_type)))
           (or (not (= (type-precision* st u) 1)) (unsigned? u))
           (truth-value-code? code)
           #t))
    (define (recurse x depth) (expr x (add1 depth)))
    ;; tree_unary_nonnegative_warnv_p
    (define (unary code u op0 depth)
      (cond
        [(unsigned? u) #t]
        [else
         (case code
           [(abs_expr) (or (not (any-integral? u)) (overflow-undefined? u))]
           [(non_lvalue_expr float_expr fix_trunc_expr) (recurse op0 depth)]
           [(nop_expr convert_expr)
            (define inner (tree-type op0))
            (cond
              [(scalar-float-type-p st u)
               (cond [(scalar-float-type-p st inner) (recurse op0 depth)]
                     [(integral-type-p st inner) (or (unsigned? inner) (recurse op0 depth))]
                     [else #f])]
              [(integral-type-p st u)
               (cond [(scalar-float-type-p st inner) (recurse op0 depth)]
                     [(integral-type-p st inner)
                      (and (< (type-precision* st inner) (type-precision* st u)) (unsigned? inner) #t)]
                     [else #f])]
              [else #f])]
           [else (simple code u)])]))
    (define (operand-equal? a b)
      (or (equal? a b)
          (and (icst? a) (icst? b) (= (integer-cst-value a) (integer-cst-value b))
               (eqv? (type-precision* st (tree-type a)) (type-precision* st (tree-type b)))
               (eq? (unsigned? (tree-type a)) (unsigned? (tree-type b))))))
;; tree_expr_maybe_nan_p of a GIMPLE operand: a REAL_CST's NaN-ness, an
    ;; SSA name or decl of a float type HONOR_NANS (the default case)
    (define (maybe-nan? t)
      (cond [(eq? (tree-code t) 'real_cst) (let ([x (real-cst-rv t)]) (unless x (unknown)) (eq? (rv-cl x) 'nan))]
            [(not (float? (tree-type t))) #f]
            [else #t]))
    ;; tree_binary_nonnegative_warnv_p (GIMPLE operands are never NOP_EXPRs)
    (define (binary code u op0 op1 depth)
      (cond
        [(unsigned? u) #t]
        [else
         (case code
           [(pointer_plus_expr plus_expr)
            (and (float? u) (recurse op0 depth) (recurse op1 depth))]
           [(mult_expr)
            (cond
              [(and (or (float? u) (overflow-undefined? u))
                    (or (operand-equal? op0 op1) (and (recurse op0 depth) (recurse op1 depth))))
               #t]
              [(and (eq? (type-code st u) 'integer_type) (icst? op0) (icst? op1))
               (define (min-prec c) (let ([v (integer-cst-value c)]) (if (zero? v) 1 (integer-length (if (< v 0) (bitwise-not v) v)))))
               (define (uns c) (or (unsigned? (tree-type c)) (>= (integer-cst-value c) 0)))
               (and (eq? (type-code st (tree-type op0)) 'integer_type) (uns op0)
                    (eq? (type-code st (tree-type op1)) 'integer_type) (uns op1)
                    (< (+ (min-prec op0) (min-prec op1)) (type-precision* st u)))]
              [else #f])]
           [(bit_and_expr) (or (recurse op0 depth) (recurse op1 depth))]
           [(max_expr)
            (if (or (maybe-nan? op0) (maybe-nan? op1))
                (and (recurse op0 depth) (recurse op1 depth))
                (or (recurse op0 depth) (recurse op1 depth)))]
           [(bit_ior_expr bit_xor_expr min_expr rdiv_expr trunc_div_expr ceil_div_expr floor_div_expr round_div_expr)
            (and (recurse op0 depth) (recurse op1 depth))]
           [(trunc_mod_expr) (recurse op0 depth)]
           [(floor_mod_expr) (recurse op1 depth)]
           [else (simple code u)])]))
    ;; tree_single_nonnegative_warnv_p
    (define (single x depth)
      (define u (tree-type x))
      (cond
        [(unsigned? u) #t]
        [else
         (case (tree-code x)
           [(integer_cst) (>= (integer-cst-value x) 0)]
           [(real_cst)
            ;; ! REAL_VALUE_NEGATIVE (a -0.0 or a negative NaN is negative)
            (define v (real-cst-rv x))
            (unless v (unknown))
            (not (rv-sign v))]
           [(fixed_cst cond_expr) (unknown)]
           [(ssa_name)
            (and (< depth MAX-SSA-NAME-QUERY-DEPTH)
                 (let ([g (def-of x)])
                   (when (eq? g 'unknown) (unknown))
                   (and g (stmt g depth))))]
           [else (simple (tree-code x) u)])]))
    ;; the combined function of a call: "CFN_BUILT_IN_..." / "CFN_...", #f for CFN_LAST
    (define (combined-fn g)
      (cond
        [(gcall-internal? g)
         (define fn (gcall-fn g))
         (define n (and fn (tree-attr fn 'internal-fn #f)))
         (unless n (unknown))
         (string-append "CFN_" n)]
        [(call-builtin-code st g) => (lambda (c) (string-append "CFN_" c))]
        [else #f]))
    ;; tree_call_nonnegative_warnv_p
    (define float-suffix (if v15? "(F|L|F16|F32|F64|F128|F32X|F64X|F128X)?" "(F|L)?"))
    (define (cfn-is? cfn bases)
      (regexp-match? (pregexp (string-append "^CFN_BUILT_IN_(" bases ")" float-suffix "$")) cfn))
    (define (int-fn? cfn base)
      (regexp-match? (pregexp (string-append "^CFN_(BUILT_IN_)?" base "(L|LL|IMAX|G)?$")) cfn))
    (define (call u cfn arg0 arg1 depth)
      (cond
        [(not cfn) (simple 'call_expr u)]
        [(or (cfn-is? cfn "ACOS|ACOSH|CABS|COSH|ERFC|EXP|EXP10|EXP2|FABS|FDIM|HYPOT|POW10")
             (int-fn? cfn "FFS") (int-fn? cfn "PARITY") (int-fn? cfn "POPCOUNT") (int-fn? cfn "CLRSB")
             (member cfn '("CFN_BUILT_IN_BSWAP16" "CFN_BUILT_IN_BSWAP32" "CFN_BUILT_IN_BSWAP64" "CFN_BUILT_IN_BSWAP128")))
         #t]
        ;; CASE_CFN_COPYSIGN, CASE_CFN_COPYSIGN_FN: the second argument
        [(or (cfn-is? cfn "COPYSIGN") (equal? cfn "CFN_COPYSIGN")) (if arg1 (recurse arg1 depth) (unknown))]
        [(and v15? (or (int-fn? cfn "CLZ") (int-fn? cfn "CTZ")))
         (if arg1 (recurse arg1 depth) #t)]
        [(int-fn? cfn "CLZ")
         ;; GCC 12: built-in CLZ; internal CLZ by CLZ_DEFINED_VALUE_AT_ZERO (unknown)
         (if (equal? cfn "CFN_CLZ") (unknown) #t)]
        [(int-fn? cfn "CTZ") (simple 'call_expr u)]
        ;; sqrt (-0.0) is -0.0 (HONOR_SIGNED_ZEROS)
        [(cfn-is? cfn "SQRT") (if arg0 (recurse arg0 depth) (unknown))]
        ;; true if the first argument is nonnegative
        [(cfn-is? cfn (string-append "ASINH|ATAN|ATANH|CBRT|CEIL|ERF|EXPM1|FLOOR|FMOD|FREXP|ICEIL|IFLOOR|IRINT|IROUND"
                                     "|LCEIL|LDEXP|LFLOOR|LLCEIL|LLFLOOR|LLRINT|LLROUND|LRINT|LROUND|MODF|NEARBYINT"
                                     "|RINT|ROUND|ROUNDEVEN|SCALB|SCALBLN|SCALBN|SIGNBIT|SIGNIFICAND|SINH|TANH|TRUNC"))
         (if arg0 (recurse arg0 depth) (unknown))]
        ;; fmax: either operand nonnegative and not a qNaN, or both
        ;; (-fsignaling-nans is off)
        [(cfn-is? cfn "FMAX")
         (unless (and arg0 arg1) (unknown))
         (if (recurse arg0 depth)
             (or (not (maybe-nan? arg0)) (recurse arg1 depth))
             (and (recurse arg1 depth) (not (maybe-nan? arg1))))]
        [(cfn-is? cfn "FMIN") (unless (and arg0 arg1) (unknown)) (and (recurse arg0 depth) (recurse arg1 depth))]
        ;; powi: an even INTEGER_CST exponent
        [(cfn-is? cfn "POWI")
         (unless (and arg0 arg1) (unknown))
         (or (and (eq? (tree-code arg1) 'integer_cst) (even? (integer-cst-value arg1))) (recurse arg0 depth))]
        ;; pow: an even integer valued REAL_CST exponent
        [(cfn-is? cfn "POW")
         (unless (and arg0 arg1) (unknown))
         (or (and (eq? (tree-code arg1) 'real_cst) (even-integer-real? arg1)) (recurse arg0 depth))]
        ;; tree_simple_nonnegative_warnv_p (CALL_EXPR, type): false
        [(regexp-match? #rx"^CFN_BUILT_IN_" cfn) (simple 'call_expr u)]
        [else (unknown)]))
    ;; real_to_integer (saturated to HOST_WIDE_INT) even, and C identical to
    ;; real_from_integer of it
    (define (even-integer-real? t)
      (define x (real-cst-rv t))
      (unless x (unknown))
      (case (rv-cl x)
        [(zero) (not (rv-sign x))]
        [(normal)
         (define v (if (rv-sign x) (- (rv-val x)) (rv-val x)))
         (define n (max (- (expt 2 63)) (min (sub1 (expt 2 63)) (truncate v))))
         (and (even? n) (= n v))]
        [else #f]))
    ;; gimple_stmt_nonnegative_warnv_p
    ;; GCC 15 first asks the global frange of a floating-point statement:
    ;; a known sign bit decides.  A sound frange never contradicts a
    ;; structural yes, so only a structural no stays undecided
    (define (stmt g depth)
      (define lhs (cond [(gassign? g) (gassign-lhs g)] [(gcall? g) (gcall-lhs g)] [(gphi? g) (gphi-result g)] [else #f]))
      (define r (stmt-structural g lhs depth))
      (if (and v15? lhs (float? (tree-type lhs)) (not r)) (unknown) r))
    (define (stmt-structural g lhs depth)
      (cond
        [(gassign? g)
         (define code (gassign-code g))
         (define u (tree-type (gassign-lhs g)))
         (case (gimple-rhs-class st code)
           [(unary) (unary code u (gassign-rhs1 g) depth)]
           [(binary) (binary code u (gassign-rhs1 g) (gassign-rhs2 g) depth)]
           [(ternary) #f]
           [(single) (single (gassign-rhs1 g) depth)]
           [else (unknown)])]
        [(gcall? g)
         (define args (gcall-args g))
         (and lhs
              (call (tree-type lhs) (combined-fn g)
                    (and (> (pvector-length* args) 0) (pvector-ref* args 0))
                    (and (> (pvector-length* args) 1) (pvector-ref* args 1))
                    depth))]
        [(gphi? g)
         (for/and ([a (in-list (phi-args* g))]) (single a (add1 depth)))]
        [else #f]))
    ;; tree_expr_nonnegative_warnv_p
    (define (expr x depth)
      (define code (tree-code x))
      (case (tree-code-class st code)
        [(tcc_binary tcc_comparison) (binary code (tree-type x) (tree-operand x 0) (tree-operand x 1) depth)]
        [(tcc_unary) (unary code (tree-type x) (tree-operand x 0) depth)]
        [(tcc_constant tcc_declaration tcc_reference) (single x depth)]
        [else
         (case code
           [(truth_and_expr truth_or_expr truth_xor_expr) (binary code (tree-type x) (tree-operand x 0) (tree-operand x 1) depth)]
           [(truth_not_expr) (unary code (tree-type x) (tree-operand x 0) depth)]
           [(cond_expr constructor obj_type_ref addr_expr with_size_expr ssa_name) (single x depth)]
           [else
            ;; tree_invalid_nonnegative_warnv_p: GENERIC trees only
            (if (unsigned? (tree-type x)) #t (unknown))])]))
    (expr t 0)))

(define (pvector-length* v) (pvector-length v))
(define (pvector-ref* v i) (pvector-ref v i))
(define (phi-args* g) (for/list ([a (in-pvector (gphi-args g))]) (cdr a)))
