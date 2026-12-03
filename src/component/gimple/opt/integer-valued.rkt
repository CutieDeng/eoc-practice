#lang racket/base

;; ============================================================
;; opt: integer_valued_real_p (fold-const.cc) with
;; gimple_stmt_integer_valued_real_p (gimple-fold.cc), 12.5 and 15.2
;; ============================================================
;;
;; (integer-valued-real? st t def-of [depth]) -> #t, #f or 'unknown
;;   whether the floating point value T is an integer (+-Inf and NaN
;;   count as integers).  DEF-OF: SSA name -> its defining statement, #f
;;   for a default definition, or 'unknown.  The unary / binary / call /
;;   single / invalid cases follow fold-const.cc; an SSA name is followed
;;   through SSA_NAME_DEF_STMT while the depth is below
;;   param_max_ssa_name_query_depth (3), a PHI's arguments at depth + 1.
;;   RECURSE adds one to the depth.  The versions differ only in
;;   CASE_CONVERT's test (REAL_TYPE / SCALAR_FLOAT_TYPE_P), alike for the
;;   scalar float types.
;; ============================================================

(require "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         (only-in "fnspec.rkt" call-builtin-code)
         (only-in "real-value.rkt" real-cst-rv rv-cl rv-trunc rv-identical?))
(provide integer-valued-real?)

(define MAX-SSA-NAME-QUERY-DEPTH 3)

(define (integer-valued-real? st t0 def-of [depth0 0])
  (let/ec return
    (define (unknown) (return 'unknown))
    (define (recurse x depth) (top x (add1 depth)))
    (define (unary code op0 depth)
      (case code
        [(float_expr) #t]
        [(abs_expr) (recurse op0 depth)]
        [(nop_expr convert_expr)
         (define ty (tree-type op0))
         (cond [(eq? (type-code st ty) 'integer_type) #t]
               [(scalar-float-type-p st ty) (recurse op0 depth)]
               [else #f])]
        [else #f]))
    (define (binary code op0 op1 depth)
      (and (memq code '(plus_expr minus_expr mult_expr min_expr max_expr))
           (recurse op0 depth) (recurse op1 depth)))
    (define float-suffix "(F|L|F16|F32|F64|F128|F32X|F64X|F128X)?")
    (define (call-p cfn arg0 arg1 depth)
      (cond
        [(not cfn) #f]
        [(regexp-match? (pregexp (string-append "^CFN_(BUILT_IN_)?(CEIL|FLOOR|NEARBYINT|RINT|ROUND|ROUNDEVEN|TRUNC)" float-suffix "$")) cfn) #t]
        [(regexp-match? (pregexp (string-append "^CFN_(BUILT_IN_)?(FMIN|FMAX)" float-suffix "$")) cfn)
         (and arg0 arg1 (recurse arg0 depth) (recurse arg1 depth))]
        [else #f]))
    (define (single t depth)
      (case (tree-code t)
        [(real_cst)
         ;; real_isinteger: real_trunc leaves the value identical
         (define x (real-cst-rv t))
         (unless x (unknown))
         (rv-identical? x (rv-trunc x))]
        [(cond_expr) (and (recurse (tree-operand t 1) depth) (recurse (tree-operand t 2) depth))]
        [(ssa_name)
         (and (< depth MAX-SSA-NAME-QUERY-DEPTH)
              (let ([g (def-of t)])
                (when (eq? g 'unknown) (unknown))
                (and g (stmt g depth))))]
        [else #f]))
    (define (combined-fn g)
      (cond
        [(gcall-internal? g)
         (define fn (gcall-fn g))
         (define n (and fn (tree-attr fn 'internal-fn #f)))
         (unless n (unknown))
         (string-append "CFN_" n)]
        [(call-builtin-code st g) => (lambda (c) (string-append "CFN_" c))]
        [else #f]))
    ;; gimple_stmt_integer_valued_real_p
    (define (stmt g depth)
      (cond
        [(gassign? g)
         (define code (gassign-code g))
         (case (gimple-rhs-class st code)
           [(unary) (unary code (gassign-rhs1 g) depth)]
           [(binary) (binary code (gassign-rhs1 g) (gassign-rhs2 g) depth)]
           [(ternary) #f]
           [else (single (gassign-rhs1 g) depth)])]
        [(gcall? g)
         (define args (gcall-args g))
         (call-p (combined-fn g)
                 (and (> (pvector-length args) 0) (pvector-ref args 0))
                 (and (> (pvector-length args) 1) (pvector-ref args 1))
                 depth)]
        [(gphi? g)
         (for/and ([a (in-pvector (gphi-args g))]) (single (cdr a) (add1 depth)))]
        [else #f]))
    ;; integer_valued_real_p
    (define (top t depth)
      (define code (tree-code t))
      (case (tree-code-class st code)
        [(tcc_binary tcc_comparison) (binary code (tree-operand t 0) (tree-operand t 1) depth)]
        [(tcc_unary) (unary code (tree-operand t 0) depth)]
        [(tcc_constant tcc_declaration tcc_reference) (single t depth)]
        [else
         (case code
           [(cond_expr ssa_name) (single t depth)]
           ;; CALL_EXPR, COMPOUND_EXPR, SAVE_EXPR ...: GENERIC trees
           [else (unknown)])]))
    (top t0 depth0)))
