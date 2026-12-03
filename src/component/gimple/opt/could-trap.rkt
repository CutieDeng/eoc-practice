#lang racket/base

;; ============================================================
;; opt: operation_could_trap_p (gcc/tree-eh.cc,
;; operation_could_trap_helper_p), 12.5 and 15.2
;; ============================================================
;;
;;   (operation-could-trap? st code fp? div) -> boolean
;;       CODE applied to values; FP? is FLOAT_TYPE_P of the operation's
;;       type (the operands' type for a comparison), DIV the divisor of
;;       a binary operation or #f.  -O1's flags: flag_trapping_math on,
;;       no -ffinite-math-only, no -fsignaling-nans, no -ftrapv, so
;;       honor_nans = FP?, honor_snans and honor_trapv false.
;;   (float-type? st ty)   FLOAT_TYPE_P: a scalar float type, or a
;;       complex or vector type of one
;;   (assign-op-could-trap? st g)
;;       gimple_could_trap_p_1 of an assignment without its memory
;;       operands (include_mem false): the operation, with a COND_EXPR's
;;       condition left to the caller (an SSA or constant condition does
;;       not trap)
;; ============================================================

(require "../state.rkt"
         "../tree.rkt"
         "../../../kernel/ir/gimple/types.rkt")
(provide operation-could-trap? float-type? assign-op-could-trap?)

(define (float-type? st ty)
  (and ty
       (or (scalar-float-type-p st ty)
           (and (or (complex-type-p st ty) (vector-type-p st ty))
                (scalar-float-type-p st (type-type st ty))))))

(define (operation-could-trap? st code fp? div)
  (define cls (tree-code-class st code))
  (cond
    [(not (memq cls '(tcc_comparison tcc_unary tcc_binary))) #f]
    [else
     (case code
       [(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr
         ceil_mod_expr floor_mod_expr round_mod_expr trunc_mod_expr)
        ;; !TREE_CONSTANT (divisor) || integer_zerop (divisor)
        (or (not div) (not (memq (tree-code div) '(integer_cst real_cst)))
            (and (eq? (tree-code div) 'integer_cst) (zero? (integer-cst-value div))))]
       ;; flag_trapping_math; fixed point is not modelled
       [(rdiv_expr) (or fp? (not div) (not (memq (tree-code div) '(integer_cst real_cst))))]
       ;; some floating point comparisons may trap (honor_nans)
       [(lt_expr le_expr gt_expr ge_expr ltgt_expr min_expr max_expr) fp?]
       ;; honor_snans
       [(eq_expr ne_expr unordered_expr ordered_expr unlt_expr unle_expr ungt_expr unge_expr uneq_expr) #f]
       [(negate_expr abs_expr conj_expr absu_expr) #f]
       [(plus_expr minus_expr mult_expr) fp?]
       [(complex_expr constructor) #f]
       ;; GCC 15 lists these with the constructors; GCC 12 takes the default
       [(vec_duplicate_expr paren_expr) (and (< (gcc-major-version st) 15) fp?)]
       [(cond_expr vec_cond_expr) #f]
       ;; any floating arithmetic may trap
       [else fp?])]))

(define (assign-op-could-trap? st g)
  (define code (gassign-code g))
  (cond
    [(eq? code 'cond_expr) #f]
    [else
     (define t (if (eq? (tree-code-class st code) 'tcc_comparison)
                   (tree-type (gassign-rhs1 g))
                   (tree-type (gassign-lhs g))))
     (operation-could-trap? st code (float-type? st t)
                            (and (eq? (gimple-rhs-class st code) 'binary) (gassign-rhs2 g)))]))
