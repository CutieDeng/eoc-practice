#lang racket/base

;; ============================================================
;; opt: constant folding of GIMPLE statements (the subset of
;; gimple_simplify / fold_binary / fold_unary that works on constants)
;; ============================================================
;;
;; GCC's gimple_simplify is generated from match.pd; its constant
;; folding goes through const_binop / const_unop (fold-const.cc).  This
;; module ports that constant part for integral and pointer types:
;;
;;   (gimple-simplify-const st g valueize) -> tree or #f
;;      the statement's result as a constant once its operands are
;;      valueized (SSA names replaced by VALUEIZE), or #f
;;   (fold-const-binop st code type a b) / (fold-const-unop st code type a)
;;   fold-const-aggregate-ref: re-exported from ../gimple-fold.rkt
;;
;; REAL_CST operands (real-value.rkt): const_binop's PLUS / MINUS / MULT
;; / RDIV / MIN / MAX with real_arithmetic and real_convert, the
;; flag_trapping_math refusals (division by zero, a NaN or an overflow
;; from ordinary operands), fold_relational_const, NEGATE / ABS, the
;; conversions of fold_convert_const (a NaN or out-of-range value to an
;; integer sets TREE_OVERFLOW: GCC 15's GIMPLE folders do not take it,
;; GCC 12's take the saturated value).
;; Not ported: match.pd identities (x + 0, x * 1, x & -1, ...), vectors,
;; overflow flags, saturating/rounding divisions.
;; ============================================================

(require racket/math
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         (only-in "../gimple-fold.rkt" fold-const-aggregate-ref)
         (only-in "real-value.rkt" rv rv-cl rv-sign rv-sig? rv-from-tree rv-arith rv-round rv-compare rv-neg rv-abs
                  rv->flonum mode-format rv-unknown? rv-trunc rv-integer-value))

(provide fold-const-aggregate-ref gimple-simplify-const fold-const-binop fold-const-unop fold-const-compare
         type-precision* type-unsigned?*)

(define (icst? t) (and t (eq? (tree-code t) 'integer_cst)))
;; TYPE_PRECISION / TYPE_SIGN as the constant folder sees them (pointers
;; are 64-bit unsigned; the dump carries no precision for them)
(define (type-precision* st ty) (or (type-attr st ty 'precision #f) 64))
(define (type-unsigned?* st ty) (or (pointer-type-p st ty) (and (type-attr st ty 'unsigned #f) #t)))

;; the truncated value fits TYPE (no TREE_OVERFLOW)
(define (int-from-real/fits st type x)
  (and (memq (rv-cl x) '(zero normal))
       (let ([n (if (eq? (rv-cl x) 'zero) 0 (rv-integer-value (rv-trunc x)))]
             [prec (type-attr st type 'precision 64)] [uns (type-attr st type 'unsigned #f)])
         (if uns (<= 0 n (sub1 (expt 2 prec))) (<= (- (expt 2 (sub1 prec))) n (sub1 (expt 2 (sub1 prec))))))))
;; REAL_CST values and trees
(define (rcst? t) (and t (Tree? t) (eq? (tree-code t) 'real_cst)))
(define (real-of t) (with-handlers ([rv-unknown? (lambda (_) #f)]) (rv-from-tree t (lambda (x k) (tree-attr x k #f)))))
(define (build-real st type x)
  (define fl (rv->flonum x))
  (and fl (make-tree 'real_cst #:type type #:attrs (list (cons 'real fl) (cons 'constant #t)))))
(define (real-format st type) (with-handlers ([rv-unknown? (lambda (_) #f)]) (mode-format (type-attr st type 'mode #f))))
;; const_binop on two REAL_CSTs (the type of the first)
(define (real-const-binop st code a b)
  (define d1 (real-of a)) (define d2 (real-of b))
  (define type (tree-type a))
  (define f (real-format st type))
  (define (nan? x) (eq? (rv-cl x) 'nan)) (define (inf? x) (eq? (rv-cl x) 'inf))
  (cond
    [(not (and d1 d2 f (memq code '(plus_expr minus_expr mult_expr rdiv_expr min_expr max_expr)))) #f]
    [(and (eq? code 'rdiv_expr) (rv-compare 'eq_expr d2 (rv 'zero #f 0 #f))) #f]
    ;; a NaN operand is the result (made quiet)
    [(nan? d1) (build-real st type (struct-copy rv d1 [sig? #f]))]
    [(nan? d2) (build-real st type (struct-copy rv d2 [sig? #f]))]
    [else
     (define value
       (case code
         [(min_expr) (if (rv-compare 'lt_expr d1 d2) d1 d2)]
         [(max_expr) (if (rv-compare 'lt_expr d1 d2) d2 d1)]
         [else (let-values ([(v _i) (rv-arith code d1 d2)]) v)]))
     (define result (rv-round value f))
     (cond
       [(nan? result) #f]
       [(and (inf? result) (not (inf? d1)) (not (inf? d2))) #f]
       [else (build-real st type result)])]))
;; fold_relational_const on two REAL_CSTs
(define (real-const-compare st code type a b)
  (define c0 (real-of a)) (define c1 (real-of b))
  (cond
    [(not (and c0 c1)) #f]
    [(or (eq? (rv-cl c0) 'nan) (eq? (rv-cl c1) 'nan))
     (case code
       [(eq_expr ordered_expr) (build-int-cst st type 0)]
       [(ne_expr unordered_expr unlt_expr unle_expr ungt_expr unge_expr uneq_expr) (build-int-cst st type 1)]
       [else #f])]                                   ; flag_trapping_math
    [(memq code '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr unordered_expr ordered_expr
                  unlt_expr unle_expr ungt_expr unge_expr uneq_expr ltgt_expr))
     (build-int-cst st type (if (rv-compare code c0 c1) 1 0))]
    [else #f]))

(define (fold-const-compare st code type a b)
  (if (and (rcst? a) (rcst? b))
      (real-const-compare st code type a b)
      (fold-const-compare/int st code type a b)))
(define (fold-const-compare/int st code type a b)
  (and (icst? a) (icst? b)
       (let ([x (integer-cst-value a)] [y (integer-cst-value b)])
         (define r
           (case code
             [(lt_expr) (< x y)] [(le_expr) (<= x y)] [(gt_expr) (> x y)] [(ge_expr) (>= x y)]
             [(eq_expr) (= x y)] [(ne_expr) (not (= x y))]
             [else 'unknown]))
         (and (boolean? r) (build-int-cst st type (if r 1 0))))))

;; const_binop (integral): #f when not foldable (division by zero, bad shift)
(define (fold-const-binop st code type a b)
  (cond
    [(memq code '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr)) (fold-const-compare st code type a b)]
    [(and (rcst? a) (rcst? b)) (real-const-binop st code a b)]
    [(not (and (icst? a) (icst? b))) #f]
    [(not (or (integral-type-p st type) (pointer-type-p st type))) #f]
    [else
     (define x (integer-cst-value a)) (define y (integer-cst-value b))
     (define prec (type-precision* st type))
     (define (wrap n) (build-int-cst st type n))
     (case code
       [(plus_expr pointer_plus_expr) (wrap (+ x y))]
       [(minus_expr pointer_diff_expr) (wrap (- x y))]
       [(mult_expr) (wrap (* x y))]
       [(bit_and_expr) (wrap (bitwise-and x y))]
       [(bit_ior_expr) (wrap (bitwise-ior x y))]
       [(bit_xor_expr) (wrap (bitwise-xor x y))]
       [(min_expr) (wrap (min x y))]
       [(max_expr) (wrap (max x y))]
       [(trunc_div_expr exact_div_expr) (and (not (zero? y)) (wrap (quotient x y)))]
       [(trunc_mod_expr) (and (not (zero? y)) (wrap (remainder x y)))]
       [(floor_div_expr) (and (not (zero? y)) (wrap (floor (/ x y))))]
       [(floor_mod_expr) (and (not (zero? y)) (wrap (modulo x y)))]
       [(ceil_div_expr) (and (not (zero? y)) (wrap (ceiling (/ x y))))]
       [(lshift_expr) (and (<= 0 y) (< y prec) (wrap (arithmetic-shift x y)))]
       [(rshift_expr) (and (<= 0 y) (< y prec) (wrap (arithmetic-shift x (- y))))]
       [(lrotate_expr rrotate_expr)
        (and (<= 0 y) (< y prec)
             (let* ([ux (bitwise-and x (sub1 (arithmetic-shift 1 prec)))]
                    [n (if (eq? code 'lrotate_expr) y (- prec y))])
               (wrap (bitwise-and (bitwise-ior (arithmetic-shift ux n) (arithmetic-shift ux (- n prec)))
                                  (sub1 (arithmetic-shift 1 prec))))))]
       [else #f])]))

;; const_unop (integral)
(define (fold-const-unop st code type a)
  (cond
    ;; fold_negate_const / fold_abs_const of a REAL_CST
    [(and (rcst? a) (memq code '(negate_expr abs_expr)) (real-of a))
     => (lambda (x) (build-real st type (if (eq? code 'negate_expr) (rv-neg x) (rv-abs x))))]
    ;; fold_convert_const: REAL_CST to an integer (fold_convert_const_int_from_real)
    [(and (rcst? a) (memq code '(nop_expr convert_expr fix_trunc_expr)) (integral-type-p st type) (real-of a))
     ;; GCC 12 takes the saturated value; GCC 15 leaves the overflowed
     ;; constant (13 and 14 not checked)
     => (lambda (x) (and (or (< (gcc-major-version st) 15) (int-from-real/fits st type x))
                         (build-int-cst st type (int-from-real st type x))))]
    ;; REAL_CST to a float type (fold_convert_const_real_from_real)
    [(and (rcst? a) (memq code '(nop_expr convert_expr)) (scalar-float-type-p st type) (real-of a))
     => (lambda (x)
          (define same? (equal? (type-attr st type 'mode #f) (type-attr st (tree-type a) 'mode #f)))
          (define f (real-format st type))
          (and (or same? f) (build-real st type (if same? x (rv-round x f)))))]
    ;; INTEGER_CST to a float type (build_real_from_int_cst)
    [(and (icst? a) (memq code '(float_expr nop_expr convert_expr)) (scalar-float-type-p st type))
     (real-from-int st type (integer-cst-value a))]
    [(not (icst? a)) #f]
    [(not (or (integral-type-p st type) (pointer-type-p st type))) #f]
    [else
     (define x (integer-cst-value a))
     (case code
       [(negate_expr) (build-int-cst st type (- x))]
       [(bit_not_expr) (build-int-cst st type (bitwise-not x))]
       [(abs_expr absu_expr) (build-int-cst st type (abs x))]
       [(nop_expr convert_expr fix_trunc_expr)
        (and (or (integral-type-p st (tree-type a)) (pointer-type-p st (tree-type a)))
             (build-int-cst st type x))]
       [else #f])]))

;; gimple_simplify on a statement whose operands are valueized first
(define (gimple-simplify-const st g valueize)
  (cond
    [(gcond? g)
     (fold-const-compare st (gcond-code g) (boolean-type st) (valueize (gcond-lhs g)) (valueize (gcond-rhs g)))]
    [(gassign? g)
     (define code (gassign-code g))
     (define type (tree-type (gassign-lhs g)))
     (case (gimple-rhs-class st code)
       [(unary) (fold-const-unop st code type (valueize (gassign-rhs1 g)))]
       [(binary) (fold-const-binop st code type (valueize (gassign-rhs1 g)) (valueize (gassign-rhs2 g)))]
       [else #f])]
    [else #f]))

