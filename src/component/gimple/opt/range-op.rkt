#lang racket/base

;; ============================================================
;; opt: range operators (gcc/range-op.cc, GCC 15) for integer ranges
;; ============================================================
;;
;;   (ro-supported? code)
;;   (ro-fold st code type lh rh)      -> irange      fold_range
;;   (ro-op1 st code type lhs op2)     -> irange | #f op1_range
;;   (ro-op2 st code type lhs op1)     -> irange | #f op2_range
;;
;; TYPE is the result type for fold and the operand's type for op1 /
;; op2.  Unary operators get the varying range of TYPE as RH (what
;; fold_using_range passes).  Codes: plus, minus, mult, negate,
;; bit_not, nop / convert (operator_cast), the six comparisons,
;; bit_and / bit_ior / bit_xor, min, max, ssa_name (identity),
;; integer_cst, pointer_plus.  Pointers are ranges over their unsigned
;; bits (prange is not ported): pointer_plus knows nonzero / zero /
;; varying only; from GCC 15 a cast to a pointer gives one interval (the
;; bounds of the cast range, as prange::set does).
;;
;; The base fold_range (wi_fold_in_parts per pair, the union over pair
;; products, value_range_with_overflow, update_known_bitmask through
;; tree-ssa-ccp's bit_value_binop / bit_value_unop) is ported exactly.
;; No relation oracle: every relation is VREL_VARYING, so the relation
;; effects and relop_early_resolve's relation cases never apply.
;; lshift: operator_lshift::fold_range (wi_fold's in-bounds cross
;; product, a constant count as a wrapping multiplication).
;; rshift: operator_rshift::fold_range (the cross product; op1_range is
;; not ported).
;; trunc_mod: operator_trunc_mod (wi_fold: the constant case, then
;; |A % B| < |B| with the sign of A; op1_range / op2_range from a
;; positive or negative result; 12.5 to 15.2 the same, GCC 15 also
;; returning false for an undefined LHS).
;; Division: operator_div (trunc / exact / floor / ceil / round; 12.5 and
;; 15.2 alike) -- wi_cross_product over the divisor's negative and
;; positive parts, a zero divisor undefined, -INF / -1 = +INF when
;; overflow is undefined; operator_exact_divide::op1_range multiplies
;; by a nonzero singleton divisor.
;; Not ported: right shifts, abs, the widening operators,
;; operator_mult::op1_range's division path.
;; ============================================================

(require racket/list
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "irange.rkt"
         "bit-value.rkt"
         (only-in "relation.rkt" rel-union rel-intersect))

(provide ro-supported? ro-fold ro-op1 ro-op2 range-true range-false range-true-and-false
         wi-add wi-sub value-range-with-overflow)

(define supported
  '(plus_expr minus_expr mult_expr lshift_expr rshift_expr negate_expr bit_not_expr nop_expr convert_expr
    lt_expr le_expr gt_expr ge_expr eq_expr ne_expr bit_and_expr bit_ior_expr bit_xor_expr
    min_expr max_expr ssa_name integer_cst pointer_plus_expr trunc_mod_expr abs_expr absu_expr
    trunc_div_expr exact_div_expr floor_div_expr ceil_div_expr round_div_expr))
(define (ro-supported? code) (and (memq code supported) #t))

(define (bool-ti st) (tinfo st (boolean-type st)))
(define (range-true t) (ir-set t 1 1))
(define (range-false t) (ir-set t 0 0))
(define (range-true-and-false t) (ir-set t 0 1))

;; ------------------------------------------------------------
;; wide_int arithmetic with overflow kinds
;; ------------------------------------------------------------

(define (wrap x t) (from-pattern x t))
(define (ovf-kind x t) (cond [(> x (ti-max t)) 'overflow] [(< x (ti-min t)) 'underflow] [else 'none]))
(define (wi-add x y t) (define r (+ x y)) (values (wrap r t) (ovf-kind r t)))
(define (wi-sub x y t) (define r (- x y)) (values (wrap r t) (ovf-kind r t)))

;; value_range_from_overflowed_bounds
(define (range-from-overflowed-bounds t wmin wmax)
  (define tmin1 (wrap (+ wmax 1) t))
  (define tmax1 (wrap (- wmin 1) t))
  (define covers (or (< tmin1 wmax) (> tmax1 wmin)))
  (if (or covers (> tmin1 tmax1)) (ir-varying t) (ir-set-anti t tmin1 tmax1)))

;; value_range_with_overflow
(define (value-range-with-overflow t wmin wmax [min-ovf 'none] [max-ovf 'none])
  (cond
    [(and (= 1 (ti-prec t)) (not (= wmax wmin))) (ir-varying t)]
    [(ti-wraps t)
     (cond
       [(eq? (not (eq? min-ovf 'none)) (not (eq? max-ovf 'none)))
        (if (> wmin wmax) (ir-varying t) (ir-set t wmin wmax))]
       [(or (and (eq? min-ovf 'underflow) (eq? max-ovf 'none))
            (and (eq? max-ovf 'overflow) (eq? min-ovf 'none)))
        (range-from-overflowed-bounds t wmin wmax)]
       [else (ir-varying t)])]
    [else
     (cond
       [(or (and (eq? min-ovf 'overflow) (eq? max-ovf 'overflow))
            (and (eq? min-ovf 'underflow) (eq? max-ovf 'underflow)))
        (ir-undefined t)]
       [else
        (define lb (case min-ovf [(underflow) (ti-min t)] [(overflow) (ti-max t)] [else wmin]))
        (define ub (case max-ovf [(underflow) (ti-min t)] [(overflow) (ti-max t)] [else wmax]))
        (ir-set t lb ub)])]))

;; create_possibly_reversed_range
(define (possibly-reversed t lb ub)
  (if (> lb ub) (range-from-overflowed-bounds t lb ub) (ir-set t lb ub)))

;; ------------------------------------------------------------
;; wi_fold per operator
;; ------------------------------------------------------------

(define (wi-fold code t a b c d)          ; lh = [a, b], rh = [c, d]
  (case code
    [(plus_expr)
     (define-values (lo o1) (wi-add a c t)) (define-values (hi o2) (wi-add b d t))
     (value-range-with-overflow t lo hi o1 o2)]
    [(minus_expr)
     (define-values (lo o1) (wi-sub a d t)) (define-values (hi o2) (wi-sub b c t))
     (value-range-with-overflow t lo hi o1 o2)]
    [(min_expr) (value-range-with-overflow t (min a c) (min b d))]
    [(max_expr) (value-range-with-overflow t (max a c) (max b d))]
    [(mult_expr) (mult-fold t a b c d)]
    [(lshift_expr) (lshift-wi-fold t a b c d)]
    [(rshift_expr) (rshift-wi-fold t a b c d)]
    [(bit_and_expr) (and-fold t a b c d)]
    [(bit_ior_expr) (ior-fold t a b c d)]
    [(bit_xor_expr) (xor-fold t a b c d)]
    [(trunc_mod_expr) (trunc-mod-fold t a b c d)]
    [(trunc_div_expr exact_div_expr floor_div_expr ceil_div_expr round_div_expr) (div-fold code t a b c d)]
    [(abs_expr) (abs-fold t a b)]
    [(absu_expr) (absu-fold t a b)]
    [else (ir-varying t)]))

;; operator_abs::wi_fold (12.5 and 15.2 the same)
(define (abs-fold t a b)
  (define minv (ti-min t)) (define maxv (ti-max t))
  (cond
    ;; pass through LH for the easy cases
    [(or (ti-uns t) (>= a 0)) (ir-set t a b)]
    ;; -TYPE_MIN_VALUE = TYPE_MIN_VALUE with -fwrapv
    [(and (ti-wraps t) (= a minv)) (ir-varying t)]
    ;; ABS ([-MIN, -MIN]) stays [-MIN, -MIN] (PR37078)
    [(and (= a minv) (= b minv)) (ir-set t minv minv)]
    [else
     (define mn0 (if (= a minv) maxv (abs a)))
     (define mx0 (if (= b minv) maxv (abs b)))
     (define-values (mn mx)
       (cond
         ;; the range contains zero: the minimum is zero
         [(and (<= a 0) (>= b 0)) (values 0 (max mn0 mx0))]
         [(> mn0 mx0) (values mx0 mn0)]
         [else (values mn0 mx0)]))
     (if (> mn mx) (ir-set t 0 maxv) (ir-set t mn mx))]))

;; operator_absu::wi_fold: LH in the signed operand type, T unsigned
(define (absu-fold t a b)
  (cond
    [(>= a 0) (ir-set t a b)]
    [(>= b 0) (ir-set t 0 (max (abs a) (abs b)))]
    [else (ir-set t (abs b) (abs a))]))

;; cross_product_operator::wi_cross_product with OP: (x y) -> (values
;; res overflowed?); an overflow gives VARYING
(define (cross-product t op a b c d)
  (let/ec return
    (define (o x y) (let-values ([(r ov) (op x y)]) (when ov (return (ir-varying t))) r))
    (define cp1 (o a c))
    (define cp3 (if (= a b) cp1 (o b c)))
    (define cp2 (if (= c d) cp1 (o a d)))
    (define cp4 (if (= a b) cp2 (o b d)))
    (define-values (x1 x2) (if (> cp1 cp2) (values cp2 cp1) (values cp1 cp2)))
    (define-values (x3 x4) (if (> cp3 cp4) (values cp4 cp3) (values cp3 cp4)))
    (value-range-with-overflow t (min x1 x3) (max x2 x4))))

;; operator_div::wi_op_overflows: division by zero overflows; -INF / -1
;; is +INF when overflow is undefined, else an overflow
(define (div-op code t w0 w1)
  (cond
    [(zero? w1) (values 0 #t)]
    [else
     (define q
       (case code
         [(trunc_div_expr exact_div_expr) (quotient w0 w1)]
         [(floor_div_expr) (floor (/ w0 w1))]
         [(ceil_div_expr) (ceiling (/ w0 w1))]
         ;; wi::div_round: to nearest, halfway cases away from zero
         [(round_div_expr)
          (define tq (quotient w0 w1)) (define r (remainder w0 w1))
          (if (>= (* 2 (abs r)) (abs w1)) (+ tq (if (eq? (< w0 0) (< w1 0)) 1 -1)) tq)]))
     (cond
       [(eq? (ovf-kind q t) 'none) (values q #f)]
       [(not (ti-wraps t)) (values (ti-max t) #f)]
       [else (values (wrap q t) #t)])]))

;; operator_div::wi_fold
(define (div-fold code t a b c d)
  (define (op x y) (div-op code t x y))
  (cond
    ;; the divisor excludes zero: just divide
    [(not (and (<= c 0) (>= d 0))) (cross-product t op a b c d)]
    ;; definitely dividing by zero
    [(= c d 0) (ir-undefined t)]
    [else
     ;; [LB, -1] and [1, UB]
     (define r1 (if (< c 0) (cross-product t op a b c -1) (ir-undefined t)))
     (if (> d 0)
         (let-values ([(r _c) (ir-union r1 (cross-product t op a b 1 d))]) r)
         r1)]))

;; operator_trunc_mod::wi_fold; wide_int arithmetic wraps in the
;; precision of T
(define (trunc-mod-fold t a b c d)
  (define signed? (not (ti-uns t)))
  (cond
    ;; mod 0 is undefined
    [(= c d 0) (ir-undefined t)]
    ;; constants: wi::mod_trunc (no overflow unless MIN % -1)
    [(and (= a b) (= c d) (not (and signed? (= a (ti-min t)) (= c -1))))
     (define r (remainder a c))
     (ir-set t r r)]
    [else
     ;; ABS (A % B) < ABS (B) and either 0 <= A % B <= A or A <= A % B <= 0
     (define ub0 (wrap (- d 1) t))
     (define ub1 (if signed? (max ub0 (wrap (- -1 c) t)) ub0))
     (define lb
       (if signed?
           (max (wrap (- ub1) t) (if (> a 0) 0 a))
           0))
     (define ub (min ub1 (if (and signed? (< b 0)) 0 b)))
     (value-range-with-overflow t lb ub)]))

;; operator_mult::wi_op_overflows -> (values res overflowed?)
(define (mult-op t w0 w1)
  (define p (* w0 w1))
  (cond
    [(eq? (ovf-kind p t) 'none) (values p #f)]
    [(not (ti-wraps t))
     (values (if (or (ti-uns t) (eq? (< w0 0) (< w1 0))) (ti-max t) (ti-min t)) #f)]
    [else (values (wrap p t) #t)]))

(define (mult-fold t a b c d)
  (cond
    [(not (ti-wraps t)) (cross-product t (lambda (x y) (mult-op t x y)) a b c d)]
    [else
     ;; the widest2_int algorithm for wrapping types
     (define prec (ti-prec t))
     (define size (arithmetic-shift 1 prec)) (define sizem1 (sub1 size))
     (define-values (min0 max0) (if (and (ti-uns t) (< size (+ a b))) (values (- a size) (- b size)) (values a b)))
     (define-values (min1 max1) (if (and (ti-uns t) (< size (+ c d))) (values (- c size) (- d size)) (values c d)))
     (define ps (sort (list (* min0 min1) (* min0 max1) (* max0 min1) (* max0 max1)) <))
     (define prod0 (first ps)) (define prod3 (last ps))
     (cond
       [(>= (- prod3 prod0) sizem1)
        (cond
          [(and (ti-uns t) (= c d) (>= (exact-log2 c) 0) (> prec 1))
           (define-values (r _c) (ir-union (ir-set t c (ti-max t)) (ir-zero t)))
           r]
          [else (ir-varying t)])]
       [else (possibly-reversed t (wrap prod0 t) (wrap prod3 t))])]))

;; operator_lshift::wi_fold: LH = [a, b] shifted by [c, d] (c >= 0 after
;; get_shift_range); the cross product when only zeroes (or, unsigned,
;; only ones) are shifted out, else VARYING
(define (lshift-wi-fold t a b c d)
  (define prec (ti-prec t))
  (cond
    [(and (= c d) (= d 0)) (ir-set t a b)]
    [else
     (define overflow-pos (if (ti-uns t) prec (sub1 prec)))
     (define bound (to-pattern (arithmetic-shift 1 (- overflow-pos d)) prec))   ; wi::set_bit_in_zero
     (define complement (to-pattern (bitwise-not (- bound 1)) prec))
     (define in-bounds?
       (if (ti-uns t)
           (or (< b bound) (< complement a))
           (and (< b (from-pattern bound t)) (< (from-pattern complement t) a))))
     (cond
       [(not in-bounds?) (ir-varying t)]
       [else
        ;; cross_product_operator::wi_cross_product, operator_lshift::wi_op_overflows
        (define (op x y) (from-pattern (if (< y 0) (arithmetic-shift x y) (arithmetic-shift x y)) t))
        (define cp1 (op a c))
        (define cp3 (if (= a b) cp1 (op b c)))
        (define cp2 (if (= c d) cp1 (op a d)))
        (define cp4 (if (= a b) cp2 (op b d)))
        (define-values (x1 x2) (if (> cp1 cp2) (values cp2 cp1) (values cp1 cp2)))
        (define-values (x3 x4) (if (> cp3 cp4) (values cp4 cp3) (values cp3 cp4)))
        (value-range-with-overflow t (min x1 x3) (max x2 x4))])]))

;; operator_rshift::wi_fold: cross_product_operator::wi_cross_product
;; with wi_op_overflows an arithmetic (signed) or logical shift that never
;; overflows (the count is in [0, prec - 1] after get_shift_range)
(define (rshift-wi-fold t a b c d)
  (define (op x y) (arithmetic-shift x (- y)))
  (define cp1 (op a c))
  (define cp3 (if (= a b) cp1 (op b c)))
  (define cp2 (if (= c d) cp1 (op a d)))
  (define cp4 (if (= a b) cp2 (op b d)))
  (define-values (x1 x2) (if (> cp1 cp2) (values cp2 cp1) (values cp1 cp2)))
  (define-values (x3 x4) (if (> cp3 cp4) (values cp4 cp3) (values cp3 cp4)))
  (value-range-with-overflow t (min x1 x3) (max x2 x4)))

;; operator_rshift::fold_range: the base fold over the count limited to
;; [0, prec - 1] (get_shift_range); none left: zero, as for lshift
(define (rshift-fold t lh rh)
  (define rt (irange-ti rh))
  (cond
    [(ir-undefined? rh) rh]
    [else
     (define-values (sr _c) (ir-intersect (ir-set rt 0 (sub1 (ti-prec t))) rh))
     (if (ir-undefined? sr) (ir-zero t) (base-fold 'rshift_expr t lh sr))]))

;; operator_lshift::fold_range: the shift count limited to [0, prec - 1]
;; (get_shift_range; none left: zero); a constant count is a wrapping
;; multiplication by 1 << count
(define (lshift-fold t lh rh)
  (define rt (irange-ti rh))
  (cond
    [(ir-undefined? rh) rh]
    [else
     (define-values (sr _c) (ir-intersect (ir-set rt 0 (sub1 (ti-prec t))) rh))
     (cond
       [(ir-undefined? sr) (ir-zero t)]
       [(ir-singleton sr)
        => (lambda (k)
             (define tw (ti (ti-type t) (ti-prec t) (ti-uns t) #t))
             (define m (from-pattern (arithmetic-shift 1 k) t))
             (ir-cast-type (base-fold 'mult_expr tw lh (ir-const tw m)) t))]
       [else (base-fold 'lshift_expr t lh sr)])]))

;; wi_optimize_and_or -> irange or #f
(define (optimize-and-or code t a b c d)
  (define prec (ti-prec t))
  (define-values (mask lo hi)
    (cond [(= c d) (values c a b)] [(= a b) (values a c d)] [else (values #f #f #f)]))
  (cond
    [(not mask) #f]
    [else
     (define w0 (to-pattern (if (eq? code 'bit_ior_expr) (bitwise-not mask) mask) prec))
     (define-values (m n)
       (cond
         [(zero? w0) (values 0 prec)]
         [else
          (define n (let loop ([x w0] [k 0]) (if (odd? x) k (loop (arithmetic-shift x -1) (add1 k)))))
          (define w (to-pattern (bitwise-not (bitwise-ior w0 (mask-low n))) prec))
          (if (zero? w)
              (values (- prec n) n)
              (values (- (let loop ([x w] [k 0]) (if (odd? x) k (loop (arithmetic-shift x -1) (add1 k)))) n) n))]))
     (define new-mask* (to-pattern (bitwise-not (mask-low (+ m n))) prec))   ; wi::mask (m + n, true, prec)
     (cond
       [(not (= (bitwise-and new-mask* (to-pattern lo prec)) (bitwise-and new-mask* (to-pattern hi prec)))) #f]
       [else
        (define-values (rl ru)
          (if (eq? code 'bit_and_expr)
              (values (wrap (bitwise-and lo mask) t) (wrap (bitwise-and hi mask) t))
              (values (wrap (bitwise-ior lo mask) t) (wrap (bitwise-ior hi mask) t))))
        (define r (value-range-with-overflow t rl ru))
        (if (and (eq? code 'bit_ior_expr) (not (= mask 0)))
            (let-values ([(r2 _c) (ir-intersect r (ir-nonzero t))]) r2)
            r)])]))

;; wi_set_zero_nonzero_bits -> (values maybe-nonzero mustbe-nonzero), as patterns
(define (zero-nonzero-bits t lb ub)
  (define prec (ti-prec t))
  (cond
    [(= lb ub) (values (to-pattern lb prec) (to-pattern lb prec))]
    [(or (>= lb 0) (< ub 0))
     (define l (to-pattern lb prec)) (define u (to-pattern ub prec))
     (define xm (bitwise-xor l u))
     (define mz (bitwise-ior l u)) (define mb (bitwise-and l u))
     (if (zero? xm)
         (values mz mb)
         (let ([m (mask-low (sub1 (integer-length xm)))])
           (values (bitwise-ior mz m) (bitwise-and mb (bitwise-not m)))))]
    [else (values (sub1 (arithmetic-shift 1 prec)) 0)]))

;; wi_optimize_signed_bitwise_op -> irange or #f
(define (optimize-signed-bitwise t a b c d)
  (define prec (ti-prec t))
  (define (clrsb x) (clrsb-in x prec))          ; X is the signed value
  (define nc (min (clrsb a) (clrsb b) (clrsb c) (clrsb d)))
  (cond
    [(= nc 0) #f]
    [else
     (define rprec (- prec nc 1))
     (value-range-with-overflow t (wrap (mask-high rprec) t) (wrap (mask-low rprec) t))]))

(define (and-fold t a b c d)
  (or (optimize-and-or 'bit_and_expr t a b c d)
      (let ()
        (define-values (mz-l mb-l) (zero-nonzero-bits t a b))
        (define-values (mz-r mb-r) (zero-nonzero-bits t c d))
        (define lb0 (wrap (bitwise-and mb-l mb-r) t))
        (define ub0 (wrap (bitwise-and mz-l mz-r) t))
        (define ub1 (let* ([u ub0]
                           [u (if (and (< b 0) (< d 0)) (min u b d) u)]
                           [u (if (>= a 0) (min u b) u)]
                           [u (if (>= c 0) (min u d) u)])
                      u))
        (define-values (lb ub)
          (if (and (> lb0 ub1) (not (ti-uns t))
                   (or (and (= a b) (= a (ti-min t))) (and (= c d) (= c (ti-min t)))))
              (values (ti-min t) 0)
              (values lb0 ub1)))
        (cond
          [(> lb ub) (or (and (not (ti-uns t)) (optimize-signed-bitwise t a b c d)) (ir-varying t))]
          [else (value-range-with-overflow t lb ub)]))))

(define (ior-fold t a b c d)
  (or (optimize-and-or 'bit_ior_expr t a b c d)
      (let ()
        (define-values (mz-l mb-l) (zero-nonzero-bits t a b))
        (define-values (mz-r mb-r) (zero-nonzero-bits t c d))
        (define lb0 (wrap (bitwise-ior mb-l mb-r) t))
        (define ub (wrap (bitwise-ior mz-l mz-r) t))
        (define lb (let* ([l lb0]
                          [l (if (and (>= a 0) (>= c 0)) (max l a c) l)]
                          [l (if (< b 0) (max l a) l)]
                          [l (if (< d 0) (max l c) l)])
                     l))
        (cond
          [(> lb ub)
           (cond
             [(or (> a 0) (> c 0) (< b 0) (< d 0)) (ir-nonzero t)]
             [(and (not (ti-uns t)) (optimize-signed-bitwise t a b c d)) => values]
             [else (ir-varying t)])]
          [else (value-range-with-overflow t lb ub)]))))

(define (xor-fold t a b c d)
  (define prec (ti-prec t))
  (define-values (mz-l mb-l) (zero-nonzero-bits t a b))
  (define-values (mz-r mb-r) (zero-nonzero-bits t c d))
  (define zero-bits (to-pattern (bitwise-ior (bitwise-and mb-l mb-r) (bitwise-not (bitwise-ior mz-l mz-r))) prec))
  (define one-bits (to-pattern (bitwise-ior (bitwise-and mb-l (bitwise-not mz-r)) (bitwise-and mb-r (bitwise-not mz-l))) prec))
  (define ub (wrap (bitwise-not zero-bits) t))
  (define lb (wrap one-bits t))
  (define r
    (cond
      [(or (< lb 0) (>= ub 0)) (value-range-with-overflow t lb ub)]
      [(and (not (ti-uns t)) (optimize-signed-bitwise t a b c d)) => values]
      [else (ir-varying t)]))
  (if (or (< b c) (< d a) (not (= one-bits 0)))
      (let-values ([(r2 _c) (ir-intersect r (ir-nonzero t))]) r2)
      r))

;; wi_fold_in_parts
(define (fold-in-parts code t a b c d)
  (define rh-range (- d c)) (define lh-range (- b a))
  (define (u r1 r2) (let-values ([(r _c) (ir-union r1 r2)]) r))
  (cond
    [(and (> rh-range 0) (< rh-range 4))
     (let* ([r (fold-in-parts code t a b c c)]
            [r (if (> rh-range 1) (u r (fold-in-parts code t a b (+ c 1) (+ c 1))) r)]
            [r (if (= rh-range 3) (u r (fold-in-parts code t a b (+ c 2) (+ c 2))) r)])
       (u r (fold-in-parts code t a b d d)))]
    [(and (> lh-range 0) (< lh-range 4))
     (let* ([r (wi-fold code t a a c d)]
            [r (if (> lh-range 1) (u r (wi-fold code t (+ a 1) (+ a 1) c d)) r)]
            [r (if (= lh-range 3) (u r (wi-fold code t (+ a 2) (+ a 2) c d)) r)])
       (u r (wi-fold code t b b c d)))]
    [else (wi-fold code t a b c d)]))

;; update_known_bitmask (GCC >= 13: range_operator::fold_range calls it;
;; GCC 12's range-op computes no known bits).  The GCC major version of
;; the ro-fold / ro-op1 / ro-op2 call in progress:
(define current-ro-major (make-parameter 15))
(define unary-codes '(nop_expr convert_expr negate_expr bit_not_expr abs_expr absu_expr))
(define (update-known-bitmask r code lh rh)
  (cond
    [(< (current-ro-major) 13) r]
    [(or (ir-undefined? r) (ir-undefined? lh) (ir-undefined? rh) (ir-singleton r)) r]
    [else
     (define t (irange-ti r))
     (define prec (ti-prec t)) (define uns (ti-uns t))
     (define lt (irange-ti lh)) (define rt (irange-ti rh))
     (define lb (ir-get-bitmask lh)) (define rb (ir-get-bitmask rh))
     (define-values (v m)
       (if (memq code unary-codes)
           (bv-unop (if (memq code '(nop_expr convert_expr)) 'convert_expr code) uns prec
                    (ext (cdr lb) (ti-prec lt) (ti-uns lt)) (ext (car lb) (ti-prec lt) (ti-uns lt)) (ti-uns lt) (ti-prec lt))
           ;; widest_int::from (bits, TYPE_SIGN (result type))
           (bv-binop code uns prec
                     (ext (cdr lb) (ti-prec lt) uns) (ext (car lb) (ti-prec lt) uns) (ti-uns lt) (ti-prec lt)
                     (ext (cdr rb) (ti-prec rt) uns) (ext (car rb) (ti-prec rt) uns) (ti-uns rt) (ti-prec rt)
                     #:major (current-ro-major))))
     (define mask (to-pattern m prec))
     (define value (bitwise-and (to-pattern v prec) (to-pattern (bitwise-not mask) prec)))
     (ir-update-bitmask r (cons mask value))]))

;; range_operator::fold_range for the wi_fold based operators
(define (base-fold code t lh rh [rel 'varying])
  (cond
    [(or (ir-undefined? lh) (ir-undefined? rh)) (ir-varying t)]
    [else
     (define nl (ir-num-pairs lh)) (define nr (ir-num-pairs rh))
     (define r0
       (cond
         ;; equivalent operands with the same range: pairs of matching
         ;; elements (wi_fold_in_parts_equiv)
         [(and (memq rel '(eq pe8 pe16 pe32 pe64)) (ir-equal? lh rh))
          (let/ec return
            (for/fold ([r (ir-undefined t)]) ([p (in-list (irange-pairs lh))])
              (define limit (if (> (ir-num-pairs/u r) 32) 0 8))
              (define lb (car p)) (define ub (cdr p))
              (define tmp
                (if (and (>= (- ub lb) 0) (< (- ub lb) limit))
                    (for/fold ([acc (ir-undefined t)]) ([v (in-range lb (add1 ub))])
                      (let-values ([(u _c) (ir-union acc (wi-fold code t v v v v))]) u))
                    (wi-fold code t lb ub lb ub)))
              (define-values (r1 _c) (ir-union r tmp))
              (if (ir-varying? r1) (return r1) r1)))]
         [(or (and (= nl 1) (= nr 1)) (> (* nl nr) 12))
          (fold-in-parts code t (ir-lower lh) (ir-upper lh) (ir-lower rh) (ir-upper rh))]
         [else
          (let/ec return
            (for*/fold ([r (ir-undefined t)]) ([p (in-list (irange-pairs lh))] [q (in-list (irange-pairs rh))])
              (define-values (r1 _c) (ir-union r (fold-in-parts code t (car p) (cdr p) (car q) (cdr q))))
              (if (ir-varying? r1) (return r1) r1)))]))
     (define r (relation-effect code t r0 rel))
     (update-known-bitmask r code lh rh)]))

;; op1_op2_relation_effect: MINUS_EXPR (minus_op1_op2_relation_effect)
;; and BIT_XOR_EXPR narrow the result by the operands' relation
(define (relation-effect code t r rel)
  (define (isect x) (let-values ([(y _c) (ir-intersect r x)]) y))
  (define zero (ir-set t 0 0))
  (case code
    [(minus_expr)
     (case rel
       [(eq) (isect zero)]
       [(ne) (isect (ir-invert zero))]
       [(gt lt) (if (ti-wraps t) (isect (ir-invert zero)) (isect (if (eq? rel 'gt) (ir-set t 1 (ti-max t)) (ir-set t (ti-min t) -1))))]
       [(ge) (if (ti-wraps t) r (isect (ir-set t 0 (ti-max t))))]
       [(le) (if (ti-wraps t) r (isect (ir-set t (ti-min t) 0)))]
       [else r])]
    [(bit_xor_expr)
     (case rel
       [(eq) (isect zero)]
       [(ne) (isect (ir-nonzero t))]
       [else r])]
    [else r]))
(define (ir-num-pairs/u r) (if (ir-undefined? r) 0 (ir-num-pairs r)))

;; ------------------------------------------------------------
;; casts
;; ------------------------------------------------------------

(define (cast-fold-pair t inner-t lo hi)
  (define outer-prec (ti-prec t)) (define inner-prec (ti-prec inner-t))
  (define truncating (< outer-prec inner-prec))
  (cond
    [(and truncating
          (let* ([diff (from-pattern (- hi lo) inner-t)])
            (not (zero? (arithmetic-shift diff (- outer-prec))))))
     (ir-varying t)]
    [else
     (possibly-reversed t (from-pattern lo t) (from-pattern hi t))]))

(define (cast-fold t inner)
  (cond
    [(ir-undefined? inner) (ir-varying t)]
    [else
     (define it (irange-ti inner))
     (define ps (irange-pairs inner))
     ;; the union stops (without the bitmask update) once a later pair makes it varying
     (let/ec return
       (define r
         (for/fold ([r (cast-fold-pair t it (car (car ps)) (cdr (car ps)))]) ([p (in-list (cdr ps))])
           (define-values (r1 _c) (ir-union r (cast-fold-pair t it (car p) (cdr p))))
           (if (ir-varying? r1) (return r1) r1)))
       (update-known-bitmask r 'convert_expr inner (ir-varying t)))]))

;; operator_cast::op1_range (integral operands): T is the operand's type,
;; LHS the range of the cast's result, OP2 the operand's known range
(define (cast-op1 st t lhs op2)
  (define lt (irange-ti lhs))
  (define (isect a b) (let-values ([(x _c) (ir-intersect a b)]) x))
  (define (unite a b) (let-values ([(x _c) (ir-union a b)]) x))
  (cond
    [(ir-undefined? lhs) #f]
    [(< (ti-prec lt) (ti-prec t))
     ;; truncating cast
     (cond
       [(ir-varying? lhs) (isect (ir-varying t) op2)]
       [else
        (define prec (ti-prec t)) (define lprec (ti-prec lt))
        (define converted (cast-fold t (cast-fold (ti (ti-type lt) lprec #t #t) lhs)))
        (define lim (arithmetic-shift 1 lprec))
        (define r0 (unite (possibly-reversed t (from-pattern lim t) (from-pattern (mask-low (sub1 prec)) t)) converted))
        (define lim2 (to-pattern (bitwise-not (mask-low lprec)) prec))
        (define neg0 (base-fold 'plus_expr t converted (ir-const t (from-pattern lim2 t))))
        (define min-val (arithmetic-shift 1 (sub1 prec)))
        (define neg (if (= lim2 min-val) neg0 (unite neg0 (ir-set t (from-pattern min-val t) (from-pattern (sub1 lim2) t)))))
        (isect (unite r0 neg) op2)])]
    [else
     (define tmp (if (= (ti-prec lt) (ti-prec t)) lhs (isect (cast-fold lt (ir-varying t)) lhs)))
     (cast-fold t tmp)]))

;; ------------------------------------------------------------
;; comparisons
;; ------------------------------------------------------------

;; get_bool_state -> 'empty 'false 'true 'full
(define (bool-state lhs)
  (cond [(ir-undefined? lhs) 'empty]
        [(ir-zero? lhs) 'false]
        [(ir-contains? lhs 0) 'full]
        [else 'true]))

(define (build-lt t v) (if (= v (ti-min t)) (ir-undefined t) (ir-set t (ti-min t) (sub1 v))))
(define (build-le t v) (ir-set t (ti-min t) v))
(define (build-gt t v) (if (= v (ti-max t)) (ir-undefined t) (ir-set t (add1 v) (ti-max t))))
(define (build-ge t v) (ir-set t v (ti-max t)))

(define (compare-fold bt code op1 op2)
  (cond
    [(or (ir-undefined? op1) (ir-undefined? op2)) (ir-varying bt)]
    [else
     (case code
       [(eq_expr ne_expr)
        (define c1 (ir-singleton op1)) (define c2 (ir-singleton op2))
        (define is-eq (eq? code 'eq_expr))
        (cond
          [(and c1 c2) (if (eq? (= c1 c2) is-eq) (range-true bt) (range-false bt))]
          [else
           (define-values (tmp _c) (ir-intersect op1 op2))
           (cond
             [(or (ir-undefined? tmp)
                  (and c2 (not (bm-member? (irange-ti op1) (ir-get-bitmask op1) c2)))
                  (and c1 (not (bm-member? (irange-ti op2) (ir-get-bitmask op2) c1))))
              (if is-eq (range-false bt) (range-true bt))]
             [else (range-true-and-false bt)])])]
       [(lt_expr)
        (cond
          [(< (ir-upper op1) (ir-lower op2)) (range-true bt)]
          [(not (< (ir-lower op1) (ir-upper op2))) (range-false bt)]
          [(and (ir-zero? op2) (let ([t1 (irange-ti op1)]) (or (ti-uns t1) (not (bitwise-bit-set? (ir-nonzero-bits op1) (sub1 (ti-prec t1)))))))
           (range-false bt)]
          [else (range-true-and-false bt)])]
       [(le_expr)
        (cond [(<= (ir-upper op1) (ir-lower op2)) (range-true bt)]
              [(not (<= (ir-lower op1) (ir-upper op2))) (range-false bt)]
              [else (range-true-and-false bt)])]
       [(gt_expr)
        (cond [(> (ir-lower op1) (ir-upper op2)) (range-true bt)]
              [(not (> (ir-upper op1) (ir-lower op2))) (range-false bt)]
              [else (range-true-and-false bt)])]
       [(ge_expr)
        (cond [(>= (ir-lower op1) (ir-upper op2)) (range-true bt)]
              [(not (>= (ir-upper op1) (ir-lower op2))) (range-false bt)]
              [else (range-true-and-false bt)])])]))

;; op1_range of a comparison (OP2 is the other operand); op2_range uses
;; the swapped comparison with the same builder table
(define (compare-op1 t code lhs op2)
  (define st (bool-state lhs))
  (cond
    [(and (memq code '(lt_expr le_expr gt_expr ge_expr)) (ir-undefined? op2)) #f]
    [(eq? st 'empty) (ir-undefined t)]
    [(eq? st 'full) (ir-varying t)]
    [else
     (define true? (eq? st 'true))
     (case code
       [(eq_expr ne_expr)
        (define want-eq (if (eq? code 'eq_expr) true? (not true?)))
        (cond
          [want-eq (ir-cast-type op2 t)]
          [(and (not (ir-undefined? op2)) (ir-singleton op2)) (ir-invert (ir-cast-type op2 t))]
          [else (ir-varying t)])]
       [(lt_expr) (if true? (build-lt t (ir-upper op2)) (build-ge t (ir-lower op2)))]
       [(le_expr) (if true? (build-le t (ir-upper op2)) (build-gt t (ir-lower op2)))]
       [(gt_expr) (if true? (build-gt t (ir-lower op2)) (build-le t (ir-upper op2)))]
       [(ge_expr) (if true? (build-ge t (ir-lower op2)) (build-lt t (ir-upper op2)))])]))
(define (swap-cmp code)
  (case code [(lt_expr) 'gt_expr] [(gt_expr) 'lt_expr] [(le_expr) 'ge_expr] [(ge_expr) 'le_expr] [else code]))

;; ------------------------------------------------------------
;; bit_and op1_range (operator_bitwise_and)
;; ------------------------------------------------------------

(define (masked-increment val-in mask sgnbit prec)
  (define val (to-pattern (bitwise-xor val-in sgnbit) prec))
  (let loop ([i 0] [bit 1])
    (cond
      [(>= i prec) (to-pattern (bitwise-xor val sgnbit) prec)]
      [(zero? (bitwise-and mask bit)) (loop (add1 i) (* 2 bit))]
      [else
       (define res (bitwise-and (to-pattern (bitwise-and (+ val bit) (bitwise-not (sub1 bit))) prec) mask))
       (if (> res val) (to-pattern (bitwise-xor res sgnbit) prec) (loop (add1 i) (* 2 bit)))])))

(define (nonzero-from-mask t lhs)
  (if (or (ir-undefined? lhs) (ir-contains? lhs 0)) (ir-varying t) (ir-nonzero t)))

(define (and-simple-op1 t lhs op2)
  (cond
    [(not (ir-singleton op2)) (nonzero-from-mask t lhs)]
    [else
     (define prec (ti-prec t))
     (define cst2v (to-pattern (ir-lower op2) prec))
     (define cst2n (and (not (ti-uns t)) (< (ir-lower op2) 0)))
     (define sgnbit (if cst2n (arithmetic-shift 1 (sub1 prec)) 0))
     (define valv (to-pattern (ir-lower lhs) prec))
     (define-values (minv nothing?)
       (let ([m (bitwise-and valv cst2v)])
         (cond [(= m valv) (values m #f)]
               [else (define m2 (masked-increment valv cst2v sgnbit prec))
                     (values m2 (= m2 valv))])))
     (define maxv0 (mask-low (- prec (if cst2n 1 0))))
     (define r0 (if nothing? (ir-varying t) (possibly-reversed t (from-pattern minv t) (from-pattern maxv0 t))))
     (define valv2 (to-pattern (ir-upper lhs) prec))
     (define minv2 (bitwise-and valv2 cst2v))
     (let/ec return
       (define maxv1
         (cond [(= minv2 valv2) valv2]
               [else (define m (masked-increment valv2 cst2v sgnbit prec))
                     (when (= m valv2) (return (if nothing? (ir-undefined t) r0)))
                     (sub1 m)]))
       (define maxv (to-pattern (bitwise-ior maxv1 (bitwise-not cst2v)) prec))
       (define upper (possibly-reversed t (from-pattern sgnbit t) (from-pattern maxv t)))
       (let-values ([(r _c) (ir-intersect r0 upper)]) r))]))

(define (and-op1 st t lhs op2)
  (cond
    [(ir-undefined? lhs) #f]
    [(boolean-type-p st (ti-type t))
     (if (eq? (bool-state lhs) 'true) (range-true t) (range-true-and-false t))]
    [else
     (define r0
       (for/fold ([r (ir-undefined t)]) ([p (in-list (irange-pairs lhs))])
         (define-values (u _c) (ir-union r (and-simple-op1 t (ir-set (irange-ti lhs) (car p) (cdr p)) op2)))
         u))
     (define r1 (if (ir-undefined? r0) (nonzero-from-mask t lhs) r0))
     (define m (ir-singleton lhs))
     (cond
       [(and m (ir-equal? lhs op2))
        (ir-update-bitmask r1 (cons (to-pattern (bitwise-not m) (ti-prec t)) (to-pattern m (ti-prec t))))]
       [(and (ir-zero? lhs) (ir-singleton op2))
        (define nz (to-pattern (bitwise-not (ir-nonzero-bits op2)) (ti-prec t)))
        (define tmp (ir-set-nonzero-bits (ir-varying t) nz))
        (let-values ([(r _c) (ir-intersect r1 tmp)]) r)]
       [else r1])]))

(define (ior-op1 st t lhs op2)
  (cond
    [(ir-undefined? lhs) #f]
    [(boolean-type-p st (ti-type t))
     (if (eq? (bool-state lhs) 'false) (range-false t) (range-true-and-false t))]
    [(ir-zero? lhs) (ir-zero t)]
    [(and (not (ti-uns t)) (>= (ir-lower lhs) 0)) (ir-set t 0 (ti-max t))]
    [else (ir-varying t)]))

(define (xor-op1 st t lhs op2)
  (cond
    [(or (ir-undefined? lhs) (ir-varying? lhs)) lhs]
    [(boolean-type-p st (ti-type t))
     (case (bool-state lhs)
       [(true) (cond [(ir-varying? op2) (ir-varying t)]
                     [(ir-zero? op2) (range-true t)]
                     [(or (ir-undefined? op2) (ir-contains? op2 0)) (range-true-and-false t)]
                     [else (range-false t)])]
       [(false) (ir-cast-type op2 t)]
       [else (ir-varying t)])]
    [else (ir-varying t)]))

;; ------------------------------------------------------------
;; entry points
;; ------------------------------------------------------------

;; REL: the relation between the operands (relation_trio::op1_op2),
;; 'varying when none is known
(define (ro-fold st code type lh rh [rel 'varying])
  (parameterize ([current-ro-major (gcc-major-version st)]) (ro-fold* st code type lh rh rel)))
;; REL: the relation between the result and the solved operand
;; (relation_trio::lhs_op1 / lhs_op2), 'varying when none is known
(define (ro-op1 st code type lhs op2 [rel 'varying])
  (parameterize ([current-ro-major (gcc-major-version st)]) (ro-op1* st code type lhs op2 rel)))
(define (ro-op2 st code type lhs op1 [rel 'varying])
  (parameterize ([current-ro-major (gcc-major-version st)]) (ro-op2* st code type lhs op1 rel)))

;; adjust_op1_for_overflow: OP1 of an unsigned wrapping PLUS / MINUS by a
;; nonzero constant, given REL between the result and OP1 (LT / LE / GT /
;; GE): the operand range of the normal (non-wrapping) case when REL
;; agrees with it, else of the wrapping one (plus_minus_ranges)
(define (adjust-op1-for-overflow t r op2 rel add?)
  (define off0 (and (not (ir-undefined? op2)) (ir-singleton op2)))
  (cond
    [(or (ir-undefined? r) (not (ti-wraps t)) (not (ti-uns t))) r]
    [(not (memq rel '(lt le gt ge))) r]
    [(or (not off0) (= off0 0)) r]
    [else
     (define prec (ti-prec t))
     ;; the offset as a signed value: a + -2 is a - 2
     (define sv (if (>= off0 (arithmetic-shift 1 (sub1 prec))) (- off0 (arithmetic-shift 1 prec)) off0))
     (define-values (add2 off) (if (< sv 0) (values (not add?) (- sv)) (values add? sv)))
     (define-values (lb ub kind) (if add2 (values 0 (- (ti-max t) off) 'gt) (values off (ti-max t) 'lt)))
     (define normal (ir-set t lb ub))
     (define overflow (ir-set-anti t lb ub))
     (define-values (x _c) (ir-intersect r (if (eq? (rel-intersect kind rel) kind) normal overflow)))
     x]))

(define (ro-fold* st code type lh rh [rel 'varying])
  (define t (tinfo st type))
  (case code
    [(ssa_name integer_cst) (if (ir-undefined? lh) lh (ir-cast-type lh t))]
    ;; GCC >= 15: a pointer result is a prange, one interval
    ;; (operator_cast::fold_range into a prange: r.set (type,
    ;; lower_bound, upper_bound), then the bitmask of the cast range)
    [(nop_expr convert_expr)
     (define r (cast-fold t lh))
     (if (and (>= (current-ro-major) 15) (pointer-type-p st type) (ir-range? r) (> (ir-num-pairs r) 1))
         (ir-update-bitmask (ir-set t (ir-lower r) (ir-upper r)) (ir-get-bitmask r))
         r)]
    [(negate_expr) (if (or (ir-undefined? lh) (ir-undefined? rh)) (ir-varying t) (base-fold 'minus_expr t (ir-zero t) lh))]
    [(bit_not_expr)
     (cond
       [(or (ir-undefined? lh) (ir-undefined? rh)) (ir-varying t)]
       [(boolean-type-p st type) (if (ir-varying? lh) lh (ir-invert lh))]
       [else (base-fold 'minus_expr t (ir-const t -1) lh)])]
    [(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr)
     ;; relop_early_resolve: a known relation inside this one is true,
     ;; one disjoint from it false
     (define my (case code [(lt_expr) 'lt] [(le_expr) 'le] [(gt_expr) 'gt] [(ge_expr) 'ge] [(eq_expr) 'eq] [else 'ne]))
     (cond
       [(eq? (rel-union rel my) my) (range-true t)]
       [(eq? (rel-intersect rel my) 'undefined) (range-false t)]
       [else (compare-fold t code lh rh)])]
    [(lshift_expr) (lshift-fold t lh rh)]
    [(rshift_expr) (rshift-fold t lh rh)]
    [(pointer_plus_expr)
     (cond
       [(or (ir-undefined? lh) (ir-undefined? rh)) (ir-varying t)]
       [(and (= 0 (ir-lower lh) (ir-upper lh)) (= (ir-lower rh) (ir-upper rh))) (ir-const t (ir-lower rh))]
       ;; -fdelete-null-pointer-checks is on
       [(and (or (not (and (<= (ir-lower lh) 0) (>= (ir-upper lh) 0)))
                 (not (and (<= (ir-lower rh) 0) (>= (ir-upper rh) 0))))
             (not (ti-wraps t)))
        (ir-nonzero t)]
       [else (ir-varying t)])]
    [else (base-fold code t lh rh rel)]))

(define (ro-op1* st code type lhs op2 [rel 'varying])
  (define t (tinfo st type))
  (case code
    [(ssa_name) lhs]
    [(plus_expr) (if (ir-undefined? lhs) #f (adjust-op1-for-overflow t (ro-fold st 'minus_expr type lhs op2) op2 rel #t))]
    [(minus_expr) (if (ir-undefined? lhs) #f (adjust-op1-for-overflow t (ro-fold st 'plus_expr type lhs op2) op2 rel #f))]
    [(pointer_plus_expr) #f]
    [(negate_expr) (ro-fold st 'negate_expr type lhs op2)]
    [(bit_not_expr) (if (ir-undefined? lhs) #f (ro-fold st 'bit_not_expr type lhs op2))]
    [(nop_expr convert_expr) (cast-op1 st t lhs op2)]
    [(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr) (compare-op1 t code lhs op2)]
    [(bit_and_expr) (and-op1 st t lhs op2)]
    [(bit_ior_expr) (ior-op1 st t lhs op2)]
    [(bit_xor_expr) (xor-op1 st t lhs op2)]
    [(exact_div_expr)
     ;; operator_exact_divide::op1_range: LHS * a nonzero singleton OP2
     (if (and (not (ir-undefined? lhs)) (ir-singleton op2) (not (zero? (ir-lower op2))))
         (ro-fold* st 'mult_expr type lhs op2)
         #f)]
    [(trunc_mod_expr)
     ;; operator_trunc_mod::op1_range (PR 91029)
     (cond
       [(ir-undefined? lhs) #f]
       ;; (a % b) >= x && x > 0, then a >= x
       [(> (ir-lower lhs) 0) (ir-set t (ir-lower lhs) (ti-max t))]
       ;; (a % b) <= x && x < 0, then a <= x
       [(< (ir-upper lhs) 0) (ir-set t (ti-min t) (ir-upper lhs))]
       [else #f])]
    [(mult_expr)
     ;; operator_mult::op1_range: LHS / a nonzero singleton OP2 in a type
     ;; whose overflow does not wrap; GCC >= 13 also makes OP1 nonzero
     ;; when LHS excludes zero
     (cond
       [(or (ir-undefined? lhs) (ti-wraps t)) #f]
       [(and (ir-singleton op2) (not (= 0 (ir-singleton op2)))) (ro-fold* st 'trunc_div_expr type lhs op2)]
       [(and (>= (current-ro-major) 13) (not (ir-contains? lhs 0))) (ir-nonzero t)]
       [else #f])]
    [(rshift_expr) (rshift-op1 st type t lhs op2)]
    [else #f]))

;; operator_rshift::op1_range: for a singleton count K below the
;; precision, LHS refined by the fold of VARYING >> K, shifted back left
;; (LB), unioned with LB plus [0, 2^K - 1]; without zero in the refined
;; LHS the values below 2^K are excluded (GCC >= 13: an undefined LHS
;; gives no range)
(define (rshift-op1 st type t lhs op2)
  (define k (and (not (ir-undefined? op2)) (ir-singleton op2)))
  (cond
    [(and (>= (current-ro-major) 13) (ir-undefined? lhs)) #f]
    [(not k) #f]
    [(or (< k 0) (>= k (ti-prec t))) #f]
    [(= k 0) lhs]
    [else
     (define-values (refined _c) (ir-intersect (rshift-fold t (ir-varying t) op2) lhs))
     (cond
       [(ir-undefined? refined) (ir-undefined t)]
       [else
        (define lb (lshift-fold t refined op2))
        (define mask-range (ir-set t 0 (sub1 (arithmetic-shift 1 k))))
        (define ub (ro-fold* st 'plus_expr type lb mask-range))
        (define-values (r _c2) (ir-union lb ub))
        (if (ir-contains? refined 0)
            r
            (let-values ([(x _c3) (ir-intersect r (ir-invert mask-range))]) x))])]))

(define (ro-op2* st code type lhs op1 [rel 'varying])
  (define t (tinfo st type))
  (case code
    ;; operator_plus::op2_range: op1_range with the trio swapped
    [(plus_expr) (ro-op1 st 'plus_expr type lhs op1 rel)]
    [(minus_expr) (if (ir-undefined? lhs) #f (ro-fold st 'minus_expr type op1 lhs))]
    [(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr) (compare-op1 t (swap-cmp code) lhs op1)]
    [(bit_and_expr) (and-op1 st t lhs op1)]
    [(bit_ior_expr) (ior-op1 st t lhs op1)]
    [(bit_xor_expr) (xor-op1 st t lhs op1)]
    [(mult_expr) (ro-op1 st 'mult_expr type lhs op1)]
    [(trunc_mod_expr)
     ;; operator_trunc_mod::op2_range (PR 91029)
     (define lo (and (not (ir-undefined? lhs)) (ir-lower lhs)))
     (define hi (and lo (ir-upper lhs)))
     (cond
       [(not lo) #f]
       ;; (a % b) >= x && x > 0: b in ~[-x, x] (signed), b > x (unsigned)
       [(> lo 0)
        (cond
          [(not (ti-uns t)) (ir-set-anti t (- lo) lo)]
          [(< lo (ti-max t)) (ir-set t (add1 lo) (ti-max t))]
          [else #f])]
       ;; (a % b) <= x && x < 0: b in ~[x, -x]
       [(< hi 0) (if (> hi (ti-min t)) (ir-set-anti t hi (- hi)) #f)]
       [else #f])]
    [else #f]))
