#lang racket/base

;; ============================================================
;; opt: GCC 12's legacy value ranges with symbolic bounds
;; (value-range.cc legacy mode, value-range-equiv.cc, tree-vrp.cc and
;; vr-values.cc), as GCC 12's DOM sees them through evrp_range_analyzer
;; ============================================================
;;
;; A bound is an integer or a symbol: (lsym VERSION NEG INV), the SSA name
;; of VERSION [+ INV]
;; negated when NEG (get_single_symbol); INV #f is no invariant.  A range
;; is (lvr KIND MIN MAX EQUIV): KIND 'undefined 'varying 'range 'anti,
;; EQUIV the versions of the equivalent names (an immutable hasheqv set).
;; T is the type's tinfo (irange.rkt): TI-MIN / TI-MAX / TI-UNS / TI-WRAPS.
;;
;;   (lvr-set t lo hi [kind] [equiv])     irange::set (legacy) + equivs
;;   (lvr-intersect a b t)                value_range_equiv::intersect
;;   (compare-values t v1 v2)             compare_values: -2 -1 0 1 2
;;   (compare-ranges code a b t)          compare_ranges: 1 0 or #f
;;   (compare-range-with-value code r v t)
;;   (extract-for-comparison t var code limit var-vr limit-vr ptr?)
;;                                        extract_range_for_var_from_comparison_expr
;;   (plus-minus-fold code t a b)         extract_range_from_plus_minus_expr
;;   (symbolic-based-on? r name)          symbolic_range_based_on_p
;;
;; Not ported: NEGATE / POINTER_PLUS bounds built from trees, overflow
;; warnings, unions of ranges.
;; ============================================================

(require "irange.rkt")
(provide (struct-out lsym) (struct-out lvr) lvr-varying lvr-undefined lvr-set lvr-intersect lvr-equal?
         lvr-symbolic? compare-values compare-ranges compare-range-with-value
         extract-for-comparison extract-shifted plus-minus-fold symbolic-based-on? lvr-equiv-add)

(struct lsym (name neg inv) #:transparent)
(struct lvr (kind min max equiv) #:transparent)

(define empty-equiv (hasheqv))
(define (lvr-varying) (lvr 'varying #f #f empty-equiv))
(define (lvr-undefined) (lvr 'undefined #f #f empty-equiv))
(define (cst? b) (exact-integer? b))
(define (bound-equal? a b)
  (cond [(and (cst? a) (cst? b)) (= a b)]
        [(and (lsym? a) (lsym? b))
         (and (eqv? (lsym-name a) (lsym-name b)) (eq? (lsym-neg a) (lsym-neg b)) (eqv? (lsym-inv a) (lsym-inv b)))]
        [else #f]))
(define (lvr-symbolic? r) (and (memq (lvr-kind r) '(range anti)) (or (lsym? (lvr-min r)) (lsym? (lvr-max r)))))
(define (lvr-equal? a b)                          ; ignoring the equivalences
  (and (eq? (lvr-kind a) (lvr-kind b))
       (or (memq (lvr-kind a) '(undefined varying))
           (and (bound-equal? (lvr-min a) (lvr-min b)) (bound-equal? (lvr-max a) (lvr-max b))))))
(define (lvr-equiv-add r v other-equiv)
  (lvr (lvr-kind r) (lvr-min r) (lvr-max r)
       (for/fold ([e (hash-set (lvr-equiv r) v #t)]) ([k (in-hash-keys other-equiv)]) (hash-set e k #t))))

(define (wrap v t)
  (define p (ti-prec t))
  (define m (bitwise-and v (sub1 (arithmetic-shift 1 p))))
  (if (and (not (ti-uns t)) (bitwise-bit-set? m (sub1 p))) (- m (arithmetic-shift 1 p)) m))

;; irange::set in legacy mode
(define (lvr-set t lo hi [kind 'range] [equiv empty-equiv])
  (cond
    [(eq? kind 'undefined) (lvr-undefined)]
    [(eq? kind 'varying) (lvr 'varying #f #f equiv)]
    [(or (not (cst? lo)) (not (cst? hi))) (lvr kind lo hi equiv)]
    [else
     ;; swap_out_of_order_endpoints
     (define-values (lo1 hi1 kind1)
       (cond
         [(<= lo hi) (values lo hi kind)]
         [(= lo (add1 hi)) (values lo hi 'varying)]
         [else (values (add1 hi) (sub1 lo) (if (eq? kind 'range) 'anti 'range))]))
     (cond
       [(eq? kind1 'varying) (lvr 'varying #f #f equiv)]
       [(eq? kind1 'anti)
        (define is-min (= lo1 (ti-min t))) (define is-max (= hi1 (ti-max t)))
        (cond
          [(and is-min is-max) (lvr-undefined)]
          [is-min (normalize t (add1 hi1) (ti-max t) 'range equiv)]
          [is-max (normalize t (ti-min t) (sub1 lo1) 'range equiv)]
          [else (lvr 'anti lo1 hi1 equiv)])]
       [else (normalize t lo1 hi1 'range equiv)])]))
(define (normalize t lo hi kind equiv)
  (if (and (eq? kind 'range) (= lo (ti-min t)) (= hi (ti-max t))) (lvr 'varying #f #f equiv) (lvr kind lo hi equiv)))

;; ---- compare_values_warnv ---------------------------------------------

(define (compare-values t v1 v2)
  (define ovf-undefined (not (ti-wraps t)))
  (cond
    [(and (cst? v1) (cst? v2)) (cond [(< v1 v2) -1] [(= v1 v2) 0] [else 1])]
    [(and (lsym? v1) (lsym? v2))
     (cond
       [(not (and (eqv? (lsym-name v1) (lsym-name v2)) (eq? (lsym-neg v1) (lsym-neg v2)))) -2]
       [(eqv? (lsym-inv v1) (lsym-inv v2)) 0]
       [(not ovf-undefined) -2]
       [else (let ([a (or (lsym-inv v1) 0)] [b (or (lsym-inv v2) 0)]) (cond [(< a b) -1] [(= a b) 0] [else 1]))])]
    [else
     ;; a symbol with an invariant against a constant
     (define-values (s c c-first?) (if (lsym? v1) (values v1 v2 #f) (values v2 v1 #t)))
     (cond
       [(not (lsym-inv s)) -2]
       [(not ovf-undefined) -2]
       [else
        (define inv (lsym-inv s))
        (define diff (- c inv))
        ;; no overflow in CST - INV: NAME can be compared with it
        (cond
          [(not (eqv? (sgn 0 inv) (sgn diff c)))
           (define res (sgn c inv))
           (if c-first? res (- res))]
          [else -2])])]))
(define (sgn a b) (cond [(< a b) -1] [(= a b) 0] [else 1]))

;; operand_less_p: 1, 0 or -2
(define (operand-less t a b)
  (cond
    [(and (cst? a) (cst? b)) (if (< a b) 1 0)]
    ;; two plain SSA names: equal or incomparable
    [(and (lsym? a) (lsym? b) (not (lsym-inv a)) (not (lsym-inv b)) (not (lsym-neg a)) (not (lsym-neg b)))
     (if (eqv? (lsym-name a) (lsym-name b)) 0 -2)]
    [else (case (compare-values t a b) [(-1) 1] [(0 1) 0] [else -2])]))

;; ---- intersect_ranges -------------------------------------------------

(define (add1b t b) (if (cst? b) (wrap (add1 b) t) b))
(define (sub1b t b) (if (cst? b) (wrap (sub1 b) t) b))
(define (vmin? t b) (and (cst? b) (= b (ti-min t))))
(define (vmax? t b) (and (cst? b) (= b (ti-max t))))

;; -> (values kind min max)
(define (intersect-ranges t k0 mn0 mx0 k1 mn1 mx1)
  (define mineq (bound-equal? mn0 mn1))
  (define maxeq (bound-equal? mx0 mx1))
  (define (lt a b) (= 1 (operand-less t a b)))
  (define-values (k mn mx)
    (cond
      [(and mineq maxeq)
       (if (eq? k0 k1) (values k0 mn0 mx0) (values 'undefined #f #f))]
      [(or (lt mx0 mn1) (lt mx1 mn0))
       (cond
         [(and (eq? k0 'range) (eq? k1 'anti)) (values k0 mn0 mx0)]
         [(and (eq? k0 'anti) (eq? k1 'range)) (values k1 mn1 mx1)]
         [(and (eq? k0 'range) (eq? k1 'range)) (values 'undefined #f #f)]
         [else
          (cond
            [(and (cst? mx0) (cst? mn1) (lt mx0 mn1) (= 1 (- mn1 mx0))) (values k0 mn0 mx1)]
            [(and (cst? mx1) (cst? mn0) (lt mx1 mn0) (= 1 (- mn0 mx1))) (values k0 mn1 mx0)]
            [else (values k0 mn0 mx0)])])]
      [(and (or maxeq (lt mx1 mx0)) (or mineq (lt mn0 mn1)))
       ;; [ (  ) ]
       (cond
         [(and (eq? k0 'range) (eq? k1 'range)) (values k1 mn1 mx1)]
         [(and (eq? k0 'range) (eq? k1 'anti))
          (cond
            [mineq (values k0 (if (cst? mx1) (add1b t mx1) mx1) mx0)]
            [maxeq (values k0 mn0 (if (cst? mn1) (sub1b t mn1) mn1))]
            [(and (vmin? t mn0) (vmax? t mx0)) (values k1 mn1 mx1)]
            [else (values k0 mn0 mx0)])]
         [(and (eq? k0 'anti) (eq? k1 'anti)) (values k0 mn0 mx0)]
         [else (values 'undefined #f #f)])]
      [(and (or maxeq (lt mx0 mx1)) (or mineq (lt mn1 mn0)))
       ;; ( [  ] )
       (cond
         [(and (eq? k0 'range) (eq? k1 'range)) (values k0 mn0 mx0)]
         [(and (eq? k0 'anti) (eq? k1 'range))
          (cond
            [mineq (values 'range (if (cst? mx0) (add1b t mx0) mx0) mx1)]
            [maxeq (values 'range mn1 (if (cst? mn0) (sub1b t mn0) mn0))]
            [(and (vmin? t mn1) (vmax? t mx1)) (values k0 mn0 mx0)]
            [(and (cst? mn0) (cst? mx0) (= mn0 mx0 0) (>= (ti-prec t) 32) (cst? mn1) (cst? mx1)
                  (< (clz (wrap (- mx1 mn1) t) (ti-prec t)) (quotient (ti-prec t) 2)))
             (values k0 mn0 mx0)]
            [else (values k1 mn1 mx1)])]
         [(and (eq? k0 'anti) (eq? k1 'anti)) (values k1 mn1 mx1)]
         [else (values 'undefined #f #f)])]
      [(and (or (lt mn1 mx0) (bound-equal? mn1 mx0)) (lt mn0 mn1) (lt mx0 mx1))
       ;; [  (  ]  )
       (cond
         [(and (eq? k0 'anti) (eq? k1 'anti)) (values k0 mn0 mx1)]
         [(and (eq? k0 'range) (eq? k1 'range)) (values k0 mn1 mx0)]
         [(and (eq? k0 'range) (eq? k1 'anti)) (values k0 mn0 (if (cst? mn1) (sub1b t mn1) mn1))]
         [else (values 'range (if (cst? mx0) (add1b t mx0) mx0) mx1)])]
      [(and (or (lt mn0 mx1) (bound-equal? mn0 mx1)) (lt mn1 mn0) (lt mx1 mx0))
       ;; (  [  )  ]
       (cond
         [(and (eq? k0 'anti) (eq? k1 'anti)) (values k0 mn1 mx0)]
         [(and (eq? k0 'range) (eq? k1 'range)) (values k0 mn0 mx1)]
         [(and (eq? k0 'range) (eq? k1 'anti)) (values k0 (if (cst? mx1) (add1b t mx1) mx1) mx0)]
         [else (values 'range mn1 (if (cst? mn0) (sub1b t mn0) mn0))])]
      [else (values k0 mn0 mx0)]))
  ;; fallback: a constant singleton VR1 wins
  (cond
    [(eq? k 'undefined) (values k mn mx)]
    [(and (eq? k1 'range) (cst? mn1) (bound-equal? mn1 mx1)) (values k1 mn1 mx1)]
    [else (values k mn mx)]))
(define (clz v prec) (let loop ([i (sub1 prec)] [n 0]) (cond [(< i 0) n] [(bitwise-bit-set? (bitwise-and v (sub1 (arithmetic-shift 1 prec))) i) n] [else (loop (sub1 i) (add1 n))])))

;; value_range_equiv::intersect (A takes B)
(define (lvr-intersect a b t)
  (cond
    [(eq? (lvr-kind a) 'varying) b]
    [else
     (define r
       (cond
         [(eq? (lvr-kind b) 'varying) a]
         [(eq? (lvr-kind a) 'undefined) a]
         [(eq? (lvr-kind b) 'undefined) (lvr-undefined)]
         [else
          (define-values (k mn mx) (intersect-ranges t (lvr-kind a) (lvr-min a) (lvr-max a) (lvr-kind b) (lvr-min b) (lvr-max b)))
          (cond [(eq? k 'undefined) (lvr-undefined)]
                [(eq? k 'varying) a]
                [else (lvr-set t mn mx k (lvr-equiv a))])]))
     (cond
       [(memq (lvr-kind r) '(varying undefined)) (lvr (lvr-kind r) (lvr-min r) (lvr-max r) empty-equiv)]
       [else (lvr (lvr-kind r) (lvr-min r) (lvr-max r)
                  (for/fold ([e (lvr-equiv a)]) ([k (in-hash-keys (lvr-equiv b))]) (hash-set e k #t)))])]))

;; ---- comparisons --------------------------------------------------------

(define (compare-ranges code a b t)
  (cond
    [(or (memq (lvr-kind a) '(varying undefined)) (memq (lvr-kind b) '(varying undefined))) #f]
    [(or (eq? (lvr-kind a) 'anti) (eq? (lvr-kind b) 'anti))
     (cond
       [(and (eq? (lvr-kind a) 'anti) (eq? (lvr-kind b) 'anti)) #f]
       [(memq code '(gt_expr ge_expr lt_expr le_expr)) #f]
       [(and (= 0 (compare-values t (lvr-min a) (lvr-min b))) (= 0 (compare-values t (lvr-max a) (lvr-max b))))
        (if (eq? code 'ne_expr) 1 0)]
       [else #f])]
    [else
     (define-values (c v0 v1)
       (case code [(gt_expr) (values 'lt_expr b a)] [(ge_expr) (values 'le_expr b a)] [else (values code a b)]))
     (define (cv x y) (compare-values t x y))
     (case c
       [(eq_expr)
        (cond
          [(and (= 0 (cv (lvr-min v0) (lvr-max v0))) (= 0 (cv (lvr-min v1) (lvr-max v1))))
           (define cmin (cv (lvr-min v0) (lvr-min v1))) (define cmax (cv (lvr-max v0) (lvr-max v1)))
           (cond [(and (= cmin 0) (= cmax 0)) 1] [(and (not (= cmin -2)) (not (= cmax -2))) 0] [else #f])]
          [(or (= 1 (cv (lvr-min v0) (lvr-max v1))) (= 1 (cv (lvr-min v1) (lvr-max v0)))) 0]
          [else #f])]
       [(ne_expr)
        (define c1 (cv (lvr-max v0) (lvr-min v1))) (define c2 (cv (lvr-min v0) (lvr-max v1)))
        (cond
          [(or (and (= c1 -1) (= c2 -1)) (and (= c1 1) (= c2 1))) 1]
          [(and (= 0 (cv (lvr-min v0) (lvr-max v0))) (= 0 (cv (lvr-min v1) (lvr-max v1)))
                (= 0 (cv (lvr-min v0) (lvr-min v1))) (= 0 (cv (lvr-max v0) (lvr-max v1))))
           0]
          [else #f])]
       [else
        (define tst (cv (lvr-max v0) (lvr-min v1)))
        (cond
          [(or (and (eq? c 'lt_expr) (= tst -1)) (and (eq? c 'le_expr) (memv tst '(-1 0)))) 1]
          [else
           (define tst2 (cv (lvr-min v0) (lvr-max v1)))
           (if (or (and (eq? c 'lt_expr) (memv tst2 '(0 1))) (and (eq? c 'le_expr) (= tst2 1))) 0 #f)])])]))

;; irange::value_inside_range (legacy): 1, 0 or -2
(define (value-inside-range t r val)
  (case (lvr-kind r)
    [(varying) 1]
    [(undefined) 0]
    [else
     (define cmp1 (operand-less t val (lvr-min r)))
     (cond
       [(= cmp1 -2) -2]
       [(= cmp1 1) (if (eq? (lvr-kind r) 'range) 0 1)]
       [else
        (define cmp2 (operand-less t (lvr-max r) val))
        (cond
          [(= cmp2 -2) -2]
          [(eq? (lvr-kind r) 'range) (if (= cmp2 1) 0 1)]
          [else cmp2])])]))

;; compare_range_with_value (VAL an integer or a symbol)
(define (compare-range-with-value code r val t)
  (define (cv x y) (compare-values t x y))
  (cond
    [(memq (lvr-kind r) '(varying undefined)) #f]
    [(eq? (lvr-kind r) 'anti)
     (cond
       [(memq code '(gt_expr ge_expr lt_expr le_expr)) #f]
       ;; !may_contain_p (value_inside_range on the legacy bounds)
       [(eqv? 0 (value-inside-range t r val)) (if (eq? code 'ne_expr) 1 0)]
       [else #f])]
    [else
     (case code
       [(eq_expr)
        (cond
          [(= 0 (cv (lvr-min r) (lvr-max r)))
           (define c (cv (lvr-min r) val))
           (cond [(= c 0) 1] [(memv c '(-1 1 2)) 0] [else #f])]
          [(or (= -1 (cv val (lvr-min r))) (= -1 (cv (lvr-max r) val))) 0]
          [else #f])]
       [(ne_expr)
        (cond
          [(or (= -1 (cv (lvr-max r) val)) (= 1 (cv (lvr-min r) val))) 1]
          [(and (= 0 (cv (lvr-min r) (lvr-max r))) (= 0 (cv (lvr-min r) val))) 0]
          [else #f])]
       [(lt_expr le_expr)
        (define tst (cv (lvr-max r) val))
        (cond
          [(or (and (eq? code 'lt_expr) (= tst -1)) (and (eq? code 'le_expr) (memv tst '(-1 0)))) 1]
          [else
           (define tst2 (cv (lvr-min r) val))
           (if (or (and (eq? code 'lt_expr) (memv tst2 '(0 1))) (and (eq? code 'le_expr) (= tst2 1))) 0 #f)])]
       [(gt_expr ge_expr)
        (define tst (cv (lvr-min r) val))
        (cond
          [(or (and (eq? code 'gt_expr) (= tst 1)) (and (eq? code 'ge_expr) (memv tst '(0 1)))) 1]
          [else
           (define tst2 (cv (lvr-max r) val))
           (if (or (and (eq? code 'gt_expr) (memv tst2 '(-1 0))) (and (eq? code 'ge_expr) (= tst2 -1))) 0 #f)])]
       [else #f])]))

;; ---- extract_range_for_var_from_comparison_expr --------------------------

;; NAME + DELTA as a bound (fold_build2 of a symbol or a constant)
(define (bound+ t b delta)
  (cond
    [(cst? b) (wrap (+ b delta) t)]
    [(lsym? b) (lsym (lsym-name b) (lsym-neg b) (let ([i (wrap (+ (or (lsym-inv b) 0) delta) t)]) (if (= i 0) #f i)))]
    [else (lsym b #f (wrap delta t))]))
;; LIMIT: an integer or (lsym VERSION #f #f)
(define (as-bound x) x)

;; VAR CODE LIMIT (LIMIT an integer or an SSA name); VAR-VR, LIMIT-VR the
;; current ranges (LIMIT-VR #f for a constant)
(define (extract-for-comparison t var-ver code limit var-vr limit-vr0 ptr? [limit-ver #f])
  (cond
    [(and ptr? (not (memq code '(eq_expr ne_expr)))) (lvr-varying)]
    [else
     (define limit-vr
       (and limit-vr0
            (not (memq (lvr-kind limit-vr0) '(undefined varying)))
            (or (not (lvr-symbolic? limit-vr0))
                (and (eq? (lvr-kind limit-vr0) 'range) (bound-equal? (lvr-min limit-vr0) (lvr-max limit-vr0))))
            limit-vr0))
     (define equiv0 (hash-set (lvr-equiv var-vr) var-ver #t))
     (define lb (as-bound limit))
     (define r
       (case code
         [(eq_expr)
          (define base (if limit-vr
                           (lvr-set t (lvr-min limit-vr) (lvr-max limit-vr) (lvr-kind limit-vr) equiv0)
                           (lvr-set t lb lb 'range equiv0)))
          (if limit-ver
              (lvr (lvr-kind base) (lvr-min base) (lvr-max base)
                   (for/fold ([e (hash-set (lvr-equiv base) limit-ver #t)]) ([k (in-hash-keys (if limit-vr0 (lvr-equiv limit-vr0) empty-equiv))]) (hash-set e k #t)))
              base)]
         [(ne_expr)
          (define-values (mn mx)
            (if (and limit-vr (eq? (lvr-kind limit-vr) 'range) (= 0 (compare-values t (lvr-min limit-vr) (lvr-max limit-vr))))
                (values (lvr-min limit-vr) (lvr-max limit-vr))
                (values lb lb)))
          (define-values (mn2 mx2) (if (and (vmin? t mn) (vmax? t mx)) (values lb lb) (values mn mx)))
          (lvr-set t mn2 mx2 'anti equiv0)]
         [(le_expr lt_expr)
          (define mn (ti-min t))
          (define mx (if (or (not limit-vr) (eq? (lvr-kind limit-vr) 'anti)) lb (lvr-max limit-vr)))
          (cond
            [(and (eq? code 'lt_expr) (= 0 (compare-values t mx mn))) (lvr 'varying #f #f equiv0)]
            [else (lvr-set t mn (if (eq? code 'lt_expr) (bound+ t mx -1) mx) 'range equiv0)])]
         [(ge_expr gt_expr)
          (define mx (ti-max t))
          (define mn (if (or (not limit-vr) (eq? (lvr-kind limit-vr) 'anti)) lb (lvr-min limit-vr)))
          (cond
            [(and (eq? code 'gt_expr) (= 0 (compare-values t mn mx))) (lvr 'varying #f #f equiv0)]
            [else (lvr-set t (if (eq? code 'gt_expr) (bound+ t mn 1) mn) mx 'range equiv0)])]
         [else (lvr-varying)]))
     (lvr-intersect r var-vr t)]))

;; extract_range_for_var_from_comparison_expr's range test (T) VAR + SHIFT
;; CODE LIMIT (CODE LE or GT; ET the expression type T): VAR in
;; [-SHIFT, LIMIT - SHIFT] modulo T, fitted to VAR's type (an anti-range
;; for GT), intersected with VAR's range
(define (extract-shifted t var-ver code limit shift et var-vr)
  (define mask (sub1 (arithmetic-shift 1 (ti-prec et))))
  (define mn0 (bitwise-and (- shift) mask))
  (define mx0 (bitwise-and (+ limit mn0) mask))
  (define equiv0 (hash-set (lvr-equiv var-vr) var-ver #t))
  (define r (lvr-set t (wrap mn0 t) (wrap mx0 t) (if (eq? code 'le_expr) 'range 'anti) equiv0))
  (lvr-intersect r var-vr t))

;; ---- extract_range_from_plus_minus_expr (VR_RANGE operands) ----------------

(define (split-bound b) ; -> (values sym neg inv-or-0); SYM #f for a constant
  (if (lsym? b) (values (lsym-name b) (lsym-neg b) (or (lsym-inv b) 0)) (values #f #f b)))
(define (plus-minus-fold code t a b)
  (define minus? (eq? code 'minus_expr))
  (define (as-range r) (if (eq? (lvr-kind r) 'varying) (lvr 'range (ti-min t) (ti-max t) empty-equiv) r))
  (define ra (as-range a)) (define rb (as-range b))
  (cond
    [(not (and (eq? (lvr-kind ra) 'range) (eq? (lvr-kind rb) 'range))) (lvr-varying)]
    [else
     (define min-op0 (lvr-min ra)) (define min-op1 (if minus? (lvr-max rb) (lvr-min rb)))
     (define max-op0 (lvr-max ra)) (define max-op1 (if minus? (lvr-min rb) (lvr-max rb)))
     (define-values (smin0 nmin0 imin0) (split-bound min-op0))
     (define-values (smin1 nmin1 imin1) (split-bound min-op1))
     (define-values (smax0 nmax0 imax0) (split-bound max-op0))
     (define-values (smax1 nmax1 imax1) (split-bound max-op1))
     (define (pair-ok? s0 n0 s1 n1) (or (not (and s0 s1)) (and (eqv? s0 s1) (eq? n0 (if minus? n1 (not n1))))))
     (cond
       [(not (and (pair-ok? smin0 nmin0 smin1 nmin1) (pair-ok? smax0 nmax0 smax1 nmax1))) (lvr-varying)]
       [else
        (define (combine i0 i1) (if minus? (- i0 i1) (+ i0 i1)))
        (define (ovf v) (cond [(> v (ti-max t)) 'over] [(< v (ti-min t)) 'under] [else #f]))
        (define wmin (combine imin0 imin1)) (define wmax (combine imax0 imax1))
        (define min-ovf (ovf wmin)) (define max-ovf (ovf wmax))
        (cond
          [(and (or (not (eqv? smin0 smin1)) (not (eqv? smax0 smax1)))
                (or min-ovf max-ovf (and (not (bound-equal? min-op0 max-op0)) (not (bound-equal? min-op1 max-op1)))))
           (lvr-varying)]
          [else
           ;; set_value_range_with_overflow
           (define-values (kind lo hi)
             (cond
               [(ti-wraps t)
                (define tmin (wrap wmin t)) (define tmax (wrap wmax t))
                (cond
                  [(eq? (and min-ovf #t) (and max-ovf #t))
                   (if (> tmin tmax) (values 'varying #f #f) (values 'range tmin tmax))]
                  [(or (and (eq? min-ovf 'under) (not max-ovf)) (and (eq? max-ovf 'over) (not min-ovf)))
                   (define lo2 (wrap (add1 tmax) t)) (define hi2 (wrap (sub1 tmin) t))
                   (define covers (or (< lo2 tmax) (> hi2 tmin)))
                   (if (or covers (> lo2 hi2)) (values 'varying #f #f) (values 'anti lo2 hi2))]
                  [else (values 'varying #f #f)])]
               [else
                (define (clamp w o) (case o [(under) (ti-min t)] [(over) (ti-max t)] [else w]))
                (values 'range (clamp wmin min-ovf) (clamp wmax max-ovf))]))
           (cond
             [(eq? kind 'varying) (lvr-varying)]
             [else
              ;; adjust_symbolic_bound
              (define (adjust bound s0 s1 n0 n1)
                (cond
                  [(eqv? s0 s1) bound]
                  [s0 (lsym s0 n0 (if (= bound 0) #f bound))]
                  [(or (not minus?) n1 (ti-wraps t)) (lsym s1 (not (eq? n1 minus?)) (if (= bound 0) #f bound))]
                  [else #f]))
              (define mn (adjust lo smin0 smin1 nmin0 nmin1))
              (define mx (adjust hi smax0 smax1 nmax0 nmax1))
              (cond
                [(or (not mn) (not mx)) (lvr-varying)]
                [else
                 (define c (compare-values t mn mx))
                 (if (or (= c -2) (= c 1)) (lvr-varying) (lvr-set t mn mx kind))])])])])]))

;; symbolic_range_based_on_p
(define (symbolic-based-on? r name)
  (define (has b) (cond [(cst? b) 'no] [(and (lsym? b) (eqv? (lsym-name b) name)) 'yes] [else #f]))
  (and (memq (lvr-kind r) '(range anti))
       (let ([a (has (lvr-min r))] [b (has (lvr-max r))])
         (and a b (or (eq? a 'yes) (eq? b 'yes))))))
