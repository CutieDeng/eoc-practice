#lang racket/base

;; ============================================================
;; opt: floating point ranges (gcc/value-range.h / value-range.cc frange,
;; value-range-pretty-print.cc, range-op-float.cc), GCC 15
;; ============================================================
;; An frange is (frange kind type min max pos-nan neg-nan): KIND
;; 'undefined 'varying 'range 'nan, MIN / MAX REAL_VALUE_TYPEs
;; (real-value.rkt), the NaN flags whether a positive / negative NaN is
;; possible.  The options are -O1's: HONOR_NANS, HONOR_INFINITIES and
;; HONOR_SIGNED_ZEROS hold for every scalar float type, flag_trapping_math
;; is on, no format is composite.
;;   constructors: fr-undefined fr-varying fr-set fr-set-nan fr-of-cst
;;   queries: fr-undefined? fr-varying? fr-known-nan? fr-maybe-nan?
;;            fr-singleton fr-signbit fr-contains? fr-equal?
;;   operations: fr-union fr-intersect (-> (values range changed?))
;;   range-op: fr-fold-unary (negate_expr abs_expr ssa_name real_cst
;;             paren_expr) and fr-fold-compare (-> the boolean irange)
;;   (fr->string st r)   "[frange] double [0.0 (0x0.0p+0), +Inf] +NAN"
;; Not ported: the other range-op-float operators (arithmetic, the
;; unordered comparisons, op1_range / op2_range for GORI), relations.
;; ============================================================

(require "../state.rkt"
         "../tree.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         (only-in "../print.rkt" print-type)
         "real-value.rkt"
         "irange.rkt")
(provide (struct-out frange) frange-type? fr-undefined fr-varying fr-set fr-set-nan fr-of-cst fr-nonnegative
         fr-undefined? fr-varying? fr-known-nan? fr-maybe-nan? fr-singleton fr-signbit fr-contains? fr-equal?
         fr-union fr-intersect fr-update-nan fr-clear-nan fr->string fr-fold-unary fr-fold-compare)

(struct frange (kind type min max pos neg) #:transparent)

;; frange::supports_p: a scalar float type that is not decimal
(define (frange-type? st ty)
  (and ty (scalar-float-type-p st ty)
       (not (member (type-attr st ty 'mode #f) '("SD" "DD" "TD")))))

(define ninf (rv 'inf #t 0 #f))
(define pinf (rv 'inf #f 0 #f))
(define pzero (rv 'zero #f 0 #f))
(define mzero (rv 'zero #t 0 #f))
(define (fmt-of st ty) (mode-format (type-attr st ty 'mode #f)))

(define (fr-undefined) (frange 'undefined #f #f #f #f #f))
;; set_varying: [-Inf, +Inf] and both NaNs (HONOR_NANS, HONOR_INFINITIES)
(define (fr-varying ty) (frange 'varying ty ninf pinf #t #t))
(define (fr-undefined? r) (eq? (frange-kind r) 'undefined))
(define (fr-varying? r) (eq? (frange-kind r) 'varying))
(define (fr-known-nan? r) (eq? (frange-kind r) 'nan))
(define (fr-maybe-nan? r [sign 'any])
  (cond [(fr-undefined? r) #f]
        [(eq? sign 'any) (or (frange-pos r) (frange-neg r))]
        [sign (frange-neg r)]
        [else (frange-pos r)]))

(define (lt? a b) (rv-compare 'lt_expr a b))
(define (identical? a b) (rv-identical? a b))
(define (min-val? x) (identical? x ninf))
(define (max-val? x) (identical? x pinf))

;; normalize_kind
(define (normalize r)
  (case (frange-kind r)
    [(range) (if (and (min-val? (frange-min r)) (max-val? (frange-max r)) (frange-pos r) (frange-neg r))
                 (fr-varying (frange-type r))
                 r)]
    [(varying) (if (or (not (frange-pos r)) (not (frange-neg r)))
                   (struct-copy frange r [kind 'range] [min ninf] [max pinf])
                   r)]
    [(nan) (if (or (frange-pos r) (frange-neg r)) r (fr-undefined))]
    [else r]))

;; frange::set (TYPE, MIN, MAX, NAN-STATE) with VR_RANGE (signed zeros and
;; infinities honoured: the bounds stay as given)
(define (fr-set ty mn mx [pos #t] [neg #t])
  (normalize (frange 'range ty mn mx pos neg)))
;; set_nonnegative: [+0.0, +Inf], either NaN
(define (fr-nonnegative ty) (fr-set ty pzero pinf))
;; set_nan: VR_NAN with the given signs
(define (fr-set-nan ty [pos #t] [neg #t])
  (normalize (frange 'nan ty #f #f pos neg)))
;; get_tree_range of a REAL_CST: the value without NaN, a NaN of its sign
(define (fr-of-cst st t)
  (define x (rv-from-tree t (lambda (x k) (tree-attr x k #f))))
  (if (eq? (rv-cl x) 'nan)
      (fr-set-nan (tree-type t) (not (rv-sign x)) (rv-sign x))
      (fr-set (tree-type t) x x #f #f)))

(define (fr-update-nan r [sign 'any])
  (define-values (p n) (if (eq? sign 'any) (values #t #t) (values (not sign) sign)))
  (normalize (struct-copy frange r [pos p] [neg n])))
(define (fr-clear-nan r) (normalize (struct-copy frange r [pos #f] [neg #f])))

;; combine_zeros
(define (combine-zeros r o union?)
  (define (z? x) (eq? (rv-cl x) 'zero))
  (define mn (if (and (z? (frange-min r)) (z? (frange-min o)) (not (eq? (rv-sign (frange-min r)) (rv-sign (frange-min o)))))
                 (rv 'zero union? 0 #f) (frange-min r)))
  (define mx (if (and (z? (frange-max r)) (z? (frange-max o)) (not (eq? (rv-sign (frange-max r)) (rv-sign (frange-max o)))))
                 (rv 'zero (not union?) 0 #f) (frange-max r)))
  (define changed (or (not (eq? mn (frange-min r))) (not (eq? mx (frange-max r)))))
  (define r1 (struct-copy frange r [min mn] [max mx]))
  (cond
    [(and (not (rv-sign mn)) (rv-sign mx) (z? mn) (z? mx))
     ;; [+0, -0]: empty
     (values (if (fr-maybe-nan? r1) (struct-copy frange r1 [kind 'nan]) (fr-undefined)) #t)]
    [else (values r1 changed)]))

;; union_
(define (fr-union a b)
  (cond
    [(or (fr-undefined? b) (fr-varying? a)) (values a #f)]
    [(or (fr-undefined? a) (fr-varying? b)) (values b #t)]
    [(or (fr-known-nan? a) (fr-known-nan? b))
     ;; union_nans
     (define a1 (if (and (fr-known-nan? a) (not (eq? (frange-kind a) (frange-kind b))))
                    (struct-copy frange a [kind (frange-kind b)] [min (frange-min b)] [max (frange-max b)])
                    a))
     (define a2 (struct-copy frange a1 [pos (or (frange-pos a1) (frange-pos b))] [neg (or (frange-neg a1) (frange-neg b))]))
     (if (equal? a2 a) (values a #f) (values (normalize a2) #t))]
    [else
     (define mn (if (lt? (frange-min b) (frange-min a)) (frange-min b) (frange-min a)))
     (define mx (if (lt? (frange-max a) (frange-max b)) (frange-max b) (frange-max a)))
     (define r1 (struct-copy frange a [min mn] [max mx] [pos (or (frange-pos a) (frange-pos b))] [neg (or (frange-neg a) (frange-neg b))]))
     (define-values (r2 _z) (combine-zeros r1 b #t))
     (define r3 (normalize r2))
     (values r3 (not (equal? r3 a)))]))

;; intersect
(define (fr-intersect a b)
  (cond
    [(or (fr-undefined? a) (fr-varying? b)) (values a #f)]
    [(fr-undefined? b) (values (fr-undefined) #t)]
    [(fr-varying? a) (values b #t)]
    [(or (fr-known-nan? a) (fr-known-nan? b))
     (define p (and (frange-pos a) (frange-pos b))) (define n (and (frange-neg a) (frange-neg b)))
     (values (if (or p n) (frange 'nan (frange-type a) #f #f p n) (fr-undefined)) #t)]
    [else
     (define mn (if (lt? (frange-min a) (frange-min b)) (frange-min b) (frange-min a)))
     (define mx (if (lt? (frange-max b) (frange-max a)) (frange-max b) (frange-max a)))
     (define r1 (struct-copy frange a [min mn] [max mx] [pos (and (frange-pos a) (frange-pos b))] [neg (and (frange-neg a) (frange-neg b))]))
     (cond
       [(lt? mx mn) (values (if (fr-maybe-nan? r1) (struct-copy frange r1 [kind 'nan]) (fr-undefined)) #t)]
       [else
        (define-values (r2 _z) (combine-zeros r1 b #f))
        (define r3 (normalize r2))
        (values r3 (not (equal? r3 a)))])]))

;; operator==
(define (fr-equal? a b)
  (and (eq? (frange-kind a) (frange-kind b))
       (case (frange-kind a)
         [(undefined) #t]
         [(varying) #t]
         [(nan) (and (eq? (frange-pos a) (frange-pos b)) (eq? (frange-neg a) (frange-neg b)))]
         [else (and (identical? (frange-min a) (frange-min b)) (identical? (frange-max a) (frange-max b))
                    (eq? (frange-pos a) (frange-pos b)) (eq? (frange-neg a) (frange-neg b)))])))

;; internal_singleton_p: the value, or #f
(define (fr-singleton r)
  (and (eq? (frange-kind r) 'range) (identical? (frange-min r) (frange-max r)) (not (fr-maybe-nan? r))
       (frange-min r)))

;; signbit_p: 'pos / 'neg when the sign bit is known, else #f
(define (fr-signbit r)
  (cond
    [(fr-undefined? r) #f]
    [(and (frange-pos r) (frange-neg r)) #f]
    [(and (not (frange-pos r)) (not (frange-neg r)))
     (and (eq? (rv-sign (frange-min r)) (rv-sign (frange-max r))) (if (rv-sign (frange-min r)) 'neg 'pos))]
    [else
     (define s (frange-neg r))
     (and (or (fr-known-nan? r) (and (eq? s (rv-sign (frange-min r))) (eq? s (rv-sign (frange-max r)))))
          (if s 'neg 'pos))]))

;; contains_p
(define (fr-contains? r x)
  (cond
    [(fr-undefined? r) #f]
    [(fr-varying? r) #t]
    [(eq? (rv-cl x) 'nan)
     (cond [(and (not (frange-pos r)) (not (frange-neg r))) #f]
           [(and (frange-pos r) (frange-neg r)) #t]
           [else (eq? (frange-neg r) (rv-sign x))])]
    [(fr-known-nan? r) #f]
    [(and (rv-compare 'ge_expr x (frange-min r)) (rv-compare 'le_expr x (frange-max r)))
     (if (eq? (rv-cl x) 'zero)
         (or (eq? (rv-sign x) (rv-sign (frange-min r))) (eq? (rv-sign x) (rv-sign (frange-max r))))
         #t)]
    [else #f]))

;; ---- printing ----------------------------------------------------------------
(define (real-text x)
  (if (memq (rv-cl x) '(inf nan)) (rv->decimal x) (format "~a (~a)" (rv->decimal x) (rv->hex x))))
(define (nan-text r)
  (cond [(not (fr-maybe-nan? r)) ""]
        [(and (frange-pos r) (frange-neg r)) " +-NAN"]
        [(frange-neg r) " -NAN"]
        [else " +NAN"]))
(define (fr->string st r)
  (cond
    [(fr-undefined? r) "[frange] UNDEFINED"]
    [(fr-varying? r) (format "[frange] ~a VARYING~a" (print-type st (frange-type r)) (nan-text r))]
    [(fr-known-nan? r) (format "[frange] ~a []~a" (print-type st (frange-type r)) (nan-text r))]
    [else (format "[frange] ~a [~a, ~a]~a" (print-type st (frange-type r))
                  (real-text (frange-min r)) (real-text (frange-max r)) (nan-text r))]))

;; ---- range-op-float ------------------------------------------------------------
;; fold_range of a unary operation on OP1 into TYPE; #f for an operator
;; not ported (the caller takes VARYING)
(define (fr-fold-unary st code ty op1)
  (cond
    ;; operator_identity copies the operand; the others start with
    ;; empty_range_varying
    [(memq code '(ssa_name paren_expr real_cst)) op1]
    [(fr-undefined? op1) (and (memq code '(negate_expr abs_expr)) (fr-varying ty))]
    [else
     (case code
       [(ssa_name paren_expr real_cst) op1]
       [(negate_expr)
        (cond
          [(fr-known-nan? op1)
           (define s (nan-sign op1))
           (if s (fr-set-nan ty (eq? s 'neg) (eq? s 'pos)) (fr-set-nan ty))]
          [else
           (define r (fr-set ty (rv-neg (frange-max op1)) (rv-neg (frange-min op1))))
           (cond
             [(fr-maybe-nan? op1)
              (define s (nan-sign op1))
              (if s (fr-update-nan r (eq? s 'pos)) (fr-update-nan r))]
             [else (fr-clear-nan r)])])]
       [(abs_expr)
        (cond
          [(fr-known-nan? op1) (fr-set-nan ty #t #f)]
          [else
           (define lb (frange-min op1)) (define ub (frange-max op1))
           (cond
             [(and (rv-compare 'ge_expr lb pzero) (not (and (eq? (rv-cl lb) 'zero) (rv-sign lb))) (not (fr-maybe-nan? op1 #t)))
              op1]
             [else
              (define-values (mn mx)
                (let ([a (rv-abs lb)] [b (rv-abs ub)])
                  (cond
                    [(and (rv-compare 'le_expr lb pzero) (rv-compare 'ge_expr ub pzero))
                     (values pzero (if (rv-compare 'gt_expr a b) a b))]
                    [(rv-compare 'gt_expr a b) (values b a)]
                    [else (values a b)])))
              (define r (fr-set ty mn mx))
              (if (fr-maybe-nan? op1) (fr-update-nan r #f) (fr-clear-nan r))])])]
       [else #f])]))
;; nan_signbit_p: 'pos / 'neg when only one NaN sign is possible
(define (nan-sign r)
  (cond [(eq? (frange-pos r) (frange-neg r)) #f] [(frange-neg r) 'neg] [else 'pos]))

;; fold_range of a comparison of two franges into the boolean irange of
;; TYPE (no relation oracle: frelop_early_resolve only sees undefined
;; operands); #f for a code not ported
(define (fr-fold-compare st code ty op1 op2)
  (define t (tinfo st ty))
  (define (true) (ir-const t 1)) (define (false) (ir-const t 0))
  (define (both) (ir-set t 0 1))
  (define maybe-nan (or (fr-maybe-nan? op1) (fr-maybe-nan? op2)))
  (define (lo r) (frange-min r)) (define (hi r) (frange-max r))
  (define (z? x) (eq? (rv-cl x) 'zero))
  (cond
    ;; frelop_early_resolve: empty_range_varying
    [(or (fr-undefined? op1) (fr-undefined? op2)) (and (memq code '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr)) (ir-varying t))]
    [else
     (case code
       [(lt_expr le_expr gt_expr ge_expr)
        (define-values (fail-test true-test)
          (case code
            [(lt_expr) (values (lambda () (not (rv-compare 'lt_expr (lo op1) (hi op2)))) (lambda () (rv-compare 'lt_expr (hi op1) (lo op2))))]
            [(le_expr) (values (lambda () (not (rv-compare 'le_expr (lo op1) (hi op2)))) (lambda () (rv-compare 'le_expr (hi op1) (lo op2))))]
            [(gt_expr) (values (lambda () (not (rv-compare 'gt_expr (hi op1) (lo op2)))) (lambda () (rv-compare 'gt_expr (lo op1) (hi op2))))]
            [else (values (lambda () (not (rv-compare 'ge_expr (hi op1) (lo op2)))) (lambda () (rv-compare 'ge_expr (lo op1) (hi op2))))]))
        (cond
          [(or (fr-known-nan? op1) (fr-known-nan? op2) (fail-test)) (false)]
          [(and (not maybe-nan) (true-test)) (true)]
          [else (both)])]
       [(eq_expr ne_expr)
        (define eq?* (eq? code 'eq_expr))
        (define (yes) (if eq?* (true) (false))) (define (no) (if eq?* (false) (true)))
        (cond
          [(or (fr-known-nan? op1) (fr-known-nan? op2)) (no)]
          [(and (fr-singleton op1) (fr-singleton op2))
           (if (or (fr-equal? op1 op2) (and (z? (lo op1)) (z? (lo op2)))) (yes) (no))]
          [(and (z? (lo op1)) (z? (hi op1)) (z? (lo op2)) (z? (hi op2)) (not maybe-nan)) (yes)]
          [else
           (define-values (x _c) (fr-intersect op1 op2))
           (cond
             [(fr-undefined? x)
              (if (or (and (z? (hi op1)) (z? (lo op2))) (and (z? (lo op1)) (z? (hi op2)))) (both) (no))]
             [else (both)])])]
       [else #f])]))

(module+ test
  (require rackunit)
  (define ty 'double)
  (define one (rv-of-rational 1))
  (define two (rv-of-rational 2))
  (define (abs-of r) (fr-fold-unary #f 'abs_expr ty r))
  (define (neg-of r) (fr-fold-unary #f 'negate_expr ty r))
  ;; ABS of VARYING: [+0, +Inf] with a positive NaN
  (define a (abs-of (fr-varying ty)))
  (check-true (fr-equal? a (fr-set ty pzero pinf #t #f)))
  (check-equal? (fr-signbit a) 'pos)
  ;; NEGATE of that: [-Inf, -0] with a negative NaN
  (define n (neg-of a))
  (check-true (fr-equal? n (fr-set ty ninf mzero #f #t)))
  (check-equal? (fr-signbit n) 'neg)
  ;; their union is VARYING
  (let-values ([(u _c) (fr-union a n)]) (check-true (fr-varying? u)))
  ;; ABS of [-2, 1] without NaN: [0, 2]
  (check-true (fr-equal? (abs-of (fr-set ty (rv-neg two) one #f #f)) (fr-set ty pzero two #f #f)))
  ;; an undefined operand: identity keeps it, negate and abs give VARYING
  (check-true (fr-undefined? (fr-fold-unary #f 'ssa_name ty (fr-undefined))))
  (check-true (fr-varying? (abs-of (fr-undefined))))
  ;; [+0, +0] and [-0, -0] intersect to nothing
  (let-values ([(x _c) (fr-intersect (fr-set ty pzero pzero #f #f) (fr-set ty mzero mzero #f #f))])
    (check-true (fr-undefined? x)))
  (check-equal? (fr-singleton (fr-set ty two two #f #f)) two)
  (check-false (fr-singleton (fr-set ty two two #t #f))))
