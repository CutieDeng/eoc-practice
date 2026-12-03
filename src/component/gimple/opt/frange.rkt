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
;;             paren_expr), fr-fold-binary (range_operator::fold_range
;;             with the rv_fold of plus / minus / mult / rdiv and
;;             frange_arithmetic; VARYING for the other operators) and
;;             fr-fold-compare (-> the boolean irange)
;;   (fr->string st r)   "[frange] double [0.0 (0x0.0p+0), +Inf] +NAN"
;;   (fr-op-range st code ty lhs other [rel] [op2?])  op1_range / op2_range
;;             for GORI: the comparisons (get_bool_state, build_lt / le /
;;             gt / ge), identity, negate, abs, and plus / minus / mult /
;;             rdiv through float_widen_lhs_range and
;;             float_binary_op_range_finish
;;   The unordered comparisons (u< u<= u> u>= u== <> ord unord) fold
;;   and solve as foperator_unordered_lt ... / _ordered / _unordered /
;;   _ltgt do.
;; Not ported: relations other than a name with itself (VREL_EQ).
;; ============================================================

(require "../state.rkt"
         "../tree.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         (only-in "../print.rkt" print-type)
         "real-value.rkt"
         "irange.rkt"
         (only-in "relation.rkt" rel-union rel-intersect))
(provide (struct-out frange) frange-type? fr-undefined fr-varying fr-set fr-set-nan fr-of-cst fr-nonnegative
         fr-undefined? fr-varying? fr-known-nan? fr-maybe-nan? fr-singleton fr-signbit fr-contains? fr-equal?
         fr-union fr-intersect fr-update-nan fr-clear-nan fr->string fr-fold-unary fr-fold-compare fr-fold-binary fr-op-range)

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
;; the unordered comparisons (foperator_unordered_lt ... / _ordered /
;; _unordered / _ltgt::fold_range): the ordered fold on the operands without
;; their NaNs, widened to TRUE_AND_FALSE when a NaN is possible and the
;; ordered answer is not TRUE (for LTGT: not FALSE)
(define unordered-base '((unlt_expr . lt_expr) (unle_expr . le_expr) (ungt_expr . gt_expr)
                         (unge_expr . ge_expr) (uneq_expr . eq_expr) (ltgt_expr . ne_expr)))
(define (no-nan r) (if (fr-maybe-nan? r) (fr-clear-nan r) r))
(define (fr-fold-compare st code ty op1 op2 [rel 'varying])
  (define t (tinfo st ty))
  (define maybe-nan (or (fr-maybe-nan? op1) (fr-maybe-nan? op2)))
  (define known-nan (or (fr-known-nan? op1) (fr-known-nan? op2)))
  (case code
    [(unordered_expr ordered_expr)
     ;; no empty_range_varying: an UNDEFINED operand is not a NaN
     (define un? (eq? code 'unordered_expr))
     (cond [known-nan (ir-const t (if un? 1 0))]
           [(not maybe-nan) (ir-const t (if un? 0 1))]
           [else (ir-set t 0 1)])]
    [(unlt_expr unle_expr ungt_expr unge_expr uneq_expr ltgt_expr)
     (define ltgt? (eq? code 'ltgt_expr))
     (cond
       [known-nan (ir-const t (if ltgt? 0 1))]
       [else
        (define r (fr-fold-compare/ordered st (cdr (assq code unordered-base)) ty (no-nan op1) (no-nan op2) rel))
        (cond [(not r) #f]
              [(or (not maybe-nan) (ir-equal? r (ir-const t (if ltgt? 0 1)))) r]
              [else (ir-set t 0 1)])])]
    [else (fr-fold-compare/ordered st code ty op1 op2 rel)]))
;; frelop_early_resolve with the operands' relation REL (NE_EXPR: a known
;; VREL_NE is TRUE even with NaNs, a VREL_EQ with a possible NaN is left
;; to the fold), then the fold
(define (fr-fold-compare/ordered st code ty op1 op2 [rel 'varying])
  (define t (tinfo st ty))
  (define my (case code [(lt_expr) 'lt] [(le_expr) 'le] [(gt_expr) 'gt] [(ge_expr) 'ge] [(eq_expr) 'eq] [(ne_expr) 'ne] [else #f]))
  (define maybe-nan (or (fr-maybe-nan? op1) (fr-maybe-nan? op2)))
  (cond
    [(not my) (fr-fold-compare/ordered* st code ty op1 op2)]
    [(and (eq? my 'ne) (eq? rel 'ne)) (ir-const t 1)]
    [(and (eq? my 'ne) (eq? rel 'eq) maybe-nan) (fr-fold-compare/ordered* st code ty op1 op2)]
    [(and (not maybe-nan) (eq? (rel-union rel my) my)) (ir-const t 1)]
    [(eq? (rel-intersect rel my) 'undefined) (ir-const t 0)]
    [else (fr-fold-compare/ordered* st code ty op1 op2)]))
(define (fr-fold-compare/ordered* st code ty op1 op2)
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

;; ---- range-op-float: binary arithmetic --------------------------------------------
;; frange_arithmetic: the operation rounded to the type's format, moved one
;; step toward INF (-Inf for a lower bound) when the rounding may have gone
;; the other way (no -frounding-math, no composite format)
(define (fr-arith code f a b low?)
  (define inf (if low? ninf pinf))
  (define-values (value inexact) (rv-arith code a b))
  (define result (rv-round value f))
  (define round?
    (cond
      [(and (eq? (rv-cl result) 'inf) (eq? (rv-sign result) (not low?)) (not (eq? (rv-cl value) 'inf)))
       ;; [+INF, +INF] rather than [MAX, +INF] unless the inexact value
       ;; lies within the last ulp beyond MAX
       (cond
         [(not inexact) #f]
         [else
          (define tmp (rv-nextafter result inf f))
          (define-values (tmp2 _i) (rv-arith 'minus_expr value tmp))
          (not (and (not (eq? (and (rv-sign tmp2) #t) low?))
                    (>= (- (rv-exp tmp2) (rv-exp tmp)) (- 2 (fmt-p f)))))])]
      [low? (not (lt? result value))]
      [else (not (lt? value result))]))
  (if (and round? (or inexact (not (identical? result value))))
      (rv-nextafter result inf f)
      result))

(define (real-zero? x) (eq? (rv-cl x) 'zero))
(define (real-neg? x) (and (rv-sign x) #t))
(define (real-inf? x [sign 'any]) (and (eq? (rv-cl x) 'inf) (or (eq? sign 'any) (eq? (rv-sign x) sign))))
(define (real-nan? x) (eq? (rv-cl x) 'nan))
(define (zero-p lb ub) (and (real-zero? lb) (real-zero? ub)))
(define (contains-zero-p lb ub) (and (rv-compare 'le_expr lb pzero) (rv-compare 'ge_expr ub pzero)))
(define (singleton-inf-p lb ub) (and (real-inf? lb) (real-inf? ub (real-neg? lb))))
(define (signbit-known-p a b c d)
  (cond [(and (eq? (real-neg? a) (real-neg? b)) (eq? (real-neg? c) (real-neg? d)))
         (if (eq? (real-neg? a) (real-neg? d)) 1 -1)]
        [else 0]))
(define (zero-range sk) (values (if (<= sk 0) (if (< sk 0) mzero mzero) pzero) (if (< sk 0) mzero pzero)))
(define (inf-range sk) (cond [(> sk 0) (values pinf pinf)] [(< sk 0) (values ninf ninf)] [else (values ninf pinf)]))
(define (zero-to-inf-range sk) (cond [(> sk 0) (values pzero pinf)] [(< sk 0) (values ninf mzero)] [else (values ninf pinf)]))
(define (set-nan-state ty lb ub nan?) (fr-set ty lb ub nan? nan?))

;; operator_plus / operator_minus::rv_fold
(define (rv-fold-plus/minus ty f minus? a b c d)
  (define-values (lb ub)
    (if minus?
        (values (fr-arith 'minus_expr f a d #t) (fr-arith 'minus_expr f b c #f))
        (values (fr-arith 'plus_expr f a c #t) (fr-arith 'plus_expr f b d #f))))
  (define maybe-nan
    (if minus?
        (or (and (real-inf? b #f) (real-inf? d #f)) (and (real-inf? a #t) (real-inf? c #t)))
        (or (and (real-inf? a #t) (real-inf? d #f)) (and (real-inf? b #f) (real-inf? c #t)))))
  (cond
    [(and (real-nan? lb) (real-nan? ub)) (fr-set-nan ty)]
    [else (set-nan-state ty (if (real-nan? lb) ninf lb) (if (and (not (real-nan? lb)) (real-nan? ub)) pinf ub) maybe-nan)]))

;; find_range: the smallest of CP[0..3] and the largest of CP[4..7], -0 below +0
(define (find-range cp)
  (for/fold ([lb (vector-ref cp 0)] [ub (vector-ref cp 4)]) ([i (in-range 1 4)])
    (define x (vector-ref cp i)) (define y (vector-ref cp (+ i 4)))
    (values (if (or (lt? x lb) (and (real-zero? lb) (real-zero? x) (real-neg? x))) x lb)
            (if (or (lt? ub y) (and (real-zero? ub) (real-neg? ub) (real-zero? y) (not (real-neg? y)))) y ub))))

;; operator_mult::rv_fold; SQUARE? for VREL_EQ operands
(define (rv-fold-mult ty f square0? a b c d)
  (define square? (and square0? (rv-compare 'eq_expr a c) (rv-compare 'eq_expr b d)
                       (eq? (real-neg? a) (real-neg? c)) (eq? (real-neg? b) (real-neg? d))))
  (define sk (signbit-known-p a b c d))
  (define (cross)
    (define cp (make-vector 8 #f))
    (define (m! i x y low?) (vector-set! cp i (fr-arith 'mult_expr f x y low?)))
    (m! 0 a c #t) (m! 4 a c #f)
    (cond
      [square?
       (vector-set! cp 1 (if (contains-zero-p a b) (if (eq? (real-neg? a) (real-neg? b)) pzero mzero) (vector-ref cp 0)))
       (vector-set! cp 2 (vector-ref cp 0))
       (vector-set! cp 5 (vector-ref cp 4)) (vector-set! cp 6 (vector-ref cp 4))]
      [else (m! 1 a d #t) (m! 5 a d #f) (m! 2 b c #t) (m! 6 b c #f)])
    (m! 3 b d #t) (m! 7 b d #f)
    (define-values (lb ub) (find-range cp))
    (set-nan-state ty lb ub #f))
  (cond
    [square? (cross)]
    [(or (and (zero-p a b) (singleton-inf-p c d)) (and (zero-p c d) (singleton-inf-p a b))) (fr-set-nan ty)]
    [(or (and (contains-zero-p a b) (or (real-inf? c) (real-inf? d)))
         (and (contains-zero-p c d) (or (real-inf? a) (real-inf? b))))
     (define-values (lb ub)
       (cond [(or (singleton-inf-p a b) (singleton-inf-p c d)) (inf-range sk)]
             [(or (zero-p a b) (zero-p c d)) (zero-range sk)]
             [else (zero-to-inf-range sk)]))
     (set-nan-state ty lb ub #t)]
    [else (cross)]))

;; foperator_div::rv_fold
(define (rv-fold-div ty f a b c d)
  (cond
    [(or (and (zero-p a b) (zero-p c d)) (and (singleton-inf-p a b) (singleton-inf-p c d))) (fr-set-nan ty)]
    [else
     (define maybe-nan (or (and (contains-zero-p a b) (contains-zero-p c d))
                           (and (or (real-inf? a) (real-inf? b)) (or (real-inf? c) (real-inf? d)))))
     (define sk (signbit-known-p a b c d))
     (cond
       [(or (zero-p a b) (singleton-inf-p c d)) (let-values ([(lb ub) (zero-range sk)]) (set-nan-state ty lb ub maybe-nan))]
       [(or (zero-p c d) (singleton-inf-p a b)) (let-values ([(lb ub) (inf-range sk)]) (set-nan-state ty lb ub maybe-nan))]
       [maybe-nan (let-values ([(lb ub) (zero-to-inf-range sk)]) (set-nan-state ty lb ub #t))]
       [else
        (define cp (vector (fr-arith 'rdiv_expr f a c #t) (fr-arith 'rdiv_expr f a d #t)
                           (fr-arith 'rdiv_expr f b c #t) (fr-arith 'rdiv_expr f b d #t)
                           (fr-arith 'rdiv_expr f a c #f) (fr-arith 'rdiv_expr f a d #f)
                           (fr-arith 'rdiv_expr f b c #f) (fr-arith 'rdiv_expr f b d #f)))
        (define-values (lb0 ub0) (find-range cp))
        (define z? (contains-zero-p c d))
        (set-nan-state ty (if (and z? (<= sk 0)) ninf lb0) (if (and z? (>= sk 0)) pinf ub0) #f)])]))

;; frange::known_isinf
(define (known-isinf? r)
  (and (eq? (frange-kind r) 'range) (not (fr-maybe-nan? r)) (identical? (frange-min r) (frange-max r))
       (real-inf? (frange-min r))))
;; flush_denormals_to_zero
(define (flush-denormals r f)
  (cond
    [(memq (frange-kind r) '(range varying))
     (define mx (frange-max r)) (define mn (frange-min r))
     (struct-copy frange r
                  [max (if (and (rv-denormal? mx f) (real-neg? mx)) mzero mx)]
                  [min (if (and (rv-denormal? mn f) (not (real-neg? mn))) pzero mn)])]
    [else r]))

;; range_operator::fold_range (frange) for an operator of the range-op
;; table: the rv_fold of PLUS / MINUS / MULT / RDIV (REL 'eq when the
;; relation oracle knows the operands equal), VARYING for the others
(define (fr-fold-binary st code ty op1 op2 [rel 'varying])
  (cond
    [(or (fr-undefined? op1) (fr-undefined? op2)) (fr-varying ty)]
    [(or (fr-known-nan? op1) (fr-known-nan? op2)) (fr-set-nan ty)]
    [else
     (define f (fmt-of st ty))
     (define-values (a b c d) (values (frange-min op1) (frange-max op1) (frange-min op2) (frange-max op2)))
     (define r0
       (case code
         [(plus_expr) (rv-fold-plus/minus ty f #f a b c d)]
         [(minus_expr) (rv-fold-plus/minus ty f #t a b c d)]
         [(mult_expr) (rv-fold-mult ty f (eq? rel 'eq) a b c d)]
         [(rdiv_expr) (rv-fold-div ty f a b c d)]
         [else (fr-varying ty)]))
     (cond
       [(fr-known-nan? r0) r0]
       [else
        (define r1 (if (or (fr-maybe-nan? op1) (fr-maybe-nan? op2)) (fr-update-nan r0) r0))
        ;; flag_trapping_math: no singleton +-INF from finite operands
        (define r2
          (if (and (known-isinf? r1) (not (known-isinf? op1)) (not (known-isinf? op2)))
              (let ([inf (frange-min r1)] [mx (rv-max-finite f)])
                (if (real-neg? inf) (fr-set ty inf (rv-neg mx)) (fr-set ty mx inf)))
              r1))
        (flush-denormals r2 f)])]))

;; ---- range-op-float: op1_range / op2_range (GORI) ---------------------------------
(define (isect a b) (let-values ([(x _c) (fr-intersect a b)]) x))
(define (unite a b) (let-values ([(x _c) (fr-union a b)]) x))
(define (fmax-of st ty) (rv-max-finite (fmt-of st ty)))
;; frange_add_zeros
(define (add-zeros ty r)
  (if (or (fr-undefined? r) (fr-known-nan? r)
          (not (or (real-zero? (frange-min r)) (real-zero? (frange-max r)))))
      r
      (unite r (fr-set ty mzero pzero #f #f))))
;; frange_drop_inf / frange_drop_ninf / frange_drop_infs
(define (drop-inf st ty r) (isect r (fr-set ty (frange-min r) (fmax-of st ty))))
(define (drop-ninf st ty r) (isect r (fr-set ty (rv-neg (fmax-of st ty)) (frange-max r))))
(define (drop-infs st ty r) (isect r (fr-set ty (rv-neg (fmax-of st ty)) (fmax-of st ty))))
;; build_le / build_lt / build_ge / build_gt: (values r more?)
(define (build-le st ty v) (values (add-zeros ty (fr-set ty ninf (frange-max v))) #t))
(define (build-ge st ty v) (values (add-zeros ty (fr-set ty (frange-min v) pinf)) #t))
(define (build-lt st ty v)
  (if (real-inf? (frange-max v) #t)
      (values (fr-set-nan ty) #f)
      (values (fr-set ty ninf (rv-nextafter (frange-max v) ninf (fmt-of st ty))) #t)))
(define (build-gt st ty v)
  (if (real-inf? (frange-min v) #f)
      (values (fr-set-nan ty) #f)
      (values (fr-set ty (rv-nextafter (frange-min v) pinf (fmt-of st ty)) pinf) #t)))

;; get_bool_state of the comparison's irange LHS
(define (bool-state lhs)
  (cond [(ir-undefined? lhs) 'empty] [(ir-zero? lhs) 'false] [(ir-contains? lhs 0) 'full] [else 'true]))

;; the relational op1_range (OTHER = op2) and op2_range (OTHER = op1) as
;; one table: CODE seen from the operand solved for (op2 of x < y solves
;; y > x, keeping the < operator's NaN handling)
(define (rel-range st ty code lhs other rel op2?)
  (case (bool-state lhs)
    [(empty) (fr-undefined)]
    [(full) (fr-varying ty)]
    [else
     (define true? (eq? (bool-state lhs) 'true))
     (define (strict build drop)
       ;; BRS_TRUE of < / >: known NaN -> UNDEFINED, else build, no NaN, no INF
       (cond [(fr-known-nan? other) (fr-undefined)]
             [(fr-undefined? other) #f]
             [else (let-values ([(r more?) (build st ty other)])
                     (if more? (drop st ty (fr-clear-nan r)) r))]))
     (define (loose build)
       (cond [(fr-known-nan? other) (fr-undefined)]
             [(fr-undefined? other) #f]
             [else (let-values ([(r more?) (build st ty other)]) (if more? (fr-clear-nan r) r))]))
     (define (otherwise build)
       ;; BRS_FALSE: a NaN operand leaves anything possible
       (cond [(fr-maybe-nan? other) (fr-varying ty)]
             [(fr-undefined? other) #f]
             [else (let-values ([(r _m) (build st ty other)]) r)]))
     (define (eq-true)
       (if (fr-known-nan? other) (fr-undefined) (fr-clear-nan (add-zeros ty other))))
     (case code
       [(lt_expr) (if op2?
                      (if true? (strict build-gt drop-ninf) (otherwise build-le))
                      (if true? (strict build-lt drop-inf) (otherwise build-ge)))]
       [(gt_expr) (if op2?
                      (if true? (strict build-lt drop-inf) (otherwise build-ge))
                      (if true? (strict build-gt drop-ninf) (otherwise build-le)))]
       [(le_expr) (if op2?
                      (if true? (loose build-ge) (otherwise build-lt))
                      (if true? (loose build-le) (otherwise build-gt)))]
       [(ge_expr) (if op2?
                      (if true? (loose build-le) (otherwise build-gt))
                      (if true? (loose build-ge) (otherwise build-lt)))]
       ;; the excluded singleton is an anti-range: VARYING
       [(eq_expr) (if true? (eq-true) (if (eq? rel 'eq) (fr-set-nan ty) (fr-varying ty)))]
       [(ne_expr) (if true?
                      (cond [(fr-singleton other) (fr-varying ty)] [(eq? rel 'eq) (fr-set-nan ty)] [else (fr-varying ty)])
                      (eq-true))]
       [else #f])]))

;; op1_range / op2_range of the unordered comparisons
(define (unordered-range st ty code lhs other rel op2?)
  (case (bool-state lhs)
    [(empty) (fr-undefined)]
    [(full) (fr-varying ty)]
    [else
     (define true? (eq? (bool-state lhs) 'true))
     ;; anything but a NaN
     (define (not-nan) (if (fr-known-nan? other) (fr-undefined) (fr-clear-nan (fr-varying ty))))
     ;; OTHER, both zeros, and a NaN
     (define (other+nan) (and (not (fr-undefined? other)) (fr-update-nan (add-zeros ty other))))
     ;; the true side of x u< y: x < y or a NaN (nothing to drop)
     (define (may build)
       (cond [(fr-maybe-nan? other) (fr-varying ty)]
             [(fr-undefined? other) #f]
             [else (let-values ([(r _m) (build st ty other)]) r)]))
     ;; the false side: both operands ordered
     (define (must build)
       (cond [(fr-known-nan? other) (fr-undefined)]
             [(fr-undefined? other) #f]
             [else (let-values ([(r more?) (build st ty other)]) (if more? (fr-clear-nan r) r))]))
     (define-values (tb fb)
       (case code
         [(unlt_expr) (if op2? (values build-gt build-le) (values build-lt build-ge))]
         [(unle_expr) (if op2? (values build-ge build-lt) (values build-le build-gt))]
         [(ungt_expr) (if op2? (values build-lt build-ge) (values build-gt build-le))]
         [(unge_expr) (if op2? (values build-le build-gt) (values build-ge build-lt))]
         [else (values #f #f)]))
     (case code
       [(unlt_expr unle_expr ungt_expr unge_expr) (if true? (may tb) (must fb))]
       [(unordered_expr)
        (if true?
            (if (or (eq? rel 'eq) (not (fr-maybe-nan? other))) (fr-set-nan ty) (fr-varying ty))
            (not-nan))]
       [(ordered_expr) (if true? (not-nan) (if (eq? rel 'eq) (fr-set-nan ty) (fr-varying ty)))]
       [(uneq_expr) (if true? (other+nan) (not-nan))]
       [(ltgt_expr) (if true? (not-nan) (other+nan))]
       [else #f])]))

;; float_widen_lhs_range: half an ulp beyond each finite bound
(define (widen-lhs st ty lhs)
  (cond
    [(fr-known-nan? lhs) lhs]
    [else
     (define f (fmt-of st ty))
     (define two (rv-of-rational 2))
     (define (widen x toward big)
       (cond
         [(memq (rv-cl x) '(inf nan)) x]
         [else
          (define n (rv-nextafter x toward f))
          (define n1 (if (real-inf? n) big n))
          (rv-div (rv-plus x n1) two)]))
     (define big (rv-of-rational (expt 2 (fmt-emax f))))
     (fr-set ty (widen (frange-min lhs) ninf (rv-neg big)) (widen (frange-max lhs) pinf big)
             (frange-pos lhs) (frange-neg lhs))]))
;; float_binary_op_range_finish
(define (finish st ty r lhs [div-op2? #f])
  (cond
    [(not r) #f]
    [(or (fr-known-nan? r) (fr-known-nan? lhs) (fr-undefined? r)) (fr-varying ty)]
    [(not (fr-maybe-nan? lhs))
     (define r1 (fr-clear-nan r))
     (define lb (frange-min lhs)) (define ub (frange-max lhs))
     (if (if div-op2?
             (not (and (rv-compare 'le_expr lb pzero) (rv-compare 'ge_expr ub pzero)))
             (not (or (real-inf? lb) (real-inf? ub))))
         (drop-infs st ty r1)
         r1)]
    [else (fr-update-nan r)]))
(define (inf-in? r) (or (real-inf? (frange-min r)) (real-inf? (frange-max r))))
(define (zero-in? r) (contains-zero-p (frange-min r) (frange-max r)))
(define (zero-to-inf-of st ty a b)
  (define-values (lb ub) (zero-to-inf-range (signbit-known-p (frange-min a) (frange-max a) (frange-min b) (frange-max b))))
  (fr-set ty lb ub))

;; op1_range (OP2? #f) / op2_range (OP2? #t) of CODE: the range of the
;; operand solved for given LHS (the statement's range: an irange for a
;; comparison) and OTHER, the other operand's range; #f when the operator
;; has none (the unordered comparisons, conversions)
(define (fr-op-range st code ty lhs other [rel 'varying] [op2? #f])
  (cond
    [(memq code '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr)) (rel-range st ty code lhs other rel op2?)]
    [(memq code '(unlt_expr unle_expr ungt_expr unge_expr uneq_expr ltgt_expr ordered_expr unordered_expr))
     (unordered-range st ty code lhs other rel op2?)]
    [(fr-undefined? lhs) #f]
    [else
     (case code
       [(ssa_name paren_expr) lhs]
       [(negate_expr) (fr-fold-unary st 'negate_expr ty lhs)]
       [(abs_expr)
        (cond
          [(fr-known-nan? lhs) (fr-set-nan ty)]
          [else
           (define pos (isect (fr-set ty pzero pinf #t #f) lhs))
           (define r (if (fr-maybe-nan? pos) (unite pos (fr-set-nan ty #f #t)) pos))
           (if (or (fr-known-nan? r) (fr-undefined? r))
               r
               (unite r (fr-set ty (rv-neg (frange-max pos)) (rv-neg (frange-min pos)) #f #f)))])]
       [(plus_expr minus_expr mult_expr rdiv_expr)
        (define w (widen-lhs st ty lhs))
        (case code
          [(plus_expr) (finish st ty (fr-fold-binary st 'minus_expr ty w other) w)]
          [(minus_expr) (finish st ty (if op2? (fr-fold-binary st 'minus_expr ty other w) (fr-fold-binary st 'plus_expr ty w other)) w)]
          [(mult_expr)
           (define r (fr-fold-binary st 'rdiv_expr ty w other))
           (finish st ty (if (or (fr-known-nan? w) (fr-known-nan? other) (fr-undefined? other)
                                 (not (or (and (zero-in? w) (zero-in? other)) (and (inf-in? w) (inf-in? other)))))
                             r
                             (zero-to-inf-of st ty w other))
                   w)]
          [else
           (cond
             [op2?
              (define r (fr-fold-binary st 'rdiv_expr ty other w))
              (finish st ty (if (or (fr-known-nan? w) (fr-known-nan? other) (fr-undefined? other)
                                    (not (or (and (zero-in? w) (zero-in? other)) (and (inf-in? w) (inf-in? other)))))
                                r
                                (zero-to-inf-of st ty w other))
                      w #t)]
             [else
              (define r (fr-fold-binary st 'mult_expr ty w other))
              (finish st ty (if (or (fr-known-nan? w) (fr-known-nan? other) (fr-undefined? other)
                                    (not (or (and (zero-in? w) (inf-in? other)) (and (zero-in? other) (inf-in? w)))))
                                r
                                (zero-to-inf-of st ty w other))
                      w)])])]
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
