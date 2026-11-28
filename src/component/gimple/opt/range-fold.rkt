#lang racket/base

;; ============================================================
;; opt: the range helpers of fold-const.cc that reassoc's range tests use
;; (range_binop, make_range_step, merge_ranges, range_predecessor /
;; range_successor, maskable_range_p, range_check_type,
;; build_range_check, invert_truthvalue on the shapes these build), and
;; force_gimple_operand of the GENERIC they produce
;; ============================================================
;;
;; The same in 12.5 and 15.2 for integral types (15.2 adds BITINT_TYPE,
;; which the C fixtures do not use).  Everything runs under generic-fold's
;; with-gs: types the folding needs (unsigned variants, nonstandard
;; integer types) are added to that state.  A bound is a tree or #f
;; (NULL_TREE: unbounded).  INTEGER_CST overflow is the 'overflow
;; attribute int_const_binop sets for a signed result out of range.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         (only-in "../gimplify.rkt" unsigned-type-for)
         (only-in "ssa-ops.rkt" ssa-name?)
         "generic-fold.rkt")

(provide range-binop make-range-step merge-ranges build-range-check invert-truthvalue
         rf-type-min rf-type-max cst-lt? cst-equal? integer-pow2? tree-overflow?
         fold-convert-range unsigned-type-for! const-op force-gimple-operand)

(define (tov? t) (and t (icst? t) (tree-attr t 'overflow #f) #t))
(define (tree-overflow? t) (tov? t))
(define (rf-type-min t) (icst t (ty-min t)))
(define (rf-type-max t) (icst t (ty-max t)))
(define (cst-lt? a b) (< (icst-val a) (icst-val b)))
(define (cst-equal? a b) (and a b (icst? a) (icst? b) (= (icst-val a) (icst-val b))))
(define (integer-pow2? t) (and (icst? t) (let ([v (bitwise-and (icst-val t) (sub1 (arithmetic-shift 1 (ty-prec (tree-type t)))))])
                                       (and (positive? v) (= v (arithmetic-shift 1 (sub1 (integer-length v))))))))
(define (unsigned-type-for! t)
  (define-values (u st) (unsigned-type-for (gs) t))
  (gs! st)
  u)

;; int_const_binop with force_fit_type: the wrapped value, 'overflow when
;; the type is signed and the exact result does not fit
(define (const-op code t a b)
  (define x (icst-val a)) (define y (icst-val b))
  (define exact
    (case code
      [(plus_expr) (+ x y)]
      [(minus_expr) (- x y)]
      [(mult_expr) (* x y)]
      [(bit_and_expr) (bitwise-and x y)]
      [(bit_ior_expr) (bitwise-ior x y)]
      [(bit_xor_expr) (bitwise-xor x y)]
      [(rshift_expr) (arithmetic-shift x (- y))]
      [else #f]))
  (and exact
       (let ([c (icst t exact)])
         (if (and (not (ty-uns? t)) (not (int-fits-type? exact t)))
             (make-tree 'integer_cst #:type t #:attrs (hash-set (Tree-attrs c) 'overflow #t))
             c))))

;; fold_convert of a constant / an expression
(define (fold-convert-range t e)
  (cond
    [(not e) #f]
    [(icst? e)
     (define c (icst t (icst-val e)))
     (if (tov? e) (make-tree 'integer_cst #:type t #:attrs (hash-set (Tree-attrs c) 'overflow #t)) c)]
    [(and (comparison-code? (tree-code e)) (eq? (type-code (gs) t) 'boolean_type))
     (build2 (gs) (tree-code e) t (tree-operand e 0) (tree-operand e 1))]
    [else (gf-convert t e)]))

;; constant_boolean_node
(define (cbool v type) (icst (or type (boolean-type (gs))) (if v 1 0)))

;; range_binop
(define (range-binop code type arg0 upper0 arg1 upper1)
  (cond
    [(and arg0 arg1)
     (define t (or type (tree-type arg0)))
     (define b (fold-convert-range (tree-type arg0) arg1))
     (cond
       [(comparison-code? code)
        (define x (icst-val arg0)) (define y (icst-val b))
        (cbool (case code [(eq_expr) (= x y)] [(ne_expr) (not (= x y))] [(lt_expr) (< x y)] [(le_expr) (<= x y)]
                 [(gt_expr) (> x y)] [(ge_expr) (>= x y)])
               type)]
       [else (const-op code t arg0 b)])]
    [(not (comparison-code? code)) #f]
    [else
     (define s0 (if arg0 0 (if upper0 1 -1)))
     (define s1 (if arg1 0 (if upper1 1 -1)))
     (cbool (case code [(eq_expr) (= s0 s1)] [(ne_expr) (not (= s0 s1))] [(lt_expr) (< s0 s1)] [(le_expr) (<= s0 s1)]
              [(gt_expr) (> s0 s1)] [(ge_expr) (>= s0 s1)])
            type)]))
(define (one? t) (and t (integer-onep t)))

;; make_range_step -> (values next-exp low high in-p strict?) with
;; next-exp #f to stop
(define (make-range-step code arg0 arg1 exp-type low high in-p strict?)
  (define arg0-type (tree-type arg0))
  (define (stop) (values #f low high in-p strict?))
  (define (zero-test?) (and low high (integer-zerop low) (integer-zerop high)))
  (case code
    [(eq_expr ne_expr lt_expr le_expr ge_expr gt_expr)
     (cond
       [(or (not (zero-test?)) (not (icst? arg1))) (stop)]
       [else
        (define-values (in1 lo1 hi1)
          (case code
            [(ne_expr) (values in-p arg1 arg1)]
            [(eq_expr) (values (not in-p) arg1 arg1)]
            [(gt_expr) (values in-p #f arg1)]
            [(ge_expr) (values (not in-p) arg1 #f)]
            [(lt_expr) (values in-p arg1 #f)]
            [(le_expr) (values (not in-p) #f arg1)]))
        (cond
          [(and (ty-uns? arg0-type) (or (not lo1) (not hi1)))
           (define-values (ok n-in n-lo n-hi) (merge-ranges in1 lo1 hi1 #t (icst arg0-type 0) #f))
           (cond
             [(not ok) (stop)]
             [(and (not n-hi) n-lo (not (integer-zerop n-lo)))
              (values arg0 (icst arg0-type 0) (range-binop 'minus_expr #f n-lo #f (icst (tree-type n-lo) 1) #f)
                      (not n-in) strict?)]
             [else (values arg0 n-lo n-hi n-in strict?)])]
          [else (values arg0 lo1 hi1 in1 strict?)])])]
    [(negate_expr)
     (define-values (lo hi)
       (if (and (not (ty-uns? arg0-type)) (not (ty-undef? arg0-type)))
           (values (or low (rf-type-min arg0-type)) (or high (rf-type-max arg0-type)))
           (values low high)))
     (define n-low (range-binop 'minus_expr exp-type (icst exp-type 0) #f hi #t))
     (define n-high (range-binop 'minus_expr exp-type (icst exp-type 0) #f lo #f))
     (if (and n-high (tov? n-high)) (stop) (normalize arg0 arg0-type n-low n-high in-p strict?))]
    [(plus_expr minus_expr)
     (cond
       [(not (icst? arg1)) (stop)]
       [(and (not (ty-uns? arg0-type)) (not (ty-undef? arg0-type))) (stop)]
       [else
        (define c (if (eq? code 'minus_expr) 'plus_expr 'minus_expr))
        (define n-low (range-binop c arg0-type low #f arg1 #f))
        (define n-high (range-binop c arg0-type high #t arg1 #f))
        (cond
          [(or (tov? n-low) (tov? n-high)) (stop)]
          [else (normalize arg0 arg0-type n-low n-high in-p (or strict? (ty-undef? arg0-type)))])])]
    [(nop_expr convert_expr non_lvalue_expr)
     (cond
       [(> (ty-prec arg0-type) (ty-prec exp-type)) (stop)]
       [(or (not (ty-int? arg0-type))
            (and low (not (int-fits-type? (icst-val low) arg0-type)))
            (and high (not (int-fits-type? (icst-val high) arg0-type))))
        (stop)]
       [else
        (define n-low (and low (fold-convert-range arg0-type low)))
        (define n-high (and high (fold-convert-range arg0-type high)))
        (cond
          [(and (not (ty-uns? exp-type)) (ty-uns? arg0-type))
           (define equiv (utype-for arg0-type))
           (define hp0 (rf-type-max equiv))
           (define hp (if (= (ty-prec exp-type) (ty-prec arg0-type))
                          (icst arg0-type (arithmetic-shift (icst-val (fold-convert-range arg0-type hp0)) -1))
                          hp0))
           (cond
             [low
              (define-values (ok n-in lo2 hi2) (merge-ranges #t n-low n-high #t (icst arg0-type 0) hp))
              (if ok (values arg0 lo2 hi2 (eq? n-in in-p) strict?) (stop))]
             [else
              (define-values (ok n-in lo2 hi2) (merge-ranges #f n-low n-high #t (icst arg0-type 0) hp))
              (if ok (values arg0 lo2 hi2 (not (eq? in-p n-in)) strict?) (stop))])]
          [(and (ty-uns? exp-type) (not (ty-uns? arg0-type)) low (not high))
           (if (integer-zerop low)
               (values arg0 #f n-high in-p strict?)
               (values arg0 (icst arg0-type 0) (icst arg0-type (sub1 (icst-val n-low))) (not in-p) strict?))]
          [else (values arg0 n-low n-high in-p strict?)])])]
    [else (stop)]))
;; the normalize: label of make_range_step
(define (normalize arg0 arg0-type n-low n-high in-p strict?)
  (cond
    [(and n-low n-high (cst-lt? n-high n-low))
     (define low (range-binop 'plus_expr arg0-type n-high #f (icst (tree-type n-high) 1) #f))
     (define high (range-binop 'minus_expr arg0-type n-low #f (icst (tree-type n-low) 1) #f))
     (if (and (cst-equal? n-low low) (cst-equal? n-high high))
         (values arg0 #f #f in-p strict?)
         (values arg0 low high (not in-p) strict?))]
    [else (values arg0 n-low n-high in-p strict?)]))

;; range_predecessor / range_successor
(define (range-predecessor v)
  (define t (tree-type v))
  (if (and (ty-int? t) (= (icst-val v) (ty-min t))) #f (range-binop 'minus_expr #f v #f (icst t 1) #f)))
(define (range-successor v)
  (define t (tree-type v))
  (if (and (ty-int? t) (= (icst-val v) (ty-max t))) #f (range-binop 'plus_expr #f v #f (icst t 1) #f)))

(define (int-type-code? t) (memq (type-code (gs) t) '(integer_type)))

;; merge_ranges -> (values ok in-p low high)
(define (merge-ranges in0 low0 high0 in1 low1 high1)
  (define lowequal (or (and (not low0) (not low1)) (one? (range-binop 'eq_expr #f low0 #f low1 #f))))
  (define highequal (or (and (not high0) (not high1)) (one? (range-binop 'eq_expr #f high0 #t high1 #t))))
  (define swap? (or (one? (range-binop 'gt_expr #f low0 #f low1 #f))
                    (and lowequal (one? (range-binop 'gt_expr #f high1 #t high0 #t)))))
  (let-values ([(in0 low0 high0 in1 low1 high1)
                (if swap? (values in1 low1 high1 in0 low0 high0) (values in0 low0 high0 in1 low1 high1))])
    (define (main)
      (define no-overlap (one? (range-binop 'lt_expr #f high0 #t low1 #f)))
      (define subset (one? (range-binop 'le_expr #f high1 #t high0 #t)))
      (define (fail) (values #f #f #f #f))
      (cond
        [(and in0 in1)
         (cond [no-overlap (values #t #f #f #f)]
               [subset (values #t #t low1 high1)]
               [else (values #t #t low1 high0)])]
        [(and in0 (not in1))
         (cond
           [no-overlap (values #t #t low0 high0)]
           [(and lowequal highequal) (values #t #f #f #f)]
           [(and subset lowequal)
            (define lo (and high1 (range-successor high1)))
            (if lo (values #t #t lo high0) (fail))]
           [(or (not subset) highequal)
            (define hi (and low1 (range-predecessor low1)))
            (if hi (values #t #t low0 hi) (fail))]
           [else (fail)])]
        [(and (not in0) in1)
         (cond
           [no-overlap (values #t #t low1 high1)]
           [(or subset highequal) (values #t #f #f #f)]
           [else
            (define lo (and high0 (range-successor high0)))
            (if lo (values #t #t lo high1) (fail))])]
        [else
         (cond
           [no-overlap
            (cond
              [(one? (range-binop 'eq_expr #f (and high0 (range-successor high0)) #t low1 #f))
               (values #t #f low0 high1)]
              [else
               (define low0* (if (and low0 (icst? low0) (int-type-code? (tree-type low0)) (= (icst-val low0) (ty-min (tree-type low0)))) #f low0))
               (define high1* (if (and high1 (icst? high1) (int-type-code? (tree-type high1)) (= (icst-val high1) (ty-max (tree-type high1)))) #f high1))
               (cond
                 [(and (not low0*) (not high1*))
                  (define lo (and high0 (range-successor high0)))
                  (define hi (and low1 (range-predecessor low1)))
                  (if (and lo hi) (values #t #t lo hi) (fail))]
                 [else (fail)])])]
           [subset (values #t #f low0 high0)]
           [else (values #t #f low0 high1)])]))
    ;; the second range is != the type maximum / minimum: try < / > first
    (cond
      [(and low1 high1 (icst? low1) (int-type-code? (tree-type low1)) (operand-equal? low1 high1))
       (define t (tree-type low1))
       (define-values (ok a b c)
         (cond
           [(= (icst-val low1) (ty-max t))
            (merge-ranges in0 low0 high0 (not in1) #f (range-predecessor low1))]
           [else (values #f #f #f #f)]))
       (cond
         [ok (values ok a b c)]
         [(= (icst-val low1) (ty-min t))
          (define-values (ok2 a2 b2 c2) (merge-ranges in0 low0 high0 (not in1) (range-successor low1) #f))
          (if ok2 (values ok2 a2 b2 c2) (main))]
         [else (main)])]
      [else (main)])))

;; maskable_range_p -> (values mask value) or (values #f #f)
(define (maskable-range low high type)
  (cond
    [(not (and (icst? low) (icst? high))) (values #f #f)]
    [else
     (define prec (ty-prec type))
     (define m (sub1 (arithmetic-shift 1 prec)))
     (define lo (bitwise-and (icst-val low) m)) (define hi (bitwise-and (icst-val high) m))
     (define end (bitwise-xor lo hi))
     (cond
       [(or (not (zero? (bitwise-and end (add1 end)))) (not (zero? (bitwise-and lo end)))) (values #f #f)]
       [else
        (define stem-mask (bitwise-and (bitwise-not end) m))
        (if (= (bitwise-and lo stem-mask) (bitwise-and hi stem-mask))
            (values (icst type stem-mask) (icst type (bitwise-and lo stem-mask)))
            (values #f #f))])]))

;; range_check_type
(define (range-check-type etype)
  (define e (if (memq (type-code (gs) etype) '(enumeral_type boolean_type)) (utype-for etype) etype))
  (cond
    [(and (eq? (type-code (gs) e) 'integer_type) (not (ty-uns? e))) (unsigned-type-for! e)]
    [(ty-ptr? e) (unsigned-type-for! e)]
    [else e]))

;; invert_truthvalue on a comparison or constant (integral operands)
(define (invert-truthvalue t)
  (cond
    [(icst? t) (icst (tree-type t) (if (zero? (icst-val t)) 1 0))]
    [(comparison-code? (tree-code t)) (build2 (gs) (invert-cmp (tree-code t)) (tree-type t) (tree-operand t 0) (tree-operand t 1))]
    [else (error 'range-test "invert_truthvalue of ~a is not ported" (tree-code t))]))

;; build_range_check -> tree or #f
(define (build-range-check type exp in-p low high)
  (define etype (tree-type exp))
  (cond
    [(not in-p)
     (define v (build-range-check type exp #t low high))
     (and v (invert-truthvalue v))]
    [(and (not low) (not high)) (icst type 1)]
    [(not low) (gf-build2 'le_expr type exp (fold-convert-range etype high))]
    [(not high) (gf-build2 'ge_expr type exp (fold-convert-range etype low))]
    [(operand-equal? low high) (gf-build2 'eq_expr type exp (fold-convert-range etype low))]
    [(and (eq? (tree-code exp) 'bit_and_expr)
          (let-values ([(mask value) (maskable-range low high etype)]) (and mask (cons mask value))))
     => (lambda (mv) (gf-build2 'eq_expr type (gf-build2 'bit_and_expr etype exp (car mv)) (cdr mv)))]
    [(integer-zerop low)
     (if (not (ty-uns? etype))
         (let ([u (unsigned-type-for! etype)])
           (build-range-check type (fold-convert-range u exp) #t #f (fold-convert-range u high)))
         (build-range-check type exp #t #f high))]
    [(and (integer-onep low) (icst? high)
          (= (icst-val high) (sub1 (arithmetic-shift 1 (sub1 (ty-prec etype))))))
     (define st-type (if (ty-uns? etype) (stype-for etype) etype))
     (gf-build2 'gt_expr type (if (ty-uns? etype) (fold-convert-range st-type exp) exp) (icst st-type 0))]
    [else
     (define et (range-check-type etype))
     (define h (fold-convert-range et high)) (define l (fold-convert-range et low)) (define e (fold-convert-range et exp))
     (define value (const-op 'minus_expr et h l))
     (and value (not (tov? value))
          (build-range-check type (gf-build2 'minus_expr et e l) #t (icst et 0) value))]))

;; force_gimple_operand (EXPR, simple) -> (values value stmts), the
;; statements in gimplification order (operands first, left to right),
;; each defining a new SSA temporary
(define (force-gimple-operand e)
  (define stmts '())
  (define (val? x) (or (ssa-name? x) (icst? x) (memq (tree-code x) '(real_cst addr_expr))))
  (define (gimp x)
    (cond
      [(val? x) x]
      [else
       (define code (tree-code x))
       (define ops (for/list ([i (in-range (tree-operand-length x))]) (gimp (tree-operand x i))))
       (define-values (n st) (make-ssa-name (gs) (tree-type x)))
       (gs! st)
       (set! stmts (cons (gassign #f (hasheq) n code (car ops) (if (pair? (cdr ops)) (cadr ops) #f) #f) stmts))
       n]))
  (define v (gimp e))
  (values v (reverse stmts)))
