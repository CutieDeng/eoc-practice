#lang racket/base
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; REAL_VALUE_TYPE (real.cc) for the C fragments of match.pd.
;;
;; A value is (rv cl sign val sig?): CL 'zero 'normal 'inf 'nan, SIGN #t
;; for negative, VAL the exact positive rational of a normal value, SIG?
;; the NaN's signalling bit.  GCC keeps SIGNIFICAND_BITS = 192 bits of
;; significand: arithmetic results are rounded to that (round to nearest,
;; ties to even); real_convert rounds to a mode's IEEE format with
;; subnormals and overflow to infinity (no -frounding-math).  Formats
;; (real.cc, value = 0.f * 2^e with f in [1/2, 1)):
;;   SF ieee_single p 24 emin -125 emax 128      DF ieee_double p 53 -1021 1024
;;   TF ieee_quad p 113 -16381 16384             HF ieee_half p 11 -13 16
;;   BF arm_bfloat_half p 8 -125 128
;; REAL_CST trees: the plugin's real_to_hexadecimal text ('hex: "0x0.c8p+7",
;; "-0x0.0p+0", "+Inf", "-QNaN") or a flonum ('real) for constants the
;; port built.

(require racket/math racket/match)
(provide (struct-out rv) (struct-out fmt) mode-format rv-from-tree rv->flonum
         rv-round rv-round-sig rv-plus rv-minus rv-mult rv-div rv-neg
         rv-compare rv-identical? rv-integer-value rv-from-integer
         rv-trunc rv-floor rv-ceil rv-exact? rv-zero rv-one rv-of-rational
         rv-unknown? rv-unknown-why)

(struct rv (cl sign val sig?) #:transparent)
(struct fmt (name p emin emax ieee-bits) #:transparent)
;; raised for a value the model does not cover
(struct rv-unknown (why) #:transparent)
(define (unknown fmt-str . args) (raise (rv-unknown (apply format fmt-str args))))

(define formats
  (hash "SF" (fmt "SF" 24 -125 128 32) "DF" (fmt "DF" 53 -1021 1024 64) "TF" (fmt "TF" 113 -16381 16384 128)
        "HF" (fmt "HF" 11 -13 16 16) "BF" (fmt "BF" 8 -125 128 16)))
(define (mode-format m) (hash-ref formats m (lambda () (unknown "the format of mode ~a" m))))

(define rv-zero (rv 'zero #f 0 #f))
(define rv-one (rv 'normal #f 1 #f))
(define (rv-of-rational q)
  (cond [(zero? q) rv-zero] [(< q 0) (rv 'normal #t (- q) #f)] [else (rv 'normal #f q #f)]))
(define (signed-value x) (if (rv-sign x) (- (rv-val x)) (rv-val x)))

;; ---- REAL_CST --------------------------------------------------------------
(define (rv-from-tree t get-attr)
  (define h (get-attr t 'hex))
  (define f (get-attr t 'real))
  (cond
    [(string? h) (parse-hex h)]
    [(flonum? f) (from-flonum f)]
    [(real? f) (rv-of-rational (inexact->exact f))]
    [else (unknown "a REAL_CST without a value")]))
(define (from-flonum f)
  (cond
    [(nan? f) (rv 'nan #f 0 #f)]
    [(infinite? f) (rv 'inf (< f 0) 0 #f)]
    [(eqv? f -0.0) (rv 'zero #t 0 #f)]
    [(zero? f) rv-zero]
    [else (rv-of-rational (inexact->exact f))]))
(define (parse-hex h)
  (match h
    ["+Inf" (rv 'inf #f 0 #f)] ["-Inf" (rv 'inf #t 0 #f)]
    [(pregexp #px"^([-+])([QS])NaN$" (list _ s q)) (rv 'nan (equal? s "-") 0 (equal? q "S"))]
    [(pregexp #px"^(-?)0x0\\.([0-9a-fA-F]*)p([-+]?[0-9]+)$" (list _ s digits e))
     (define m (if (string=? digits "") 0 (/ (string->number digits 16) (expt 16 (string-length digits)))))
     (define v (* m (expt 2 (string->number e))))
     (if (zero? v) (rv 'zero (equal? s "-") 0 #f) (rv 'normal (equal? s "-") v #f))]
    [_ (unknown "REAL_CST text ~a" h)]))
;; the flonum of a value exact in double precision, or #f
(define (rv->flonum x)
  (case (rv-cl x)
    [(zero) (if (rv-sign x) -0.0 0.0)]
    [(inf) (if (rv-sign x) -inf.0 +inf.0)]
    [(nan) (if (rv-sig? x) #f +nan.0)]
    [else (define f (exact->inexact (signed-value x))) (and (= (inexact->exact f) (signed-value x)) f)]))

;; ---- rounding ---------------------------------------------------------------
;; the exponent e with v = f * 2^e, f in [1/2, 1)
(define (exponent v)
  (let loop ([e (- (integer-length (numerator v)) (integer-length (denominator v)))])
    (define f (/ v (expt 2 e)))
    (cond [(>= f 1) (loop (add1 e))] [(< f 1/2) (loop (sub1 e))] [else e])))
(define (round-even q)                       ; q >= 0 rational
  (define n (floor q)) (define r (- q n))
  (cond [(> r 1/2) (add1 n)] [(< r 1/2) n] [(even? n) n] [else (add1 n)]))
;; round a positive rational to P bits, exponent at least EMIN (subnormals)
(define (round-bits v p emin)
  (define e (exponent v))
  (define q (expt 2 (- (if emin (max e emin) e) p)))
  (* (round-even (/ v q)) q))
(define (rv-round-sig x)                      ; REAL_VALUE_TYPE arithmetic precision
  (if (eq? (rv-cl x) 'normal) (rv 'normal (rv-sign x) (round-bits (rv-val x) 192 #f) #f) x))
;; real_convert to format F
(define (rv-round x f)
  (case (rv-cl x)
    [(normal)
     (define r (round-bits (rv-val x) (fmt-p f) (fmt-emin f)))
     (cond
       [(zero? r) (rv 'zero (rv-sign x) 0 #f)]
       [(>= r (expt 2 (fmt-emax f))) (rv 'inf (rv-sign x) 0 #f)]
       [else (rv 'normal (rv-sign x) r #f)])]
    [else x]))
(define (rv-exact? x f) (equal? (rv-round x f) x))

;; ---- arithmetic (real_arithmetic) ---------------------------------------------
(define (nan) (rv 'nan #f 0 #f))
(define (rv-neg x) (struct-copy rv x [sign (not (rv-sign x))]))
(define (rv-plus a b)
  (cond
    [(or (eq? (rv-cl a) 'nan) (eq? (rv-cl b) 'nan)) (unknown "NaN arithmetic")]
    [(and (eq? (rv-cl a) 'inf) (eq? (rv-cl b) 'inf)) (if (eq? (rv-sign a) (rv-sign b)) a (nan))]
    [(eq? (rv-cl a) 'inf) a]
    [(eq? (rv-cl b) 'inf) b]
    [(and (eq? (rv-cl a) 'zero) (eq? (rv-cl b) 'zero)) (rv 'zero (and (rv-sign a) (rv-sign b)) 0 #f)]
    [else (rv-round-sig (rv-of-rational (+ (signed-value a) (signed-value b))))]))
(define (rv-minus a b) (rv-plus a (rv-neg b)))
(define (rv-mult a b)
  (define s (not (eq? (rv-sign a) (rv-sign b))))
  (cond
    [(or (eq? (rv-cl a) 'nan) (eq? (rv-cl b) 'nan)) (unknown "NaN arithmetic")]
    [(or (eq? (rv-cl a) 'inf) (eq? (rv-cl b) 'inf))
     (if (or (eq? (rv-cl a) 'zero) (eq? (rv-cl b) 'zero)) (nan) (rv 'inf s 0 #f))]
    [(or (eq? (rv-cl a) 'zero) (eq? (rv-cl b) 'zero)) (rv 'zero s 0 #f)]
    [else (rv-round-sig (rv 'normal s (* (rv-val a) (rv-val b)) #f))]))
(define (rv-div a b)
  (define s (not (eq? (rv-sign a) (rv-sign b))))
  (cond
    [(or (eq? (rv-cl a) 'nan) (eq? (rv-cl b) 'nan)) (unknown "NaN arithmetic")]
    [(eq? (rv-cl b) 'zero) (if (memq (rv-cl a) '(zero)) (nan) (rv 'inf s 0 #f))]
    [(eq? (rv-cl a) 'inf) (if (eq? (rv-cl b) 'inf) (nan) (rv 'inf s 0 #f))]
    [(eq? (rv-cl b) 'inf) (rv 'zero s 0 #f)]
    [(eq? (rv-cl a) 'zero) (rv 'zero s 0 #f)]
    [else (rv-round-sig (rv 'normal s (/ (rv-val a) (rv-val b)) #f))]))

;; ---- comparisons --------------------------------------------------------------
;; real_compare (CODE as a symbol such as 'lt_expr); NaNs are unordered
(define (rv-compare code a b)
  (define un? (or (eq? (rv-cl a) 'nan) (eq? (rv-cl b) 'nan)))
  (define (num x) (case (rv-cl x) [(zero) 0] [(inf) (if (rv-sign x) -inf.0 +inf.0)] [else (signed-value x)]))
  (define (cmp op) (and (not un?) (op (num a) (num b))))
  (case code
    [(lt_expr) (cmp <)] [(le_expr) (cmp <=)] [(gt_expr) (cmp >)] [(ge_expr) (cmp >=)]
    [(eq_expr) (cmp =)] [(ne_expr) (or un? (not (= (num a) (num b))))]
    [(unordered_expr) un?] [(ordered_expr) (not un?)]
    [(unlt_expr) (or un? (< (num a) (num b)))] [(unle_expr) (or un? (<= (num a) (num b)))]
    [(ungt_expr) (or un? (> (num a) (num b)))] [(unge_expr) (or un? (>= (num a) (num b)))]
    [(uneq_expr) (or un? (= (num a) (num b)))] [(ltgt_expr) (and (not un?) (not (= (num a) (num b))))]
    [else (unknown "real_compare ~a" code)]))
;; real_identical (NaN significands: the port has only canonical NaNs)
(define (rv-identical? a b)
  (and (eq? (rv-cl a) (rv-cl b)) (eq? (rv-sign a) (rv-sign b))
       (case (rv-cl a)
         [(normal) (= (rv-val a) (rv-val b))]
         [(nan) (eq? (rv-sig? a) (rv-sig? b))]
         [else #t])))

;; ---- integers -------------------------------------------------------------------
;; real_to_integer: truncation toward zero (specials are not modelled)
(define (rv-integer-value x)
  (case (rv-cl x)
    [(zero) 0]
    [(normal) (truncate (signed-value x))]
    [else (unknown "real_to_integer of ~a" (rv-cl x))]))
(define (rv-from-integer n) (rv-of-rational n))
(define (rv-trunc x) (if (eq? (rv-cl x) 'normal) (keep-sign x (truncate (signed-value x))) x))
(define (rv-floor x) (if (eq? (rv-cl x) 'normal) (keep-sign x (floor (signed-value x))) x))
(define (rv-ceil x) (if (eq? (rv-cl x) 'normal) (keep-sign x (ceiling (signed-value x))) x))
;; a zero result keeps the operand's sign (-0.5 truncates to -0.0)
(define (keep-sign x v) (if (zero? v) (rv 'zero (rv-sign x) 0 #f) (rv-of-rational v)))
