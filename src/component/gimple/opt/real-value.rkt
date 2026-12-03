#lang racket/base
;;
;; opt: REAL_VALUE_TYPE (real.cc), shared by frange.rkt and the match.pd
;; interpreter (gcc-match/capi.rkt).  Ported from gcc/real.cc (GPLv3+)
;; function by function; see doc/roadmap.md 6.3 for the licensing note.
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

(require racket/math racket/match (only-in racket/math exact-floor))
(provide (struct-out rv) (struct-out fmt) mode-format rv-from-tree rv->flonum
         rv-round rv-round-sig rv-plus rv-minus rv-mult rv-div rv-neg
         rv-compare rv-identical? rv-integer-value rv-from-integer
         rv-trunc rv-floor rv-ceil rv-exact? rv-zero rv-one rv-of-rational
         rv-unknown? rv-unknown-why rv->decimal rv->hex rv-abs rv-denormal?)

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

(define (rv-abs x) (struct-copy rv x [sign #f]))
;; real_isdenormal for format F: a normal value whose exponent is below emin
(define (rv-denormal? x f) (and (eq? (rv-cl x) 'normal) (< (exponent (rv-val x)) (fmt-emin f))))

;; real_to_decimal (str, r, 100, 0, 1): 57 significant digits (SIGNIFICAND_BITS
;; * log10 2), the last rounded half to even on the remaining digits, trailing
;; zeros cropped; "d.ddde+N"
(define (rv->decimal x)
  (case (rv-cl x)
    [(zero) (if (rv-sign x) "-0.0" "0.0")]
    [(inf) (if (rv-sign x) "-Inf" "+Inf")]
    [(nan) (format "~a~aNaN" (if (rv-sign x) "-" "+") (if (rv-sig? x) "S" "Q"))]
    [else
     (define v (rv-val x))
     (define e10 (let loop ([e (- (exact-floor (* (- (integer-length (numerator v)) (integer-length (denominator v))) 0.30103)) 1)])
                   (cond [(>= (/ v (expt 10 e)) 10) (loop (add1 e))] [(< (/ v (expt 10 e)) 1) (loop (sub1 e))] [else e])))
     (define digits 57)
     (define scaled (* (/ v (expt 10 e10)) (expt 10 (sub1 digits))))     ; [10^56, 10^57)
     (define n0 (floor scaled))
     (define rem (- scaled n0))
     (define n (cond [(> rem 1/2) (add1 n0)] [(< rem 1/2) n0] [(odd? n0) (add1 n0)] [else n0]))
     ;; a carry out of the first digit
     (define-values (n* e*) (if (>= n (expt 10 digits)) (values (quotient n 10) (add1 e10)) (values n e10)))
     (define ds (number->string n*))
     (define frac (let loop ([f (substring ds 1)]) (if (and (> (string-length f) 1) (char=? (string-ref f (sub1 (string-length f))) #\0)) (loop (substring f 0 (sub1 (string-length f)))) f)))
     (format "~a~a.~ae~a~a" (if (rv-sign x) "-" "") (substring ds 0 1) frac (if (< e* 0) "-" "+") (abs e*))]))
;; real_to_hexadecimal (str, r, 100, 0, 1): "0x0.HHHp+E" with the
;; significand's hex digits, trailing zeros cropped (at least one digit)
(define (rv->hex x)
  (case (rv-cl x)
    [(zero) (if (rv-sign x) "-0x0.0p+0" "0x0.0p+0")]
    [(inf) (if (rv-sign x) "-Inf" "+Inf")]
    [(nan) (format "~a~aNaN" (if (rv-sign x) "-" "+") (if (rv-sig? x) "S" "Q"))]
    [else
     (define v (rv-val x))
     (define e (exponent v))
     (define f (/ v (expt 2 e)))                                   ; [1/2, 1)
     (define digs (let loop ([f f] [n 0] [acc '()])
                    (if (or (= n 48) (zero? f)) (reverse acc)
                        (let* ([g (* f 16)] [d (floor g)]) (loop (- g d) (add1 n) (cons d acc))))))
     (define s (apply string-append (map (lambda (d) (string (string-ref "0123456789abcdef" d))) (if (null? digs) '(0) digs))))
     (format "~a0x0.~ap~a~a" (if (rv-sign x) "-" "") s (if (< e 0) "-" "+") (abs e))]))

(module+ test
  (require rackunit)
  (define (dec q) (rv->decimal (rv-of-rational q)))
  (define (hex q) (rv->hex (rv-of-rational q)))
  (check-equal? (dec 0) "0.0")
  (check-equal? (hex 0) "0x0.0p+0")
  (check-equal? (dec 1/2) "5.0e-1")
  (check-equal? (hex 1/2) "0x0.8p+0")
  (check-equal? (hex 100) "0x0.c8p+7")
  (check-equal? (hex 1) "0x0.8p+1")
  (check-equal? (dec 1) "1.0e+0")
  ;; 0.1 rounded to double
  (define tenth (rv-round (rv-of-rational 1/10) (mode-format "DF")))
  (check-equal? (rv->hex tenth) "0x0.ccccccccccccdp-3")
  (check-equal? (rv->decimal tenth) "1.000000000000000055511151231257827021181583404541015625e-1"))
