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

(require racket/math racket/match (only-in racket/math exact-floor)
         (only-in "../../../kernel/ir/gimple/types.rkt" tree-attr))
(provide (struct-out rv) (struct-out fmt) mode-format rv-from-tree rv->flonum
         rv-round rv-round-sig rv-plus rv-minus rv-mult rv-div rv-neg
         rv-compare rv-identical? rv-integer-value rv-from-integer
         rv-trunc rv-floor rv-ceil rv-exact? rv-zero rv-one rv-of-rational
         rv-unknown? rv-unknown-why rv->decimal rv->hex rv-abs rv-denormal?
         rv-arith rv-nextafter rv-max-finite rv-exp real-cst-identical? real-cst-equal-integer? real-cst-rv)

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

;; real_arithmetic with its inexact result: (values value inexact?), computed
;; by real.cc's significand steps (rr-add / rr-mult / rr-div below: the
;; truncated 192-bit significand with the lost bits ORed into its lowest
;; bit; an operand 192 or more binary places below the other is dropped)
(define (rv-arith code a b)
  (define r (case code
              [(plus_expr) (rv-plus a b)] [(minus_expr) (rv-minus a b)]
              [(mult_expr) (rv-mult a b)] [(rdiv_expr) (rv-div a b)]
              [else (unknown "real_arithmetic ~a" code)]))
  (cond
    [(and (eq? (rv-cl a) 'normal) (eq? (rv-cl b) 'normal))
     ;; real.cc's own steps: do_add / do_multiply / do_divide
     (define x (rr-of-rv a)) (define y (rr-of-rv b))
     (define-values (v inexact)
       (case code
         [(plus_expr) (rr-add x y #f)] [(minus_expr) (rr-add x y #t)]
         [(mult_expr) (rr-mult/i x y)] [else (rr-div/i x y)]))
     (values (rv-of-rr v) inexact)]
    [else (values r #f)]))
;; TREE_REAL_CST of a REAL_CST tree from either representation ('hex /
;; 'real), #f when it has none
(define (real-cst-rv t)
  (with-handlers ([rv-unknown? (lambda (_) #f)]) (rv-from-tree t (lambda (x k) (tree-attr x k #f)))))
;; real_identical of two REAL_CST trees (#f when the model has no value)
(define (real-cst-identical? a b)
  (define (get t k) (tree-attr t k #f))
  (with-handlers ([rv-unknown? (lambda (_) #f)])
    (rv-identical? (rv-from-tree a get) (rv-from-tree b get))))
;; real_equal of a REAL_CST tree with the integer N (#f without a value)
(define (real-cst-equal-integer? t n)
  (with-handlers ([rv-unknown? (lambda (_) #f)])
    (rv-compare 'eq_expr (rv-from-tree t (lambda (x k) (tree-attr x k #f))) (rv-of-rational n))))
;; REAL_EXP: the exponent e of a normal value 0.f * 2^e; 0 for the others
(define (rv-exp x) (if (eq? (rv-cl x) 'normal) (exponent (rv-val x)) 0))
;; the largest finite number of format F
(define (rv-max-finite f) (rv 'normal #f (* (- 1 (expt 2 (- (fmt-p f)))) (expt 2 (fmt-emax f))) #f))
;; real_nextafter: the neighbour of X (a number of format F) toward Y
(define (rv-nextafter x y f)
  (define p (fmt-p f)) (define emin (fmt-emin f)) (define emax (fmt-emax f))
  (cond
    [(or (eq? (rv-cl x) 'nan) (eq? (rv-cl y) 'nan)) (nan)]
    [(rv-compare 'eq_expr x y) (rv-round y f)]
    [(eq? (rv-cl x) 'zero) (rv 'normal (rv-sign y) (expt 2 (- emin p)) #f)]
    [(eq? (rv-cl x) 'inf) (struct-copy rv (rv-max-finite f) [sign (rv-sign x)])]
    [else
     (define v (rv-val x))
     (define e (exponent v))
     (define ulp (expt 2 (- (max e emin) p)))
     ;; away from zero when Y is beyond X on X's side
     (define away? (if (rv-sign x) (rv-compare 'lt_expr y x) (rv-compare 'gt_expr y x)))
     (cond
       [away?
        (define v1 (+ v ulp))
        (if (>= v1 (expt 2 emax)) (rv 'inf (rv-sign x) 0 #f) (rv 'normal (rv-sign x) v1 #f))]
       [else
        ;; a power of two above the subnormals: the step below is half
        (define v1 (- v (if (and (> e emin) (= v (expt 2 (sub1 e)))) (/ ulp 2) ulp)))
        (if (zero? v1) (rv 'zero (rv-sign x) 0 #f) (rv 'normal (rv-sign x) v1 #f))])]))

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

;; ---- real.cc's significand arithmetic (for real_to_decimal) ------------------
;; (rr cl sign exp sig): SIG the SIGNIFICAND_BITS (192) bit significand as an
;; integer, its top bit set for a normal value; the value is
;; SIG * 2^(EXP - 192).  do_add / do_multiply / do_divide keep real.cc's
;; truncation: bits shifted out set the inexact flag, which is ORed into the
;; lowest bit of the result.
(struct rr (cl sign exp sig) #:transparent)
(define SB 192)
(define SBMAX (expt 2 SB))
(define (rr-zero s) (rr 'zero s 0 0))
(define (rr-norm sign exp sig)
  (if (zero? sig)
      (rr 'zero sign 0 0)
      (let ([shift (- SB (integer-length sig))])
        (rr 'normal sign (- exp shift) (arithmetic-shift sig shift)))))
(define (rr-from-integer n) (rr-norm #f SB n))
(define (rr-of-rv x)
  (case (rv-cl x)
    [(normal)
     (define v (rv-val x)) (define e (exponent v))
     (rr 'normal (rv-sign x) e (* v (expt 2 (- SB e))))]
    [else (rr-zero (rv-sign x))]))
(define (sticky-rshift sig n)
  (if (>= n SB)
      (values 0 (not (zero? sig)))
      (values (arithmetic-shift sig (- n)) (not (zero? (bitwise-and sig (sub1 (expt 2 n))))))))
;; do_add (a, b, subtract_p) for zero and normal operands -> (values r inexact)
(define (rr-add a b subtract?)
  (define sign (rr-sign a))
  (define (xor a b) (not (eq? (and a #t) (and b #t))))
  (define sub? (xor (xor sign (rr-sign b)) subtract?))
  (cond
    [(and (eq? (rr-cl a) 'zero) (eq? (rr-cl b) 'zero)) (values (rr-zero (and sign (not sub?))) #f)]
    [(eq? (rr-cl a) 'zero) (values (struct-copy rr b [sign (xor sign sub?)]) #f)]
    [(eq? (rr-cl b) 'zero) (values a #f)]
    [else
     (define-values (a1 b1 sign1)
       (if (< (rr-exp a) (rr-exp b)) (values b a (xor sign sub?)) (values a b sign)))
     (define dexp (- (rr-exp a1) (rr-exp b1)))
     (define exp (rr-exp a1))
     (cond
       [(>= dexp SB) (values (struct-copy rr a1 [sign sign1]) #t)]
       [else
        (define-values (bs inex) (if (> dexp 0) (sticky-rshift (rr-sig b1) dexp) (values (rr-sig b1) #f)))
        (define-values (sig sign2 exp2 inex2)
          (cond
            [sub?
             (define d (- (rr-sig a1) bs (if inex 1 0)))
             (if (< d 0) (values (- d) (not sign1) exp inex) (values d sign1 exp inex))]
            [else
             (define s (+ (rr-sig a1) bs))
             (if (>= s SBMAX)
                 (let-values ([(s1 i1) (sticky-rshift s 1)]) (values s1 sign1 (add1 exp) (or inex i1)))
                 (values s sign1 exp inex))]))
        (define r (rr-norm sign2 exp2 sig))
        (values (if (eq? (rr-cl r) 'zero)
                    (rr-zero #f)
                    (struct-copy rr r [sig (if inex2 (bitwise-ior (rr-sig r) 1) (rr-sig r))]))
                inex2)])]))
(define (half sig i)
  (define w (bitwise-and (arithmetic-shift sig (- (* 64 (quotient i 2)))) (sub1 (expt 2 64))))
  (if (odd? i) (arithmetic-shift w -32) (bitwise-and w (sub1 (expt 2 32)))))
;; do_multiply: the half-word partial products summed with do_add
(define (rr-mult a b) (let-values ([(r _i) (rr-mult/i a b)]) r))
(define (rr-mult/i a b)
  (define sign (not (eq? (rr-sign a) (rr-sign b))))
  (cond
    [(or (eq? (rr-cl a) 'zero) (eq? (rr-cl b) 'zero)) (values (rr-zero sign) #f)]
    [else
     (define-values (acc inexact)
       (for*/fold ([acc (rr-zero #f)] [inexact #f]) ([i (in-range 6)] #:unless (zero? (half (rr-sig a) i)) [j (in-range 2)])
         (define ai (half (rr-sig a) i))
         (define exp (+ (- (rr-exp a) (* (- 5 i) 32)) (- (rr-exp b) (* (- 1 j) 32))))
         (define usig (for/fold ([s 0]) ([k (in-range j 6 2)])
                        (+ s (arithmetic-shift (* ai (half (rr-sig b) k)) (* 64 (quotient k 2))))))
         (define-values (r inx) (rr-add acc (rr-norm #f exp usig) #f))
         (values r (or inexact inx))))
     (values (struct-copy rr acc [sign sign]) inexact)]))
;; do_divide: div_significands' restoring division
(define (rr-div a b) (let-values ([(r _i) (rr-div/i a b)]) r))
(define (rr-div/i a b)
  (define sign (not (eq? (rr-sign a) (rr-sign b))))
  (cond
    [(eq? (rr-cl a) 'zero) (values (rr-zero sign) #f)]
    [else
     (define n (* (rr-sig a) (expt 2 (sub1 SB))))
     (define q (quotient n (rr-sig b)))
     (define inexact (not (zero? (remainder n (rr-sig b)))))
     (define r (rr-norm sign (+ (- (rr-exp a) (rr-exp b)) 1) q))
     (values (struct-copy rr r [sig (if inexact (bitwise-ior (rr-sig r) 1) (rr-sig r))]) inexact)]))
(define (rv-of-rr x)
  (if (eq? (rr-cl x) 'zero)
      (rv 'zero (rr-sign x) 0 #f)
      (rv 'normal (rr-sign x) (* (rr-sig x) (expt 2 (- (rr-exp x) SB))) #f)))
;; do_compare of nonnegative values
(define (rr-cmp a b)
  (cond
    [(and (eq? (rr-cl a) 'zero) (eq? (rr-cl b) 'zero)) 0]
    [(eq? (rr-cl a) 'zero) -1]
    [(eq? (rr-cl b) 'zero) 1]
    [(not (= (rr-exp a) (rr-exp b))) (if (> (rr-exp a) (rr-exp b)) 1 -1)]
    [else (let ([x (rr-sig a)] [y (rr-sig b)]) (cond [(> x y) 1] [(< x y) -1] [else 0]))]))
(define (rr-fix-trunc r)
  (cond
    [(not (eq? (rr-cl r) 'normal)) r]
    [(<= (rr-exp r) 0) (rr-zero (rr-sign r))]
    [(< (rr-exp r) SB)
     (define k (- SB (rr-exp r)))
     (struct-copy rr r [sig (bitwise-and (rr-sig r) (bitwise-not (sub1 (expt 2 k))))])]
    [else r]))
;; rtd_divmod: (values quotient remainder)
(define (rr-divmod num den)
  (cond
    [(or (eq? (rr-cl num) 'zero) (< (rr-exp num) (rr-exp den))) (values 0 num)]
    [else
     (define n (* (rr-sig num) (expt 2 (- (rr-exp num) (rr-exp den)))))
     (define q (quotient n (rr-sig den)))
     (values q (rr-norm (rr-sign num) (rr-exp den) (- n (* q (rr-sig den)))))]))
(define ten-ptwo (make-hasheqv))
(define (ten-to-ptwo n)
  (hash-ref! ten-ptwo n
             (lambda () (if (< n 5)
                            (rr-from-integer (expt 10 (expt 2 n)))
                            (let ([t (ten-to-ptwo (sub1 n))]) (rr-mult t t))))))
(define ten-mptwo (make-hasheqv))
(define (ten-to-mptwo n) (hash-ref! ten-mptwo n (lambda () (rr-div (rr-from-integer 1) (ten-to-ptwo n)))))
(define (floor-log2 n) (if (<= n 0) -1 (sub1 (integer-length n))))
(define M-LOG10-2 0.30102999566398119521)
;; real_to_decimal (str, r, 100, 0, 1) of a normal value
(define (rr->decimal x)
  (define r0 (rr-of-rv x))
  (define sign (rr-sign r0))
  (define r1 (struct-copy rr r0 [sign #f]))
  (define one (rr-from-integer 1))
  (define ten (ten-to-ptwo 0))
  (define buf-digits
    (let loop ([d (exact-truncate (* (rr-exp r1) M-LOG10-2))] [n 1])
      (if (zero? d) (- 100 1 1 2 n 1) (loop (quotient d 10) (add1 n)))))
  (define digits (min 57 buf-digits))
  (define dec-exp 0)
  (define pten one)
  (define r r1)
  (define cmp-one (rr-cmp r1 one))
  (when (> cmp-one 0)
    (define u (struct-copy rr r1 [exp (sub1 SB)]))
    (for ([m (in-range (floor-log2 buf-digits) -1 -1)])
      (define t (rr-div u (ten-to-ptwo m)))
      (when (= (rr-sig (rr-fix-trunc t)) (rr-sig t))
        (set! u t) (set! dec-exp (+ dec-exp (expt 2 m)))))
    (set! u (struct-copy rr u [exp (+ (rr-exp u) (rr-exp r1) (- (sub1 SB)))]))
    (set! r u)
    (cond
      [(> (rr-exp r) 0)
       (for ([m (in-range (add1 (floor-log2 (exact-truncate (* (rr-exp r) M-LOG10-2)))) -1 -1)])
         (define p (ten-to-ptwo m))
         (when (>= (rr-cmp u p) 0)
           (set! u (rr-div u p)) (set! pten (rr-mult pten p)) (set! dec-exp (+ dec-exp (expt 2 m)))))]
      [else (set! cmp-one -1)]))
  (when (< cmp-one 0)
    (define v r)
    (let loop ()
      (unless (not (zero? (bitwise-and (rr-sig v) 7)))
        (define u (rr-mult v ten))
        (unless (or (> (rr-exp u) 0) (eq? (rr-cl u) 'zero))
          (set! v u) (set! dec-exp (sub1 dec-exp)) (loop))))
    (set! r v)
    (for ([m (in-range (add1 (floor-log2 (exact-truncate (* (- (rr-exp r)) M-LOG10-2)))) -1 -1)])
      (when (<= (rr-cmp v (ten-to-mptwo m)) 0)
        (set! v (rr-mult v (ten-to-ptwo m))) (set! pten (rr-mult pten (ten-to-ptwo m)))
        (set! dec-exp (- dec-exp (expt 2 m)))))
    (set! pten (rr-div one pten)))
  (define (divmod!) (let-values ([(q rem) (rr-divmod r pten)]) (set! r rem) q))
  (define (times10!) (set! r (rr-mult r ten)))
  (define out '())                                  ; digit characters, reversed
  (define (emit! d) (set! out (cons d out)))
  (define d0 (divmod!))
  (define d1 (if (and (zero? d0) (not (zero? (rr-sig r))))
                 (begin (times10!) (set! dec-exp (sub1 dec-exp)) (divmod!))
                 d0))
  (define left digits)
  (cond
    [(= d1 10) (emit! 1) (set! left (sub1 left)) (when (> left 0) (emit! 0)) (set! dec-exp (add1 dec-exp))]
    [else (emit! d1)])
  (let loop () (set! left (sub1 left)) (when (> left 0) (times10!) (emit! (divmod!)) (loop)))
  (times10!)
  (define rd0 (divmod!))
  (define rd (if (= rd0 5) (if (or (not (zero? (rr-sig r))) (odd? (car out))) 6 5) rd0))
  (define ds0 (reverse out))
  ;; rounding up with the carry; all nines become "10..."
  (define-values (ds dec-exp*)
    (if (> rd 5)
        (let loop ([rev (reverse ds0)] [acc '()])
          (cond
            [(null? rev) (values (cons 1 (cdr acc)) (add1 dec-exp))]
            [(= (car rev) 9) (loop (cdr rev) (cons 0 acc))]
            [else (values (append (reverse (cdr rev)) (list (add1 (car rev))) acc) dec-exp)]))
        (values ds0 dec-exp)))
  (define frac0 (map number->string (cdr ds)))
  (define frac (let loop ([l (reverse frac0)]) (if (and (> (length l) 1) (equal? (car l) "0")) (loop (cdr l)) (reverse l))))
  (format "~a~a.~ae~a~a" (if sign "-" "") (car ds) (apply string-append (if (null? frac) '("0") frac))
          (if (< dec-exp* 0) "-" "+") (abs dec-exp*)))

;; real_to_decimal (str, r, 100, 0, 1): 57 significant digits (SIGNIFICAND_BITS
;; * log10 2) produced by real.cc's algorithm on the 192-bit significand
;; (rr->decimal), the last rounded half to even, trailing zeros cropped;
;; "d.ddde+N"
(define (rv->decimal x)
  (case (rv-cl x)
    [(zero) (if (rv-sign x) "-0.0" "0.0")]
    [(inf) (if (rv-sign x) "-Inf" "+Inf")]
    [(nan) (format "~a~aNaN" (if (rv-sign x) "-" "+") (if (rv-sig? x) "S" "Q"))]
    [else (rr->decimal x)]))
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
  (check-equal? (rv->decimal tenth) "1.000000000000000055511151231257827021181583404541015625e-1")
  (define df (mode-format "DF"))
  (define pinf (rv 'inf #f 0 #f)) (define ninf (rv 'inf #t 0 #f))
  ;; nextafter (1.0, 0.0) = 1 - 2^-53, nextafter (1.0, 2.0) = 1 + 2^-52
  (check-equal? (rv-nextafter (rv-of-rational 1) rv-zero df) (rv-of-rational (- 1 (expt 2 -53))))
  (check-equal? (rv-nextafter (rv-of-rational 1) pinf df) (rv-of-rational (+ 1 (expt 2 -52))))
  (check-equal? (rv-nextafter rv-zero ninf df) (rv 'normal #t (expt 2 -1074) #f))
  (check-equal? (rv-nextafter (rv-max-finite df) pinf df) pinf)
  (check-equal? (rv-nextafter pinf ninf df) (rv-max-finite df))
  ;; 0.1 + 0.2 is not exact in 192 bits only when the operands are not
  (define-values (v i) (rv-arith 'plus_expr (rv-of-rational 1) (rv-of-rational 2)))
  (check-equal? v (rv-of-rational 3)) (check-false i)
  (define-values (v3 i3) (rv-arith 'rdiv_expr (rv-of-rational 1) (rv-of-rational 3)))
  (check-true (< (abs (- (rv-val v3) 1/3)) (expt 2 -190))) (check-true i3)
  ;; do_add drops an operand 192 or more places below the other
  (define-values (v4 i4) (rv-arith 'minus_expr (rv-of-rational 1) (rv-of-rational (expt 2 -300))))
  (check-equal? v4 (rv-of-rational 1)) (check-true i4)
  ;; real_to_decimal digits as GCC prints them (real.cc's 192-bit steps
  ;; differ from the exact expansion in the last digit)
  (define (hexdec h) (rv->decimal (rv-from-tree #f (lambda (t k) (and (eq? k 'hex) h)))))
  (check-equal? (hexdec "0x0.ab70fe17c79ac8p-996") "1.00000000000000002505909183520875968569614680770370524992e-300")
  (check-equal? (hexdec "0x0.fffffffffffff8p+1024") "1.79769313486231570814527423731704356798070567525844996599e+308")
  (check-equal? (hexdec "-0x0.bdcp-1061") "-2.99996660154804901624012571029584017300064312147417996959e-320")
  (check-equal? (hexdec "0x0.8ba2e8ba2e8bap-1") "2.727272727272727070868540977244265377521514892578125e-1"))
