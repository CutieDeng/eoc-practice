#lang racket/base

;; ============================================================
;; opt: the printf-family check of the strlen pass (strlen1)
;; (gcc/gimple-ssa-sprintf.cc handle_printf_call, 12.5 and 15.2 alike)
;; ============================================================
;;
;; strlen1 runs loop_optimizer_init (LOOPS_NORMAL), then walks the
;; dominator tree (children in RPO order) and the statements forward; for
;; every call to a printf-family builtin (printf, fprintf, sprintf,
;; snprintf and their _chk / _unlocked forms) handle_printf_call:
;; - the dump line "FILE:LINE: FN: objsize = N, fmtstr = "FMT"";
; - compute_format_length: each directive (plain text, %%, the integer
;;   conversions d i u o x X b with flags, constant width / precision and
;;   the hh h l ll L j z t modifiers, %c, %s) is printed by
;;   parse_directive and measured by its format function; format_directive
;;   adds its result [min, likely, max, unlikely] to the running total
;;   and prints both (the terminating NUL counts as a last directive);
; - try_substitute_return_value: an exact and safe result is substituted
;;   for the return value ("Substituting N for return value."; a used lhs
;;   is moved to `lhs = N' after the call), otherwise a used int lhs gets
;;   the range or the result is discarded ("Setting / Discarding ...");
;; - try_simplify_call: snprintf / sprintf with a format without `%'
;;   become memcpy (builtin-fold.rkt).
;; Integer argument ranges come from the ranger at the call; %s lengths
;; from the static part of get_range_strlen (string constants, char
;; arrays: [0, size - 1]; copies and PHIs of those).
;;
;; Not ported: the strlen pass's own string length tracking
;; (get_range_strlen_dynamic over strinfo; a string written earlier in
;; the function is unknown here), floating-point and wide directives,
;; `*' width or precision from a non-constant argument, user functions
;; with attribute format (their argument indices are not in the dump),
;; the va_list variants' arguments, the "%s" forms of the simplification,
;; warnings (they do not change the dump).
;; ============================================================

(require racket/list
         racket/string
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         (only-in "../ssa.rkt" stmt-vdef)
         "ssa-ops.rkt"
         "mfn.rkt"
         "irange.rkt"
         "ranger.rkt"
         "range-info.rkt"
         (only-in "fnspec.rkt" call-builtin-code)
         (only-in "../builtin-fold.rkt" fold-sprintf-to-copy c-getstr string-arg)
         (only-in "../gimplify.rkt" is-gimple-min-invariant)
         (only-in "scev.rkt" with-loops bb-loop loop-num poly? analyze-scalar-evolution instantiate-parameters
                  initial-condition-in-loop-num evolution-part-in-loop-num scev-probably-wraps?)
         (only-in "niter-bounds.rkt" estimate-numbers-of-iterations! max-loop-iterations))

(provide printf-pass)

(define HWI-MAX (sub1 (expt 2 63)))
(define HWI-M1U (sub1 (expt 2 64)))       ; HOST_WIDE_INT_M1U
(define INT-MAX 2147483647)
(define INT-MIN -2147483648)
(define DIR-MAX (+ INT-MAX 4932 2))       ; target_dir_max
(define SIZE-MAX HWI-M1U)
(define WARN-LEVEL 1)

;; a result range (min likely max unlikely), mutable like GCC's
(struct rr ([min #:mutable] [likely #:mutable] [max #:mutable] [unlikely #:mutable]) #:transparent)
;; fmtresult
(struct fres ([range #:mutable] [knownrange #:mutable] [mayfail #:mutable] [nullp #:mutable]) #:transparent)
(define (fres1 [min HWI-MAX])           ; fmtresult (min)
  (fres (rr min min min min) (< min HWI-MAX) #f #f))
(define (fres2 min max [likely HWI-MAX]) ; fmtresult (min, max, likely)
  (fres (rr min (if (< max likely) min likely) max max) (and (< min HWI-MAX) (< max HWI-MAX)) #f #f))

;; the printed form of an unsigned HOST_WIDE_INT through %ld
(define (hwi-dec v) (if (> v HWI-MAX) (- v (expt 2 64)) v))
(define (u+ a b) (modulo (+ a b) (expt 2 64)))

;; directive
(struct dir (no beg len flags width prec modifier specifier arg fmtfunc) #:mutable)

;; adjust_for_width_or_precision (warn_level <= 1)
(define (adjust! r adjust)
  (define rg (fres-range r))
  (define minadjusted #f)
  (cond
    [(>= (car adjust) 0)
     (when (< (rr-min rg) (car adjust)) (set-rr-min! rg (car adjust)) (set! minadjusted #t))
     (when (< (rr-likely rg) (rr-min rg)) (set-rr-likely! rg (rr-min rg)))]
    [(and (= (car adjust) INT-MIN) (= (cdr adjust) INT-MAX)) (set-fres-knownrange! r #f)])
  (when (and (> (cdr adjust) 0) (< (rr-max rg) (cdr adjust)))
    (set-rr-max! rg (cdr adjust))
    (set-fres-knownrange! r minadjusted))
  (when (< (rr-likely rg) (if (> (rr-min rg) 0) (rr-min rg) 1))
    (set-rr-likely! rg (cond [(> (rr-min rg) 0) (rr-min rg)]
                             [(and (> (rr-max rg) 0) (< (rr-max rg) HWI-MAX)) 1]
                             [else 0])))
  (when (< (rr-unlikely rg) (rr-max rg)) (set-rr-unlikely! rg (rr-max rg)))
  r)

;; ---- integers --------------------------------------------------------

(define (ilog x base) (let loop ([x x] [n 0]) (let ([n (add1 n)] [x (quotient x base)]) (if (zero? x) n (loop x n)))))
;; tree_digits for the value V (already in the directive's type)
(define (tree-digits v base prec plus prefix)
  (define-values (absval res)
    (cond [(< v 0) (if (= v (- (expt 2 63))) (values HWI-MAX 1) (values (- v) 1))]
          [else (values v (if plus 1 0))]))
  (define ndigs (ilog absval base))
  (define r (+ res (if (< prec ndigs) ndigs prec)))
  (cond
    [(and prefix (> absval 0) (= base 8) (<= prec ndigs)) (add1 r)]
    [(and prefix (> absval 0) (memv base '(16 2))) (+ r 2)]
    [else r]))

;; a type as (precision . unsigned?)
(define (type-ps st t) (cons (or (type-attr st t 'precision #f) 64) (and (type-attr st t 'unsigned #f) #t)))
(define (ps-min ps) (if (cdr ps) 0 (- (expt 2 (sub1 (car ps))))))
(define (ps-max ps) (if (cdr ps) (sub1 (expt 2 (car ps))) (sub1 (expt 2 (sub1 (car ps))))))
(define (ps-fit ps v)                     ; force_fit_type / fold_convert of a value
  (define m (modulo v (expt 2 (car ps))))
  (if (and (not (cdr ps)) (>= m (expt 2 (sub1 (car ps))))) (- m (expt 2 (car ps))) m))

(define (format-integer st Rr id d arg)
  (define spec (dir-specifier d))
  (define flags (dir-flags d))
  (define maybebase (memv #\# flags))
  (define sign (memv spec '(#\d #\i)))
  (define maybesign (and sign (or (memv #\space flags) (memv #\+ flags)) #t))
  (define base (case spec [(#\d #\i #\u) 10] [(#\b #\B) 2] [(#\o) 8] [else 16]))
  (define dirtype
    (case (dir-modifier d)
      [(none) (cons 32 (not sign))]
      [(h) (cons 16 (not sign))]
      [(hh) (cons 8 (not sign))]
      [(l ll L z t j) (cons 64 (not sign))]))
  (define (from-const v)
    (define r (fres1))
    (define cv (ps-fit dirtype v))
    (define prec (dir-prec d))
    (define rg (fres-range r))
    (cond
      [(and (<= (car prec) 0) (>= (cdr prec) 0) (zero? v))
       (set-rr-min! rg (if (or (and (= base 8) (memv #\# flags)) maybesign) 1 0))
       (cond [(and (= (rr-min rg) 0) (not (= (car prec) (cdr prec)))) (set-rr-max! rg 1) (set-rr-likely! rg 1)]
             [else (set-rr-max! rg (rr-min rg)) (set-rr-likely! rg (rr-min rg))])]
      [else
       (set-rr-min! rg (tree-digits cv base (car prec) maybesign maybebase))
       (set-rr-max! rg (if (= (car prec) (cdr prec)) (rr-min rg) (tree-digits cv base (cdr prec) maybesign maybebase)))
       (set-rr-likely! rg (rr-min rg))
       (set-fres-knownrange! r #t)])
    (set-rr-unlikely! rg (rr-max rg))
    (adjust! r (dir-width d))
    (adjust! r (dir-prec d))
    r)
  (cond
    [(and arg (eq? (tree-code arg) 'integer_cst)) (from-const (tree-attr arg 'value))]
    [(and arg (not (or (integral-type-p st (tree-type arg)) (pointer-type-p st (tree-type arg)))))
     (fres1)]
    [else
     (define r (fres1))
     (define argtype0 (if arg (type-ps st (tree-type arg)) dirtype))
     (define pointer? (and arg (pointer-type-p st (tree-type arg))))
     (define known-wp? (and (= (car (dir-width d)) (cdr (dir-width d))) (= (car (dir-prec d)) (cdr (dir-prec d)))))
     (define-values (argmin argmax argtype)
       (let/ec k
         (when (and arg (ssa-name? arg) (integral-type-p st (tree-type arg)))
           (define vr (rg-range-of-expr* Rr arg id))
           (cond
             [(and vr (not (ir-varying? vr)) (not (ir-undefined? vr)))
              (define lo (ir-lower vr)) (define hi (ir-upper vr))
              (set-fres-knownrange! r (and (or (not (= lo (ps-min dirtype))) (not (= hi (ps-max dirtype)))) known-wp?))
              (k lo hi argtype0)]
             [else
              (define def (mfn-def-stmt (R-m Rr) arg))
              (when (and def (gassign? def))
                (case (gassign-code def)
                  [(integer_cst) (k 'const (tree-attr (gassign-rhs1 def) 'value) #f)]
                  [(nop_expr convert_expr)
                   (define t (tree-type (gassign-rhs1 def)))
                   (when (or (integral-type-p st t) (pointer-type-p st t))
                     (k #f #f (if (pointer-type-p st t) 'pointer (type-ps st t))))]
                  [else (void)]))]))
         (values #f #f (if pointer? 'pointer argtype0))))
     (cond
       [(eq? argmin 'const) (from-const argmax)]
       [else
        (define at (if (eq? argtype 'pointer) (cons 64 #t) argtype))
        (define-values (amin amax)
          (if argmin (values argmin argmax) (values (ps-min at) (ps-max at))))
        ;; adjust_range_for_overflow
        (define-values (amin* amax* overflow?)
          (cond
            [(and (= (car at) (car dirtype)) (eq? (cdr at) (cdr dirtype))) (values amin amax #f)]
            [(or (>= (car dirtype) (car at)) (zero? (arithmetic-shift (- amax amin) (- (car dirtype)))))
             (define a (ps-fit dirtype amin)) (define b (ps-fit dirtype amax))
             (if (<= a b) (values a b #f) (values (ps-min dirtype) (ps-max dirtype) #t))]
            [else (values (ps-min dirtype) (ps-max dirtype) #t)]))
        (when overflow? (set-fres-knownrange! r #f))
        (define rg (fres-range r))
        (define (len-min v) (rr-min (fres-range (from-const v))))
        (define (len-max v) (rr-max (fres-range (from-const v))))
        (cond
          [(or (cdr dirtype) (>= amin* 0)) (set-rr-min! rg (len-min amin*)) (set-rr-max! rg (len-max amax*))]
          [(< amax* 0) (set-rr-min! rg (len-min amax*)) (set-rr-max! rg (len-max amin*))]
          [else (set-rr-min! rg (len-min 0)) (set-rr-max! rg (max (len-max amin*) (len-max amax*)))])
        (cond
          [(fres-knownrange r) (set-rr-likely! rg (rr-max rg))]
          [else
           (set-rr-likely! rg (rr-min rg))
           (when (and maybebase (not (= base 10)) (or (< amin* 0) (> amax* 0)))
             (cond
               [(= (rr-min rg) 1) (set-rr-likely! rg (+ (rr-likely rg) (if (= base 8) 1 2)))]
               [(and (= (rr-min rg) 2) (memv base '(16 2)) (or (= (car (dir-width d)) 2) (= (car (dir-prec d)) 2)))
                (set-rr-likely! rg (add1 (rr-likely rg)))]))])
        (set-rr-unlikely! rg (rr-max rg))
        (adjust! r (dir-width d))
        (adjust! r (dir-prec d))
        r])]))

;; ---- strings ---------------------------------------------------------

;; the static get_range_strlen: (values minlen maxlen maxbound) or #f
(define (strlen-range st m arg)
  (let loop ([t arg] [seen '()])
    (cond
      [(not t) #f]
      [(string-arg t)
       => (lambda (p)
            (define s (c-getstr t))
            (and s (let ([n (bytes-length s)]) (list n n n))))]
      [(and (eq? (tree-code t) 'addr_expr) (eq? (tree-code (tree-operand t 0)) 'var_decl))
       (define v (tree-operand t 0))
       (define at (tree-type v))
       (define sz (and (eq? (type-code st at) 'array_type) (tree-attr v 'size-unit #f)))
       (define n (and sz (eq? (tree-code sz) 'integer_cst) (tree-attr sz 'value)))
       (and n (> n 0) (list 0 (sub1 n) (sub1 n)))]
      [(and (ssa-name? t) (not (memv (ssa-name-version t) seen)))
       (define def (mfn-def-stmt m t))
       (cond
         [(and def (gassign? def) (eq? (gimple-rhs-class st (gassign-code def)) 'single))
          (loop (gassign-rhs1 def) (cons (ssa-name-version t) seen))]
         [(and def (gphi? def))
          (define rs (for/list ([a (in-pvector (gphi-args def))]) (loop (cdr a) (cons (ssa-name-version t) seen))))
          (and (andmap values rs)
               (list (apply min (map first rs)) (apply max (map second rs)) (apply max (map third rs))))]
         [else #f])]
      [else #f])))

;; c_strlen_data as a vector #(minlen maxlen maxbound): an integer, #f
;; (NULL_TREE) or, for maxbound, 'request (get_string_length's non-null
;; non-integer node asking for the length of the longest string in a
;; PHI); SIZE_MAX of size_t is all ones
(define ALL1 (sub1 (expt 2 64)))
(define LENMAX (- (sub1 (expt 2 63)) 2))     ; max_object_size () - 2

;; get_range_strlen (gimple-fold.cc), the wrapper over the static walk
;; (strlen-range above): a failure gives [0, SIZE_MAX]; a MAXBOUND left
;; at its initial non-null value becomes SIZE_MAX
(define (lendata-static! st m arg pd)
  (define mb0 (vector-ref pd 2))
  (define r (strlen-range st m arg))
  (cond
    [r (vector-set! pd 0 (first r)) (vector-set! pd 1 (second r))
       (let ([mb (vector-ref pd 2)])
         (when (or (not mb) (not (exact-integer? mb)) (< mb (third r))) (vector-set! pd 2 (third r))))]
    [else (vector-set! pd 0 0) (vector-set! pd 1 ALL1)])
  (unless (vector-ref pd 0) (vector-set! pd 0 0))
  (when (and mb0 (eq? (vector-ref pd 2) mb0)) (vector-set! pd 2 ALL1)))

;; get_range_strlen_dynamic (tree-ssa-strlen.cc, 12.5 and 15.2 alike) without
;; the strlen pass's string tracking (get_stridx knows only string
;; constants): a constant string's length, a PHI through
;; get_range_strlen_phi, else the static get_range_strlen.  -> #f when the
;; PHI walk ran out of its ssa_name_def_chain_limit (512) budget
(define (lendata-dyn! st m src pd visited budget)
  (define phi (and (ssa-name? src) (let ([d (mfn-def-stmt m src)]) (and d (gphi? d) d))))
  (cond
    [(and (not phi) (c-getstr src))
     => (lambda (b) (define n (bytes-length b)) (vector-set! pd 0 n) (vector-set! pd 1 n) (vector-set! pd 2 n) #t)]
    [phi (lendata-phi! st m src phi pd visited budget)]
    [else (lendata-static! st m src pd) #t]))

;; get_range_strlen_phi: an argument of unknown length only makes the
;; maximum unbounded; the others lower the minimum, raise the maximum and
;; the bound (an all-ones bound does not replace an integer one)
(define (lendata-phi! st m src phi pd visited budget)
  (define v (ssa-name-version src))
  (cond
    [(hash-ref visited v #f) #t]
    [(begin (hash-set! visited v #t) (<= (unbox budget) 0)) #f]
    [else
     (set-box! budget (sub1 (unbox budget)))
     (for ([a (in-pvector (gphi-args phi))])
       (define arg (cdr a))
       (unless (and (ssa-name? arg) (= (ssa-name-version arg) v))
         (define ad (vector #f #f #f))
         (cond
           [(not (lendata-dyn! st m arg ad visited budget)) (vector-set! pd 1 ALL1)]
           [(let ([mn (vector-ref ad 0)] [mx (vector-ref ad 1)] [mb (vector-ref ad 2)])
              (or (not mn) (and (eqv? mn 0) (or (not mb) (eqv? mb ALL1)) (eqv? mx ALL1))))
            (vector-set! pd 1 ALL1)]
           [else
            (define mn (vector-ref ad 0)) (define mx (vector-ref ad 1)) (define mb (vector-ref ad 2))
            (when (and (exact-integer? mn) (or (not (vector-ref pd 0)) (< mn (vector-ref pd 0)))) (vector-set! pd 0 mn))
            (when (and (exact-integer? mx) (or (not (vector-ref pd 1)) (< (vector-ref pd 1) mx))) (vector-set! pd 1 mx))
            (define pmb (vector-ref pd 2))
            (when (or (not pmb) (not (exact-integer? pmb))
                      (and (exact-integer? mb) (< pmb mb) (not (= mb ALL1))))
              (vector-set! pd 2 mb))])))
     #t]))

;; get_string_length (12.5 and 15.2 alike; max_size 0: -Wrestrict is off)
(define (string-length-result st m arg)
  (define pd (vector #f #f 'request))
  (when arg (lendata-dyn! st m arg pd (make-hasheqv) (box 512)))
  (define mn (vector-ref pd 0)) (define mx (vector-ref pd 1)) (define mb (vector-ref pd 2))
  (cond
    [(or (not arg) (and mb (not (exact-integer? mb))) (not (exact-integer? mx))) (fres1)]
    [(and (eqv? mn 0) (or (not mb) (<= LENMAX mb)) (<= LENMAX mx)) (fres1)]
    [else
     (define min0 (if (exact-integer? mn) mn 0))
     (define max0 (if (exact-integer? mb) mb HWI-M1U))
     (define unbounded (or (= mx ALL1) (and (exact-integer? mb) (< mb mx))))
     (define max1 (if (and (> min0 0) (< min0 HWI-M1U) unbounded) HWI-M1U max0))
     (define min2 (if (= min0 ALL1) HWI-M1U min0))
     (define max2 (if (= max1 ALL1) HWI-M1U max1))
     (define res (fres2 min2 max2))
     (define rg (fres-range res))
     (cond
       [(< (rr-max rg) INT-MAX) (set-fres-knownrange! res #t) (set-rr-likely! rg (rr-max rg))]
       [else
        (set-rr-likely! rg (if (> (rr-min rg) 0) (rr-min rg) (if (> WARN-LEVEL 1) 1 0)))
        (when (and (exact-integer? mb) (not (= mb ALL1))) (set-rr-min! rg 0))])
     (set-rr-unlikely! rg (if unbounded HWI-MAX (rr-max rg)))
     res]))

(define (format-string st m d arg)
  (define slen (string-length-result st m arg))
  (define sr (fres-range slen))
  (define prec (dir-prec d))
  (define res (fres1))
  (cond
    [(memv (dir-modifier d) '(l)) (error 'sprintf "%ls is not ported")]
    [(and (= (rr-min sr) (rr-max sr)) (< (rr-min sr) HWI-MAX))
     (define rg (struct-copy rr sr))
     (set-fres-range! res rg)
     (set-fres-knownrange! res #t)
     (cond [(and (< (car prec) 0) (> (cdr prec) -1)) (set-rr-min! rg 0)]
           [(and (>= (car prec) 0) (< (car prec) (rr-min rg))) (set-rr-min! rg (car prec))])
     (when (and (>= (cdr prec) 0) (< (cdr prec) (rr-max rg)))
       (set-rr-max! rg (cdr prec)) (set-rr-likely! rg (cdr prec)) (set-rr-unlikely! rg (cdr prec)))]
    [(and arg (eq? (tree-code arg) 'integer_cst) (zero? (tree-attr arg 'value)))
     (define r0 (fres1 0)) (set-fres-nullp! r0 #t) (set! res r0)]
    [else
     (define rg (struct-copy rr sr))
     (set-fres-range! res rg)
     (cond
       [(>= (car prec) 0)
        (cond [(>= (rr-min sr) INT-MAX) (set-rr-min! rg 0)]
              [(< (car prec) (rr-min sr)) (set-rr-min! rg (car prec))])
        (when (or (< (cdr prec) (rr-max sr)) (>= (rr-max sr) INT-MAX))
          (set-rr-max! rg (cdr prec)) (set-rr-unlikely! rg (cdr prec)))
        (set-rr-likely! rg (cond [(= (car prec) (cdr prec)) (if (< (car prec) (rr-max sr)) (car prec) (rr-max sr))]
                                 [(> (car prec) 0) (rr-min rg)]
                                 [else 0]))]
       [(>= (cdr prec) 0)
        (set-rr-min! rg 0)
        (when (< (cdr prec) (rr-max sr)) (set-rr-max! rg (cdr prec)))
        (set-rr-likely! rg 0)
        (when (< (cdr prec) (rr-unlikely sr)) (set-rr-unlikely! rg (cdr prec)))]
       [(>= (rr-min sr) INT-MAX)
        (set-rr-min! rg 0) (set-rr-max! rg HWI-MAX) (set-rr-likely! rg 0) (set-rr-unlikely! rg HWI-MAX)]
       [else (when (>= (rr-likely rg) INT-MAX) (set-rr-likely! rg 0))])])
  (if (fres-nullp res) res (adjust! res (dir-width d))))

(define (format-character st d arg)
  (when (memv (dir-modifier d) '(l)) (error 'sprintf "%lc is not ported"))
  (define r (fres (rr 1 1 1 1) #t #f #f))
  (adjust! r (dir-width d)))

;; ---- parsing ---------------------------------------------------------

(define (digit? b) (and (>= b 48) (<= b 57)))

;; parse_directive: (values dir n) -- n the bytes consumed (0: stop)
(define (parse-directive fmt pos dirno args argno msg!)
  (define n (bytes-length fmt))
  (define pcnt (for/first ([i (in-range pos n)] #:when (= (bytes-ref fmt i) 37)) i))
  (define len (cond [pcnt (- pcnt pos)] [(< pos n) (- n pos)] [else 1]))
  (cond
    [(> len 0)
     (define d (dir dirno pos len '() '(-1 . -1) '(-1 . -1) 'none #f #f 'plain))
     (msg! (format "  Directive ~a at offset ~a: \"~a\", length = ~a" dirno pos (bytes->string/latin-1 (subbytes fmt pos (min n (+ pos len)))) len))
     (values d (- len (if (< pos n) 0 1)) argno)]
    [else
     (define d (dir dirno pos 0 '() '(-1 . -1) '(-1 . -1) 'none #f #f #f))
     (define (at i) (if (< i n) (bytes-ref fmt i) 0))
     (define pf (add1 pcnt))
     (define (read-num i) (let loop ([i i] [v 0]) (if (digit? (at i)) (loop (add1 i) (+ (* v 10) (- (at i) 48))) (values v i))))
     (define width -1) (define precision -1)
     (define star-width #f) (define star-prec #f)
     (define (next-arg!) (if (< argno (length args)) (begin0 (list-ref args argno) (set! argno (add1 argno))) 'va))
     (cond
       [(digit? (at pf)) (let-values ([(v i) (read-num pf)]) (set! width v) (set! pf i))]
       [(= (at pf) 42) (set! star-width (next-arg!)) (set! pf (add1 pf))])
     (when (= (at pf) 36) (error 'sprintf "positional arguments are not ported"))
     (let/ec go-prec
       (when (>= width 0)
         (cond [(= width 0) (set! width -1) (set-dir-flags! d (cons #\0 (dir-flags d)))]
               [else (go-prec (void))]))
       (when star-width (go-prec (void)))
       (let flags ()
         (case (integer->char (at pf))
           [(#\space #\0 #\+ #\- #\#) (set-dir-flags! d (cons (integer->char (at pf)) (dir-flags d))) (set! pf (add1 pf)) (flags)]
           [else (void)]))
       (cond
         [(digit? (at pf)) (let-values ([(v i) (read-num pf)]) (set! width v) (set! pf i))]
         [(= (at pf) 42) (set! star-width (next-arg!)) (set! pf (add1 pf))]
         [(= (at pf) 39) (error 'sprintf "the ' flag is not ported")]))
     (when (= (at pf) 46)
       (set! pf (add1 pf))
       (cond
         [(digit? (at pf)) (let-values ([(v i) (read-num pf)]) (set! precision v) (set! pf i))]
         [(= (at pf) 42) (set! star-prec (next-arg!)) (set! pf (add1 pf))]
         [else (set! precision 0)]))
     (case (integer->char (at pf))
       [(#\h) (if (= (at (add1 pf)) 104) (begin (set-dir-modifier! d 'hh) (set! pf (+ pf 2))) (begin (set-dir-modifier! d 'h) (set! pf (add1 pf))))]
       [(#\l) (if (= (at (add1 pf)) 108) (begin (set-dir-modifier! d 'll) (set! pf (+ pf 2))) (begin (set-dir-modifier! d 'l) (set! pf (add1 pf))))]
       [(#\j) (set-dir-modifier! d 'j) (set! pf (add1 pf))]
       [(#\L) (set-dir-modifier! d 'L) (set! pf (add1 pf))]
       [(#\t) (set-dir-modifier! d 't) (set! pf (add1 pf))]
       [(#\z) (set-dir-modifier! d 'z) (set! pf (add1 pf))]
       [else (void)])
     (define c (integer->char (at pf)))
     (case c
       [(#\% #\nul) (set-dir-fmtfunc! d 'percent)]
       [(#\a #\A #\e #\E #\f #\F #\g #\G) (error 'sprintf "floating directives are not ported")]
       [(#\d #\i #\o #\u #\x #\X #\b #\B) (set-dir-fmtfunc! d 'integer)]
       [(#\c #\C) (set-dir-fmtfunc! d 'character)]
       [(#\s #\S) (set-dir-fmtfunc! d 'string)]
       [(#\n) (set-dir-fmtfunc! d 'none)]
       [else (void)])
     (cond
       [(not (dir-fmtfunc d)) (values d 0 argno)]             ; %p, unknown: processing stops
       [else
        (when (eqv? c #\nul) (error 'sprintf "a lone %% at the end is not ported"))
        (set-dir-specifier! d c)
        (set! pf (add1 pf))
        (set-dir-len! d (- pf pcnt))
        (define (const-of t) (and (Tree? t) (eq? (tree-code t) 'integer_cst) (tree-attr t 'value)))
        (cond
          [star-width
           (define v (const-of star-width))
           (unless v (error 'sprintf "a non-constant * width is not ported"))
           (set-dir-width! d (cons (abs v) (abs v)))]
          [else (set-dir-width! d (cons width width))])
        (cond
          [star-prec
           (define v (const-of star-prec))
           (unless v (error 'sprintf "a non-constant * precision is not ported"))
           (set-dir-prec! d (cons (if (< v 0) -1 v) (if (< v 0) -1 v)))]
          [else (set-dir-prec! d (cons precision precision))])
        (when (and (not (eqv? c #\%)) (< argno (length args)))
          (set-dir-arg! d (list-ref args argno)) (set! argno (add1 argno)))
        (msg! (format "  Directive ~a at offset ~a: \"~a\"~a~a" dirno pcnt (bytes->string/latin-1 (subbytes fmt pcnt pf))
                      (if star-width (format ", width = ~a" (car (dir-width d))) "")
                      (if star-prec (format ", precision = ~a" (car (dir-prec d))) "")))
        (values d (dir-len d) argno)])]))

;; ---- the pass --------------------------------------------------------

(define printf-codes
  ;; code -> (format-index arg-index dst? size-index objsize-index bounded?)
  (hash "BUILT_IN_FPRINTF" '(1 2 #f #f #f #f) "BUILT_IN_FPRINTF_UNLOCKED" '(1 2 #f #f #f #f)
        "BUILT_IN_FPRINTF_CHK" '(2 3 #f #f #f #f)
        "BUILT_IN_PRINTF" '(0 1 #f #f #f #f) "BUILT_IN_PRINTF_UNLOCKED" '(0 1 #f #f #f #f)
        "BUILT_IN_PRINTF_CHK" '(1 2 #f #f #f #f)
        "BUILT_IN_SPRINTF" '(1 2 #t #f #f #f) "BUILT_IN_SPRINTF_CHK" '(3 4 #t #f 2 #f)
        "BUILT_IN_SNPRINTF" '(2 3 #t 1 #f #t) "BUILT_IN_SNPRINTF_CHK" '(4 5 #t 1 3 #t)))

;; get_user_idx_format for a call that is not to a normal builtin: the
;; "format" attribute of the callee (DECL_ATTRIBUTES, else its type's
;; TYPE_ATTRIBUTES) with archetype printf; its value is the plugin's
;; print_generic_expr text "[PURPOSE ]printf, FMTARG, FIRSTARG".  The call
;; is handled when the 0-based format index is an argument of pointer
;; type and the first variadic index is at most the argument count (so a
;; va_list style FIRSTARG 0 is not).  -> spec (as printf-codes) or #f
(define (user-format-spec st g)
  (define d (gcall-fndecl g))
  (define (lookup names vals)
    (and (list? names) (member "format" names)
         (let ([i (- (length names) (length (member "format" names)))])
           (if (and (list? vals) (= (length vals) (length names))) (list-ref vals i) 'none))))
  (define text
    (and d (not (call-builtin-code st g))
         (or (lookup (tree-attr d 'attributes #f) (tree-attr d 'attribute-values #f))
             (lookup (type-attr st (tree-type d) 'attributes #f) (type-attr st (tree-type d) 'attribute-values #f)))))
  (define parts (and (string? text) (string-split text ", ")))
  (and parts (= (length parts) 3)
       (equal? (last (string-split (first parts))) "printf")
       (let ([fi (string->number (second parts))] [ai (string->number (third parts))]
             [n (pvector-length (gcall-args g))])
         (and (exact-positive-integer? fi) (exact-nonnegative-integer? ai)
              (let ([fi (sub1 fi)] [ai (if (zero? ai) +inf.0 (sub1 ai))])
                (and (< fi n) (<= ai n)
                     (pointer-type-p st (tree-type (pvector-ref (gcall-args g) fi)))
                     (list fi ai #f #f #f #f)))))))

;; the spec of a call the pass handles, or #f
(define (call-spec st g)
  (and (gcall? g)
       (or (hash-ref printf-codes (or (call-builtin-code st g) "") #f)
           (user-format-spec st g))))

;; the R record the formatters use: the ranger and the working copy
(struct R (rg m))
(define (rg-range-of-expr* Rr arg id) (rg-range-of-expr (R-rg Rr) arg id))

(define (printf-pass loops-normal)
  (lambda (st fndecl cfg0)
    (define-values (cfg st0) (loops-normal st fndecl cfg0))
    (define calls
      (for*/list ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))]
                  #:when (call-spec st0 g))
        g))
    (cond
      [(null? calls) (values cfg st0)]
      ;; loop_optimizer_init (LOOPS_NORMAL) + scev_initialize: the ranger's
      ;; PHI ranges take the loop information
      [else (parameterize ([ranger-loop-info (scev-loop-info st0 fndecl cfg)]) (run st0 fndecl cfg))])))

;; get_scev_info for every integral PHI inside a loop (its innermost one),
;; with the loop's max_loop_iterations (estimate_numbers_of_iterations
;; first; the estimate's records are not kept).  scev_probably_wraps_p's
;; loop_exits_before_overflow with the loop's upper bound is added to
;; scev.rkt's check.  -> NAME -> #f or (vector init step dir nit)
(define (scev-loop-info st0 fndecl cfg)
  (define v15? (>= (gcc-major-version st0) 13))
  (define (sign-bit? c prec) (let ([v (integer-cst-value c)]) (or (< v 0) (>= v (expt 2 (sub1 prec))))))
  (define (prec-of st t) (type-attr st t 'precision 64))
  ;; loop_exits_before_overflow by max_loop_iterations (constant base and step)
  (define (exits-before-overflow? st base step nit)
    (and nit (eq? (tree-code base) 'integer_cst) (eq? (tree-code step) 'integer_cst)
         (let* ([t (tree-type step)] [prec (prec-of st t)] [mod (expt 2 prec)]
                [uns? (type-attr st t 'unsigned #f)]
                [hi (if uns? (sub1 mod) (sub1 (expt 2 (sub1 prec))))]
                [lo (if uns? 0 (expt 2 (sub1 prec)))]
                [ub (modulo (integer-cst-value base) mod)]
                [sv (modulo (integer-cst-value step) mod)]
                [neg (sign-bit? step prec)]
                [delta (if neg (modulo (- ub lo) mod) (modulo (- hi ub) mod))]
                [step-abs (if neg (modulo (- sv) mod) sv)])
           (and (> step-abs 0) (< nit mod) (> (quotient delta step-abs) nit)))))
  (define-values (tbl _st)
    (with-loops st0 fndecl cfg
      (lambda ()
        (define st (gs-set-fndecl st0 fndecl))
        (define h (make-hasheqv))
        (for* ([bb (in-pvector (cfg-bbs cfg))]
               [ph (in-pvector (GBlock-phis (cfg-block cfg bb)))])
          (define name (gphi-result ph))
          (define l (bb-loop bb))
          (when (and l (not (ssa-virtual? name)) (integral-type-p st (tree-type name)))
            (define ev (instantiate-parameters l (analyze-scalar-evolution l name)))
            (define info
              (cond
                ;; 12.5: a constant evolution is the range itself
                [(and (not v15?) (Tree? ev) (eq? (tree-code ev) 'integer_cst)) (vector ev (build-int-cst st (tree-type ev) 0) 'const #f)]
                [(not (poly? ev)) #f]
                [else
                 (define init (initial-condition-in-loop-num ev (loop-num l)))
                 (define step (evolution-part-in-loop-num ev (loop-num l)))
                 (cond
                   [(not (and init step (eq? (tree-code step) 'integer_cst))) #f]
                   [else
                    (define dir (if (sign-bit? step (prec-of st (tree-type step))) 'decreases 'grows))
                    (estimate-numbers-of-iterations! l)
                    (define nit (max-loop-iterations l))
                    (if (and (scev-probably-wraps? #f init step ph l #t) (not (exits-before-overflow? st init step nit)))
                        #f
                        (vector init step dir nit))])]))
            (when info (hash-set! h (ssa-name-version name) info))))
        h)))
  (lambda (name) (hash-ref tbl (ssa-name-version name) #f)))

(define (run st0 fndecl cfg)
  (define st (gs-set-fndecl st0 fndecl))
  (define m (gcfg->mfn cfg))
  (define dom (cfg-dom cfg))
  (define rg (make-ranger st fndecl m dom))
  (define Rr (R rg m))
  (define msgs '())
  (define (msg! s) (set! msgs (cons s msgs)))
  (define stv st)
  ;; the dominator tree, children in RPO order
  (define (kids bb)
    (define i (dom-index dom bb))
    (if i (for/list ([k (in-list (sort (pvector->list (dom-children dom i)) <))]) (dom-node dom k)) '()))
  (define (handle-call! id g spec)
    (define-values (fi ai dst? si oi bounded?) (apply values spec))
    (define args (pvector->list (gcall-args g)))
    (define fmt-t (and (< fi (length args)) (list-ref args fi)))
    (define (cst t) (and t (eq? (tree-code t) 'integer_cst) (let ([v (tree-attr t 'value)]) (if (< v 0) (+ v (expt 2 64)) v))))
    (define dstptr (and dst? (first args)))
    (define dstsize
      (cond
        [(not si) (dest-size dstptr)]
        [(cst (list-ref args si)) => values]
        [else (error 'sprintf "a non-constant snprintf bound is not ported")]))
    (define objsize (or (and oi (cst (list-ref args oi))) HWI-M1U))
    (define nowrite (and bounded? (zero? dstsize)))
    (define info-objsize (if nowrite HWI-MAX (min dstsize objsize)))
    (define fmtstr (and fmt-t (c-getstr fmt-t)))
    (when (and fmtstr (not (and dstptr (eq? (tree-code dstptr) 'integer_cst) (zero? (tree-attr dstptr 'value)))))
      (define spot (loc-spot (stmt-loc g)))
      (msg! (format "~a:~a: ~a: objsize = ~a, fmtstr = \"~a\"" (car spot) (cadr spot) (decl-name (gcall-fndecl g))
                    info-objsize (bytes->string/latin-1 fmtstr)))
      ;; compute_format_length
      (define tot (rr 0 0 0 0))
      (define knownrange #t)
      (define posunder4k (and dstptr #t))
      (define (format-directive! d)
        (define f (dir-fmtfunc d))
        (cond
          [(or (not f) (>= (rr-min tot) HWI-MAX)) #f]
          [else
           (define r (case f
                       [(plain) (fres1 (dir-len d))]
                       [(percent) (fres1 1)]
                       [(none) (fres1 0)]
                       [(integer) (format-integer stv Rr id d (dir-arg d))]
                       [(string) (format-string stv m d (dir-arg d))]
                       [(character) (format-character stv d (dir-arg d))]))
           (define rg (fres-range r))
           (set! knownrange (and knownrange (fres-knownrange r)))
           (let/ec k
             (unless (fres-knownrange r)
               (when (> (rr-max rg) DIR-MAX) (set-rr-max! rg HWI-M1U) (set-rr-max! tot HWI-M1U))
               (when (> (rr-min rg) DIR-MAX) (k #t)))
             (when (fres-nullp r) (set-rr-min! tot HWI-M1U) (set-rr-max! tot HWI-M1U) (k #f))
             (when (and (< (rr-max tot) HWI-MAX) (< (rr-max rg) HWI-MAX)) (set-rr-max! tot (+ (rr-max tot) (rr-max rg))))
             (define save (rr-unlikely tot))
             (set-rr-unlikely! tot (u+ save (if (< (rr-max rg) (rr-unlikely rg)) (rr-unlikely rg) (rr-max rg))))
             (when (< (rr-unlikely tot) save) (set-rr-unlikely! tot HWI-M1U))
             (set-rr-min! tot (u+ (rr-min tot) (rr-min rg)))
             (set-rr-likely! tot (u+ (rr-likely tot) (rr-likely rg)))
             (unless (< (rr-max rg) 4096) (set! posunder4k #f))
             (when (fres-mayfail r) (set! posunder4k #f))
             (when (< (dir-beg d) (bytes-length fmtstr))
               (msg! (format "    Result: ~a, ~a, ~a, ~a (~a, ~a, ~a, ~a)"
                             (hwi-dec (rr-min rg)) (hwi-dec (rr-likely rg)) (hwi-dec (rr-max rg)) (hwi-dec (rr-unlikely rg))
                             (hwi-dec (rr-min tot)) (hwi-dec (rr-likely tot)) (hwi-dec (rr-max tot)) (hwi-dec (rr-unlikely tot)))))
             #t)]))
      (define success
        (let loop ([pos 0] [dirno 1] [argno ai])
          (define-values (d n argno*) (parse-directive fmtstr pos dirno args argno msg!))
          (cond
            [(not (format-directive! d)) #f]
            [(zero? n) (>= pos (bytes-length fmtstr))]
            [else (loop (+ pos n) (add1 dirno) argno*)])))
      (when success
        (define lhs (gcall-lhs g))
        ;; is_call_safe
        (define (call-safe under4k)
          (cond
            [(and under4k (not posunder4k)) (values #f 0 0)]
            [else
             (define r0 (rr-min tot))
             (define r1 (if (< (rr-unlikely tot) (rr-max tot)) (rr-max tot) (rr-unlikely tot)))
             (define a (if (<= r0 (add1 INT-MAX)) (sub1 r0) r0))
             (define b (if (<= r1 (add1 INT-MAX)) (sub1 r1) r1))
             (values (or (and (= a b) (or bounded? (< a info-objsize)) (<= a INT-MAX))
                         (and (or bounded? (< b info-objsize)) (< a INT-MAX) (< b INT-MAX))
                         (and (not under4k) (or bounded? (< a info-objsize))))
                     a b)]))
        ;; try_substitute_return_value
        (define-values (safe r0 r1) (call-safe #t))
        (define removed #f)
        (cond
          [(and safe (= r0 r1))
           (define cst-t (if lhs (tree-type lhs) (integer-type stv)))
           (cond
             [(and (not lhs) nowrite) (mfn-unlink-vdef! m id) (mfn-remove! m id) (set! removed #t)]
             [nowrite (error 'sprintf "the zero-size call replacement is not ported")]
             [lhs
              (mfn-replace! m id (gcall (gcall-loc g) (gcall-flags g) #f (gcall-fn g) (gcall-args g) (gcall-fntype g) (gcall-internal? g) (gcall-ecf g)))
              (mfn-insert-after! m id (gassign (gcall-loc g) (hasheq) lhs 'integer_cst (build-int-cst stv cst-t r0) #f #f))])
           (msg! (if removed "  Removing call statement." (format "  Substituting ~a for ~a." r0 (if nowrite "statement" "return value"))))]
          [(and lhs (useless-type-conversion-p stv (integer-type stv) (tree-type lhs)) (useless-type-conversion-p stv (tree-type lhs) (integer-type stv)))
           (define setrange (and safe (or bounded? (< r1 info-objsize)) (< r0 INT-MAX) (< r1 INT-MAX)))
           (when setrange
             (define-values (st1 line) (set-range-info stv fndecl lhs (ir-set (tinfo stv (tree-type lhs)) r0 r1)))
             (set! stv st1)
             (when (and line (>= (gcc-major-version stv) 13)) (msg! line)))
           (define inb (if (< r0 info-objsize) (if (< r1 info-objsize) "in" "potentially out-of") "out-of"))
           (define what (if setrange "Setting" "Discarding"))
           (msg! (if (= r0 r1)
                     (format "  ~a ~a-bounds return value ~a." what inb r0)
                     (format "  ~a ~a-bounds return value range [~a, ~a]." what inb r0 r1)))])
        (msg! "")
        ;; try_simplify_call
        (unless removed
          (define-values (safe2 _a _b) (call-safe (and (gcall-lhs (mfn-stmt m id)) #t)))
          (when (and safe2 (stmt-vdef (mfn-stmt m id)))
            (define-values (repl st1) (fold-sprintf-to-copy stv fndecl (mfn-stmt m id)))
            (when repl
              (set! stv st1)
              (mfn-replace! m id (car repl))
              (for/fold ([after id]) ([x (in-list (cdr repl))]) (mfn-insert-after! m after x)))))))
    (void))
  (let walk ([bb (dom-node dom 0)])
    (unless (or (= bb ENTRY) (= bb EXIT))
      (let loop ([id (mfn-first m bb)])
        (when id
          (define nxt (mfn-next m id))
          (define g (mfn-stmt m id))
          (define spec (call-spec stv g))
          (when spec (handle-call! id g spec))
          (loop nxt))))
    (for ([k (in-list (kids bb))]) (walk k)))
  (values (for/fold ([c (mfn->gcfg m)]) ([l (in-list (reverse msgs))]) (cfg-add-message c l)) stv))

;; get_destination_size for sprintf: the remaining size of a whole
;; variable whose address is taken, else HWI_MAX (compute_objsize's other
;; cases are not ported)
(define (dest-size t)
  (cond
    [(and t (eq? (tree-code t) 'addr_expr) (eq? (tree-code (tree-operand t 0)) 'var_decl)
          (let ([sz (tree-attr (tree-operand t 0) 'size-unit #f)]) (and sz (eq? (tree-code sz) 'integer_cst) (tree-attr sz 'value))))
     => values]
    [else HWI-MAX]))
