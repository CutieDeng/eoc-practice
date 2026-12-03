#lang racket/base
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; The GCC API names used by the C fragments of match.pd, implemented over
;; the src/ IR for the -O1 GIMPLE pipeline (default options: no -fwrapv,
;; -ftrapv, sanitizers or fast-math; flag_trapping_math, flag_signed_zeros
;; set).  A name absent from the table makes every pattern that uses it
;; untranslated; an entry that meets a case it does not model raises
;; (c-unknown ...), which makes the whole match unknown at run time.
;;
;; C values: trees (Tree structs, #f = NULL_TREE), types (ty uid), tree
;; codes (symbols such as 'plus_expr), signop ('signed / 'unsigned),
;; integers, booleans, wide ints (wi val prec: VAL the bit pattern of PREC
;; bits; widest_int: PREC #f, VAL signed).

(require racket/list racket/match racket/math
         "../src/component/gimple/opt/real-value.rkt"
         "../src/kernel/ir/gimple/types.rkt"
         "../src/component/gimple/state.rkt"
         "../src/component/gimple/tree.rkt"
         (only-in "../src/component/gimple/gimplify.rkt" unsigned-type-for signed-type-for tree-swap-operands-p)
         (only-in "../src/component/gimple/opt/fold.rkt" type-precision* type-unsigned?*)
         (only-in "../src/component/gimple/gimple-fold.rkt" is-gimple-min-invariant)
         (only-in "../src/component/gimple/opt/optabs.rkt" ifn-supported?)
         (only-in "../src/component/gimple/opt/irange.rkt"
                  irange-ti ti-prec ti-min ti-max tinfo ir-get-bitmask ir-equal? ir-set ir-undefined? ir-varying? ir-lower ir-upper ir-num-pairs ir-varying))
(provide (struct-out ty) (struct-out wi) (struct-out c-unknown-exn) (struct-out refproc) (struct-out lazy) c-unknown
         current-st current-host current-predicate capi-ref capi-member-ref capi-names capi-default-value
         c-true? c-equal? tree-code-name->symbol type-of generic-mode?)

;; the decision tree being walked: genmatch's GENERIC (generic_simplify) or
;; GIMPLE (gimple_simplify) code
(define generic-mode? (make-parameter #f))

(struct ty (uid) #:transparent)
(struct wi (val prec) #:transparent)
(struct c-unknown-exn (what) #:transparent)
(define (c-unknown fmt . args) (raise (c-unknown-exn (apply format fmt args))))

(define current-st (make-parameter #f))
;; the host callbacks of the match (interp.rkt's mctx)
(define current-host (make-parameter #f))
;; (name x) -> #f or the list of res_ops: a match.pd predicate gimple_<name>
(define current-predicate (make-parameter #f))
(define (pred name x) ((current-predicate) name x))
;; a function whose arguments at POSITIONS are C++ references: the
;; evaluator passes the variable's box there
(struct refproc (positions proc))
;; a global whose value depends on the state (integer_type_node)
(struct lazy (thunk))
(define (st) (current-st))

(define (c-true? v) (not (or (eq? v #f) (eqv? v 0))))
(define (c-equal? a b)
  (cond
    [(and (number? a) (number? b)) (= a b)]
    [(and (boolean? a) (number? b)) (= (if a 1 0) b)]
    [(and (number? a) (boolean? b)) (= a (if b 1 0))]
    [(and (wi? a) (wi? b)) (= (wi-signed a) (wi-signed b))]
    [(and (wi? a) (exact-integer? b)) (= (wi-signed a) (wi-signed (wi-of-int b (wi-prec a))))]
    [(and (exact-integer? a) (wi? b)) (c-equal? b a)]
    [else (equal? a b)]))

(define (tree-code-name->symbol s) (string->symbol (string-downcase s)))

;; ---- types ----------------------------------------------------------------
;; the type of a tree, or the type itself
(define (type-of x)
  (cond
    [(ty? x) (ty-uid x)]
    [(Tree? x) (or (tree-type x) (c-unknown "untyped tree"))]
    [else (c-unknown "not a tree: ~s" x)]))
(define (tcode x) (type-code (st) (type-of x)))
(define (integral? x) (integral-type-p (st) (type-of x)))
(define (pointer? x) (pointer-type-p (st) (type-of x)))
(define (element-type u)
  (if (memq (type-code (st) u) '(vector_type complex_type)) (type-type (st) u) u))
(define (any-integral? x)
  (define u (type-of x))
  (or (integral-type-p (st) u)
      (and (memq (type-code (st) u) '(vector_type complex_type)) (integral-type-p (st) (type-type (st) u)))))
(define (float-type? x)
  (define u (type-of x))
  (or (scalar-float-type-p (st) u)
      (and (memq (type-code (st) u) '(vector_type complex_type)) (scalar-float-type-p (st) (type-type (st) u)))))
(define (precision x)
  (define u (type-of x))
  (case (type-code (st) u)
    [(vector_type complex_type) (c-unknown "TYPE_PRECISION of ~a" (type-code (st) u))]
    [else (or (type-attr (st) u 'precision #f) (c-unknown "type without precision"))]))
(define (unsigned? x) (type-unsigned?* (st) (type-of x)))
(define (element-precision x) (precision (ty (element-type (type-of x)))))
;; TYPE_OVERFLOW_UNDEFINED / WRAPS with flag_wrapv = flag_trapv = 0 and
;; flag_wrapv_pointer = 0
(define (overflow-undefined? x)
  (cond [(pointer? x) #t]
        [(any-integral? x) (not (type-unsigned?* (st) (element-type (type-of x))))]
        [else (c-unknown "TYPE_OVERFLOW_UNDEFINED on a non-integral type")]))
(define (overflow-wraps? x)
  (cond [(pointer? x) #f]
        [(any-integral? x) (type-unsigned?* (st) (element-type (type-of x)))]
        [else (c-unknown "TYPE_OVERFLOW_WRAPS on a non-integral type")]))
(define (with-st-unchanged proc)
  (define-values (u st1) (proc (st)))
  (unless (eq? st1 (st)) (c-unknown "a new type would be created"))
  (ty u))

;; ---- range queries -----------------------------------------------------------
;; get_range_query (cfun) / get_global_range_query (): (rq 'current / 'global);
;; an int_range_max / value_range object holds an irange (#f before set)
(struct rq (kind))
(struct vro ([r #:mutable]))
(define range-classes '("int_range_max" "value_range" "int_range<1>" "int_range<2>" "irange"))
;; the value of a declaration without an initializer, or #f
(define (capi-default-value t)
  (cond [(member t range-classes) (vro #f)]
        [(equal? t "REAL_VALUE_TYPE") rv-zero]
        [else #f]))
(define (vro-range v what)
  (unless (vro? v) (c-unknown "~a on ~s" what v))
  (define r (vro-r v))
  (unless r (c-unknown "~a of an unset range" what))
  r)
(define (range-of q v expr . _)
  (unless (and (rq? q) (vro? v)) (c-unknown "range_of_expr on ~s" q))
  (unless (Tree? expr) (c-unknown "range_of_expr of ~s" expr))
  (unless (integral-type-p (st) (tree-type expr)) (c-unknown "range_of_expr of a non-integral operand"))
  (define r ((hash-ref (current-host) 'range-of) expr (eq? (rq-kind q) 'global)))
  (unless r (c-unknown "range_of_expr of a ~a" (tree-code expr)))
  (set-vro-r! v r)
  #t)
(define (bound v which)
  (define r (vro-range v "a bound"))
  (when (ir-undefined? r) (c-unknown "a bound of an undefined range"))
  (wi-of-int (if (eq? which 'lower) (ir-lower r) (ir-upper r)) (ti-prec (irange-ti r))))
(define (range-kind v)
  (define r (vro-range v "kind"))
  (define t (irange-ti r))
  (cond
    [(ir-undefined? r) 'VR_UNDEFINED]
    [(ir-varying? r) 'VR_VARYING]
    [(= (ir-num-pairs r) 1) (if (and (= (ir-lower r) (ti-min t)) (= (ir-upper r) (ti-max t))) 'VR_VARYING 'VR_RANGE)]
    [(= (gcc-major-version (st)) 12) (c-unknown "the legacy kind of a multi-pair range")]
    [else 'VR_RANGE]))
;; wide-int arithmetic reporting overflow (wide-int.h / wide-int.cc)
(define (signed-of w sg) (if (eq? sg 'unsigned) (wi-unsigned w) (wi-signed-any w)))
(define (ovf-arith f a b sg ovf kind)
  (define p (cond [(wi? a) (wi-prec a)] [(wi? b) (wi-prec b)] [else (c-unknown "overflow arithmetic on integers")]))
  (unless p (c-unknown "overflow arithmetic on widest ints"))
  (define (val x) (if (wi? x) x (wi-of-int x p)))
  (define exact (f (signed-of (val a) sg) (signed-of (val b) sg)))
  (define lo (if (eq? sg 'unsigned) 0 (- (arithmetic-shift 1 (sub1 p)))))
  (define hi (if (eq? sg 'unsigned) (mask p) (mask (sub1 p))))
  (when ovf
    (unless (box? ovf) (c-unknown "an overflow argument that is not a variable"))
    (set-box! ovf (cond [(<= lo exact hi) 0]
                        [(and (eq? kind 'mul) (not (eq? sg 'unsigned))) 2]   ; OVF_UNKNOWN
                        [(> exact hi) 1]
                        [else -1])))
  (wi-of-int exact p))

;; get_known_nonzero_bits_1 (tree-ssanames.cc 15.2): the bits known to be
;; one, from the stored range info's bitmask
(define (known-nonzero-bits-1 t)
  (cond
    [(icst? t) (to-wide t)]
    [(not (Tree? t)) (c-unknown "get_known_nonzero_bits of ~s" t)]
    [else
     (define p (element-precision t))
     (cond
       [(or (not (eq? (tree-code t) 'ssa_name)) (pointer? t)) (wi-of-int 0 p)]
       [(not (integral? t)) (wi-of-int 0 p)]
       [else
        (define r ((hash-ref (current-host) 'range-info) t))
        (cond
          [(or (not r) (ir-undefined? r)) (wi-of-int 0 p)]
          [else
           (define bm (ir-get-bitmask r))             ; (mask . value)
           (wi-of-int (bitwise-and (cdr bm) (bitwise-not (car bm))) p)])])]))

;; ---- ptrs_compare_unequal (tree-ssa-alias.cc) ---------------------------------
;; get_base_address
(define (base-address t)
  (let loop ([t t])
    (cond
      [(and (Tree? t) (memq (tree-code t) '(component_ref array_ref array_range_ref bit_field_ref realpart_expr imagpart_expr view_convert_expr)))
       (loop (tree-operand t 0))]
      [(and (Tree? t) (memq (tree-code t) '(mem_ref target_mem_ref)) (eq? (tree-code (tree-operand t 0)) 'addr_expr))
       (tree-operand (tree-operand t 0) 0)]
      [(and (Tree? t) (eq? (tree-code t) 'with_size_expr)) #f]
      [else t])))
;; SSA_NAME_PTR_INFO solutions exist only once the function's own PTA ran:
;; inlined names get none without IPA PTA, and the infos CCP / VRP create
;; (alignment, nonnull) are pt_solution_reset, ANYTHING and NULL, for which
;; every branch below answers false.  After PTA the solution is needed.
(define (ptrs-compare-unequal p1 p2)
  (define v15? (>= (gcc-major-version (st)) 15))               ; the SSA / SSA and SSA / 0 cases
  (define (obj-of p)
    (cond
      [(and (Tree? p) (eq? (tree-code p) 'addr_expr))
       (define tem (base-address (tree-operand p 0)))
       (cond
         [(not tem) (values 'fail p)]
         [(memq (tree-code tem) '(var_decl parm_decl result_decl)) (values tem p)]
         [(eq? (tree-code tem) 'mem_ref) (values #f (tree-operand tem 0))]
         [else (values #f p)])]
      [else (values #f p)]))
  (let/ec return
    (define-values (o1 q1) (obj-of p1))
    (when (eq? o1 'fail) (return #f))
    (define-values (o2 q2) (obj-of p2))
    (when (eq? o2 'fail) (return #f))
    (define (ssa? x) (and (Tree? x) (eq? (tree-code x) 'ssa_name)))
    (define-values (obj1 ptr1 obj2 ptr2)
      (if (and (ssa? q1) o2) (values o2 q2 o1 q1) (values o1 q1 o2 q2)))
    (define pta? (decl-flag (st) (GS-fndecl (st)) 'pta-ran #f))
    (cond
      [(and obj1 obj2) #f]
      [(and obj1 (ssa? ptr2)) (if pta? (c-unknown "ptrs_compare_unequal with points-to solutions") #f)]
      [(and (ssa? ptr1) v15?) (if pta? (c-unknown "ptrs_compare_unequal with points-to solutions") #f)]
      [else #f])))

;; ---- const_binop / int_const_binop (fold-const.cc, 12.5 and 15.2 alike) -----
(define (comparison-code? c) (memq c '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr)))
(define (compare-csts code a b)
  (define x (int-value a)) (define y (int-value b))
  (case code [(lt_expr) (< x y)] [(le_expr) (<= x y)] [(gt_expr) (> x y)] [(ge_expr) (>= x y)] [(eq_expr) (= x y)] [(ne_expr) (not (= x y))]))
(define (int-const-binop code a b)
  (cond
    [(not (and (icst? a) (icst? b)))
     (when (and (Tree? a) (Tree? b) (memq (tree-code a) '(integer_cst real_cst)) (memq (tree-code b) '(integer_cst real_cst)))
       (c-unknown "const_binop of real constants"))
     (if (and (Tree? a) (Tree? b) (constant-class-p (st) a) (constant-class-p (st) b))
         (c-unknown "const_binop of ~a and ~a" (tree-code a) (tree-code b))
         #f)]
    [else
     (define u (tree-type a))
     (define p (type-precision* (st) u))
     (define sg (if (type-unsigned?* (st) u) 'unsigned 'signed))
     (define x (wi-of-int (int-value a) p))
     ;; arg2 at arg1's precision, extended by its own type's sign
     (define y (wi-of-int (int-value b) p))
     (define (sv w) (signed-of w sg))
     (define lo (if (eq? sg 'unsigned) 0 (- (arithmetic-shift 1 (sub1 p)))))
     (define hi (if (eq? sg 'unsigned) (mask p) (mask (sub1 p))))
     (define-values (r ovf)
       (case code
         [(plus_expr pointer_plus_expr) (let ([e (+ (sv x) (sv y))]) (values e (not (<= lo e hi))))]
         [(minus_expr) (let ([e (- (sv x) (sv y))]) (values e (not (<= lo e hi))))]
         [(mult_expr) (let ([e (* (sv x) (sv y))]) (values e (not (<= lo e hi))))]
         [(bit_and_expr) (values (bitwise-and (wi-val x) (wi-val y)) #f)]
         [(bit_ior_expr) (values (bitwise-ior (wi-val x) (wi-val y)) #f)]
         [(bit_xor_expr) (values (bitwise-xor (wi-val x) (wi-val y)) #f)]
         [(lshift_expr rshift_expr)
          (define n (wi-signed y))
          (cond
            [(< n 0) (values 'none #f)]
            [(eq? code 'lshift_expr) (values (if (>= n p) 0 (arithmetic-shift (wi-val x) n)) #f)]
            [else (values (if (>= n p) (if (< (sv x) 0) -1 0) (arithmetic-shift (sv x) (- n))) #f)])]
         [(trunc_div_expr exact_div_expr trunc_mod_expr)
          (cond
            [(zero? (wi-val y)) (values 'none #f)]
            [else
             (define q (quotient (sv x) (sv y)))
             (values (if (eq? code 'trunc_mod_expr) (remainder (sv x) (sv y)) q) (not (<= lo q hi)))])]
         [(min_expr) (values (min (sv x) (sv y)) #f)]
         [(max_expr) (values (max (sv x) (sv y)) #f)]
         [else (c-unknown "const_binop ~a" code)]))
     (cond
       [(eq? r 'none) #f]
       [else
        ;; force_fit_type: TREE_OVERFLOW for signed overflow (overflowable 1)
        (define over (or (and (eq? sg 'signed) ovf) (tree-attr a 'overflow #f) (tree-attr b 'overflow #f)))
        (define t (build-int u r))
        (if over
            (make-tree 'integer_cst #:type u #:attrs (list (cons 'value (int-value t)) (cons 'constant #t) (cons 'overflow #t)))
            t)])]))
(define (wi-div a b sg)
  (unless (and (wi? a) (wi-prec a)) (c-unknown "wide int division"))
  (define y (signed-of b sg))
  (when (zero? y) (c-unknown "wide int division by zero"))
  (wi-of-int (quotient (signed-of a sg) y) (wi-prec a)))
;; HONOR_* false -> #f; a REAL_CST -> (F value); another tree -> DEFAULT
(define (float-query t f default)
  (cond
    [(not (float-type? t)) #f]
    [(and (Tree? t) (eq? (tree-code t) 'real_cst)) (f (real-of t))]
    [(and (Tree? t) (memq (tree-code t) '(complex_cst vector_cst))) (c-unknown "a ~a" (tree-code t))]
    [else default]))

;; ---- REAL_VALUE_TYPE (real.rkt) --------------------------------------------
(define (real-of t)
  (unless (and (Tree? t) (eq? (tree-code t) 'real_cst)) (c-unknown "TREE_REAL_CST of ~a" (and (Tree? t) (tree-code t))))
  (with-rv (lambda () (rv-from-tree t (lambda (x k) (tree-attr x k #f))))))
(define (with-rv thunk) (with-handlers ([rv-unknown? (lambda (e) (c-unknown "~a" (rv-unknown-why e)))]) (thunk)))
;; a REAL_VALUE_TYPE argument: the value, or the variable a pointer names
(define (rarg x) (cond [(rv? x) x] [(and (box? x) (rv? (unbox x))) (unbox x)] [else (c-unknown "not a REAL_VALUE_TYPE: ~s" x)]))
(define (minus-zero? r) (and (eq? (rv-cl r) 'zero) (rv-sign r)))
;; a format_helper: a format, a mode, or VOIDmode (no conversion)
(define (fmt-of x)
  (cond [(fmt? x) x] [(md? x) (if (equal? (md-name x) "VOID") #f (with-rv (lambda () (mode-format (md-name x)))))]
        [(ty? x) (with-rv (lambda () (mode-format (md-name (type-mode (ty-uid x))))))]
        [else (c-unknown "a format of ~s" x)]))
(define (convert-to f r) (if f (rv-round r f) r))
(define (set-out! b v) (unless (box? b) (c-unknown "an output that is not a variable")) (set-box! b v))
;; build_real: a REAL_CST of TYPE holding R, which must be exact in its format
(define (build-real-cst x r)
  (define u (type-of x))
  (unless (scalar-float-type-p (st) u) (c-unknown "build_real of a non-scalar-float type"))
  (define f (fmt-of (ty u)))
  (unless (rv-exact? r f) (c-unknown "build_real of a value inexact in ~a" (fmt-name f)))
  (define fl (rv->flonum r))
  (unless fl (c-unknown "build_real of a value the port prints only as a double"))
  (build-real-cst-tree u fl))
(define (build-real-cst-tree u fl) (make-tree 'real_cst #:type u #:attrs (list (cons 'real fl) (cons 'constant #t))))
(define (exact-real-truncate f r)
  ;; no conversion to denormals; the converted value identical
  (and (or (not (eq? (rv-cl r) 'normal))
           (let ([v (rv-val r)]) (> (let loop ([e 0] [v v]) (cond [(>= v 1) (loop (add1 e) (/ v 2))] [(< v 1/2) (loop (sub1 e) (* v 2))] [else e])) (sub1 (fmt-emin f)))))
       (rv-identical? (rv-round r f) r)))

;; const_unop on an INTEGER_CST of an integral type (fold-const.cc): the
;; result through force_fit_type, TREE_OVERFLOW for a signed overflow
(define (to-unsigned-pattern t) (bitwise-and (int-value t) (mask (type-precision* (st) (tree-type t)))))
(define (const-unop code u a)
  (unless (and (icst? a) (or (integral-type-p (st) u) (pointer-type-p (st) u))) (c-unknown "const_unop ~a of a non-integer constant" code))
  (define p (type-precision* (st) u))
  (define signed? (not (type-unsigned?* (st) u)))
  (define lo (if signed? (- (arithmetic-shift 1 (sub1 p))) 0))
  (define hi (if signed? (mask (sub1 p)) (mask p)))
  (define v (int-value a))
  (define-values (r ovf)
    (case code
      [(negate_expr) (let ([e (- v)]) (values e (and signed? (not (<= lo e hi)))))]
      [(abs_expr) (let ([e (abs v)]) (values e (and signed? (not (<= lo e hi)))))]
      [(bit_not_expr) (values (bitwise-not v) #f)]
      [(nop_expr convert_expr)
       (values v (and signed? (not (pointer-type-p (st) (tree-type a))) (not (<= lo v hi))))]
      [else (c-unknown "const_unop ~a" code)]))
  (define t (build-int u r))
  (if (or ovf (tree-attr a 'overflow #f))
      (make-tree 'integer_cst #:type u #:attrs (list (cons 'value (int-value t)) (cons 'constant #t) (cons 'overflow #t)))
      t))

;; real_onep / real_minus_onep (tree.cc): a REAL_CST equal to V, false for
;; other trees; complex and vector constants are not modelled
(define (real-cst-is t v what)
  (cond
    [(and (Tree? t) (eq? (tree-code t) 'real_cst))
     (define r (real-of t))
     (and (eq? (rv-cl r) 'normal) (= (if (rv-sign r) (- (rv-val r)) (rv-val r)) v))]
    [(and (Tree? t) (memq (tree-code t) '(complex_cst vector_cst))) (c-unknown "~a of a ~a" what (tree-code t))]
    [else #f]))

;; ---- modes -----------------------------------------------------------------
(struct md (name) #:transparent)
(define (type-mode u)
  (define m (type-attr (st) u 'mode #f))
  (unless (string? m) (c-unknown "type without a mode"))
  (md m))
(define mode-precisions
  (hash "BI" 1 "QI" 8 "HI" 16 "SI" 32 "DI" 64 "TI" 128 "OI" 256 "HF" 16 "BF" 16 "SF" 32 "DF" 64 "TF" 128))
(define (mode-precision m)
  (or (hash-ref mode-precisions (md-name m) #f) (c-unknown "precision of mode ~a" (md-name m))))
(define (mode-class m)
  (case (md-name m)
    [("BI" "QI" "HI" "SI" "DI" "TI" "OI") 'MODE_INT]
    [("HF" "BF" "SF" "DF" "TF") 'MODE_FLOAT]
    [("BLK") 'MODE_RANDOM]
    [else (c-unknown "class of mode ~a" (md-name m))]))

;; ---- constants ------------------------------------------------------------
(define (icst? t) (and (Tree? t) (eq? (tree-code t) 'integer_cst)))
(define (require-scalar-cst t what)
  (when (and (Tree? t) (memq (tree-code t) '(vector_cst complex_cst)))
    (c-unknown "~a of a ~a" what (tree-code t))))
(define (int-value t) (integer-cst-value t))
(define (all-ones? t)
  (and (icst? t)
       (let ([p (type-precision* (st) (tree-type t))])
         (= (bitwise-and (int-value t) (sub1 (arithmetic-shift 1 p))) (sub1 (arithmetic-shift 1 p))))))
(define (build-int u n) (build-int-cst (st) u n))
(define (build-const u n what)
  (cond
    [(or (integral-type-p (st) u) (pointer-type-p (st) u)) (build-int u n)]
    ;; build_real (type, dconst0 / dconst1 / dconstm1): exact in every format
    [(scalar-float-type-p (st) u) (build-real-cst-tree u (exact->inexact n))]
    [else (c-unknown "~a of a ~a" what (type-code (st) u))]))

;; ---- wide ints ------------------------------------------------------------
(define (mask p) (sub1 (arithmetic-shift 1 p)))
(define (wi-of-int n p) (if p (wi (bitwise-and n (mask p)) p) (wi n #f)))
(define (wi-signed w)
  (define p (wi-prec w)) (define v (wi-val w))
  (if (and p (bitwise-bit-set? v (sub1 p))) (- v (arithmetic-shift 1 p)) v))
;; wi::to_wide (t) and wi::to_wide (t, prec): the value at PREC, extended by
;; the type's sign (wide_int::from)
(define (to-wide t [p #f])
  (unless (icst? t) (c-unknown "wi::to_wide of ~a" (and (Tree? t) (tree-code t))))
  (wi-of-int (int-value t) (or p (type-precision* (st) (tree-type t)))))
(define (to-widest t)
  (unless (icst? t) (c-unknown "wi::to_widest of ~a" (and (Tree? t) (tree-code t))))
  (wi (int-value t) #f))

;; binary operations on wide ints of one precision (an integer operand takes it)
(define (wi-op2 a b f)
  (define p (cond [(wi? a) (wi-prec a)] [(wi? b) (wi-prec b)] [else (c-unknown "wide int operation on integers")]))
  (define (v x) (if (wi? x) (wi-val x) (wi-val (wi-of-int x p))))
  (wi-of-int (f (v a) (v b) p) p))
(define (wi-unsigned w) (if (wi? w) (if (wi-prec w) (wi-val w) (if (< (wi-val w) 0) (c-unknown "unsigned compare of a negative widest int") (wi-val w))) w))
(define (wi-signed-any w) (if (wi? w) (wi-signed w) w))

;; ---- gimple-match-head.cc helpers (GCC 15.2) ------------------------------
(define (v15-only what) (unless (= (gcc-major-version (st)) 15) (c-unknown "~a outside GCC 15" what)))
(define (opeq a b) ((hash-ref (current-host) 'operand-equal?) a b))
(define (nop-conv-p a b)
  ((hash-ref table "tree_nop_conversion_p") (ty (tree-type a)) (ty (tree-type b))))
;; gimple_bitwise_equal_p
(define (bitwise-equal? e1 e2)
  (cond
    [(equal? e1 e2) #t]
    [(not (nop-conv-p e1 e2)) #f]
    [(and (icst? e1) (icst? e2)) (c-equal? (to-wide e1) (to-wide e2))]
    [(opeq e1 e2) #t]
    [else
     (define e3 (let ([r (pred "nop_convert" e1)]) (if r (car r) e1)))
     (define e4 (let ([r (pred "nop_convert" e2)]) (if r (car r) e2)))
     (cond
       [(and (not (equal? e1 e3)) (opeq e3 e2)) #t]
       [(and (not (equal? e1 e3)) (not (equal? e2 e4)) (opeq e3 e4)) #t]
       [(and (not (equal? e2 e4)) (opeq e1 e4)) #t]
       [else
        (define t3 (pred "maybe_truncate" e3))
        (define t4 (and t3 (pred "maybe_truncate" e4)))
        (and t3 t4 (opeq (car t3) (car t4)))])]))
(define (uniform-int-cst t)
  (cond [(icst? t) t]
        [(and (Tree? t) (memq (tree-code t) '(vector_cst constructor vec_duplicate_expr))) (c-unknown "uniform_integer_cst_p of a vector")]
        [else #f]))
(define (wi-not w) (wi-of-int (bitwise-not (wi-val w)) (wi-prec w)))
;; gimple_bitwise_inverted_equal_p; WASCMP: the box of the bool& argument
(define (bitwise-inverted-equal? e1 e2 wascmp)
  (set-box! wascmp #f)
  (let/ec return
    (when (equal? e1 e2) (return #f))
    (unless (nop-conv-p e1 e2) (return #f))
    (define c1 (uniform-int-cst e1)) (define c2 (uniform-int-cst e2))
    (when (and c1 c2) (return (c-equal? (to-wide c1) (wi-not (to-wide c2)))))
    (when (opeq e1 e2) (return #f))
    (define x1 (pred "bit_xor_cst" e1))
    (define x2 (and x1 (pred "bit_xor_cst" e2)))
    (when (and x1 x2 (opeq (car x1) (car x2))
               (c-equal? (to-wide (uniform-int-cst (cadr x1))) (wi-not (to-wide (uniform-int-cst (cadr x2))))))
      (return #t))
    (let ([o (pred "bit_not_with_nop" e1)]) (when (and o (bitwise-equal? (car o) e2)) (return #t)))
    (let ([o (pred "bit_not_with_nop" e2)]) (when (and o (bitwise-equal? (car o) e1)) (return #t)))
    (define n1 (pred "maybe_cmp" e1))
    (unless n1 (return #f))
    (define n2 (pred "maybe_cmp" e2))
    (unless n2 (return #f))
    (define get-def (hash-ref (current-host) 'get-def))
    (define valueize (hash-ref (current-host) 'valueize))
    (define (v x) (if (and (Tree? x) (eq? (tree-code x) 'ssa_name)) (or (valueize x) x) x))
    (define a1 (get-def (car n1))) (define a2 (get-def (car n2)))
    (unless (and (gassign? a1) (gassign? a2)) (c-unknown "maybe_cmp without an assignment"))
    (define op10 (v (gassign-rhs1 a1))) (define op20 (v (gassign-rhs1 a2)))
    (unless (opeq op10 op20) (return #f))
    (define op11 (v (gassign-rhs2 a1))) (define op21 (v (gassign-rhs2 a2)))
    (unless (opeq op11 op21) (return #f))
    (set-box! wascmp #t)
    (define ac1 (gassign-code a1)) (define ac2 (gassign-code a2))
    (cond
      [(eq? ac1 'bit_xor_expr) (eq? ac2 'eq_expr)]
      [(eq? ac2 'bit_xor_expr) (eq? ac1 'eq_expr)]
      [else (eq? (invert-comparison ac1 (float-type? op10)) ac2)])))

;; invert_tree_comparison (fold-const.cc)
(define (invert-comparison code honor-nans)
  (define hn (c-true? honor-nans))
  (cond
    [(and hn (not (memq code '(eq_expr ne_expr ordered_expr unordered_expr)))) 'error_mark] ; flag_trapping_math
    [else
     (case code
       [(eq_expr) 'ne_expr] [(ne_expr) 'eq_expr]
       [(gt_expr) (if hn 'unle_expr 'le_expr)] [(ge_expr) (if hn 'unlt_expr 'lt_expr)]
       [(lt_expr) (if hn 'unge_expr 'ge_expr)] [(le_expr) (if hn 'ungt_expr 'gt_expr)]
       [(ltgt_expr) 'uneq_expr] [(uneq_expr) 'ltgt_expr]
       [(ungt_expr) 'le_expr] [(unge_expr) 'lt_expr] [(unlt_expr) 'ge_expr] [(unle_expr) 'gt_expr]
       [(ordered_expr) 'unordered_expr] [(unordered_expr) 'ordered_expr]
       [else 'error_mark])]))

;; ---- the table ------------------------------------------------------------
;; name -> procedure (called with the evaluated arguments) or (box value)
(define table
  (hash
   ;; trees and types
   "TREE_TYPE" (lambda (x) (cond [(ty? x) (let ([u (type-type (st) (ty-uid x))]) (if u (ty u) #f))]
                                 [(Tree? x) (let ([u (tree-type x)]) (and u (ty u)))]
                                 [else (c-unknown "TREE_TYPE of ~s" x)]))
   "TREE_CODE" (lambda (x) (if (ty? x) (tcode x) (tree-code x)))
   "NULL_TREE" (box #f)
   "INTEGRAL_TYPE_P" integral?
   "ANY_INTEGRAL_TYPE_P" any-integral?
   "POINTER_TYPE_P" pointer?
   "FLOAT_TYPE_P" float-type?
   "SCALAR_FLOAT_TYPE_P" (lambda (x) (scalar-float-type-p (st) (type-of x)))
   "VECTOR_TYPE_P" (lambda (x) (eq? (tcode x) 'vector_type))
   "VECTOR_INTEGER_TYPE_P" (lambda (x) (and (eq? (tcode x) 'vector_type) (integral-type-p (st) (type-type (st) (type-of x)))))
   "COMPLEX_FLOAT_TYPE_P" (lambda (x) (and (eq? (tcode x) 'complex_type) (scalar-float-type-p (st) (type-type (st) (type-of x)))))
   "TYPE_PRECISION" precision
   "TYPE_UNSIGNED" unsigned?
   "TYPE_SIGN" (lambda (x) (if (unsigned? x) 'unsigned 'signed))
   "element_precision" element-precision
   "TYPE_OVERFLOW_UNDEFINED" overflow-undefined?
   "TYPE_OVERFLOW_WRAPS" overflow-wraps?
   "TYPE_OVERFLOW_TRAPS" (lambda (x) #f)
   "TYPE_OVERFLOW_SANITIZED" (lambda (x) #f)
   "TYPE_SATURATING" (lambda (x) (when (eq? (tcode x) 'fixed_point_type) (c-unknown "fixed-point type")) #f)
   "types_match" (lambda (a b) (types-compatible-p (st) (type-of a) (type-of b)))
   "useless_type_conversion_p" (lambda (a b) (useless-type-conversion-p (st) (type-of a) (type-of b)))
   "tree_nop_conversion_p"
   (lambda (o i)
     (define ou (type-of o)) (define iu (type-of i))
     (define (iop? u) (or (integral-type-p (st) u) (pointer-type-p (st) u) (eq? (type-code (st) u) 'offset_type)))
     (cond
       [(and (iop? ou) (iop? iu)) (= (type-precision* (st) ou) (type-precision* (st) iu))]
       [else (define m1 (type-attr (st) ou 'mode #f)) (define m2 (type-attr (st) iu 'mode #f))
             (if (and m1 m2) (equal? m1 m2) (c-unknown "tree_nop_conversion_p without modes"))]))
   "unsigned_type_for" (lambda (x) (with-st-unchanged (lambda (s) (unsigned-type-for s (type-of x)))))
   "signed_type_for"
   (lambda (x)
     (unless (integral? x) (c-unknown "signed_type_for of a non-integral type"))
     (with-st-unchanged (lambda (s) (signed-type-for s (type-of x)))))
   "FIXED_POINT_TYPE_P" (lambda (x) (eq? (tcode x) 'fixed_point_type))
   "BITS_PER_UNIT" (box 8)
   "operand_equal_p"
   (lambda (a b [flags 0])
     (case flags
       [(0) ((hash-ref (current-host) 'operand-equal?) a b)]
       ;; OEP_ONLY_CONST: only constants compare equal
       [(1) (and (Tree? a) (Tree? b) (constant-class-p (st) a) (constant-class-p (st) b)
                 ((hash-ref (current-host) 'operand-equal?) a b))]
       [else (c-unknown "operand_equal_p with flags ~a" flags)]))
   "OEP_ONLY_CONST" (box 1)
   ;; diagnostics only (-Wstrict-overflow)
   "fold_overflow_warning" (lambda args (void))
   "WARN_STRICT_OVERFLOW_ALL" (box 1)
   "WARN_STRICT_OVERFLOW_CONDITIONAL" (box 2)
   "WARN_STRICT_OVERFLOW_COMPARISON" (box 3)
   "WARN_STRICT_OVERFLOW_MISC" (box 4)
   "WARN_STRICT_OVERFLOW_MAGNITUDE" (box 5)
   ;; zerop: an integer, real or fixed-point zero constant
   "zerop"
   (lambda (t)
     (cond [(icst? t) (integer-zerop t)]
           [(and (Tree? t) (eq? (tree-code t) 'real_cst)) (eq? (rv-cl (real-of t)) 'zero)]
           [(and (Tree? t) (memq (tree-code t) '(complex_cst vector_cst fixed_cst))) (c-unknown "zerop of a ~a" (tree-code t))]
           [else #f]))
   "fold_convert"
   (lambda (x t)
     (define u (type-of x))
     (unless (and (icst? t) (or (integral-type-p (st) u) (pointer-type-p (st) u))) (c-unknown "fold_convert of a non-constant"))
     (build-int u (int-value t)))
   "wi::cmp"
   (lambda (a b sg)
     (define x (signed-of a sg)) (define y (signed-of b sg))
     (cond [(< x y) -1] [(> x y) 1] [else 0]))
   "boolean_type_node" (lambda () (c-unknown "boolean_type_node read as a call"))
   ;; float semantics: no -ffast-math, flag_rounding_math = flag_signaling_nans = 0
   "HONOR_NANS" float-type?
   "HONOR_INFINITIES" float-type?
   "HONOR_SIGNED_ZEROS" float-type?
   "HONOR_SNANS" (lambda (x) #f)
   "HONOR_SIGN_DEPENDENT_ROUNDING" (lambda (x) #f)
   "flag_unsafe_math_optimizations" (box 0)
   "flag_trapping_math" (box 1)
   "flag_reciprocal_math" (box 0)
   "flag_associative_math" (box 0)
   "flag_finite_math_only" (box 0)
   "flag_signed_zeros" (box 1)
   "flag_rounding_math" (box 0)
   "flag_wrapv" (box 0)
   "flag_trapv" (box 0)
   "optimize" (box 1)
   "optimize_vectors_before_lowering_p" (lambda () (not (decl-flag (st) (GS-fndecl (st)) 'gimple-lvec #f)))
   "canonicalize_math_after_vectorization_p" (lambda () (and (decl-flag (st) (GS-fndecl (st)) 'gimple-lvec #f) #t))
   ;; constants
   "build_zero_cst" (lambda (x) (build-const (type-of x) 0 "build_zero_cst"))
   "build_one_cst" (lambda (x) (build-const (type-of x) 1 "build_one_cst"))
   "build_all_ones_cst" (lambda (x) (build-const (type-of x) -1 "build_all_ones_cst"))
   "build_minus_one_cst" (lambda (x) (build-const (type-of x) -1 "build_minus_one_cst"))
   "build_int_cst" (lambda (x n) (build-const (type-of x) (if (wi? n) (wi-signed n) n) "build_int_cst"))
   "constant_boolean_node"
   (lambda (v x)
     (define u (type-of x))
     (if (or (integral-type-p (st) u) (pointer-type-p (st) u))
         (build-int u (if (c-true? v) 1 0))
         (c-unknown "constant_boolean_node of a ~a" (type-code (st) u))))
   "integer_zerop" (lambda (t) (require-scalar-cst t "integer_zerop") (integer-zerop t))
   "integer_onep" (lambda (t) (require-scalar-cst t "integer_onep") (integer-onep t))
   "integer_minus_onep" (lambda (t) (require-scalar-cst t "integer_minus_onep") (integer-minus-onep t))
   "integer_all_onesp" (lambda (t) (require-scalar-cst t "integer_all_onesp") (all-ones? t))
   "integer_nonzerop" (lambda (t) (require-scalar-cst t "integer_nonzerop") (integer-nonzerop t))
   "integer_truep" (lambda (t) (require-scalar-cst t "integer_truep") (integer-onep t))
   "CONSTANT_CLASS_P" (lambda (t) (and (Tree? t) (constant-class-p (st) t)))
   "uniform_integer_cst_p"
   (lambda (t)
     (cond [(icst? t) t]
           [(and (Tree? t) (memq (tree-code t) '(vector_cst constructor vec_duplicate_expr))) (c-unknown "uniform_integer_cst_p of a vector")]
           [else #f]))
   "real_zerop"
   (lambda (t)
     (cond [(and (Tree? t) (eq? (tree-code t) 'real_cst)) (eq? (rv-cl (real-of t)) 'zero)]
           [(and (Tree? t) (memq (tree-code t) '(complex_cst vector_cst))) (c-unknown "real_zerop of a ~a" (tree-code t))]
           [else #f]))
   "TREE_OVERFLOW" (lambda (t) (and (Tree? t) (constant-class-p (st) t) (tree-attr t 'overflow #f) #t))
   "tree_int_cst_sgn"
   (lambda (t)
     (unless (icst? t) (c-unknown "tree_int_cst_sgn of a non-INTEGER_CST"))
     (define v (int-value t)) (cond [(> v 0) 1] [(< v 0) -1] [else 0]))
   "TREE_INT_CST_LOW" (lambda (t) (unless (icst? t) (c-unknown "TREE_INT_CST_LOW")) (bitwise-and (int-value t) (mask 64)))
   "tree_log2"
   (lambda (t)
     (unless (icst? t) (c-unknown "tree_log2 of ~a" (and (Tree? t) (tree-code t))))
     (define v (bitwise-and (int-value t) (mask (type-precision* (st) (tree-type t)))))
     (if (and (> v 0) (= v (arithmetic-shift 1 (sub1 (integer-length v))))) (sub1 (integer-length v)) -1))
   "uniform_vector_p"
   (lambda (t) (when (and (Tree? t) (memq (tree-code t) '(vector_cst constructor vec_duplicate_expr))) (c-unknown "uniform_vector_p"))
     #f)
   "is_gimple_min_invariant" (lambda (t) (is-gimple-min-invariant (st) t))
   "tree_swap_operands_p" (lambda (a b) (tree-swap-operands-p (st) a b))
   ;; wide ints
   "wi::to_wide" to-wide
   "wi::to_widest" to-widest
   "wi::eq_p" (lambda (a b) (c-equal? a b))
   "wi::ne_p" (lambda (a b) (not (c-equal? a b)))
   ;; codes
   "invert_tree_comparison" invert-comparison
   "swap_tree_comparison"
   (lambda (c) (case c [(lt_expr) 'gt_expr] [(gt_expr) 'lt_expr] [(le_expr) 'ge_expr] [(ge_expr) 'le_expr]
                 [(unlt_expr) 'ungt_expr] [(ungt_expr) 'unlt_expr] [(unle_expr) 'unge_expr] [(unge_expr) 'unle_expr]
                 [(eq_expr ne_expr ordered_expr unordered_expr ltgt_expr uneq_expr) c]
                 [else (c-unknown "swap_tree_comparison ~a" c)]))
   "ERROR_MARK" (box 'error_mark)
   "UNSIGNED" (box 'unsigned)
   "SIGNED" (box 'signed)
   "wi::bit_and_not" (lambda (a b) (wi-op2 a b (lambda (x y p) (bitwise-and x (bitwise-not y)))))
   "wi::bit_and" (lambda (a b) (wi-op2 a b (lambda (x y p) (bitwise-and x y))))
   "wi::bit_or" (lambda (a b) (wi-op2 a b (lambda (x y p) (bitwise-ior x y))))
   "wi::bit_not" (lambda (a) (wi-op2 a a (lambda (x y p) (bitwise-not x))))
   "wi::ltu_p" (lambda (a b) (< (wi-unsigned a) (wi-unsigned b)))
   "wi::leu_p" (lambda (a b) (<= (wi-unsigned a) (wi-unsigned b)))
   "wi::gtu_p" (lambda (a b) (> (wi-unsigned a) (wi-unsigned b)))
   "wi::geu_p" (lambda (a b) (>= (wi-unsigned a) (wi-unsigned b)))
   "wi::lts_p" (lambda (a b) (< (wi-signed-any a) (wi-signed-any b)))
   "wi::les_p" (lambda (a b) (<= (wi-signed-any a) (wi-signed-any b)))
   "wi::gts_p" (lambda (a b) (> (wi-signed-any a) (wi-signed-any b)))
   "wi::ges_p" (lambda (a b) (>= (wi-signed-any a) (wi-signed-any b)))
   "wi::lt_p" (lambda (a b sg) (if (eq? sg 'unsigned) (< (wi-unsigned a) (wi-unsigned b)) (< (wi-signed-any a) (wi-signed-any b))))
   "wi::le_p" (lambda (a b sg) (if (eq? sg 'unsigned) (<= (wi-unsigned a) (wi-unsigned b)) (<= (wi-signed-any a) (wi-signed-any b))))
   "wi::gt_p" (lambda (a b sg) (if (eq? sg 'unsigned) (> (wi-unsigned a) (wi-unsigned b)) (> (wi-signed-any a) (wi-signed-any b))))
   "wi::ge_p" (lambda (a b sg) (if (eq? sg 'unsigned) (>= (wi-unsigned a) (wi-unsigned b)) (>= (wi-signed-any a) (wi-signed-any b))))
   "wi::min_value"
   (lambda (a [sg #f])
     (cond [sg (define p a) (wi-of-int (if (eq? sg 'unsigned) 0 (- (arithmetic-shift 1 (sub1 p)))) p)]
           [else (define p (precision a)) (wi-of-int (if (unsigned? a) 0 (- (arithmetic-shift 1 (sub1 p)))) p)]))
   "wi::max_value"
   (lambda (a [sg #f])
     (cond [sg (define p a) (wi-of-int (if (eq? sg 'unsigned) (mask p) (mask (sub1 p))) p)]
           [else (define p (precision a)) (wi-of-int (if (unsigned? a) (mask p) (mask (sub1 p))) p)]))
   "wide_int_to_tree"
   (lambda (x w)
     (define u (type-of x))
     (unless (or (integral-type-p (st) u) (pointer-type-p (st) u)) (c-unknown "wide_int_to_tree of a ~a" (type-code (st) u)))
     (build-int u (if (wi? w) (if (wi-prec w) (wi-val w) (wi-val w)) w)))
   "build_uniform_cst"
   (lambda (x sc) (when (eq? (tcode x) 'vector_type) (c-unknown "build_uniform_cst of a vector")) sc)
   "tree_int_cst_compare"
   (lambda (a b) (unless (and (icst? a) (icst? b)) (c-unknown "tree_int_cst_compare"))
     (let ([x (int-value a)] [y (int-value b)]) (cond [(< x y) -1] [(> x y) 1] [else 0])))
   "int_fits_type_p"
   (lambda (c x)
     (unless (icst? c) (c-unknown "int_fits_type_p of a non-INTEGER_CST"))
     (define u (type-of x))
     (unless (or (integral-type-p (st) u) (pointer-type-p (st) u)) (c-unknown "int_fits_type_p on a ~a" (type-code (st) u)))
     (define p (type-precision* (st) u)) (define v (int-value c))
     (if (type-unsigned?* (st) u) (<= 0 v (mask p)) (<= (- (arithmetic-shift 1 (sub1 p))) v (mask (sub1 p)))))
   "get_nonzero_bits"
   (lambda (t)
     (unless (and (Tree? t) (memq (tree-code t) '(ssa_name integer_cst))) (c-unknown "get_nonzero_bits of ~a" (and (Tree? t) (tree-code t))))
     (wi-of-int ((hash-ref (current-host) 'nonzero-bits) t) (type-precision* (st) (tree-type t))))
   "tree_nonzero_bits"
   (lambda (t)
     (unless (and (Tree? t) (memq (tree-code t) '(ssa_name integer_cst))) (c-unknown "tree_nonzero_bits of ~a" (and (Tree? t) (tree-code t))))
     (wi-of-int ((hash-ref (current-host) 'nonzero-bits) t) (type-precision* (st) (tree-type t))))
   "get_known_nonzero_bits"
   (lambda (t)
     (unless (>= (gcc-major-version (st)) 14) (c-unknown "get_known_nonzero_bits before GCC 14"))
     (define (k1 x) (known-nonzero-bits-1 x))
     (cond
       [(and (Tree? t) (eq? (tree-code t) 'bit_ior_expr)) (wi-op2 (k1 (tree-operand t 0)) (k1 (tree-operand t 1)) (lambda (a b p) (bitwise-ior a b)))]
       [(and (Tree? t) (eq? (tree-code t) 'ssa_name))
        (define g ((hash-ref (current-host) 'ssa-def) t))
        (when (eq? g 'unknown) (c-unknown "SSA_NAME_DEF_STMT without the function's statements"))
        (if (and (gassign? g) (eq? (gassign-code g) 'bit_ior_expr))
            (wi-op2 (wi-op2 (k1 t) (k1 (gassign-rhs1 g)) (lambda (a b p) (bitwise-ior a b))) (k1 (gassign-rhs2 g))
                    (lambda (a b p) (bitwise-ior a b)))
            (k1 t))]
       [else (k1 t)]))
   "ptrs_compare_unequal" (lambda (a b) (ptrs-compare-unequal a b))
   ;; fold-const.cc / gimple-fold.cc through opt/nonnegative.rkt
   "tree_expr_nonnegative_p"
   (lambda (t)
     (unless (Tree? t) (c-unknown "tree_expr_nonnegative_p of ~s" t))
     (define r ((hash-ref (current-host) 'nonnegative?) t))
     (when (eq? r 'unknown) (c-unknown "tree_expr_nonnegative_p not decided"))
     r)
   ;; fold-const.cc / gimple-fold.cc through opt/integer-valued.rkt
   "integer_valued_real_p"
   (lambda (t)
     (unless (Tree? t) (c-unknown "integer_valued_real_p of ~s" t))
     (define r ((hash-ref (current-host) 'integer-valued?) t))
     (when (eq? r 'unknown) (c-unknown "integer_valued_real_p not decided"))
     r)
   "tree_expr_nonzero_p"
   (lambda (t)
     (unless (Tree? t) (c-unknown "tree_expr_nonzero_p of ~s" t))
     ((hash-ref (current-host) 'nonzero?) t))
   ;; options (verified with gcc-12 / gcc-15 -O1 -Q --help=optimizers)
   "flag_errno_math" (box 1)
   "flag_non_call_exceptions" (box 0)
   "canonicalize_math_p" (lambda () (not (decl-flag (st) (GS-fndecl (st)) 'gimple-opt-math #f)))
   ;; constant folding
   "const_binop"
   (case-lambda
     [(code a b) (int-const-binop code a b)]
     [(code x a b)
      (cond
        [(and (symbol? code) (comparison-code? code))
         (unless (and (icst? a) (icst? b)) (c-unknown "const_binop comparison of non-constants"))
         (define u (type-of x))
         (unless (or (integral-type-p (st) u) (pointer-type-p (st) u)) (c-unknown "const_binop comparison result type"))
         (build-int u (if (compare-csts code a b) 1 0))]
        [else (c-unknown "const_binop with a type and ~a" code)])])
   "int_const_binop" (lambda (code a b [overflowable 1]) (unless (eqv? overflowable 1) (c-unknown "int_const_binop overflowable ~a" overflowable)) (int-const-binop code a b))
   "drop_tree_overflow" (lambda (t) (unless (icst? t) (c-unknown "drop_tree_overflow of a non-INTEGER_CST")) (build-int (tree-type t) (int-value t)))
   "TREE_SIDE_EFFECTS" (lambda (t) (and (Tree? t) (tree-side-effects t) #t))
   "inverse_conditions_p"
   (lambda (c1 c2)
     (define (cmp? t) (and (Tree? t) (comparison-class-p (st) t)))
     (and (cmp? c1) (cmp? c2)
          (eq? (invert-comparison (tree-code c1) (float-type? (tree-operand c1 0))) (tree-code c2))
          ((hash-ref (current-host) 'operand-equal?) (tree-operand c1 0) (tree-operand c2 0))
          ((hash-ref (current-host) 'operand-equal?) (tree-operand c1 1) (tree-operand c2 1))))
   ;; NaN / infinity queries: false when the type has none
   ;; fold-const.cc on GIMPLE operands: a REAL_CST by its value, other
   ;; trees the default case (maybe: true, definitely: false)
   "tree_expr_maybe_nan_p" (lambda (t) (float-query t (lambda (r) (eq? (rv-cl r) 'nan)) #t))
   "tree_expr_nan_p" (lambda (t) (float-query t (lambda (r) (eq? (rv-cl r) 'nan)) #f))
   "tree_expr_maybe_infinite_p" (lambda (t) (float-query t (lambda (r) (eq? (rv-cl r) 'inf)) #t))
   "tree_expr_maybe_real_minus_zero_p"
   (lambda (t)
     (cond [(not (float-type? t)) #f]
           [(and (Tree? t) (eq? (tree-code t) 'real_cst)) (minus-zero? (real-of t))]
           [(and (Tree? t) (eq? (tree-code t) 'integer_cst)) #f]
           [else #t]))
   "tree_expr_maybe_signaling_nan_p" (lambda (t) #f)                ; HONOR_SNANS: flag_signaling_nans = 0
   ;; integer constants
   "tree_int_cst_sign_bit"
   (lambda (t) (unless (icst? t) (c-unknown "tree_int_cst_sign_bit"))
     (define p (type-precision* (st) (tree-type t)))
     (if (bitwise-bit-set? (bitwise-and (int-value t) (mask p)) (sub1 p)) 1 0))
   "tree_int_cst_equal"
   (lambda (a b) (or (equal? a b) (and (icst? a) (icst? b) (= (int-value a) (int-value b)))))
   "tree_fits_uhwi_p" (lambda (t) (and (icst? t) (<= 0 (int-value t) (mask 64))))
   "tree_fits_shwi_p" (lambda (t) (and (icst? t) (<= (- (arithmetic-shift 1 63)) (int-value t) (mask 63))))
   "tree_to_uhwi" (lambda (t) (unless (and (icst? t) (<= 0 (int-value t) (mask 64))) (c-unknown "tree_to_uhwi")) (int-value t))
   "tree_to_shwi" (lambda (t) (unless (and (icst? t) (<= (- (arithmetic-shift 1 63)) (int-value t) (mask 63))) (c-unknown "tree_to_shwi")) (int-value t))
   "integer_type_node" (lazy (lambda () (ty (integer-type (st)))))
   "build_each_one_cst" (lambda (x) (build-const (type-of x) 1 "build_each_one_cst"))
   "num_imm_uses"
   (lambda (t) (define n ((hash-ref (current-host) 'num-uses) t)) (when (eq? n 'unknown) (c-unknown "num_imm_uses without use lists")) n)
   ;; wide ints
   "wi::only_sign_bit_p"
   (lambda (w [p #f])
     (unless (and (wi? w) (wi-prec w)) (c-unknown "wi::only_sign_bit_p"))
     (define q (or p (wi-prec w)))
     (= (bitwise-and (wi-val w) (mask q)) (arithmetic-shift 1 (sub1 q))))
   "wi::neg_p" (lambda (w [sg 'signed]) (if (eq? sg 'unsigned) #f (< (wi-signed-any w) 0)))
   "wi::exact_log2"
   (lambda (w) (define v (wi-unsigned w)) (if (and (> v 0) (= v (arithmetic-shift 1 (sub1 (integer-length v))))) (sub1 (integer-length v)) -1))
   "wi::clz" (lambda (w) (unless (and (wi? w) (wi-prec w)) (c-unknown "wi::clz")) (- (wi-prec w) (integer-length (wi-val w))))
   "wi::ctz" (lambda (w) (unless (and (wi? w) (wi-prec w)) (c-unknown "wi::ctz"))
               (if (zero? (wi-val w)) (wi-prec w) (let loop ([v (wi-val w)] [n 0]) (if (odd? v) n (loop (arithmetic-shift v -1) (add1 n))))))
   "wi::popcount" (lambda (w) (unless (and (wi? w) (wi-prec w)) (c-unknown "wi::popcount"))
                    (let loop ([v (wi-val w)] [n 0]) (if (zero? v) n (loop (arithmetic-shift v -1) (+ n (bitwise-and v 1))))))
   "wi::mask" (lambda (width neg p) (wi-of-int (let ([m (mask width)]) (if (c-true? neg) (bitwise-not m) m)) p))
   "wi::shifted_mask" (lambda (start width neg p) (wi-of-int (let ([m (arithmetic-shift (mask width) start)]) (if (c-true? neg) (bitwise-not m) m)) p))
   "wi::zext" (lambda (w off) (unless (and (wi? w) (wi-prec w)) (c-unknown "wi::zext")) (wi-of-int (bitwise-and (wi-val w) (mask off)) (wi-prec w)))
   "wi::sext"
   (lambda (w off) (unless (and (wi? w) (wi-prec w)) (c-unknown "wi::sext"))
     (define v (bitwise-and (wi-val w) (mask off)))
     (wi-of-int (if (and (> off 0) (bitwise-bit-set? v (sub1 off))) (- v (arithmetic-shift 1 off)) v) (wi-prec w)))
   "wi::uhwi" (lambda (v p) (wi-of-int v p))
   "wi::shwi" (lambda (v p) (wi-of-int v p))
   "wi::sdiv_trunc" (lambda (a b) (wi-div a b 'signed))
   "wi::udiv_trunc" (lambda (a b) (wi-div a b 'unsigned))
   "wi::div_trunc" (lambda (a b sg [ovf #f]) (when ovf (c-unknown "wi::div_trunc with overflow")) (wi-div a b sg))
   "wi::multiple_of_p"
   (lambda (a b sg [res #f])
     (when (and res (not (box? res))) (c-unknown "wi::multiple_of_p with a result that is no variable"))
     (define x (signed-of a sg)) (define y (signed-of b sg))
     (when (zero? y) (c-unknown "wi::multiple_of_p by zero"))
     ;; *RES: the truncating quotient (widest_int: no precision)
     (when res (set-box! res (wi (quotient x y) (wi-prec a))))
     (zero? (remainder x y)))
   ;; target optabs (opt/optabs.rkt)
   "direct_internal_fn_supported_p"
   (lambda (ifn x opt)
     (unless (and (string? ifn) (regexp-match? #rx"^IFN_" ifn)) (c-unknown "direct_internal_fn_supported_p of ~s" ifn))
     (define m (type-mode (type-of x)))
     (define r (ifn-supported? (st) (substring ifn 4) (md-name m)))
     (when (eq? r 'unknown) (c-unknown "optab of ~a" ifn))
     r)
   "OPTIMIZE_FOR_SPEED" (box 'speed)
   "OPTIMIZE_FOR_BOTH" (box 'both)
   "OPTIMIZE_FOR_SIZE" (box 'size)
   "MAX_FIXED_MODE_SIZE" (box 128)
   "BITS_PER_WORD" (box 64)
   "unsigned_type_node"
   (lazy (lambda () (with-st-unchanged (lambda (s) (unsigned-type-for s (integer-type s))))))
   ;; batch: ranges, sizes, constants, wide ints
   "ssa_name_has_boolean_range"
   (lambda (t)
     (unless (and (Tree? t) (eq? (tree-code t) 'ssa_name)) (c-unknown "ssa_name_has_boolean_range of a non-SSA name"))
     (define u (tree-type t))
     (cond
       [(and (= (gcc-major-version (st)) 12) (eq? (type-code (st) u) 'boolean_type)) #t]
       [(and (integral-type-p (st) u) (type-unsigned?* (st) u) (= (type-precision* (st) u) 1)) #t]
       [(and (integral-type-p (st) u) (> (type-precision* (st) u) 1))
        (define r ((hash-ref (current-host) 'range-of) t #f))
        (unless r (c-unknown "ssa_name_has_boolean_range without a range"))
        (or (ir-equal? r (ir-set (tinfo (st) u) 0 1))
            (= ((hash-ref (current-host) 'nonzero-bits) t) 1))]
       [else #f]))
   "as_internal_fn"
   (lambda (cfn)
     (unless (and (string? cfn) (regexp-match? #rx"^CFN_" cfn) (not (regexp-match? #rx"^CFN_BUILT_IN_" cfn))) (c-unknown "as_internal_fn of ~s" cfn))
     (string-append "IFN_" (substring cfn 4)))
   "TYPE_SIZE"
   (lambda (x) (define z (type-attr (st) (type-of x) 'size #f)) (unless (icst? z) (c-unknown "TYPE_SIZE without a constant")) z)
   "TYPE_SIZE_UNIT"
   (lambda (x) (define z (type-attr (st) (type-of x) 'size-unit #f)) (unless (icst? z) (c-unknown "TYPE_SIZE_UNIT without a constant")) z)
   "ALL_FRACT_MODE_P" (lambda (m) #f)
   "DECIMAL_FLOAT_TYPE_P" (lambda (x) (and (scalar-float-type-p (st) (type-of x)) (member (md-name (type-mode (type-of x))) '("SD" "DD" "TD")) #t))
   "VOID_TYPE_P" (lambda (x) (eq? (tcode x) 'void_type))
   "VECTOR_BOOLEAN_TYPE_P" (lambda (x) (when (eq? (tcode x) 'vector_type) (c-unknown "VECTOR_BOOLEAN_TYPE_P of a vector")) #f)
   "truth_type_for" (lambda (x) (when (eq? (tcode x) 'vector_type) (c-unknown "truth_type_for a vector")) (ty (boolean-type (st))))
   "SCALAR_TYPE_MODE" (lambda (x) (when (memq (tcode x) '(vector_type complex_type)) (c-unknown "SCALAR_TYPE_MODE")) (type-mode (type-of x)))
   "NULL" (box #f)
   "integer_zero_node" (lazy (lambda () (build-int (integer-type (st)) 0)))
   "integer_one_node" (lazy (lambda () (build-int (integer-type (st)) 1)))
   "boolean_true_node" (lazy (lambda () (build-int (boolean-type (st)) 1)))
   "boolean_false_node" (lazy (lambda () (build-int (boolean-type (st)) 0)))
   "HOST_WIDE_INT_1U" (box 1)
   "HOST_WIDE_INT_1" (box 1)
   "HOST_WIDE_INT_M1U" (box (mask 64))
   "HOST_WIDE_INT_MAX" (box (mask 63))
   "HOST_WIDE_INT_MIN" (box (- (arithmetic-shift 1 63)))
   "ceil_log2" (lambda (n) (if (<= n 1) 0 (integer-length (sub1 n))))
   "exact_log2" (lambda (n) (if (and (> n 0) (= n (arithmetic-shift 1 (sub1 (integer-length n))))) (sub1 (integer-length n)) -1))
   "floor_log2" (lambda (n) (if (<= n 0) -1 (sub1 (integer-length n))))
   "compare_tree_int"
   (lambda (t u)
     (unless (icst? t) (c-unknown "compare_tree_int"))
     (define v (int-value t))
     (cond [(< v 0) -1] [(> v (mask 64)) 1] [(= v u) 0] [(< v u) -1] [else 1]))
   "tree_int_cst_min_precision"
   (lambda (t sg)
     (unless (icst? t) (c-unknown "tree_int_cst_min_precision"))
     (define v (let ([x (int-value t)]) (if (< x 0) (bitwise-not x) x)))
     (if (zero? v) 1 (+ (integer-length v) (if (eq? sg 'signed) 1 0))))
   "may_negate_without_overflow_p"
   (lambda (t)
     (unless (icst? t) (c-unknown "may_negate_without_overflow_p of a non-INTEGER_CST"))
     (define u (tree-type t))
     (and (not (type-unsigned?* (st) u))
          (not (= (to-unsigned-pattern t) (arithmetic-shift 1 (sub1 (type-precision* (st) u)))))))
   ;; sign_bit_p (fold-const.cc) on GIMPLE operands (no NOP_EXPR trees)
   "sign_bit_p"
   (lambda (e v)
     (unless (and (Tree? e) (memq (tree-code e) '(ssa_name integer_cst))) (c-unknown "sign_bit_p of ~a" (and (Tree? e) (tree-code e))))
     (cond
       [(not (integral-type-p (st) (tree-type e))) #f]
       [(not (icst? v)) #f]
       [(tree-attr v 'overflow #f) #f]
       [else
        (define w (type-precision* (st) (tree-type e)))
        (and (= (bitwise-and (int-value v) (mask w)) (arithmetic-shift 1 (sub1 w))) e)]))
   "build_low_bits_mask" (lambda (x bits) (build-const (type-of x) (mask bits) "build_low_bits_mask"))
   "wi::one" (lambda (p) (wi-of-int 1 p))
   "wi::zero" (lambda (p) (wi-of-int 0 p))
   "wi::lshift" (lambda (w n) (unless (and (wi? w) (wi-prec w)) (c-unknown "wi::lshift"))
                  (define k (if (wi? n) (wi-unsigned n) n)) (wi-of-int (if (>= k (wi-prec w)) 0 (arithmetic-shift (wi-val w) k)) (wi-prec w)))
   "wi::lrshift" (lambda (w n) (unless (and (wi? w) (wi-prec w)) (c-unknown "wi::lrshift"))
                   (define k (if (wi? n) (wi-unsigned n) n)) (wi-of-int (if (>= k (wi-prec w)) 0 (arithmetic-shift (wi-val w) (- k))) (wi-prec w)))
   "wi::arshift" (lambda (w n) (unless (and (wi? w) (wi-prec w)) (c-unknown "wi::arshift"))
                   (define k (if (wi? n) (wi-unsigned n) n)) (wi-of-int (arithmetic-shift (wi-signed w) (- (min k (wi-prec w)))) (wi-prec w)))
   "wi::set_bit_in_zero" (lambda (b p) (wi-of-int (arithmetic-shift 1 b) p))
   "widest_int::from" (lambda (w sg) (unless (wi? w) (c-unknown "widest_int::from")) (wi (if (eq? sg 'unsigned) (wi-unsigned w) (wi-signed-any w)) #f))
   ;; aarch64.h: ((VALUE) = GET_MODE_UNIT_BITSIZE (MODE), 2)
   "CLZ_DEFINED_VALUE_AT_ZERO" (refproc '(1) (lambda (m b) (set-box! b (mode-precision m)) 2))
   "CTZ_DEFINED_VALUE_AT_ZERO" (refproc '(1) (lambda (m b) (set-box! b (mode-precision m)) 2))
   "const_unop" (lambda (code x a) (const-unop code (type-of x) a))
   ;; tree.cc tree_ctz on GIMPLE operands
   "tree_ctz"
   (lambda (e)
     (unless (Tree? e) (c-unknown "tree_ctz of ~s" e))
     (define u (tree-type e))
     (cond
       [(not (or (integral-type-p (st) u) (pointer-type-p (st) u))) 0]
       [else
        (define p (type-precision* (st) u))
        (define (ctz v) (if (zero? v) p (let loop ([v v] [n 0]) (if (odd? v) n (loop (arithmetic-shift v -1) (add1 n))))))
        (case (tree-code e)
          [(integer_cst) (min (ctz (bitwise-and (int-value e) (mask p))) p)]
          [(ssa_name) (min (ctz (bitwise-and ((hash-ref (current-host) 'nonzero-bits) e) (mask p))) p)]
          [else (c-unknown "tree_ctz of a ~a" (tree-code e))])]))
   "tree_int_cst_le" (lambda (a b) (unless (and (icst? a) (icst? b)) (c-unknown "tree_int_cst_le")) (<= (int-value a) (int-value b)))
   "tree_int_cst_lt" (lambda (a b) (unless (and (icst? a) (icst? b)) (c-unknown "tree_int_cst_lt")) (< (int-value a) (int-value b)))
   "pow2p_hwi" (lambda (x) (let ([v (bitwise-and x (mask 64))]) (and (not (zero? v)) (zero? (bitwise-and v (sub1 v))))))
   ;; gimple-match-head.cc: GIMPLE values have no side effects
   "expr_no_side_effects_p" (lambda (t) #t)
   "tree_single_nonzero_warnv_p"
   (refproc '(1) (lambda (t b)
                   (unless (and (Tree? t) (memq (tree-code t) '(integer_cst ssa_name addr_expr))) (c-unknown "tree_single_nonzero_warnv_p of ~a" (and (Tree? t) (tree-code t))))
                   ((hash-ref (current-host) 'nonzero?) t)))
   ;; wide-int.cc: extended Euclid at precision + 1
   "wi::mod_inv"
   (lambda (a b)
     (unless (and (wi? a) (wi? b) (wi-prec a) (eqv? (wi-prec a) (wi-prec b))) (c-unknown "wi::mod_inv"))
     (define p (add1 (wi-prec a)))
     (define (w x) (bitwise-and x (mask p)))
     (define (sgn x) (if (bitwise-bit-set? x (sub1 p)) (- x (arithmetic-shift 1 p)) x))
     (cond
       [(= (wi-val b) 1) (wi 1 p)]
       [else
        (let loop ([c (wi-val a)] [d (wi-val b)] [x0 0] [x1 1])
          (cond
            [(> c 1)
             (when (zero? d) (c-unknown "wi::mod_inv of non-coprime values"))
             (define q (quotient c d))
             (loop d (remainder c d) (w (- x1 (* q x0))) x0)]
            [else (wi (w (if (< (sgn x1) 0) (+ x1 d) x1)) p)]))]))
   ;; fold-const.cc (GCC 15) minmax_from_comparison
   "minmax_from_comparison"
   (lambda (cmp e0 e1 e2 e3)
     (unless (>= (gcc-major-version (st)) 15) (c-unknown "minmax_from_comparison before GCC 15"))
     (define opeq (hash-ref (current-host) 'operand-equal?))
     (cond
       [(float-type? e0) 'error_mark]                     ; HONOR_NANS / HONOR_SIGNED_ZEROS
       [(not (opeq e0 e2)) 'error_mark]
       [else
        (define code
          (cond
            [(and (icst? e3) (icst? e1))
             (define x1 (int-value e1)) (define x3 (int-value e3))
             (define (bound which)
               (define r ((hash-ref (current-host) 'range-of) e0 #f))
               (unless r (c-unknown "minmax_from_comparison without a range"))
               (if (ir-undefined? r) (if (eq? which 'lower) (ti-min (tinfo (st) (tree-type e0))) (ti-max (tinfo (st) (tree-type e0))))
                   (if (eq? which 'lower) (ir-lower r) (ir-upper r))))
             (define c1
               (cond
                 [(= x1 (- x3 1))
                  (cond [(eq? cmp 'le_expr) 'lt_expr] [(eq? cmp 'gt_expr) 'ge_expr]
                        [(and (eq? cmp 'ne_expr) (eq? (tree-code e0) 'ssa_name) (= (bound 'lower) x1)) 'max_expr]
                        [else 'error_mark])]
                 [else 'error_mark]))
             (cond
               [(= x1 (+ x3 1))
                (cond [(eq? cmp 'lt_expr) 'le_expr] [(eq? cmp 'ge_expr) 'gt_expr]
                      [(and (eq? cmp 'ne_expr) (eq? (tree-code e0) 'ssa_name) (= (bound 'upper) x1)) 'min_expr]
                      [else c1])]
               [else c1])]
            [else 'error_mark]))
        (cond
          [(or (not (eq? code 'error_mark)) (opeq e1 e3))
           (cond [(memq cmp '(lt_expr le_expr)) 'min_expr] [(memq cmp '(gt_expr ge_expr)) 'max_expr] [else code])]
          [else code])]))
   "optimize_successive_divisions_p"
   (lambda (divisor inner)
     (define uses ((hash-ref (current-host) 'use-stmts) inner))
     (when (eq? uses 'unknown) (c-unknown "optimize_successive_divisions_p without use lists"))
     (not (for/or ([g (in-list uses)])
            (and (gassign? g) (eq? (gassign-code g) 'trunc_mod_expr)
                 ((hash-ref (current-host) 'operand-equal?) (gassign-rhs2 g) divisor)))))
   ;; TYPE_MIN_VALUE / TYPE_MAX_VALUE of an integral type (the type's bounds)
   "TYPE_MIN_VALUE"
   (lambda (x) (define u (type-of x))
     (unless (integral-type-p (st) u) (c-unknown "TYPE_MIN_VALUE of a ~a" (type-code (st) u)))
     (define p (type-precision* (st) u))
     (build-int u (if (type-unsigned?* (st) u) 0 (- (arithmetic-shift 1 (sub1 p))))))
   "TYPE_MAX_VALUE"
   (lambda (x) (define u (type-of x))
     (unless (integral-type-p (st) u) (c-unknown "TYPE_MAX_VALUE of a ~a" (type-code (st) u)))
     (define p (type-precision* (st) u))
     (build-int u (if (type-unsigned?* (st) u) (mask p) (mask (sub1 p)))))
   "real_onep" (lambda (t) (real-cst-is t 1.0 "real_onep"))
   "real_minus_onep" (lambda (t) (real-cst-is t -1.0 "real_minus_onep"))
   ;; REAL_VALUE_TYPE (real.cc / real.h) through real.rkt
   "TREE_REAL_CST" real-of
   "TREE_REAL_CST_PTR" real-of
   "REAL_VALUE_NEGATIVE" (lambda (r) (rv-sign (rarg r)))
   "REAL_VALUE_ISNAN" (lambda (r) (eq? (rv-cl (rarg r)) 'nan))
   "REAL_VALUE_ISINF" (lambda (r) (eq? (rv-cl (rarg r)) 'inf))
   "REAL_VALUE_MINUS_ZERO" (lambda (r) (minus-zero? (rarg r)))
   "real_isnan" (lambda (r) (eq? (rv-cl (rarg r)) 'nan))
   "real_isinf" (lambda (r) (eq? (rv-cl (rarg r)) 'inf))
   "real_isfinite" (lambda (r) (and (memq (rv-cl (rarg r)) '(zero normal)) #t))
   "real_isneg" (lambda (r) (rv-sign (rarg r)))
   "real_iszero" (lambda (r) (eq? (rv-cl (rarg r)) 'zero))
   "real_equal" (lambda (a b) (rv-compare 'eq_expr (rarg a) (rarg b)))
   "real_less" (lambda (a b) (rv-compare 'lt_expr (rarg a) (rarg b)))
   "real_compare" (lambda (code a b) (with-rv (lambda () (rv-compare code (rarg a) (rarg b)))))
   "real_identical" (lambda (a b) (rv-identical? (rarg a) (rarg b)))
   ;; real_isinteger (c, fmt) and real_isinteger (c, &int_out)
   "real_isinteger"
   (lambda (c x)
     (define r (rarg c))
     (cond
       [(box? x)
        (define n (with-rv (lambda () (rv-integer-value r))))
        (cond [(and (<= (- (arithmetic-shift 1 63)) n (mask 63)) (rv-identical? r (rv-from-integer n))) (set-box! x n) #t]
              [else #f])]
       [else (rv-identical? r (convert-to (fmt-of x) (rv-trunc r)))]))
   ;; real_to_integer (r) and real_to_integer (r, &fail, precision): the
   ;; truncated magnitude at PRECISION, negated for a negative value;
   ;; exponent above PRECISION, infinity or NaN: *FAIL and the extreme
   "real_to_integer"
   (case-lambda
     [(r) (with-rv (lambda () (rv-integer-value (rarg r))))]
     [(r fail p)
      (define x (rarg r))
      (define (extreme) (set-out! fail #t) (if (rv-sign x) (wi-of-int (arithmetic-shift 1 (sub1 p)) p) (wi-of-int (mask (sub1 p)) p)))
      (case (rv-cl x)
        [(zero) (wi-of-int 0 p)]
        [(inf nan) (extreme)]
        [else
         (define m (floor (rv-val x)))
         (cond
           [(zero? m) (wi-of-int 0 p)]
           [(> (integer-length m) p) (extreme)]
           [else (wi-of-int (if (rv-sign x) (- m) m) p)])])])
   "real_from_integer"
   (lambda (out f n sg)
     (define v (cond [(wi? n) (if (eq? sg 'unsigned) (wi-unsigned n) (wi-signed-any n))] [else n]))
     (set-out! out (convert-to (fmt-of f) (rv-round-sig (rv-from-integer v)))))
   "real_convert" (lambda (out f x) (set-out! out (convert-to (fmt-of f) (rarg x))))
   "real_value_truncate" (lambda (f x) (convert-to (fmt-of f) (rarg x)))
   "exact_real_truncate" (lambda (f x) (exact-real-truncate (or (fmt-of f) (c-unknown "exact_real_truncate to VOIDmode")) (rarg x)))
   "real_arithmetic"
   (lambda (out code a b)
     (define x (rarg a)) (define y (rarg b))
     (set-out! out (with-rv (lambda ()
                              (case code
                                [(plus_expr) (rv-plus x y)] [(minus_expr) (rv-minus x y)]
                                [(mult_expr) (rv-mult x y)] [(rdiv_expr) (rv-div x y)]
                                [else (c-unknown "real_arithmetic ~a" code)]))))
     #f)
   "real_trunc" (lambda (out f x) (set-out! out (convert-to (fmt-of f) (rv-trunc (rarg x)))))
   "real_floor" (lambda (out f x) (set-out! out (convert-to (fmt-of f) (rv-floor (rarg x)))))
   "real_ceil" (lambda (out f x) (set-out! out (convert-to (fmt-of f) (rv-ceil (rarg x)))))
   "build_real" (lambda (x r) (build-real-cst x (rarg r)))
   ;; fold-const.cc exact_inverse / real.cc exact_real_inverse: a power of two
   ;; whose inverse, converted to TYPE's format, is a normal power of two
   "exact_inverse"
   (lambda (x c)
     (cond
       [(not (and (Tree? c) (eq? (tree-code c) 'real_cst))) (c-unknown "exact_inverse of a ~a" (and (Tree? c) (tree-code c)))]
       [else
        (define r (real-of c))
        (define (pow2? v) (and (= (numerator v) 1) (= (denominator v) (arithmetic-shift 1 (sub1 (integer-length (denominator v))))))
                          )
        (define (power-of-two? v) (or (and (integer? v) (= v (arithmetic-shift 1 (sub1 (integer-length v))))) (pow2? v)))
        (cond
          [(not (and (eq? (rv-cl r) 'normal) (power-of-two? (rv-val r)))) #f]
          [else
           (define u (rv-round (rv 'normal (rv-sign r) (/ 1 (rv-val r)) #f) (fmt-of (ty (type-of x)))))
           (and (eq? (rv-cl u) 'normal) (power-of-two? (rv-val u)) (build-real-cst x u))])]))
   "build_real_truncate" (lambda (x r) (build-real-cst x (convert-to (fmt-of (ty (type-of x))) (rarg r))))
   "REAL_MODE_FORMAT" (lambda (m) (fmt-of m))
   "MODE_HAS_INFINITIES" (lambda (m) (and (member (md-name m) '("SF" "DF" "TF" "HF" "BF")) #t))
   "MODE_HAS_NANS" (lambda (m) (and (member (md-name m) '("SF" "DF" "TF" "HF" "BF")) #t))
   "MODE_HAS_SIGNED_ZEROS" (lambda (m) (and (member (md-name m) '("SF" "DF" "TF" "HF" "BF")) #t))
   "dconst0" (box rv-zero)
   "dconst1" (box rv-one)
   "dconst2" (box (rv-of-rational 2))
   "dconstm1" (box (rv-of-rational -1))
   "dconsthalf" (box (rv-of-rational 1/2))
   "dconstinf" (box (rv 'inf #f 0 #f))
   "dconstninf" (box (rv 'inf #t 0 #f))
   "dconst_quarter" (lambda () (rv-of-rational 1/4))
   "dconst_third" (lambda () (rv-round-sig (rv-of-rational 1/3)))
   "dconst_sixth" (lambda () (rv-round-sig (rv-of-rational 1/6)))
   "dconst_ninth" (lambda () (rv-round-sig (rv-of-rational 1/9)))
   ;; fold-const.cc fold_real_zero_addition_p (flag_signaling_nans and
   ;; flag_rounding_math off)
   "fold_real_zero_addition_p"
   (lambda (x arg zero negate)
     (cond
       [(not (and (Tree? zero) (eq? (tree-code zero) 'real_cst) (eq? (rv-cl (real-of zero)) 'zero))) #f]
       [(not (float-type? x)) #t]                             ; !HONOR_SIGNED_ZEROS
       [else
        (define neg (if (minus-zero? (real-of zero)) (not (c-true? negate)) (c-true? negate)))
        (or neg (and arg (not ((hash-ref table "tree_expr_maybe_real_minus_zero_p") arg))))]))
   "gcc_unreachable" (lambda () (c-unknown "gcc_unreachable reached"))
   "gcc_assert" (lambda (v) (unless (c-true? v) (c-unknown "gcc_assert failed")) (void))
   "gcc_checking_assert" (lambda (v) (unless (c-true? v) (c-unknown "gcc_checking_assert failed")) (void))
   ;; machine modes (the 'mode attribute of types: "QI" "SI" "DI" "SF" "BLK" ...)
   "TYPE_MODE" (lambda (x) (type-mode (type-of x)))
   "SCALAR_INT_TYPE_MODE"
   (lambda (x) (define m (type-mode (type-of x)))
     (unless (eq? (mode-class m) 'MODE_INT) (c-unknown "SCALAR_INT_TYPE_MODE of ~a" (md-name m))) m)
   "SCALAR_FLOAT_TYPE_MODE"
   (lambda (x) (define m (type-mode (type-of x)))
     (unless (eq? (mode-class m) 'MODE_FLOAT) (c-unknown "SCALAR_FLOAT_TYPE_MODE of ~a" (md-name m))) m)
   "GET_MODE_PRECISION" (lambda (m) (mode-precision m))
   "GET_MODE_BITSIZE" (lambda (m) (mode-precision m))
   "GET_MODE_CLASS" (lambda (m) (mode-class m))
   "MODE_INT" (box 'MODE_INT)
   "MODE_FLOAT" (box 'MODE_FLOAT)
   "BLKmode" (box (md "BLK"))
   "VOIDmode" (box (md "VOID"))
   "type_has_mode_precision_p"
   (lambda (x) (define u (type-of x)) (= (precision (ty u)) (mode-precision (type-mode u))))
   "integer_pow2p"
   (lambda (t)
     (cond [(icst? t) (let ([v (bitwise-and (int-value t) (mask (type-precision* (st) (tree-type t))))])
                        (and (> v 0) (= v (arithmetic-shift 1 (sub1 (integer-length v))))))]
           [(and (Tree? t) (memq (tree-code t) '(complex_cst vector_cst))) (c-unknown "integer_pow2p of a ~a" (tree-code t))]
           [else #f]))
   "bitwise_equal_p" (lambda (a b) (v15-only "bitwise_equal_p") (bitwise-equal? a b))
   "bitwise_inverted_equal_p"
   (refproc '(2) (lambda (a b wascmp) (v15-only "bitwise_inverted_equal_p") (bitwise-inverted-equal? a b wascmp)))
   ;; range queries
   "cfun" (box 'cfun)
   "get_range_query" (lambda (f) (rq 'current))
   "get_global_range_query" (lambda () (rq 'global))
   "VR_UNDEFINED" (box 'VR_UNDEFINED)
   "VR_VARYING" (box 'VR_VARYING)
   "VR_RANGE" (box 'VR_RANGE)
   "VR_ANTI_RANGE" (box 'VR_ANTI_RANGE)
   "wi::OVF_NONE" (box 0)
   "wi::OVF_UNDERFLOW" (box -1)
   "wi::OVF_OVERFLOW" (box 1)
   "wi::OVF_UNKNOWN" (box 2)
   "wi::add" (lambda (a b [sg 'signed] [ovf #f]) (ovf-arith + a b sg ovf 'add))
   "wi::sub" (lambda (a b [sg 'signed] [ovf #f]) (ovf-arith - a b sg ovf 'sub))
   "wi::mul" (lambda (a b [sg 'signed] [ovf #f]) (ovf-arith * a b sg ovf 'mul))
   "wi::neg"
   (lambda (a [ovf #f])
     (unless (and (wi? a) (wi-prec a)) (c-unknown "wi::neg"))
     (define p (wi-prec a))
     (when ovf
       (unless (box? ovf) (c-unknown "an overflow argument that is not a variable"))
       (set-box! ovf (if (= (wi-val a) (arithmetic-shift 1 (sub1 p))) 1 0)))
     (wi-of-int (- (wi-val a)) p))
   "wi::abs"
   (lambda (a) (unless (and (wi? a) (wi-prec a)) (c-unknown "wi::abs")) (wi-of-int (abs (wi-signed a)) (wi-prec a)))
   "wide_int::from"
   (lambda (w p sg)
     (unless (wi? w) (c-unknown "wide_int::from of ~s" w))
     (wi-of-int (if (eq? sg 'unsigned) (wi-unsigned w) (wi-signed-any w)) p))
   "GIMPLE" (lazy (lambda () (if (generic-mode?) 0 1)))
   "GENERIC" (lazy (lambda () (if (generic-mode?) 1 0)))
   ;; the match
   "single_use" (lambda (t) ((hash-ref (current-host) 'single-use?) t))
   "true" (box #t)
   "false" (box #f)))

;; methods: ".name" -> (lambda (object arg ...) ...)
(define member-table
  (hash
   ;; struct real_format fields (real.cc) of the IEEE formats
   ".p" (lambda (f) (fmt-p (fmt-of f)))
   ".emin" (lambda (f) (fmt-emin (fmt-of f)))
   ".emax" (lambda (f) (fmt-emax (fmt-of f)))
   ".ieee_bits" (lambda (f) (fmt-ieee-bits (fmt-of f)))
   ".b" (lambda (f) 2)
   ".has_nans" (lambda (f) #t) ".has_inf" (lambda (f) #t) ".has_denorm" (lambda (f) #t)
   ".has_signed_zero" (lambda (f) #t) ".signbit_ro" (lambda (f) (sub1 (fmt-ieee-bits (fmt-of f))))
   ".sign" (lambda (r) (if (rv-sign (rarg r)) 1 0))
   ;; format_helper::can_represent_integral_type_p (real.h)
   ".can_represent_integral_type_p"
   (lambda (f x) (define u (type-of x))
     (<= (- (type-precision* (st) u) (if (type-unsigned?* (st) u) 0 1)) (fmt-p (fmt-of f))))
   ".range_of_expr" range-of
   ".undefined_p" (lambda (v) (ir-undefined? (vro-range v "undefined_p")))
   ".varying_p" (lambda (v) (ir-varying? (vro-range v "varying_p")))
   ".lower_bound" (lambda (v) (bound v 'lower))
   ".upper_bound" (lambda (v) (bound v 'upper))
   ".kind" range-kind
   ".nonnegative_p" (lambda (v) (define r (vro-range v "nonnegative_p")) (when (ir-undefined? r) (c-unknown "nonnegative_p of undefined")) (>= (ir-lower r) 0))
   ".nonpositive_p" (lambda (v) (define r (vro-range v "nonpositive_p")) (when (ir-undefined? r) (c-unknown "nonpositive_p of undefined")) (<= (ir-upper r) 0))
   ".set_varying" (lambda (v x) (unless (vro? v) (c-unknown "set_varying")) (set-vro-r! v (ir-varying (tinfo (st) (type-of x)))) (void))
   ".to_shwi" (lambda (w) (unless (wi? w) (c-unknown ".to_shwi")) (wi-signed w))
   ".to_uhwi" (lambda (w) (unless (wi? w) (c-unknown ".to_uhwi")) (bitwise-and (wi-val w) (mask 64)))))

;; combined_fn / internal_fn constants: their names
(define (capi-ref name)
  (or (hash-ref table name #f)
      (and (regexp-match? #rx"^(CFN|IFN)_[A-Z0-9_]+$" name) (box name))))
(define (capi-member-ref name) (hash-ref member-table name #f))
(define (capi-names) (append (hash-keys table) (hash-keys member-table)))
