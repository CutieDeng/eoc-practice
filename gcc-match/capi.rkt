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

(require racket/list racket/match
         "../src/kernel/ir/gimple/types.rkt"
         "../src/component/gimple/state.rkt"
         "../src/component/gimple/tree.rkt"
         (only-in "../src/component/gimple/gimplify.rkt" unsigned-type-for tree-swap-operands-p)
         (only-in "../src/component/gimple/opt/fold.rkt" type-precision* type-unsigned?*)
         (only-in "../src/component/gimple/gimple-fold.rkt" is-gimple-min-invariant))
(provide (struct-out ty) (struct-out wi) (struct-out c-unknown-exn) (struct-out refproc) c-unknown
         current-st current-host current-predicate capi-ref capi-member-ref capi-names
         c-true? c-equal? tree-code-name->symbol type-of)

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
    [else (c-unknown "~a of a ~a" what (type-code (st) u))]))

;; ---- wide ints ------------------------------------------------------------
(define (mask p) (sub1 (arithmetic-shift 1 p)))
(define (wi-of-int n p) (if p (wi (bitwise-and n (mask p)) p) (wi n #f)))
(define (wi-signed w)
  (define p (wi-prec w)) (define v (wi-val w))
  (if (and p (bitwise-bit-set? v (sub1 p))) (- v (arithmetic-shift 1 p)) v))
(define (to-wide t)
  (unless (icst? t) (c-unknown "wi::to_wide of ~a" (and (Tree? t) (tree-code t))))
  (wi-of-int (int-value t) (type-precision* (st) (tree-type t))))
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
     (cond [(and (Tree? t) (eq? (tree-code t) 'real_cst))
            (define v (tree-attr t 'real #f))
            (unless (real? v) (c-unknown "real_zerop of an unmodelled REAL_CST"))
            (= v 0)]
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
   "gcc_unreachable" (lambda () (c-unknown "gcc_unreachable reached"))
   "gcc_assert" (lambda (v) (unless (c-true? v) (c-unknown "gcc_assert failed")) (void))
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
   "GIMPLE" (box 1)
   "GENERIC" (box 0)
   ;; the match
   "single_use" (lambda (t) ((hash-ref (current-host) 'single-use?) t))
   "true" (box #t)
   "false" (box #f)))

;; methods: ".name" -> (lambda (object arg ...) ...)
(define member-table
  (hash
   ".to_shwi" (lambda (w) (unless (wi? w) (c-unknown ".to_shwi")) (wi-signed w))
   ".to_uhwi" (lambda (w) (unless (wi? w) (c-unknown ".to_uhwi")) (bitwise-and (wi-val w) (mask 64)))))

(define (capi-ref name) (hash-ref table name #f))
(define (capi-member-ref name) (hash-ref member-table name #f))
(define (capi-names) (append (hash-keys table) (hash-keys member-table)))
