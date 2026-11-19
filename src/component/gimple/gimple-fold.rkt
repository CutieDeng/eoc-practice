#lang racket/base

;; ============================================================
;; gimple-fold.cc / varpool.cc / fold-const.cc: reads from constant
;; initializers, shared by the gimplifier (maybe_fold_stmt) and the
;; optimizers (fold_stmt, CCP)
;; ============================================================
;;
;; is_gimple_min_invariant and its predicates (gimple-expr.cc, moved here
;; from gimplify.rkt), get_ref_base_and_extent (tree-dfa.cc, from
;; alias.rkt), get_addr_base_and_unit_offset (from simplify.rkt), and,
;; 12.5 and 15.2 alike for what is ported:
;;   ctor_for_folding (varpool.cc), get_symbol_constant_value,
;;   canonicalize_constructor_val, get_base_constructor,
;;   fold_ctor_reference, fold_array_ctor_reference,
;;   fold_nonarray_ctor_reference, get_array_ctor_element_at_index
;;   (fold-const.cc), fold_read_from_constant_string,
;;   fold_const_aggregate_ref_1, the tcc_reference case of
;;   gimple_fold_stmt_to_constant_1, fold_build2 (MEM_REF),
;;   maybe_fold_reference, fold_gimple_assign's GIMPLE_SINGLE_RHS case.
;;
;; Not ported: native_encode_initializer (a read spanning several
;; CONSTRUCTOR elements, or through a type matching no element), native
;; encoding / interpretation of REAL_CST, COMPLEX_CST and VECTOR_CST,
;; GCC 15's RAW_DATA_CST, the bit-field representative read, BIT_FIELD_REF
;; and REALPART / IMAGPART folding, the pointer cases of
;; canonicalize_constructor_val (POINTER_PLUS_EXPR -> &MEM,
;; can_refer_decl_in_current_unit_p), weak declarations in
;; ctor_for_folding.
;; ============================================================

(require racket/list
         "../../kernel/data/data.rkt"
         "../../kernel/ir/gimple/types.rkt"
         "state.rkt"
         "tree.rkt"
         "gimple.rkt")

(provide is-gimple-reg-type is-gimple-constant decl-function-context-is-current? decl-address-invariant-p
         strip-invariant-refs is-gimple-invariant-address is-gimple-min-invariant
         get-ref-base-and-extent type-size-bits get-addr-base-and-unit-offset
         ctor-for-folding get-symbol-constant-value fold-ctor-reference
         fold-const-aggregate-ref fold-const-aggregate-ref/valueized fold-build-mem-ref
         maybe-fold-reference fold-gimple-assign-single bool-compare-identity
         array-ref-low-bound array-ref-element-size)

(define (icst? t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst)))
(define (ssa? t) (and t (Tree? t) (eq? (tree-code t) 'ssa_name)))
(define (cst-value t) (and (icst? t) (integer-cst-value t)))
(define (mem-ref-offset t) (integer-cst-value (tree-operand t 1)))
(define (size-unit st ty) (and ty (cst-value (type-attr st ty 'size-unit #f))))
(define (precision st ty) (or (type-attr st ty 'precision #f) 64))
(define (unsigned-type? st ty) (or (pointer-type-p st ty) (and (type-attr st ty 'unsigned #f) #t)))
(define (pv->list v) (for/list ([x (in-pvector v)]) x))
;; the low PREC bits of X read as SGN ('signed / 'unsigned)
(define (ext x prec sgn)
  (define m (bitwise-and x (sub1 (arithmetic-shift 1 prec))))
  (if (and (eq? sgn 'signed) (bitwise-bit-set? m (sub1 prec))) (- m (arithmetic-shift 1 prec)) m))

;; ------------------------------------------------------------
;; is_gimple_min_invariant
;; ------------------------------------------------------------

(define (is-gimple-reg-type st type) (not (aggregate-type-p st type)))


(define (is-gimple-constant t)
  (and t (memq (tree-code t) '(integer_cst poly_int_cst real_cst fixed_cst complex_cst vector_cst string_cst)) #t))

(define (decl-function-context-is-current? st d)
  (define c (decl-flag st d 'context #f))
  (and c (eq? (car c) 'function_decl) (eqv? (cdr c) (decl-uid (GS-fndecl st)))))

;; decl_address_invariant_p (tree.cc)
(define (decl-address-invariant-p st op)
  (case (tree-code op)
    [(parm_decl result_decl label_decl function_decl) #t]
    [(var_decl const_decl) (or (tree-static op) (decl-external op) (decl-function-context-is-current? st op))]
    [else #f]))

(define (strip-invariant-refs op)
  (let loop ([op op])
    (cond
      [(not (handled-component-p op)) op]
      [else
       (case (tree-code op)
         [(array_ref array_range_ref)
          (if (or (not (is-gimple-constant (tree-operand op 1))) (tree-operand op 2) (tree-operand op 3))
              #f
              (loop (tree-operand op 0)))]
         [(component_ref) (if (tree-operand op 2) #f (loop (tree-operand op 0)))]
         [else (loop (tree-operand op 0))])])))

(define (is-gimple-invariant-address st t)
  (and (eq? (tree-code t) 'addr_expr)
       (let ([op (strip-invariant-refs (tree-operand t 0))])
         (and op
              (if (eq? (tree-code op) 'mem_ref)
                  (let ([op0 (tree-operand op 0)])
                    (and (eq? (tree-code op0) 'addr_expr)
                         (or (constant-class-p st (tree-operand op0 0)) (decl-address-invariant-p st (tree-operand op0 0)))))
                  (or (constant-class-p st op) (decl-address-invariant-p st op)))))))

(define (is-gimple-min-invariant st t)
  (if (eq? (tree-code t) 'addr_expr) (is-gimple-invariant-address st t) (is-gimple-constant t)))

;; ------------------------------------------------------------
;; get_ref_base_and_extent, get_addr_base_and_unit_offset
;; ------------------------------------------------------------

;; TYPE_SIZE in bits or #f
(define (type-size-bits st ty) (and ty (cst-value (type-attr st ty 'size #f))))

;; -> (values base offset size max-size), bits
(define (get-ref-base-and-extent st exp0)
  (define (sz-of t) (type-size-bits st (tree-type t)))
  (define bitsize
    (cond
      [(eq? (tree-code exp0) 'component_ref) (cst-value (tree-attr (tree-operand exp0 1) 'size #f))]
      [(eq? (tree-code exp0) 'bit_field_ref) (cst-value (tree-operand exp0 1))]
      [(void-type-p st (tree-type exp0)) #f]
      [else (sz-of exp0)]))
  (let loop ([exp exp0] [bit-offset 0] [maxsize bitsize] [seen-var-array #f])
    (define (finish exp bit-offset maxsize)
      (define maxsize1
        (cond
          [(and (not maxsize) (decl-p st exp))
           (define ds (cst-value (tree-attr exp 'size #f)))
           (and ds (- ds bit-offset))]
          [(and (not maxsize) (constant-class-p st exp))
           (define ts (sz-of exp))
           (and ts (- ts bit-offset))]
          [else maxsize]))
      (values exp bit-offset (or bitsize -1) (if (and maxsize1 (>= maxsize1 0)) maxsize1 -1)))
    (case (tree-code exp)
      [(bit_field_ref)
       (define o (cst-value (tree-operand exp 2)))
       (if o (loop (tree-operand exp 0) (+ bit-offset o) maxsize seen-var-array) (finish exp 0 #f))]
      [(component_ref)
       (define field (tree-operand exp 1))
       (define foff (cst-value (tree-attr field 'offset #f)))
       (define boff (cst-value (tree-attr field 'bit-offset #f)))
       (cond
         [(and foff boff)
          (define woff (+ (* foff 8) boff))
          ;; a variable array ref below this field: the last field of a
          ;; struct (or a union member) adds the padding after it to
          ;; maxsize; a field with a next field bounds the array
          (define stype (tree-type (tree-operand exp 0)))
          (define has-next?
            (and (eq? (type-code st stype) 'record_type)
                 (let ([fs (for/list ([f (in-pvector (type-attr st stype 'fields (pvector-empty)))]
                                      #:when (eq? (tree-code f) 'field_decl))
                             f)])
                   (let ([tail (memf (lambda (f) (equal? (tree-attr f 'uid #f) (tree-attr field 'uid #f))) fs)])
                     (and tail (pair? (cdr tail)))))))
          (define-values (maxsize1 seen1)
            (cond
              [(not seen-var-array) (values maxsize #f)]
              [has-next? (values maxsize #f)]
              [else
               (define fsize (cst-value (tree-attr field 'size #f)))
               (define ssize (type-size-bits st stype))
               (values (and fsize ssize maxsize (+ maxsize (- ssize fsize woff))) #t)]))
          (loop (tree-operand exp 0) (+ bit-offset woff) maxsize1 seen1)]
         [else
          (define csize (sz-of (tree-operand exp 0)))
          (loop (tree-operand exp 0) bit-offset (and maxsize csize (- csize bit-offset)) seen-var-array)])]
      [(array_ref array_range_ref)
       (define index (tree-operand exp 1))
       (define arr-ty (tree-type (tree-operand exp 0)))
       (define domain (type-attr st arr-ty 'domain #f))
       (define low (if domain (type-attr st domain 'min #f) #f))
       (define low-v (if low (cst-value low) 0))
       (define unit (cst-value (type-attr st (tree-type exp) 'size-unit #f)))
       (cond
         [(and (icst? index) low-v unit)
          (loop (tree-operand exp 0) (+ bit-offset (* (- (integer-cst-value index) low-v) unit 8)) maxsize #f)]
         [else
          (define asize (type-size-bits st arr-ty))
          (loop (tree-operand exp 0) bit-offset (and maxsize asize (- asize bit-offset)) #t)])]
      [(realpart_expr view_convert_expr) (loop (tree-operand exp 0) bit-offset maxsize seen-var-array)]
      [(imagpart_expr) (loop (tree-operand exp 0) (+ bit-offset (or bitsize 0)) maxsize seen-var-array)]
      [(mem_ref)
       (define maxsize1
         (if (and seen-var-array maxsize
                  (let ([ts (sz-of exp)]) (or (not ts) (= (+ bit-offset maxsize) ts))))
             #f maxsize))
       (define base (tree-operand exp 0))
       (cond
         [(eq? (tree-code base) 'addr_expr)
          (define off (mem-ref-offset exp))
          (finish (tree-operand base 0) (+ bit-offset (* off 8)) maxsize1)]
         [else (finish exp bit-offset maxsize1)])]
      [else (finish exp bit-offset maxsize)])))

;; get_addr_base_and_unit_offset (no valueization): (values base byte-offset) or (values #f #f)
(define (get-addr-base-and-unit-offset st exp)
  (let loop ([exp exp] [off 0])
    (case (tree-code exp)
      [(component_ref)
       (define field (tree-operand exp 1))
       (define foff (tree-attr field 'offset #f))          ; DECL_FIELD_OFFSET (bytes)
       (define boff (tree-attr field 'bit-offset #f))      ; DECL_FIELD_BIT_OFFSET
       (cond
         [(and (icst? foff) (icst? boff) (zero? (remainder (integer-cst-value boff) 8)))
          (loop (tree-operand exp 0) (+ off (integer-cst-value foff) (quotient (integer-cst-value boff) 8)))]
         [else (values #f #f)])]
      [(array_ref)
       (define index (tree-operand exp 1))
       (define domain (type-attr st (tree-type (tree-operand exp 0)) 'domain #f))
       (define low (and domain (type-attr st domain 'min #f)))
       (define unit (type-attr st (tree-type exp) 'size-unit #f))
       (cond
         [(and (icst? index) (or (not low) (icst? low)) (icst? unit))
          (loop (tree-operand exp 0)
                (+ off (* (- (integer-cst-value index) (if low (integer-cst-value low) 0)) (integer-cst-value unit))))]
         [else (values #f #f)])]
      [(realpart_expr view_convert_expr) (loop (tree-operand exp 0) off)]
      [(imagpart_expr)
       (define u (type-attr st (tree-type exp) 'size-unit #f))
       (if (icst? u) (loop (tree-operand exp 0) (+ off (integer-cst-value u))) (values #f #f))]
      [(mem_ref)
       (define base (tree-operand exp 0))
       (cond
         [(eq? (tree-code base) 'addr_expr)
          (values (tree-operand base 0) (+ off (mem-ref-offset exp)))]
         [else (values exp off)])]
      [(bit_field_ref) (values #f #f)]
      [else (values exp off)])))

;; ------------------------------------------------------------
;; ctor_for_folding, get_symbol_constant_value
;; ------------------------------------------------------------

;; ctor_for_folding (varpool.cc) with varpool_node::ctor_useable_for_folding_p,
;; for a C translation unit -> 'error (error_mark_node: unknown), #f (no
;; initializer: zero) or DECL_INITIAL.  A static or external, readonly,
;; non-volatile variable qualifies; one without an initializer only when it
;; is not external (decl_replaceable_p is false for a definition on this
;; target; weak declarations are not modelled).  Automatic variables give
;; error_mark_node (the front-end folding exception does not apply).
(define (ctor-for-folding st decl)
  (case (tree-code decl)
    [(const_decl) (decl-initial st decl)]
    [(var_decl)
     (cond
       [(tree-this-volatile decl) 'error]
       [(not (or (tree-static decl) (decl-external decl))) 'error]
       [(not (decl-flag st decl 'readonly #f)) 'error]
       [(and (not (decl-initial st decl)) (decl-external decl)) 'error]
       [else (decl-initial st decl)])]
    [else 'error]))

;; get_symbol_constant_value: the canonicalized initializer when it is a
;; gimple invariant of the symbol's type; zero for a register-typed symbol
;; without an initializer
(define (get-symbol-constant-value st sym)
  (define val (ctor-for-folding st sym))
  (cond
    [(eq? val 'error) #f]
    [val
     (define v (canonicalize-constructor-val st val sym))
     (and v (is-gimple-min-invariant st v) (useless-type-conversion-p st (tree-type sym) (tree-type v)) v)]
    [(is-gimple-reg-type st (tree-type sym)) (build-zero-cst st (tree-type sym))]
    [else #f]))

;; canonicalize_constructor_val for what a C initializer holds: a constant
;; as it is; an address or integer constant with its NOPs stripped,
;; converted back when that is not a useless conversion; anything else as
;; it is
(define (canonicalize-constructor-val st cval from)
  (cond
    [(constant-class-p st cval) cval]
    [else
     (define c (strip-nops st cval))
     (cond
       [(or (eq? (tree-code c) 'addr_expr) (icst? c))
        (if (useless-type-conversion-p st (tree-type cval) (tree-type c)) c (fold-convert st (tree-type cval) c))]
       [else cval])]))

;; ------------------------------------------------------------
;; native_encode_expr / native_interpret_expr (little-endian)
;; ------------------------------------------------------------

;; MAX_BITSIZE_MODE_ANY_MODE is target-defined; the reads here are at most
;; a few words, so any bound above them gives the same result
(define max-bitsize-mode-any-mode 2048)

;; native_encode_int / native_encode_string: up to LEN bytes of E from byte
;; OFF; #f when nothing can be encoded
(define (native-encode st e len off)
  (case (tree-code e)
    [(integer_cst)
     (define total (size-unit st (tree-type e)))
     (and total (< off total)
          (let ([u (bitwise-and (integer-cst-value e) (sub1 (arithmetic-shift 1 (* 8 total))))])
            (apply bytes (for/list ([i (in-range off (+ off (min len (- total off))))])
                           (bitwise-and (arithmetic-shift u (* -8 i)) 255)))))]
    [(string_cst)
     ;; an array of byte-sized integers, zero-padded to the array's size
     (define ty (tree-type e))
     (define elt (and (eq? (type-code st ty) 'array_type) (type-type st ty)))
     (define total (size-unit st ty))
     (and elt (eq? (type-code st elt) 'integer_type) (eqv? (size-unit st elt) 1) total (< off total)
          (let ([s (string-cst-bytes e)])
            (apply bytes (for/list ([i (in-range off (+ off (min len (- total off))))])
                           (if (< i (bytes-length s)) (bytes-ref s i) 0)))))]
    [else #f]))

;; can_native_interpret_type_p
(define (can-native-interpret? st type)
  (and (memq (type-code st type) '(integer_type enumeral_type boolean_type pointer_type reference_type offset_type
                                   real_type fixed_point_type complex_type vector_type))
       #t))

;; native_interpret_int for the integral and pointer types (the others:
;; not ported): the type's bytes, wrapped to the type
(define (native-interpret st type bs)
  (and (memq (type-code st type) '(integer_type enumeral_type boolean_type pointer_type reference_type offset_type))
       (let ([total (size-unit st type)])
         (and total (<= total (bytes-length bs))
              (build-int-cst st type (for/fold ([v 0]) ([i (in-range (sub1 total) -1 -1)]) (+ (* v 256) (bytes-ref bs i))))))))

;; fold_view_convert_expr on a constant
(define (view-convert-constant st type v)
  (define total (size-unit st type))
  (and total (constant-class-p st v)
       (let ([bs (native-encode st v total 0)]) (and bs (native-interpret st type bs)))))

;; ------------------------------------------------------------
;; fold_ctor_reference
;; ------------------------------------------------------------

;; fold_ctor_reference: the value of SIZE bits at bit OFFSET of CTOR read
;; as TYPE, or #f
(define (fold-ctor-reference st type ctor offset size from)
  (cond
    ;; the field with exact match
    [(and type (useless-type-conversion-p st type (tree-type ctor)) (= offset 0))
     (canonicalize-constructor-val st ctor from)]
    ;; the end of the walk: VIEW_CONVERT_EXPR of matching size
    [(and (not (aggregate-type-p st (tree-type ctor))) (= offset 0)
          (eqv? (type-size-bits st type) size) (eqv? (type-size-bits st (tree-type ctor)) size))
     (define v (canonicalize-constructor-val st ctor from))
     (and v (view-convert-constant st type v))]
    ;; byte-aligned reads of a constant through native_encode / interpret
    [(and (constant-class-p st ctor) (zero? (remainder offset 8)) (zero? (remainder size 8))
          (<= size max-bitsize-mode-any-mode) (can-native-interpret? st type))
     (define bs (native-encode st ctor (quotient size 8) (quotient offset 8)))
     (and bs (positive? (bytes-length bs)) (native-interpret st type bs))]
    [(eq? (tree-code ctor) 'constructor)
     (if (memq (type-code st (tree-type ctor)) '(array_type vector_type))
         (fold-array-ctor-reference st type ctor offset size from)
         (fold-nonarray-ctor-reference st type ctor offset size from))]
    [else #f]))

;; fold_array_ctor_reference (an access wider than one element, native-
;; encoding adjacent elements, is not ported)
(define (fold-array-ctor-reference st type ctor offset size from)
  (define cty (tree-type ctor))
  (define dom (and (eq? (type-code st cty) 'array_type) (type-attr st cty 'domain #f)))
  (define minv (and dom (type-attr st dom 'min #f)))
  (define esz (type-attr st (type-type st cty) 'size-unit #f))
  (cond
    [(and minv (not (icst? minv))) #f]
    [(not (icst? esz)) #f]
    [else
     (define low (if minv (integer-cst-value minv) 0))
     (define elt-size (integer-cst-value esz))
     (cond
       [(or (zero? elt-size) (and type (not (icst? (type-attr st type 'size-unit #f))))) #f]
       [else
        (define access-index (+ (quotient (quotient offset 8) elt-size) low))
        (define inner (remainder offset (* elt-size 8)))
        (cond
          [(> size (* elt-size 8)) #f]
          [(array-ctor-element-at-index st ctor access-index)
           => (lambda (val)
                (if (and (positive? size) (< access-index (sub1 (pvector-length (constructor-elts ctor))))
                         (eq? (tree-code val) 'constructor) (< (- (* elt-size 8) inner) size))
                    #f
                    (fold-ctor-reference st type val inner size from)))]
          ;; memory not mentioned in the constructor is zero
          [else (and type (build-zero-cst st type))])])]))

;; get_array_ctor_element_at_index (fold-const.cc): the value of the
;; element at ACCESS-INDEX, or #f
(define (array-ctor-element-at-index st ctor access-index)
  (define cty (tree-type ctor))
  (define dom (and (eq? (type-code st cty) 'array_type) (type-attr st cty 'domain #f)))
  (define minv (and dom (type-attr st dom 'min #f)))
  (define maxv (and dom (type-attr st dom 'max #f)))
  (define index-type (and (icst? minv) (tree-type minv)))
  (define-values (sgn low)
    (cond
      [(not index-type) (values 'unsigned 0)]
      ;; an unsigned domain that is obviously signed
      [(and (unsigned-type? st index-type) (icst? maxv) (< (integer-cst-value maxv) (integer-cst-value minv)))
       (values 'signed (ext (integer-cst-value minv) (precision st index-type) 'signed))]
      [else (values (if (unsigned-type? st index-type) 'unsigned 'signed) (integer-cst-value minv))]))
  (define (norm x) (if index-type (ext x (precision st index-type) sgn) x))
  (define (from c) (ext (integer-cst-value c) (precision st (tree-type c)) sgn))
  (define ai (norm access-index))
  (let loop ([elts (pv->list (constructor-elts ctor))] [index (norm low)] [max-index (norm low)] [first? #t])
    (cond
      [(null? elts) #f]
      [else
       (define cfield (car (car elts)))
       (define cval (cdr (car elts)))
       ;; an explicit index, a RANGE_EXPR, or the next index after the
       ;; previous one (the first NULL index keeps the low bound)
       (define-values (i m f)
         (cond
           [(icst? cfield) (let ([v (from cfield)]) (values v v first?))]
           [cfield (values (from (tree-operand cfield 0)) (from (tree-operand cfield 1)) first?)]
           [(not first?) (let ([v (norm (add1 max-index))]) (values v v #f))]
           [else (values index max-index #f)]))
       (cond
         [(>= ai i) (if (<= ai m) cval (loop (cdr elts) i m f))]
         ;; in GIMPLE form: past the element searched for
         [else #f])])))

;; fold_nonarray_ctor_reference
(define (fold-nonarray-ctor-reference st type ctor offset size from)
  (let loop ([elts (pv->list (constructor-elts ctor))])
    (cond
      [(null? elts) (and type (build-zero-cst st type))]
      [else
       (define cfield (car (car elts)))
       (define cval (cdr (car elts)))
       (define byte-off (and cfield (cst-value (tree-attr cfield 'offset #f))))
       (define bit-off (and cfield (cst-value (tree-attr cfield 'bit-offset #f))))
       ;; a flexible array member: the size of its initializer
       (define fsize (or (and cfield (cst-value (tree-attr cfield 'size #f))) (type-size-bits st (tree-type cval))))
       (cond
         [(not (and byte-off bit-off)) #f]
         [else
          (define bitoffset (+ bit-off (* byte-off 8)))
          (define bitoffset-end (if fsize (+ bitoffset fsize) 0))
          (define access-end (if (positive? size) (+ offset size) bitoffset-end))
          (cond
            [(and (> access-end bitoffset) (or (not fsize) (< offset bitoffset-end)))
             (cond
               ;; beyond the end of the field, or spanning fields
               [(> access-end bitoffset-end) #f]
               [(< offset bitoffset) #f]
               [else (fold-ctor-reference st type cval (- offset bitoffset) size from)])]
            [else (loop (cdr elts))])])])))

;; ------------------------------------------------------------
;; fold_const_aggregate_ref_1
;; ------------------------------------------------------------

;; get_base_constructor: (values ctor bit-offset), ctor #f (unknown), 'zero
;; (error_mark_node: an empty constructor) or the constructor / constant
(define (get-base-constructor st base0 offset valueize)
  (define-values (base off)
    (cond
      [(eq? (tree-code base0) 'mem_ref)
       (define p (tree-operand base0 0))
       (define b (if (and valueize (ssa? p)) (valueize p) p))
       (values (and b (Tree? b) (eq? (tree-code b) 'addr_expr) (tree-operand b 0))
               (+ offset (* (mem-ref-offset base0) 8)))]
      [(and valueize (ssa? base0)) (values (valueize base0) offset)]
      [else (values base0 offset)]))
  (cond
    [(not (and base (Tree? base))) (values #f off)]
    [else
     (case (tree-code base)
       [(var_decl const_decl)
        (define init (ctor-for-folding st base))
        (cond
          [(eq? init 'error) (values #f off)]
          [(not init) (values 'zero off)]
          [else (values init off)])]
       [(view_convert_expr) (get-base-constructor st (tree-operand base 0) off valueize)]
       [(array_ref component_ref)
        (define-values (b o size max-size) (get-ref-base-and-extent st base))
        (if (or (= max-size -1) (not (= size max-size)))
            (values #f off)
            (get-base-constructor st b (+ off o) valueize))]
       [(constructor) (values base off)]
       [else (values (and (constant-class-p st base) base) off)])]))

;; array_ref_low_bound / array_ref_element_size (no operand 3)
(define (array-ref-low-bound st t)
  (or (tree-operand t 2)
      (let ([dom (type-attr st (tree-type (tree-operand t 0)) 'domain #f)]) (and dom (type-attr st dom 'min #f)))
      (build-int-cst st (tree-type (tree-operand t 1)) 0)))
(define (array-ref-element-size st t)
  (type-attr st (type-type st (tree-type (tree-operand t 0))) 'size-unit #f))

;; fold_read_from_constant_string: a byte of a STRING_CST indexed by a
;; constant
(define (fold-read-from-constant-string st t)
  (and (eq? (tree-code t) 'array_ref)
       (eq? (type-code st (tree-type t)) 'integer_type)
       (let ([s (tree-operand t 0)] [idx (tree-operand t 1)])
         (and (eq? (tree-code s) 'string_cst) (icst? idx)
              (let* ([low (array-ref-low-bound st t)]
                     [i (- (integer-cst-value idx) (if (icst? low) (integer-cst-value low) 0))]
                     [bs (string-cst-bytes s)])
                (and (>= i 0) (< i (bytes-length bs))
                     (eqv? (size-unit st (tree-type t)) 1)
                     (eqv? (size-unit st (type-type st (tree-type s))) 1)
                     (build-int-cst st (tree-type t) (bytes-ref bs i))))))))

;; fold_const_aggregate_ref_1 (T, VALUEIZE); VALUEIZE #f is NULL
(define (fold-const-aggregate-ref st t valueize)
  (cond
    [(tree-this-volatile t) #f]
    [(decl-p st t) (get-symbol-constant-value st t)]
    [(fold-read-from-constant-string st t)]
    [else
     (case (tree-code t)
       [(array_ref array_range_ref)
        (define r (fold-array-ref-variable-index st t valueize))
        (if (eq? r 'fall-through) (fold-ref-by-extent st t valueize) r)]
       [(component_ref bit_field_ref target_mem_ref mem_ref) (fold-ref-by-extent st t valueize)]
       ;; REALPART_EXPR / IMAGPART_EXPR of a COMPLEX_CST: not modelled
       [else #f])]))

;; the ARRAY_REF special case: an SSA index with a constant value
(define (fold-array-ref-variable-index st t valueize)
  (define idx0 (tree-operand t 1))
  (define idx (and valueize (ssa? idx0) (valueize idx0)))
  (define low (array-ref-low-bound st t))
  (define unit (array-ref-element-size st t))
  (cond
    [(and (icst? idx) (icst? low) (icst? unit) (>= (integer-cst-value unit) 0))
     (define off (* (ext (- (integer-cst-value idx) (integer-cst-value low)) (precision st (sizetype st)) 'signed)
                    (integer-cst-value unit) 8))
     (cond
       [(not (< (- (expt 2 63)) off (expt 2 63))) 'fall-through]
       [else
        (define-values (ctor off1) (get-base-constructor st (tree-operand t 0) off valueize))
        (cond
          [(eq? ctor 'zero) (build-zero-cst st (tree-type t))]
          ;; out of bound: undefined, not folded
          [(< off1 0) #f]
          [(not ctor) #f]
          [else (fold-ctor-reference st (tree-type t) ctor off1 (* (integer-cst-value unit) 8) (tree-operand t 0))])])]
    [else 'fall-through]))

(define (fold-ref-by-extent st t valueize)
  (define-values (base off size max-size) (get-ref-base-and-extent st t))
  (define-values (ctor off1) (get-base-constructor st base off valueize))
  (cond
    [(not ctor) #f]
    [(eq? ctor 'zero) (build-zero-cst st (tree-type t))]
    ;; the precise access is not known
    [(or (= max-size -1) (not (= max-size size))) #f]
    [(< off1 0) #f]
    [else (fold-ctor-reference st (tree-type t) ctor off1 size base)]))

;; fold_build2 (MEM_REF, TYPE, ARG0, ARG1), fold_binary_loc's MEM_REF case:
;; MEM[&MEM[p, C1], C2] -> MEM[p, C1 + C2], MEM[&a.b, C] -> MEM[&a,
;; offsetof (a, b) + C]; otherwise the MEM_REF as built
(define (fold-build-mem-ref st type arg0 arg1)
  (cond
    [(and (eq? (tree-code arg0) 'addr_expr) (eq? (tree-code (tree-operand arg0 0)) 'mem_ref))
     (define iref (tree-operand arg0 0))
     (fold-build-mem-ref st type (tree-operand iref 0)
                         (build-int-cst st (tree-type arg1) (+ (integer-cst-value arg1) (mem-ref-offset iref))))]
    [(and (eq? (tree-code arg0) 'addr_expr) (handled-component-p (tree-operand arg0 0))
          (let-values ([(base coff) (get-addr-base-and-unit-offset st (tree-operand arg0 0))]) (and base (cons base coff))))
     => (lambda (bc)
          (fold-build-mem-ref st type
                              (make-tree 'addr_expr #:type (tree-type arg0) #:ops (list (car bc)) #:attrs (list (cons 'constant #f)))
                              (build-int-cst st (tree-type arg1) (+ (integer-cst-value arg1) (cdr bc)))))]
    [else (build2 st 'mem_ref type arg0 arg1)]))

;; gimple_fold_stmt_to_constant_1's tcc_reference case for the right-hand
;; side RHS: VIEW_CONVERT_EXPR of a valueized SSA name through fold_unary
;; (a constant only; REALPART / IMAGPART / BIT_FIELD_REF of an SSA name
;; not modelled), MEM[ssa] with a valueized invariant address rebuilt by
;; fold_build2, then fold_const_aggregate_ref_1
(define (fold-const-aggregate-ref/valueized st rhs valueize)
  (define code (tree-code rhs))
  (define op0 (and (memq code '(view_convert_expr realpart_expr imagpart_expr bit_field_ref mem_ref)) (tree-operand rhs 0)))
  (cond
    [(and (memq code '(view_convert_expr realpart_expr imagpart_expr)) (ssa? op0))
     (define val (valueize op0))
     (and (eq? code 'view_convert_expr) val (Tree? val) (view-convert-constant st (tree-type rhs) val))]
    [(and (eq? code 'bit_field_ref) (ssa? op0)) #f]
    [(and (eq? code 'mem_ref) (ssa? op0))
     (define val (valueize op0))
     (fold-const-aggregate-ref
      st
      (if (and val (Tree? val) (eq? (tree-code val) 'addr_expr) (is-gimple-min-invariant st val))
          (fold-build-mem-ref st (tree-type rhs) val (tree-operand rhs 1))
          rhs)
      valueize)]
    [else (fold-const-aggregate-ref st rhs valueize)]))

;; maybe_fold_reference: VIEW_CONVERT_EXPR of a constant through
;; fold_unary (REALPART / IMAGPART / BIT_FIELD_REF of a constant: not
;; modelled), otherwise fold_const_aggregate_ref; the result only when it
;; is a gimple invariant
(define (maybe-fold-reference st e)
  (define code (tree-code e))
  (define r
    (cond
      [(and (memq code '(view_convert_expr realpart_expr imagpart_expr)) (constant-class-p st (tree-operand e 0)))
       (and (eq? code 'view_convert_expr) (view-convert-constant st (tree-type e) (tree-operand e 0)))]
      [(and (eq? code 'bit_field_ref) (constant-class-p st (tree-operand e 0))) #f]
      [else (fold-const-aggregate-ref st e #f)]))
  (and r (is-gimple-min-invariant st r) r))

;; fold_gimple_assign's GIMPLE_SINGLE_RHS case on RHS -> #f or a tree: a
;; reference through maybe_fold_reference, &MEM[p + 0] -> p (a NOP_EXPR to
;; the address's type unless useless), a register-typed DECL through
;; get_symbol_constant_value (C has no OBJ_TYPE_REF; vector CONSTRUCTORs
;; are not modelled)
(define (fold-gimple-assign-single st rhs)
  (cond
    [(tree-clobber-p rhs) #f]
    [(eq? (tree-code-class st (tree-code rhs)) 'tcc_reference) (maybe-fold-reference st rhs)]
    [(eq? (tree-code rhs) 'addr_expr)
     (define ref (tree-operand rhs 0))
     (and (eq? (tree-code ref) 'mem_ref) (icst? (tree-operand ref 1)) (integer-zerop (tree-operand ref 1))
          (let ([p (tree-operand ref 0)])
            (if (useless-type-conversion-p st (tree-type rhs) (tree-type p)) p (build1 st 'nop_expr (tree-type rhs) p))))]
    [(and (decl-p st rhs) (is-gimple-reg-type st (tree-type rhs))) (get-symbol-constant-value st rhs)]
    [else #f]))

;; match.pd "bool_var != 0 becomes bool_var" / "bool_var == 1 becomes
;; bool_var" (12.5:5788-5799, 15.2:8154-8165, the same): (ne @0
;; integer_zerop) / (eq @0 integer_onep) with @0 of a BOOLEAN_TYPE and
;; types_match (TYPE, TREE_TYPE (@0)) -> @0 (non_lvalue is a no-op on
;; GIMPLE).  A lone rule so that the gimplifier's fold_stmt (no SSA edges
;; followed) and gimple_simplify share it.  -> @0 or #f
(define (bool-compare-identity st type code a b)
  (and a b (Tree? b) (eq? (tree-code b) 'integer_cst)
       (or (and (eq? code 'ne_expr) (integer-zerop b))
           (and (eq? code 'eq_expr) (integer-onep b)))
       (boolean-type-p st (tree-type a))
       (types-compatible-p st type (tree-type a))
       a))
