#lang racket/base

;; ============================================================
;; compute_builtin_object_size (gcc/tree-object-size.cc), static sizes
;; ============================================================
;;
;; (compute-builtin-object-size st ptr ost) -> (values ok? size)
;;   SIZE is a sizetype value (0 .. 2^64-1); unknown is 2^64-1 for the
;;   maximum types (0, 1) and 0 for the minimum types (2, 3).
;; (addr-object-size* st ptr ost) -> (values ok? size wholesize)
;;
;; An ADDR_EXPR is measured by addr_object_size (the base decl, STRING_CST
;; or MEM_REF, narrowed to the innermost subobject for types 1 and 3).
;; An SSA pointer needs the object-size tables of a running objsz pass
;; (`current-objsz': init_object_sizes); outside the pass (computed[] is
;; NULL, optimize > 0) its size is unknown.  Inside the pass the use-def
;; chains are walked (collect_object_sizes_for: POINTER_PLUS_EXPR,
;; &MEM[p + c], COND_EXPR, copies and conversions, PHIs, pass-through and
;; allocation calls), dependency loops reexamined until no size changes
;; (with check_for_plus_in_loops for the minimum types), and the dump
;; gets "Computing ... object size for P:" and the "P: ... object size N"
;; lines of compute_builtin_object_size.
;;
;; 12.5 / 15.2 differences: size_for_offset's STRICT (15), the wholesize
;; of a MEM_REF base with a negative offset (get_wholesize_for_memref,
;; 15), POINTER_PLUS_EXPR with a variable offset (12: unknown; 15: the
;; wholesize for the maximum when the size is the wholesize), the &X->fld
;; test of a MEM_REF base (12: fld is not the last field; 15:
;; TYPE_INCLUDES_FLEXARRAY and array_ref_flexible_size_p).
;; Not ported (an error): dynamic sizes, a declaration of non-constant
;; size, decl_init_size of an initialized declaration with a flexible
;; array member, array_ref_flexible_size_p on a declared base.
;; ============================================================

(require racket/list
         "../../kernel/data/data.rkt"
         "../../kernel/ir/gimple/types.rkt"
         "state.rkt"
         "tree.rkt"
         "gimple.rkt"
         (only-in "gimple-fold.rkt" array-ref-low-bound array-ref-element-size))

(provide compute-builtin-object-size addr-object-size* size-unknown size-unknown? M64
         (struct-out objsz) make-objsz current-objsz)

(define M64 (sub1 (expt 2 64)))
(define offset-limit (quotient M64 2))         ; init_offset_limit
(define (u64 n) (bitwise-and n M64))
(define (ost-min? ost) (bitwise-bit-set? ost 1))
(define (ost-sub? ost) (bitwise-bit-set? ost 0))
(define (size-unknown ost) (if (ost-min? ost) 0 M64))
(define (size-initval ost) (if (ost-min? ost) M64 0))
(define (size-unknown? v ost) (eqv? v (size-unknown ost)))

(define (not-ported what) (error 'object-size "not ported: ~a" what))
(define (ssa-name? t) (and (Tree? t) (eq? (tree-code t) 'ssa_name)))
(define (ver t) (tree-attr t 'version))
;; an INTEGER_CST as a sizetype value, else #f
(define (icst-u t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst) (u64 (integer-cst-value t))))

;; ---- the pass context (init_object_sizes .. fini_object_sizes)
;;   def      : ssa-name -> defining statement, #f for a default definition
;;   call-size: st gcall ost -> sizetype value or #f (call_object_size
;;              for a call that does not pass an argument through)
;;   pass-through: st gcall -> the returned argument or #f
;;   print    : tree -> string (print_generic_expr); msg! : string -> void
;;   computed : vector of 4 mutable hasheqv (version -> #t)
;;   sizes    : vector of 4 mutable hasheqv (version -> (mcons size whole))
(struct objsz (def call-size pass-through print msg! computed sizes))
(define (make-objsz #:def def #:call-size call-size #:pass-through pass-through #:print print #:msg! msg!)
  (objsz def call-size pass-through print msg!
         (build-vector 4 (lambda (_) (make-hasheqv))) (build-vector 4 (lambda (_) (make-hasheqv)))))
(define current-objsz (make-parameter #f))

;; object_size_info
(struct osi (ost [pass #:mutable] visited reexamine [changed #:mutable] names
                 [depths #:mutable] [stack #:mutable]))

(define (computed? ctx ost v) (hash-ref (vector-ref (objsz-computed ctx) ost) v #f))
(define (computed-set! ctx ost v) (hash-set! (vector-ref (objsz-computed ctx) ost) v #t))
(define (os-cell ctx ost v)
  (hash-ref! (vector-ref (objsz-sizes ctx) ost) v (lambda () (mcons (size-initval ost) (size-initval ost)))))
(define (os-get ctx ost v) (mcar (os-cell ctx ost v)))
(define (os-whole ctx ost v) (mcdr (os-cell ctx ost v)))
(define (os-init! ctx ost v val whole) (define c (os-cell ctx ost v)) (set-mcar! c val) (set-mcdr! c whole))
;; object_sizes_set (static): the new MAX (MIN for the minimum types)
(define (os-set! ctx ost v val whole)
  (define c (os-cell ctx ost v))
  (define pick (if (ost-min? ost) min max))
  (define val1 (pick val (mcar c))) (define whole1 (pick whole (mcdr c)))
  (define changed (not (and (= val1 (mcar c)) (= whole1 (mcdr c)))))
  (set-mcar! c val1) (set-mcdr! c whole1)
  changed)

;; size_for_offset; OFF #f = not a constant (the result is not one either)
(define (size-for-offset sz off [whole #f] [strict #t])
  (cond
    [(not (and sz off)) #f]
    [else
     (define-values (sz1 off1)
       (if (and whole (not (= whole sz)))
           (let ([tmp (max whole sz)]) (values tmp (u64 (- (+ tmp off) sz))))
           (values sz off)))
     (cond
       [(zero? off1) sz1]
       [(> off1 offset-limit) (if strict 0 sz1)]
       [else (- (max sz1 off1) off1)])]))

;; compute_object_offset: the offset of EXPR within VAR, #f when unknown
;; or not constant
(define (compute-object-offset st expr var)
  (cond
    [(eq? expr var) 0]
    [else
     (define (base) (compute-object-offset st (tree-operand expr 0) var))
     (case (tree-code expr)
       [(component_ref)
        (define b (base))
        (define f (tree-operand expr 1))
        (define fo (icst-u (or (tree-operand expr 2) (tree-attr f 'offset #f))))
        (define bo (icst-u (tree-attr f 'bit-offset #f)))
        (and b fo bo (u64 (+ b fo (quotient bo 8))))]
       [(realpart_expr nop_expr convert_expr view_convert_expr non_lvalue_expr) (base)]
       [(imagpart_expr)
        (define b (base))
        (define u (icst-u (type-attr st (tree-type expr) 'size-unit #f)))
        (and b u (u64 (+ b u)))]
       [(array_ref)
        (define b (base))
        (define idx (tree-operand expr 1))
        (define low (array-ref-low-bound st expr))
        (define unit (icst-u (array-ref-element-size st expr)))
        (define t (and (eq? (tree-code idx) 'integer_cst) (eq? (tree-code low) 'integer_cst)
                       (- (integer-cst-value idx) (integer-cst-value low))))
        (and b t unit
             (if (negative? t) (u64 (- b (* unit (- t)))) (u64 (+ b (* unit t)))))]
       [(mem_ref) (icst-u (tree-operand expr 1))]
       [else #f])]))

(define (fields-of st ty) (for/list ([f (in-pvector (type-attr st ty 'fields (pvector-empty)))] #:when (eq? (tree-code f) 'field_decl)) f))
(define (last-field st ty) (let ([fs (fields-of st ty)]) (and (pair? fs) (last fs))))
(define (field-after? st rec f)
  (define fs (member f (fields-of st rec)))
  (and fs (pair? (cdr fs))))
(define (byte-position f)
  (define o (icst-u (tree-attr f 'offset #f))) (define b (icst-u (tree-attr f 'bit-offset #f)))
  (and o b (+ o (quotient b 8))))
(define (array-type-has-size? st ty) (and (type-attr st ty 'size #f) #t))
(define (array-domain-max st ty) (let ([d (type-attr st ty 'domain #f)]) (and d (type-attr st d 'max #f))))

;; decl_init_size: DECL_SIZE_UNIT, for a struct whose last field is a
;; flexible array member its size with the member (component_ref_size of
;; a declaration without an initializer: the tail padding of the struct)
(define (decl-init-size st decl min?)
  (define sz (tree-attr decl 'size-unit #f))
  (define size (icst-u sz))
  (when (and sz (not size)) (not-ported "object size of a declaration of non-constant size"))
  (define type (tree-type decl))
  (define lastf (and (eq? (type-code st type) 'record_type) (last-field st type)))
  (cond
    [(or (not lastf) (not (eq? (type-code st (tree-type lastf)) 'array_type)) (array-type-has-size? st (tree-type lastf))) size]
    [else
     (define tsize (icst-u (type-attr st type 'size-unit #f)))
     (define pos (byte-position lastf))
     (define compsize
       (cond
         [(not (eq? (tree-code decl) 'var_decl)) #f]
         [(tree-attr decl 'initial #f) (not-ported "decl_init_size of an initialized struct with a flexible array member")]
         [(tree-attr decl 'external #f) #f]
         [else (if (< pos tsize) (- tsize pos) 0)]))
     (cond
       [(not compsize) (if min? tsize #f)]
       [else (u64 (+ pos compsize))])]))

;; TYPE_INCLUDES_FLEXARRAY (c-decl.cc finish_struct): the last field is a
;; flexible array member or a struct / union including one; for a union
;; any field
(define (type-includes-flexarray? st ty)
  (define fs (fields-of st ty))
  (define union? (memq (type-code st ty) '(union_type qual_union_type)))
  (for/or ([f (in-list fs)] [i (in-naturals)])
    (define last? (or union? (= i (sub1 (length fs)))))
    (define ft (tree-type f))
    (and last?
         (case (type-code st ft)
           [(array_type) (not (and (array-type-has-size? st ft) (array-domain-max st ft)))]
           [(record_type union_type qual_union_type) (type-includes-flexarray? st ft)]
           [else #f]))))

;; array_ref_flexible_size_p (GCC 15, -fstrict-flex-arrays=0) for a
;; COMPONENT_REF V of array type below a MEM_REF of an SSA pointer
(define (component-array-flexible? st v)
  (define atype (tree-type (tree-operand v 1)))
  (let/ec return
    ;; the reference chain: a following field or an outer ARRAY_REF means
    ;; the array is not at the end of the object; a VIEW_CONVERT_EXPR ends it
    (let loop ([r v])
      (when (and (handled-component-p r) (not (eq? (tree-code r) 'view_convert_expr)))
        (case (tree-code r)
          [(component_ref)
           (when (and (eq? (type-code st (tree-type (tree-operand r 0))) 'record_type)
                      (field-after? st (tree-type (tree-operand r 0)) (tree-operand r 1)))
             (return #f))]
          [(array_ref) (return #f)]
          [else (void)])
        (loop (tree-operand r 0))))
    (when (or (not (array-type-has-size? st atype)) (not (array-domain-max st atype))) (return #t))
    (define base (let loop ([t v]) (if (handled-component-p t) (loop (tree-operand t 0)) t)))
    (when (and (eq? (tree-code base) 'mem_ref) (eq? (tree-code (tree-operand base 0)) 'addr_expr))
      (not-ported "array_ref_flexible_size_p on a declared object"))
    #t))

;; inner_at_offset (GCC 15)
(define (inner-at-offset? st container inner offset)
  (let/ec return
    (for ([t (in-list (fields-of st container))])
      (define bo (icst-u (tree-attr t 'bit-offset #f)))
      (unless (and bo (not (zero? (remainder bo 8))))
        (define bp (byte-position t))
        (when (or (not bp) (< offset bp)) (return #f))
        (define tt (tree-type t))
        (when (and (or (and (eq? (type-code st tt) 'array_type) (equal? (type-type st tt) inner)) (equal? tt inner))
                   (= bp offset))
          (return #t))
        (when (and (memq (type-code st tt) '(record_type union_type qual_union_type))
                   (inner-at-offset? st tt inner (u64 (- offset bp))))
          (return #t))))
    #f))

;; get_wholesize_for_memref (GCC 15)
(define (wholesize-for-memref st memref whole)
  (define base (tree-operand memref 0))
  (define offset (icst-u (tree-operand memref 1)))
  (define memref-type (tree-type memref))
  (define base-type (let ([t (tree-type base)]) (if (pointer-type-p st t) (type-type st t) t)))
  (cond
    [(or (not offset) (< offset offset-limit) (not (record-or-union-type-p st memref-type))) whole]
    [else
     (define neg (u64 (- offset)))
     (if (inner-at-offset? st memref-type base-type neg) (u64 (+ whole neg)) whole)]))

;; addr_object_size -> (values ok? size wholesize)
(define (addr-object-size st o ptr ost)
  (define unknown (size-unknown ost))
  (define v15? (>= (gcc-major-version st) 15))
  (define ref (tree-operand ptr 0))
  (define pt-var (let loop ([v ref]) (if (handled-component-p v) (loop (tree-operand v 0)) v)))
  (let/ec return
    (define (fail!) (return #f unknown unknown))
    (define-values (pt-var-size pt-var-whole)
      (case (tree-code pt-var)
        [(mem_ref)
         (define base (tree-operand pt-var 0))
         (define ctx (current-objsz))
         (define-values (sz whole)
           (cond
             [(or (not o) (ost-sub? ost) (not (ssa-name? base)))
              (define-values (_ok sz) (compute-builtin-object-size st base (bitwise-and ost (bitwise-not 1))))
              (values sz (if v15? (wholesize-for-memref st pt-var sz) sz))]
             [else
              (when (= (osi-pass o) 0) (collect! st o base))
              (if (computed? ctx ost (ver base))
                  (values (os-get ctx ost (ver base))
                          (let ([w (os-whole ctx ost (ver base))]) (if v15? (wholesize-for-memref st pt-var w) w)))
                  (values unknown unknown))]))
         (define sz1 (if (size-unknown? sz ost) sz (size-for-offset sz (icst-u (tree-operand pt-var 1)) whole)))
         (if (and sz1 (not (size-unknown? sz1 ost)) (< sz1 offset-limit))
             (values sz1 whole)
             (values #f #f))]
        [(string_cst)
         (define s (icst-u (type-attr st (tree-type pt-var) 'size-unit #f)))
         (values s s)]
        [else
         (cond
           [(decl-p st pt-var)
            (define s (decl-init-size st pt-var (ost-min? ost)))
            (unless s (fail!))
            (values s s)]
           [else (fail!)])]))
    (when (and pt-var-size (>= pt-var-size offset-limit)) (fail!))
    (define-values (bytes whole)
      (cond
        [(not (eq? pt-var ref))
         (define var
           (cond
             [(ost-sub? ost)
              (define v0
                (let loop ([v ref])
                  (if (or (eq? v pt-var)
                          (memq (tree-code v) '(bit_field_ref component_ref array_ref array_range_ref realpart_expr imagpart_expr)))
                      v
                      (loop (tree-operand v 0)))))
              (define v1 (if (and (not (eq? v0 pt-var)) (eq? (tree-code v0) 'array_ref)) (tree-operand v0 0) v0))
              (define vsz (icst-u (type-attr st (tree-type v1) 'size-unit #f)))
              (cond
                [(or (not vsz) (and pt-var-size (< pt-var-size vsz))) pt-var]
                [(and (not (eq? v1 pt-var)) (eq? (tree-code pt-var) 'mem_ref))
                 (if (eq? (flex-walk st v1 pt-var v15?) pt-var) pt-var v1)]
                [else v1])]
             [else pt-var]))
         (define var-size
           (cond
             [(not (eq? var pt-var))
              (or (icst-u (type-attr st (tree-type var) 'size-unit #f)) (fail!))]
             [(not pt-var-size) (fail!)]
             [else pt-var-size]))
         (define off (compute-object-offset st ref var))
         (define b
           (cond
             [off
              (define b0 (size-for-offset var-size off))
              (cond
                [(and (not (eq? var pt-var)) pt-var-size (eq? (tree-code pt-var) 'mem_ref))
                 (define off2 (compute-object-offset st ref pt-var))
                 (if off2 (min b0 (size-for-offset pt-var-size off2)) b0)]
                [else b0])]
             [else unknown]))
         (values b (if (ost-sub? ost) var-size pt-var-whole))]
        [(not pt-var-size) (fail!)]
        [else (values pt-var-size pt-var-whole)]))
    (if (and bytes (not (size-unknown? bytes ost)) whole)
        (values #t bytes whole)
        (fail!))))

;; the &X->fld walk of addr_object_size for a MEM_REF base: V when the
;; size of fld is used, PT-VAR when the whole object is
(define (flex-walk st var pt-var v15?)
  (define (union-ctx? r) (memq (type-code st (tree-type (tree-operand r 0))) '(union_type qual_union_type)))
  (define (skip-union-components v)
    (let loop ([v v]) (if (and (not (eq? v pt-var)) (eq? (tree-code v) 'component_ref) (union-ctx? v)) (loop (tree-operand v 0)) v)))
  (let loop ([v var])
    (cond
      [(or (not v) (eq? v pt-var)) v]
      [else
       (case (tree-code v)
         [(array_ref)
          (define at (tree-type (tree-operand v 0)))
          (if (and (type-attr st at 'size-unit #f) (array-domain-max st at))
              #f
              (loop (tree-operand v 0)))]
         [(realpart_expr imagpart_expr) #f]
         [(component_ref)
          (define vt (tree-type v))
          (cond
            [v15?
             (cond
               [(not (aggregate-type-p st vt)) #f]
               [(record-or-union-type-p st vt)
                (if (type-includes-flexarray? st vt) (loop (tree-operand v 0)) #f)]
               [else
                (define flex? (component-array-flexible? st v))
                (define v1 (skip-union-components v))
                (define v2
                  (if (and (eq? (tree-code v1) 'component_ref) (eq? (type-code st (tree-type (tree-operand v1 0))) 'record_type))
                      (if flex? (tree-operand v1 0) 'stop)
                      v1))
                (cond
                  [(eq? v2 'stop) #f]
                  [else (if (eq? (skip-union-components v2) pt-var) pt-var #f)])])]
            [(not (eq? (type-code st vt) 'array_type)) #f]
            [else
             (define v1 (skip-union-components v))
             (define v2
               (if (and (eq? (tree-code v1) 'component_ref) (eq? (type-code st (tree-type (tree-operand v1 0))) 'record_type))
                   (if (field-after? st (tree-type (tree-operand v1 0)) (tree-operand v1 1)) 'stop (tree-operand v1 0))
                   v1))
             (cond
               [(eq? v2 'stop) #f]
               [else (if (eq? (skip-union-components v2) pt-var) pt-var #f)])])]
         [else pt-var])])))

;; ---- the use-def walk (static sizes)

(define (expr-object-size! st o var value)
  (define ctx (current-objsz)) (define ost (osi-ost o))
  (define-values (bytes whole)
    (if (eq? (tree-code value) 'addr_expr)
        (let-values ([(_ok b w) (addr-object-size st o value ost)]) (values b w))
        (values (size-unknown ost) (size-unknown ost))))
  (os-set! ctx ost (ver var) bytes whole))

(define (unknown-object-size! o var)
  (define u (size-unknown (osi-ost o)))
  (os-set! (current-objsz) (osi-ost o) (ver var) u u))

(define (call-object-size! st o var g)
  (define ost (osi-ost o))
  (define b ((objsz-call-size (current-objsz)) st g ost))
  (define bytes (or b (size-unknown ost)))
  (os-set! (current-objsz) ost (ver var) bytes bytes))

(define (merge! st o dest orig)
  (define ctx (current-objsz)) (define ost (osi-ost o))
  (cond
    [(size-unknown? (os-get ctx ost (ver dest)) ost) #f]
    [else
     (when (= (osi-pass o) 0) (collect! st o orig))
     (when (os-set! ctx ost (ver dest) (os-get ctx ost (ver orig)) (os-whole ctx ost (ver orig)))
       (set-osi-changed! o #t))
     (hash-ref (osi-reexamine o) (ver orig) #f)]))

(define (plus-stmt! st o var g)
  (define ctx (current-objsz)) (define ost (osi-ost o))
  (define v15? (>= (gcc-major-version st) 15))
  (define-values (op0 op1)
    (if (eq? (gassign-code g) 'pointer_plus_expr)
        (values (gassign-rhs1 g) (gassign-rhs2 g))
        (let ([r (tree-operand (gassign-rhs1 g) 0)]) (values (tree-operand r 0) (tree-operand r 1)))))
  (cond
    [(size-unknown? (os-get ctx ost (ver var)) ost) #f]
    [else
     (define off (icst-u op1))
     (define reexamine #f)
     (define-values (bytes whole)
       (cond
         [(and (memq (tree-code op0) '(ssa_name addr_expr)) (or v15? off))
          (define-values (b w)
            (cond
              [(ssa-name? op0)
               (when (= (osi-pass o) 0) (collect! st o op0))
               (set! reexamine (hash-ref (osi-reexamine o) (ver op0) #f))
               (values (os-get ctx ost (ver op0)) (os-whole ctx ost (ver op0)))]
              [else (let-values ([(_ok b w) (addr-object-size st o op0 ost)]) (values b w))]))
          (define pos-offset (and off (<= off offset-limit)))
          (cond
            [(= b M64) (values b w)]                             ; size_unknown_p (bytes, 0)
            [(or (if v15? (not (= b w)) #f) pos-offset)
             (values (size-for-offset b off w (or (not v15?) pos-offset)) w)]
            [(ost-min? ost) (values (size-unknown ost) w)]
            [else (values w w)])]
         [else (values (size-unknown ost) (size-unknown ost))]))
     (define-values (bytes1 whole1)
       (if (and bytes whole) (values bytes whole) (values (size-unknown ost) (size-unknown ost))))
     (when (os-set! ctx ost (ver var) bytes1 whole1) (set-osi-changed! o #t))
     reexamine]))

(define (cond-expr! st o var g)
  (define ctx (current-objsz)) (define ost (osi-ost o))
  (cond
    [(size-unknown? (os-get ctx ost (ver var)) ost) #f]
    [else
     (define r1 (let ([t (gassign-rhs2 g)]) (if (ssa-name? t) (merge! st o var t) (begin (expr-object-size! st o var t) #f))))
     (cond
       [(size-unknown? (os-get ctx ost (ver var)) ost) r1]
       [else
        (define r2 (let ([t (gassign-rhs3 g)]) (if (ssa-name? t) (merge! st o var t) (begin (expr-object-size! st o var t) #f))))
        (or r1 r2)])]))

(define (collect! st o var)
  (define ctx (current-objsz)) (define ost (osi-ost o)) (define v (ver var))
  (unless (computed? ctx ost v)
    (let/ec return
      (hash-set! (osi-names o) v var)
      (when (= (osi-pass o) 0)
        (cond
          [(not (hash-ref (osi-visited o) v #f))
           (hash-set! (osi-visited o) v #t)
           (os-init! ctx ost v (size-initval ost) (size-initval ost))]
          [else
           (hash-set! (osi-reexamine o) v #t)
           (return (void))]))
      (define g ((objsz-def ctx) var))
      (define reexamine
        (cond
          [(not g) (unknown-object-size! o var) #f]
          [(gassign? g)
           (define code (gassign-code g)) (define rhs (gassign-rhs1 g))
           (cond
             [(or (eq? code 'pointer_plus_expr)
                  (and (eq? code 'addr_expr) (eq? (tree-code (tree-operand rhs 0)) 'mem_ref)))
              (plus-stmt! st o var g)]
             [(eq? code 'cond_expr) (cond-expr! st o var g)]
             [(or (eq? (gimple-rhs-class st code) 'single) (memq code '(nop_expr convert_expr non_lvalue_expr)))
              (cond
                [(and (ssa-name? rhs) (pointer-type-p st (tree-type rhs))) (merge! st o var rhs)]
                [else (expr-object-size! st o var rhs) #f])]
             [else (unknown-object-size! o var) #f])]
          [(gcall? g)
           (define arg ((objsz-pass-through ctx) st g))
           (cond
             [(and arg (ssa-name? arg) (pointer-type-p st (tree-type arg))) (merge! st o var arg)]
             [arg (expr-object-size! st o var arg) #f]
             [else (call-object-size! st o var g) #f])]
          [(gphi? g)
           (for/fold ([r #f]) ([a (in-pvector (gphi-args g))]
                               #:break (size-unknown? (os-get ctx ost v) ost))
             (define rhs (cdr a))
             (cond
               [(ssa-name? rhs) (or (merge! st o var rhs) r)]
               [(= (osi-pass o) 0) (expr-object-size! st o var rhs) r]
               [else r]))]
          [else (unknown-object-size! o var) #f]))
      (cond
        [(or (not reexamine) (size-unknown? (os-get ctx ost v) ost))
         (computed-set! ctx ost v)
         (hash-remove! (osi-reexamine o) v)]
        [else (hash-set! (osi-reexamine o) v #t)]))))

;; check_for_plus_in_loops_1
(define (check-plus-1 st o var depth)
  (define ctx (current-objsz)) (define ost (osi-ost o)) (define v (ver var))
  (define g ((objsz-def ctx) var))
  (define d (hash-ref (osi-depths o) v 0))
  (cond
    [(not (zero? d))
     (unless (= d depth)
       ;; a loop with a pointer addition: every name on the stack down to VAR
       (let loop ([sp (osi-stack o)])
         (when (pair? sp)
           (define x (car sp))
           (hash-remove! (osi-reexamine o) x)
           (computed-set! ctx ost x)
           (os-set! ctx ost x 0 (os-whole ctx ost x))
           (unless (= x v) (loop (cdr sp))))))]
    [(not (hash-ref (osi-reexamine o) v #f)) (void)]
    [else
     (hash-set! (osi-depths o) v depth)
     (set-osi-stack! o (cons v (osi-stack o)))
     (cond
       [(gassign? g)
        (define code (gassign-code g)) (define rhs (gassign-rhs1 g))
        (cond
          [(and (or (eq? (gimple-rhs-class st code) 'single) (memq code '(nop_expr convert_expr non_lvalue_expr))) (ssa-name? rhs))
           (check-plus-1 st o rhs depth)]
          [(eq? code 'pointer_plus_expr)
           (define cst (gassign-rhs2 g))
           (unless (icst-u cst) (not-ported "check_for_plus_in_loops on a variable offset"))
           (check-plus-1 st o rhs (+ depth (if (integer-zerop cst) 0 1)))]
          [else (not-ported "check_for_plus_in_loops on this assignment")])]
       [(gcall? g)
        (define arg ((objsz-pass-through ctx) st g))
        (when arg
          (if (ssa-name? arg) (check-plus-1 st o arg depth) (not-ported "check_for_plus_in_loops on a constant pass-through")))]
       [(gphi? g)
        (for ([a (in-pvector (gphi-args g))] #:when (ssa-name? (cdr a)))
          (check-plus-1 st o (cdr a) depth))]
       [else (not-ported "check_for_plus_in_loops on this definition")])
     (hash-set! (osi-depths o) v 0)
     (set-osi-stack! o (cdr (osi-stack o)))]))

(define (check-plus st o var)
  (define g ((objsz-def (current-objsz)) var))
  (when (and (gassign? g) (eq? (gassign-code g) 'pointer_plus_expr))
    (define basevar (gassign-rhs1 g))
    (define cst (icst-u (gassign-rhs2 g)))
    (unless cst (not-ported "check_for_plus_in_loops on a variable offset"))
    (unless (or (zero? cst) (> cst offset-limit))
      (hash-set! (osi-depths o) (ver basevar) 1)
      (set-osi-stack! o (cons (ver basevar) (osi-stack o)))
      (check-plus-1 st o var 2)
      (hash-set! (osi-depths o) (ver basevar) 0)
      (set-osi-stack! o (cdr (osi-stack o))))))

;; compute_builtin_object_size -> (values ok? size)
(define (compute-builtin-object-size st ptr ost)
  (define unknown (size-unknown ost))
  (define ctx (current-objsz))
  (when (bitwise-bit-set? ost 2) (not-ported "dynamic object sizes"))
  (cond
    [(eq? (tree-code ptr) 'addr_expr)
     (define-values (ok b _w) (addr-object-size st #f ptr ost))
     (values ok b)]
    [(not (and (ssa-name? ptr) (pointer-type-p st (tree-type ptr)))) (values #f unknown)]
    [(not ctx) (values #f unknown)]
    [else
     (define v (ver ptr))
     (unless (computed? ctx ost v)
       (define (kind) (format "~a ~aobject size" (if (ost-min? ost) "minimum" "maximum") (if (ost-sub? ost) "sub" "")))
       ((objsz-msg! ctx) (format "Computing ~a for ~a:" (kind) ((objsz-print ctx) ptr)))
       (define o (osi ost 0 (make-hasheqv) (make-hasheqv) #f (make-hasheqv) #f '()))
       (collect! st o ptr)
       (unless (zero? (hash-count (osi-reexamine o)))
         (define (reexamine-list) (sort (hash-keys (osi-reexamine o)) <))
         (when (ost-min? ost)
           (set-osi-depths! o (make-hasheqv)) (set-osi-stack! o '()) (set-osi-pass! o 1)
           (for ([i (in-list (reexamine-list))] #:when (hash-ref (osi-reexamine o) i #f))
             (check-plus st o (hash-ref (osi-names o) i))))
         (let loop ()
           (set-osi-pass! o 2) (set-osi-changed! o #f)
           (for ([i (in-list (reexamine-list))] #:when (hash-ref (osi-reexamine o) i #f))
             (collect! st o (hash-ref (osi-names o) i)))
           (when (osi-changed o) (loop))))
       (for ([i (in-list (hash-keys (osi-reexamine o)))]) (computed-set! ctx ost i))
       (for ([i (in-list (sort (hash-keys (osi-visited o)) <))]
             #:unless (size-unknown? (os-get ctx ost i) ost))
         ((objsz-msg! ctx) (format "~a: ~a ~a" ((objsz-print ctx) (hash-ref (osi-names o) i)) (kind) (os-get ctx ost i)))))
     (define s (os-get ctx ost v))
     (values (not (size-unknown? s ost)) s)]))

(define (addr-object-size* st ptr ost) (addr-object-size st #f ptr ost))
