#lang racket/base

;; ============================================================
;; opt: pass_waccess's late instance (gimple-ssa-warn-access.cc, dump
;; "waccess3") as far as its dump shows: the pointer_query counters
;; ============================================================
;;
;; The warnings are not ported.  What the dump prints is the
;; pointer_query of the pass instance (pointer-query.cc): a two-level
;; cache of access_refs per SSA name and object-size type, flushed after
;; every function, and counters that accumulate over the functions
;; (hits, misses, failures, max_depth).  The queries are the
;; compute_objsize calls of the late checks (12.5 and 15.2 make them in
;; the same order):
;;   check_builtin: check_read_access (ostype 1, 0 for memchr / memcmp),
;;     check_memop_access (source, then destination, ostype 0),
;;     check_strcat / check_stxcpy / check_stxncpy (source, then
;;     destination), check_strncat (destination), check_strncmp (both,
;;     unless both lengths are constant or the bound may be 0);
;;   maybe_check_dealloc_call: the pointer free / realloc release
;;     (ostype 0).
;; check_pointer_uses, check_call_access, check_stmt and
;; check_nonstring_args make no query on the cases the port handles.
;;
;; The cache is GCC's, quirks included: put_ref stores a new entry at
;; access_refs[indices[idx]] after setting indices[idx] to the old length
;; plus one (so the vector grows by two), handle_ssa_name's lookup reads
;; that slot (a repeated query of a name is a hit), the dump counts an
;; index entry as used when nonzero.
;;
;; compute_objsize_r / handle_ssa_name / access_ref::get_ref and
;; merge_ref / handle_min_max_size follow pointer-query.cc (12.5 and
;; 15.2 differ only in ASSERT_EXPR, absent here, and ref_nullptr_p).
;; The access_ref keeps what decides the counters: whether an entry is
;; cached (a referenced object and a nonnegative minimum size), the
;; sizes and base0 that steer the PHI merge.  Approximations, which only
;; change sizes and offsets: offsets other than constants are the
;; maximum range (GCC asks the ranger); an allocation size that is not a
;; constant is [0, max]; component_ref_size's special members and
;; decl_init_size's flexible array members are not modelled;
;; unterminated_array / check_nul_terminated_array are taken to accept
;; the argument; the strncmp bound's lower limit is its constant value,
;; else 0.
;;
;; Not ported (an error): realloc (check_pointer_uses' pointers_related_p
;; queries), the atomic builtins (check_atomic_builtin), and the
;; attributes the import has without their arguments: "access" on a
;; function type (check_call_access, gimple_parm_array_size), "*dealloc"
;; (fndecl_dealloc_argno), "alloc_size" on a callee that is not a known
;; allocation builtin.
;; ============================================================

(require "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "ssa-ops.rkt"
         "mfn.rkt"
         "fnspec.rkt")

(provide waccess-pointer-query)

(define MAXOBJ (sub1 (expt 2 63)))                 ; max_object_size (): PTRDIFF_MAX
(define param-min-pagesize 4096)
(define param-ssa-name-def-chain-limit 512)

;; ---------------- access_ref
(struct aref (ref deref base0 parmarray s0 s1 o0 o1 trail1special nullptr) #:mutable)
(define (make-aref) (aref #f 0 #t #f -1 -1 0 0 #t #f))
(define (aref-copy a) (struct-copy aref a))
(define (aref-assign! a b)
  (set-aref-ref! a (aref-ref b)) (set-aref-deref! a (aref-deref b)) (set-aref-base0! a (aref-base0 b))
  (set-aref-parmarray! a (aref-parmarray b)) (set-aref-s0! a (aref-s0 b)) (set-aref-s1! a (aref-s1 b))
  (set-aref-o0! a (aref-o0 b)) (set-aref-o1! a (aref-o1 b))
  (set-aref-trail1special! a (aref-trail1special b)) (set-aref-nullptr! a (aref-nullptr b)))
(define (set-max-size-range! a) (set-aref-s0! a 0) (set-aref-s1! a MAXOBJ))
(define (clamp x) (max (- (- MAXOBJ) 1) (min MAXOBJ x)))
(define (add-offset! a lo hi)
  (define n0 (clamp (+ (aref-o0 a) lo))) (define n1 (clamp (+ (aref-o1 a) hi)))
  (set-aref-o0! a (min n0 n1)) (set-aref-o1! a (max n0 n1)))
(define (add-max-offset! a) (add-offset! a (- (- MAXOBJ) 1) MAXOBJ))
;; access_ref::size_remaining (the upper bound)
(define (size-remaining a)
  (define s0 (aref-s0 a)) (define s1 (aref-s1 a)) (define o0 (aref-o0 a)) (define o1 (aref-o1 a))
  (cond
    [(< s0 0) MAXOBJ]
    [(and (aref-base0 a) (< o0 0) (< o1 0)) 0]
    [(<= s1 o0) 0]
    [else (- s1 (if (< o0 0) 0 o0))]))

;; ---------------- the pass instance's pointer_query
(struct pq (indices ilen refs rlen hits misses failures depth max-depth) #:mutable)
(define (pq-index p i) (hash-ref (pq-indices p) i 0))
(define (cache-idx v ostype) (bitwise-ior (arithmetic-shift v 1) (bitwise-and ostype 1)))
;; const get_ref (ptr, ostype)
(define (pq-lookup p ptr ostype)
  (define idx (cache-idx (ssa-name-version ptr) ostype))
  (cond
    [(<= (pq-ilen p) idx) (set-pq-misses! p (add1 (pq-misses p))) #f]
    [else
     (define ci (pq-index p idx))
     (define r (and (< ci (pq-rlen p)) (hash-ref (pq-refs p) ci #f)))
     (cond
       [(and r (aref-ref r)) (set-pq-hits! p (add1 (pq-hits p))) r]
       [else (set-pq-misses! p (add1 (pq-misses p))) #f])]))
;; put_ref
(define (pq-put! p ptr a ostype)
  (when (and (aref-ref a) (>= (aref-s0 a) 0))
    (define idx (cache-idx (ssa-name-version ptr) ostype))
    (when (<= (pq-ilen p) idx) (set-pq-ilen! p (add1 idx)))
    (when (zero? (pq-index p idx)) (hash-set! (pq-indices p) idx (add1 (pq-rlen p))))
    (define ci (pq-index p idx))
    (when (<= (pq-rlen p) ci) (set-pq-rlen! p (add1 ci)))
    (define old (hash-ref (pq-refs p) ci #f))
    (unless (and old (aref-ref old)) (hash-set! (pq-refs p) ci (aref-copy a)))))
(define (pq-dump p)
  (define nused (for/sum ([i (in-range (pq-ilen p))]) (if (zero? (pq-index p i)) 0 1)))
  (define nrefs (for/sum ([i (in-range (pq-ilen p))] #:unless (zero? (pq-index p i)))
                  (let ([r (hash-ref (pq-refs p) (pq-index p i) #f)]) (if (and r (aref-ref r)) 1 0))))
  (list "pointer_query counters:"
        (format "  index cache size:   ~a" (pq-ilen p))
        (format "  index entries:      ~a" nused)
        (format "  access cache size:  ~a" (pq-rlen p))
        (format "  access entries:     ~a" nrefs)
        (format "  hits:               ~a" (pq-hits p))
        (format "  misses:             ~a" (pq-misses p))
        (format "  failures:           ~a" (pq-failures p))
        (format "  max_depth:          ~a" (pq-max-depth p))))

;; ssa_name_limit_t
(struct snlim (left visited) #:mutable)
(define (snlim-next! s) (and (positive? (snlim-left s)) (begin (set-snlim-left! s (sub1 (snlim-left s))) #t)))
(define (snlim-visit-phi! s name)
  (define v (ssa-name-version name))
  (and (not (hash-ref (snlim-visited s) v #f)) (begin (hash-set! (snlim-visited s) v #t) #t)))
(define (snlim-leave-phi! s name) (hash-remove! (snlim-visited s) (ssa-name-version name)))

(define (not-ported what) (error 'waccess (format "pointer_query: ~a is not ported" what)))

;; ---------------- compute_objsize
(define (make-query st fndecl m p)
  (define (ty t) (and (Tree? t) (tree-type t)))
  (define (ptr-type? t) (and t (pointer-type-p st t)))
  (define (int-cst t) (and (Tree? t) (eq? (tree-code t) 'integer_cst) (integer-cst-value t)))
  (define (size-of-type t) (and t (int-cst (type-attr st t 'size-unit #f))))
  (define (type-attrs t) (let ([a (and t (type-attr st t 'attributes #f))]) (if (list? a) a '())))
  (define (decl-attrs d) (let ([a (tree-attr d 'attributes #f)]) (if (list? a) a '())))
  ;; STRIP_NOPS for the pointer operands seen here
  (define (strip-nops t)
    (let loop ([t t])
      (if (and (Tree? t) (memq (tree-code t) '(nop_expr convert_expr non_lvalue_expr))
               (ptr-type? (ty t)) (ptr-type? (ty (tree-operand t 0))))
          (loop (tree-operand t 0))
          t)))
  ;; get_offset_range with constants only
  (define (offset-range off) (let ([c (int-cst off)]) (if c (values c c) (values #f #f))))

  (define (handle-decl decl addr a)
    (set-aref-ref! a decl) (set-aref-o0! a 0) (set-aref-o1! a 0)
    (cond
      [(and (not addr) (ptr-type? (ty decl))) (set-max-size-range! a) (set-aref-base0! a #f) #t]
      [else
       (set-aref-base0! a #t)
       (define size (int-cst (tree-attr decl 'size-unit #f)))
       (if size (begin (set-aref-s0! a size) (set-aref-s1! a size)) (set-max-size-range! a))
       #t]))

  (define (handle-array-ref t addr ostype a sn)
    (define op (tree-operand t 0))
    (define reftype (ty op))
    (cond
      [(and (not addr) reftype (ptr-type? (type-type st reftype))) #f]
      [(not (compute-r op addr ostype a sn)) #f]
      [else
       (define-values (lo hi) (offset-range (tree-operand t 1)))
       (define eltype (ty t))
       (define sz (size-of-type eltype))
       (cond
         [(not sz) (add-max-offset! a) #t]
         [else
          (define olo (if lo (* lo sz) (* (- (- MAXOBJ) 1) sz)))
          (define ohi (if hi (* hi sz) (* MAXOBJ sz)))
          (when (and (not (zero? ostype)) eltype (eq? (type-code st eltype) 'array_type))
            (define r0 (+ (aref-o0 a) olo sz)) (define r1 (+ (aref-o1 a) ohi sz))
            (define-values (a0 a1) (if (< r1 r0) (values r1 r0) (values r0 r1)))
            (when (and (>= a0 0) (<= a0 (aref-s0 a))) (set-aref-s0! a a0))
            (when (and (>= a1 0) (<= a1 (aref-s1 a))) (set-aref-s1! a a1)))
          (add-offset! a olo ohi)
          #t])]))

  (define (handle-component-ref t addr ostype a sn)
    (define base (tree-operand t 0))
    (define field (tree-operand t 1))
    (define b (aref-copy a))
    (cond
      [(not (compute-r base addr 0 b sn)) #f]
      [else
       (let ([off (int-cst (tree-attr field 'byte-offset #f))])
         (if off (add-offset! b off off) (add-max-offset! b)))
       (unless (aref-ref b) (set-aref-ref! b base))
       (define ost (if (eq? (type-code st (ty base)) 'union_type) 0 ostype))
       (cond
         [(zero? ost) (aref-assign! a b) #t]
         [else
          (set-aref-ref! a field)
          (cond
            [(and (not addr) (ptr-type? (ty field))) (set-max-size-range! a) #t]
            [else
             ;; set_component_ref_size: the member's size, or [0, max]
             (define fs (size-of-type (ty field)))
             (if fs (begin (set-aref-s0! a fs) (set-aref-s1! a fs)) (begin (set-aref-s0! a 0) (set-aref-s1! a MAXOBJ)))
             (when (< (size-remaining b) (size-remaining a)) (aref-assign! a b))
             #t])])]))

  (define (handle-mem-ref t ostype a sn)
    (cond
      [(not (compute-r (tree-operand t 0) #f ostype a sn)) #f]
      [else
       (set-aref-deref! a (add1 (aref-deref a)))
       (define-values (lo hi) (offset-range (tree-operand t 1)))
       (if lo (add-offset! a lo hi) (add-max-offset! a))
       #t]))

  ;; gimple_call_alloc_size: the size argument(s) of a known allocation
  ;; builtin (alloc_size positions; ALLOCA_WITH_ALIGN without one)
  (define (call-alloc-size g)
    (define d (call-fndecl g))
    (define code (builtin-code d))
    (define has-attr (and d (member "alloc_size" (type-attrs (ty d)))))
    (define positions
      (cond
        [(member code '("BUILT_IN_MALLOC" "BUILT_IN_ALLOCA" "BUILT_IN_ALLOCA_WITH_ALIGN_AND_MAX")) (and has-attr '(0))]
        [(equal? code "BUILT_IN_ALLOCA_WITH_ALIGN") '(0)]
        [(equal? code "BUILT_IN_CALLOC") (and has-attr '(0 1))]
        [(member code '("BUILT_IN_REALLOC" "BUILT_IN_ALIGNED_ALLOC" "BUILT_IN_GOMP_ALLOC")) (and has-attr '(1))]
        [has-attr (not-ported "alloc_size of a function that is not an allocation builtin")]
        [else #f]))
    (define args (gcall-args g))
    (and positions
         (for/and ([i (in-list positions)]) (< i (pvector-length args)))
         (let ([vals (for/list ([i (in-list positions)]) (int-cst (pvector-ref args i)))])
           (if (andmap values vals)
               (let ([n (apply * vals)]) (cons n n))
               (cons 0 MAXOBJ)))))

  ;; gimple_call_return_array: the argument the call returns
  (define (call-return-array g sn)
    (define spec (call-fnspec st g))
    (define args (gcall-args g))
    (define code (builtin-code (call-fndecl g)))
    (cond
      [(and (fnspec-known? spec) (fnspec-returns-arg spec)) => (lambda (n) (pvector-ref args n))]
      [(zero? (pvector-length args)) #f]
      [(not code) #f]
      [(member code '("BUILT_IN_MEMCPY" "BUILT_IN_MEMCPY_CHK" "BUILT_IN_MEMMOVE" "BUILT_IN_MEMMOVE_CHK" "BUILT_IN_MEMSET"
                      "BUILT_IN_STRCAT" "BUILT_IN_STRCAT_CHK" "BUILT_IN_STRCPY" "BUILT_IN_STRCPY_CHK" "BUILT_IN_STRNCAT"
                      "BUILT_IN_STRNCAT_CHK" "BUILT_IN_STRNCPY" "BUILT_IN_STRNCPY_CHK"
                      "BUILT_IN_MEMCHR" "BUILT_IN_STRCHR" "BUILT_IN_STRRCHR" "BUILT_IN_STRSTR"))
       (pvector-ref args 0)]
      [(member code '("BUILT_IN_MEMPCPY" "BUILT_IN_MEMPCPY_CHK" "BUILT_IN_STPNCPY" "BUILT_IN_STPNCPY_CHK"))
       ;; the source object bounds the offset unless it is a constant
       (unless (int-cst (pvector-ref args 2)) (compute-r (pvector-ref args 1) #f 1 (make-aref) sn))
       (pvector-ref args 0)]
      [(member code '("BUILT_IN_STPCPY" "BUILT_IN_STPCPY_CHK"))
       (compute-r (pvector-ref args 1) #f 1 (make-aref) sn)
       (pvector-ref args 0)]
      [else #f]))

  (define (handle-ssa-name ptr addr ostype a sn)
    (let/ec k
      (unless (snlim-next! sn) (k #f))
      (set-pq-depth! p (add1 (pq-depth p)))
      (when (> (pq-depth p) (pq-max-depth p)) (set-pq-max-depth! p (pq-depth p)))
      (let ([c (pq-lookup p ptr ostype)])
        (when c
          (define d (aref-deref a))
          (aref-assign! a c)
          (set-aref-deref! a (+ (aref-deref a) d))
          (k #t)))
      (define g (mfn-def-stmt m ptr))
      (cond
        [(gcall? g)
         (cond
           [(call-alloc-size g)
            => (lambda (r) (set-aref-ref! a ptr) (set-aref-s0! a (min (car r) MAXOBJ)) (set-aref-s1! a (min (cdr r) MAXOBJ)))]
           [(call-return-array g sn)
            => (lambda (ret) (unless (compute-r ret addr ostype a sn) (k #f)))]
           [else (set-max-size-range! a) (set-aref-base0! a #f) (set-aref-ref! a ptr)])
         (pq-put! p ptr a ostype)
         #t]
        [(not g)
         ;; a default definition: gimple_parm_array_size reads the
         ;; function type's "access" specification
         (when (member "access" (type-attrs (ty fndecl))) (not-ported "attribute access on the function's type"))
         (set-max-size-range! a) (set-aref-base0! a #f) (set-aref-ref! a ptr)
         (pq-put! p ptr a ostype)
         #t]
        [(gphi? g)
         (set-aref-ref! a ptr)
         (define phi-ref (aref-copy a))
         (unless (aref-get-ref a phi-ref ostype sn) (k #f))
         (aref-assign! a phi-ref)
         (pq-put! p ptr a ostype)
         #t]
        [(not (gassign? g)) (set-aref-base0! a #f) (set-max-size-range! a) (set-aref-ref! a ptr) #t]
        [else
         (define code (gassign-code g))
         (define rhs (gassign-rhs1 g))
         (cond
           [(memq code '(min_expr max_expr))
            (unless (handle-min-max ptr g ostype a sn) (k #f))
            (pq-put! p ptr a ostype)
            #t]
           [(and (eq? code 'pointer_plus_expr) (ptr-type? (ty rhs)))
            (unless (compute-r rhs addr ostype a sn) (k #f))
            (define-values (lo hi) (offset-range (gassign-rhs2 g)))
            (if lo (add-offset! a lo hi) (add-max-offset! a))
            (pq-put! p ptr a ostype)
            #t]
           [(memq code '(addr_expr ssa_name))
            (unless (compute-r rhs addr ostype a sn) (k #f))
            (pq-put! p ptr a ostype)
            #t]
           [else (set-aref-ref! a rhs) (set-aref-base0! a #f) (set-max-size-range! a) #t])])))

  (define (handle-min-max ptr g ostype a sn)
    (define code (gassign-code g))
    (define (side t)
      (define r (aref-copy a))
      (unless (compute-r t #f ostype r sn)
        (set-aref-base0! r #f) (set-aref-o0! r 0) (set-aref-o1! r 0) (add-max-offset! r) (set-max-size-range! r))
      r)
    (define r0 (side (gassign-rhs1 g)))
    (define r1 (side (gassign-rhs2 g)))
    (cond
      [(and (not (aref-ref r0)) (not (aref-ref r1))) #f]
      [(and (aref-ref r0) (aref-base0 r0) (aref-ref r1) (aref-base0 r1))
       (define-values (ri rj) (if (eq? code 'max_expr) (values r1 r0) (values r0 r1)))
       (aref-assign! a (if (< (size-remaining ri) (size-remaining rj)) rj ri))
       (unless (eq? (aref-ref ri) (aref-ref rj)) (set-aref-ref! a ptr))
       #t]
      [else
       (aref-assign! a (if (and (aref-ref r0) (aref-base0 r0)) r0 r1))
       (set-aref-ref! a ptr)
       #t]))

  ;; access_ref::merge_ref (no ALL_REFS)
  (define (merge-ref! this arg ostype skip-null sn)
    (define r (make-aref))
    (cond
      [(or (not (compute-r arg #f ostype r sn)) (< (aref-s0 r) 0))
       (set-aref-base0! this #f) (set-aref-o0! this 0) (set-aref-o1! this 0)
       (add-max-offset! this) (set-max-size-range! this)]
      [else
       (when (ssa-name? arg) (pq-put! p arg r ostype))
       (set-aref-deref! r (+ (aref-deref r) (aref-deref this)))
       (define merged-parmarray (aref-parmarray r))
       (define nullp (and skip-null (integer-zerop arg)))
       (define minsize (aref-s0 this))
       (cond
         [(< (aref-s0 this) 0)
          (unless nullp (aref-assign! this r))
          (when (or (not (= (aref-s0 r) 0)) (not (= (aref-s1 r) MAXOBJ)))
            (set-aref-s0! this (aref-s0 r)))]
         [nullp (void)]
         [else
          (define known (or (not (= (aref-s0 this) 0)) (not (= (aref-s1 this) MAXOBJ))))
          (define ms (if (and known (< (aref-s0 r) minsize)) (aref-s0 r) minsize))
          (define-values (oa ob)
            (if (< (aref-s1 this) (aref-s1 r))
                (let ([x (aref-o0 this)] [y (aref-o1 this)]) (aref-assign! this r) (values x y))
                (values (aref-o0 r) (aref-o1 r))))
          (when (< oa (aref-o0 this)) (set-aref-o0! this oa))
          (when (< (aref-o1 this) ob) (set-aref-o1! this ob))
          (unless (aref-base0 r) (set-aref-base0! this #f))
          (set-aref-s0! this ms)
          (set-aref-parmarray! this merged-parmarray)])]))

  ;; access_ref::get_ref for a PHI (THIS refers to the PHI result; PREF
  ;; receives the merged result, keeping its ref): the merged ref or #f
  (define (aref-get-ref this pref ostype sn)
    (define name (aref-ref this))
    (define g (mfn-def-stmt m name))
    (let/ec k
      (unless (snlim-visit-phi! sn name) (k #f))
      (define phi-ref (aref-copy pref))
      (define args (gphi-args g))
      (define n (pvector-length args))
      (for ([pr (in-pvector args)] [i (in-naturals)])
        #:break (and (> i 0)
                     (not (aref-base0 phi-ref)) (= (aref-s0 phi-ref) 0) (>= (aref-s1 phi-ref) MAXOBJ))
        (merge-ref! phi-ref (cdr pr) ostype (or (> i 0) (< (add1 i) n)) sn))
      (when (< (aref-s0 phi-ref) 0) (snlim-leave-phi! sn name) (k #f))
      (define keep (aref-ref pref))
      (aref-assign! pref phi-ref)
      (set-aref-ref! pref keep)
      (snlim-leave-phi! sn name)
      (aref-ref phi-ref)))

  ;; compute_objsize_r
  (define (compute-r ptr0 addr ostype a sn)
    (define ptr (strip-nops ptr0))
    (cond
      [(and (Tree? ptr) (decl-p st ptr)) (handle-decl ptr addr a)]
      [(ssa-name? ptr) (handle-ssa-name ptr addr ostype a sn)]
      [else
       (case (tree-code ptr)
         [(addr_expr)
          (and (compute-r (tree-operand ptr 0) #t ostype a sn)
               (begin (set-aref-deref! a (sub1 (aref-deref a))) #t))]
         [(bit_field_ref) (compute-r (tree-operand ptr 0) addr ostype a sn)]
         [(array_ref) (handle-array-ref ptr addr ostype a sn)]
         [(component_ref) (handle-component-ref ptr addr ostype a sn)]
         [(mem_ref) (handle-mem-ref ptr ostype a sn)]
         [(target_mem_ref)
          (and (compute-r (tree-operand ptr 0) addr ostype a sn)
               (begin (set-aref-ref! a ptr) (add-max-offset! a) #t))]
         [(integer_cst)
          (define v (integer-cst-value ptr))
          (cond
            [(or (zero? v) (>= v param-min-pagesize)) (set-max-size-range! a)]
            [else (set-aref-s0! a 0) (set-aref-s1! a 0) (when (ptr-type? (ty ptr)) (set-aref-nullptr! a #t))])
          (set-aref-ref! a ptr)
          #t]
         [(string_cst)
          (define len (bytes-length (string-cst-bytes ptr)))
          (set-aref-s0! a len) (set-aref-s1! a len) (set-aref-ref! a ptr)
          #t]
         [(pointer_plus_expr)
          (and (compute-r (tree-operand ptr 0) addr ostype a sn)
               (= (aref-deref a) -1)
               (let-values ([(lo hi) (offset-range (tree-operand ptr 1))])
                 (if lo (add-offset! a lo hi) (add-max-offset! a))
                 #t))]
         [(view_convert_expr) (compute-r (tree-operand ptr 0) addr ostype a sn)]
         [else (set-aref-ref! a ptr) (set-aref-base0! a #f) (set-max-size-range! a) #t])]))

  ;; compute_objsize (ptr, stmt, ostype, pref, &m_ptr_qry)
  (lambda (ptr ostype)
    (set-pq-depth! p 0)
    (compute-r ptr #f ostype (make-aref) (snlim param-ssa-name-def-chain-limit (make-hasheqv)))))

;; c_strlen of a constant string argument (an ADDR_EXPR of a STRING_CST)
(define (constant-string? t)
  (and (Tree? t) (eq? (tree-code t) 'addr_expr) (eq? (tree-code (tree-operand t 0)) 'string_cst)))

;; ---------------- the pass: (values dump-lines st)
(define (waccess-pointer-query st fndecl cfg)
  (define major (gcc-major-version st))
  (define c (hash-ref (GS-globals st) 'waccess3-counters (vector 0 0 0 0)))
  (define p (pq (make-hasheqv) 0 (make-hasheqv) 0 (vector-ref c 0) (vector-ref c 1) (vector-ref c 2) 0 (vector-ref c 3)))
  (define m (gcfg->mfn cfg))
  (define q (make-query st fndecl m p))
  (define (int-cst t) (and (Tree? t) (eq? (tree-code t) 'integer_cst) (integer-cst-value t)))
  (define (check-call! g)
    (define d (call-fndecl g))
    (define code (builtin-code d))
    (define args (gcall-args g))
    (define (arg i) (pvector-ref args i))
    (define (in? . codes) (and code (member code codes)))
    ;; check_call_access
    (when (and d (member "access" (let ([a (type-attr st (tree-type d) 'attributes #f)]) (if (list? a) a '()))))
      (not-ported "attribute access on a callee's type"))
    ;; check_builtin
    (cond
      [(in? "BUILT_IN_EXECL" "BUILT_IN_EXECLE" "BUILT_IN_EXECLP" "BUILT_IN_EXECV" "BUILT_IN_EXECVE" "BUILT_IN_EXECVP"
            "BUILT_IN_GETTEXT" "BUILT_IN_PUTS" "BUILT_IN_PUTS_UNLOCKED" "BUILT_IN_STRDUP" "BUILT_IN_INDEX"
            "BUILT_IN_RINDEX" "BUILT_IN_STRCHR" "BUILT_IN_STRRCHR" "BUILT_IN_STRLEN" "BUILT_IN_FPUTS"
            "BUILT_IN_FPUTS_UNLOCKED" "BUILT_IN_STRNDUP" "BUILT_IN_STRNLEN")
       (q (arg 0) 1)]
      [(in? "BUILT_IN_STRCAT" "BUILT_IN_STPCPY" "BUILT_IN_STRCPY" "BUILT_IN_STPNCPY" "BUILT_IN_STRNCPY")
       (q (arg 1) 1) (q (arg 0) 1)]
      [(in? "BUILT_IN_STRNCAT") (q (arg 0) 1)]
      [(in? "BUILT_IN_STRCASECMP" "BUILT_IN_STRCMP" "BUILT_IN_STRPBRK" "BUILT_IN_STRSPN" "BUILT_IN_STRCSPN" "BUILT_IN_STRSTR")
       (q (arg 0) 1) (q (arg 1) 1)]
      [(in? "BUILT_IN_STRNCASECMP" "BUILT_IN_STRNCMP")
       (define bound (int-cst (arg 2)))
       (unless (or (and (constant-string? (arg 0)) (constant-string? (arg 1))) (not bound) (zero? bound))
         (and (q (arg 0) 1) (q (arg 1) 1)))]
      [(in? "BUILT_IN_MEMCMP") (q (arg 0) 0) (q (arg 1) 0)]
      [(in? "BUILT_IN_MEMCPY" "BUILT_IN_MEMPCPY" "BUILT_IN_MEMMOVE") (q (arg 1) 0) (q (arg 0) 0)]
      [(in? "BUILT_IN_MEMCHR") (q (arg 0) 0)]
      [(in? "BUILT_IN_MEMSET") (q (arg 0) 0)]
      [(in? "BUILT_IN_REALLOC" "BUILT_IN_GOMP_REALLOC") (not-ported "realloc (check_pointer_uses)")]
      [(and code (regexp-match? #rx"^BUILT_IN_(ATOMIC|SYNC)_" code)) (not-ported "the atomic builtins")]
      [else (void)])
    ;; maybe_check_dealloc_call (fndecl_dealloc_argno)
    (when (and d (member "*dealloc" (let ([a (tree-attr d 'attributes #f)]) (if (list? a) a '()))))
      (not-ported "attribute *dealloc"))
    (when (or (in? "BUILT_IN_FREE") (and (>= major 15) (in? "BUILT_IN_GOMP_FREE")))
      (when (and (positive? (pvector-length args)) (not (integer-zerop (arg 0))))
        (q (arg 0) 0))))
  (for* ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))] #:when (gcall? g))
    (check-call! g))
  (values (pq-dump p)
          (gs-set-globals st (hash-set (GS-globals st) 'waccess3-counters
                                       (vector (pq-hits p) (pq-misses p) (pq-failures p) (pq-max-depth p))))))
