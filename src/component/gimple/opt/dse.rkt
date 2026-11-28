#lang racket/base

;; ============================================================
;; opt: pass_dse (gcc/tree-ssa-dse.cc), first instance "dse1"
;; ============================================================
;;
;; Blocks in reverse RPO, statements last to first:
;;   - a statement with a VDEF: dse_optimize_stmt -> dse_classify_store
;;     walks the uses of the store's virtual definition (through PHIs);
;;     a use that may read the stored bytes keeps the store live, a
;;     later store covering it (stmt_kills_ref_p) kills it, a VDEF
;;     without uses whose memory is not global ends the walk dead;
;;     dead stores are removed (clobbers only when killed by a real
;;     store), dead calls with a VDEF lose their lhs;
;;   - a statement with one SSA definition without uses and without
;;     side effects is removed;
;;   - PHIs without uses are removed.
;; TODO_cleanup_cfg when a block lost all its PHIs.
;;
;; Byte tracking (12.5 and 15.2 alike): a store of at most
;; param_dse_max_object_size (256) bytes tracks its live bytes; a later
;; store on the walk clears the bytes it writes (clear_bytes_written_by,
;; with the callee's modref kills), an assignment reading only dead bytes
;; is not a use (live_bytes_read), and a store that is used or reached
;; along several paths is partially dead: an empty CONSTRUCTOR or a
;; COMPLEX_CST store and memset / memcpy / memmove (and _chk) calls are
;; trimmed at the head and tail (compute_trims, keeping power-of-two
;; aligned pieces).  memset / memcpy / memmove / strncpy calls store
;; through their pointer and size (initialize_ao_ref_for_dse); a dead
;; one, or one of length zero, is deleted (its lhs becomes the pointer).
;;
;; A call that is not a store goes to dse_optimize_call (modref summary
;; with try_dse, every store access dead).
;;
;; Not ported: redundant zero stores (dse_optimize_redundant_stores),
;; calloc, strncpy head trimming (an error names it), the IFN stores of
;; GCC 15, data-reference disambiguation, GCC 15's recursion over several
;; surviving definitions, the back-edge index check of dse_classify_store.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../gimplify.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "../print.rkt"
         "ssa-ops.rkt"
         "mfn.rkt"
         "alias.rkt"
         (only-in "fnspec.rkt" call-builtin-code)
         (only-in "../builtin-fold.rkt" plain-int-type char-array-type)
         (only-in "../gimple-fold.rkt" fold-build-mem-ref is-gimple-min-invariant)
         (only-in "simplify.rkt" get-addr-base-and-unit-offset)
         (only-in "generic-fold.rkt" addr-operand-constant?)
         (only-in "modref.rkt" modref-try-dse-stores acc-call-ao-ref acc-parm-index* modref-call-kill-refs))

(provide dse)

(define MAX-OBJECT-SIZE 256)    ; param_dse_max_object_size

;; the pass's state: types created on the way (char, char *, char[N])
;; are added to it
(define current-st (make-parameter #f))
(define (char-type!)
  (define b (current-st))
  (define-values (ch st1) (plain-int-type (unbox b) "char" 8 #f))
  (set-box! b st1)
  ch)

(define (icst? t) (and t (eq? (tree-code t) 'integer_cst)))
;; a sizetype / pointer offset constant as a signed 64-bit value
(define (sext64 v) (if (>= v (expt 2 63)) (- v (expt 2 64)) v))

(define memstar-codes
  '("BUILT_IN_MEMCPY" "BUILT_IN_MEMMOVE" "BUILT_IN_MEMSET" "BUILT_IN_MEMCPY_CHK" "BUILT_IN_MEMMOVE_CHK"
    "BUILT_IN_MEMSET_CHK" "BUILT_IN_STRNCPY" "BUILT_IN_STRNCPY_CHK"))
(define (memstar-code st g)
  (and (gcall? g) (let ([c (call-builtin-code st g)]) (and c (member c memstar-codes) c))))
(define (calloc-call? st g)
  (and (gcall? g) (equal? (call-builtin-code st g) "BUILT_IN_CALLOC")))

;; ------------------------------------------------------------
;; ao_ref_init_from_ptr_and_size (tree-ssa-alias.cc): PTR's defining
;; &X or P + CST is looked through
;; ------------------------------------------------------------
(define (ao-ref-from-ptr-and-size st m ptr size)
  (define sz (and (icst? size) (integer-cst-value size)))
  (define range-known? (and sz (>= sz 0) (< sz (quotient (expt 2 63) 8))))
  (define-values (p extra)
    (let ([g (and (ssa-name? ptr) (mfn-def-stmt m ptr))])
      (cond
        [(and g (gassign? g) (gassign-single-p st g) (eq? (gassign-code g) 'addr_expr)) (values (gassign-rhs1 g) 0)]
        [(and g (gassign? g) (eq? (gassign-code g) 'pointer_plus_expr) (icst? (gassign-rhs2 g)))
         (values (gassign-rhs1 g) (* 8 (sext64 (integer-cst-value (gassign-rhs2 g)))))]
        [else (values ptr 0)])))
  (define-values (base off known?)
    (cond
      [(eq? (tree-code p) 'addr_expr)
       (define-values (b u) (get-addr-base-and-unit-offset st (tree-operand p 0)))
       (if b
           (values b (* 8 u) range-known?)
           (values (get-base-address* (tree-operand p 0)) 0 #f))]
      [else
       (define ch (char-type!))
       (values (make-tree 'mem_ref #:type ch #:ops (list p (build-int-cst st (ptr-type st) 0))) 0 range-known?)]))
  (define bits (and known? (* 8 sz)))
  (ao-ref #f base (+ off extra) (or bits -1) (or bits -1) #f))
(define (get-base-address* t)
  (let loop ([t t])
    (cond
      [(handled-component-p t) (loop (tree-operand t 0))]
      [(and (eq? (tree-code t) 'mem_ref) (eq? (tree-code (tree-operand t 0)) 'addr_expr)) (loop (tree-operand (tree-operand t 0) 0))]
      [else t])))

;; initialize_ao_ref_for_dse: the written reference or #f.  MAY-DEF-OK:
;; dse_optimize_stmt's call (a store that may throw is kept)
(define (dse-write-ref st m g)
  (cond
    [(memstar-code st g)
     (define args (gcall-args g))
     (ao-ref-from-ptr-and-size st m (pvector-ref args 0) (pvector-ref args 2))]
    [(calloc-call? st g)
     (define args (gcall-args g))
     (define lhs (gcall-lhs g))
     (and (icst? (pvector-ref args 0)) (icst? (pvector-ref args 1)) lhs
          (ao-ref-from-ptr-and-size st m lhs (build-int-cst st (tree-type (pvector-ref args 0))
                                                         (* (integer-cst-value (pvector-ref args 0)) (integer-cst-value (pvector-ref args 1))))))]
    [else
     (define lhs (stmt-get-lhs g))
     (and lhs (not (ssa-name? lhs)) (make-ao-ref st lhs))]))

;; ------------------------------------------------------------
;; byte ranges (bits in, bytes out); live bytes: an integer bit set
;; ------------------------------------------------------------

(define (known? x) (and x (>= x 0)))
(define (floor8 x) (* 8 (floor (/ x 8))))
(define (ceil8 x) (* 8 (ceiling (/ x 8))))

;; valid_ao_ref_kill_for_dse / valid_ao_ref_for_dse
(define (valid-kill? r)
  (and (ao-ref-base r) (known? (ao-ref-max-size r)) (not (eqv? (ao-ref-size r) 0))
       (eqv? (ao-ref-max-size r) (ao-ref-size r)) (>= (ao-ref-offset r) 0)))
(define (valid-for-dse? r)
  (and (ao-ref-base r) (known? (ao-ref-max-size r)) (>= (ao-ref-offset r) 0)))

;; get_byte_aligned_range_containing_ref / _contained_in_ref: (cons offset size) in bits or #f
(define (range-containing r)
  (and (known? (ao-ref-max-size r))
       (let ([o (floor8 (ao-ref-offset r))])
         (cons o (- (ceil8 (+ (ao-ref-offset r) (ao-ref-max-size r))) o)))))
(define (range-contained r)
  (and (known? (ao-ref-size r)) (eqv? (ao-ref-size r) (ao-ref-max-size r))
       (let ([o (ceil8 (ao-ref-offset r))] [e (floor8 (+ (ao-ref-offset r) (ao-ref-max-size r)))])
         (and (> e o) (cons o (- e o))))))

;; get_byte_range: COPY's bytes inside REF as (cons start size) or #f
(define (byte-range copy r kill?)
  (define c (if kill? (range-contained copy) (range-containing copy)))
  (define rr (range-containing r))
  (and c rr
       (let* ([copy-off (car c)] [copy-size (quotient (cdr c) 8)]
              [ref-off (car rr)] [ref-size (quotient (cdr rr) 8)])
         (let-values ([(copy-off copy-size)
                       (if (< copy-off ref-off)
                           (let ([diff (- ref-off copy-off)])
                             (if (< copy-size (quotient diff 8)) (values #f #f) (values ref-off (- copy-size (quotient diff 8)))))
                           (values copy-off copy-size))])
           (and copy-off
                (let ([diff (- copy-off ref-off)])
                  (and (> ref-size (quotient diff 8))
                       (let ([limit (- ref-size (quotient diff 8))])
                         (cons (quotient diff 8) (min copy-size limit))))))))))

(define (bits-range start size) (arithmetic-shift (sub1 (arithmetic-shift 1 size)) start))
(define (first-bit x) (sub1 (integer-length (bitwise-and x (- x)))))
(define (last-bit x) (sub1 (integer-length x)))

;; operand_equal_p (OEP_ADDRESS_OF) of two ao_ref bases
(define (same-base? st b1 b2)
  (cond
    [(and (eq? (tree-code b1) 'mem_ref) (eq? (tree-code b2) 'mem_ref))
     (and (equal? (tree-operand b1 0) (tree-operand b2 0))
          (= (integer-cst-value (tree-operand b1 1)) (integer-cst-value (tree-operand b2 1))))]
    [(and (decl-p st b1) (decl-p st b2)) (decl-eq? b1 b2)]
    [else (equal? b1 b2)]))

;; clear_live_bytes_for_ref
(define (clear-live-for-ref! st live r w)
  (when (and (valid-kill? w) (same-base? st (ao-ref-base w) (ao-ref-base r)))
    (define br (byte-range w r #t))
    (when br (set-box! live (bitwise-and (unbox live) (bitwise-not (bits-range (car br) (cdr br))))))))

;; clear_bytes_written_by
(define (clear-bytes-written-by! st m live g r)
  (when (gcall? g)
    (for ([w (in-list (modref-call-kill-refs st g))]) (clear-live-for-ref! st live r w)))
  (define w (and (not (stmt-could-throw* st g)) (dse-write-ref st m g)))
  (when w (clear-live-for-ref! st live r w)))
(define (stmt-could-throw* st g) #f)

;; setup_live_bytes_from_ref: a box with every byte live, or #f
(define (setup-live r)
  (and (valid-for-dse? r)
       (let ([const-size (- (ceil8 (+ (ao-ref-offset r) (ao-ref-max-size r))) (floor8 (ao-ref-offset r)))])
         (and (<= (quotient const-size 8) MAX-OBJECT-SIZE) (> const-size 1)
              (box (bits-range 0 (quotient const-size 8)))))))

;; live_bytes_read
(define (live-bytes-read? use r live)
  (define br (byte-range use r #f))
  (cond
    [(not br) #t]
    [(and (= (car br) 0) (= (* 8 (cdr br)) (ao-ref-size r))) #t]
    [else (not (zero? (bitwise-and live (bits-range (car br) (cdr br)))))]))

;; ------------------------------------------------------------
;; dse_classify_store: (values status by-clobber?), status 'dead,
;; 'live or 'partial (DSE_STORE_MAYBE_PARTIAL_DEAD).  LIVE: the live
;; bytes (a box) when byte tracking is enabled, else #f
;; ------------------------------------------------------------
(define (classify-store st m dom r id [live #f])
  (define limit 256)           ; param_dse_max_alias_queries_per_store
  (define cnt 0)
  (define visited (make-hasheqv))
  (define g0 (mfn-stmt m id))
  (define (clobber? g) (and (gassign? g) (tree-clobber-p (gassign-rhs1 g))))
  (define (fail-status) (if (and live (not (clobber? g0))) 'partial 'live))
  (define (vdef-of id) (let ([g (mfn-stmt m id)]) (if (gphi? g) (gphi-result g) (stmt-vdef g))))
  (define (dominates? a b) (dom-dominates? dom (dom-index dom a) (dom-index dom b)))
  ;; byte tracking: an assignment that reads only dead bytes of the
  ;; stored object is not a use
  (define (reads-no-live-byte? ug)
    (and live (gassign? ug)
         (let ([u (make-ao-ref st (gassign-rhs1 ug))])
           (and (valid-for-dse? u) (same-base? st (ao-ref-base u) (ao-ref-base r))
                (not (live-bytes-read? u r (unbox live)))))))
  (let loop ([temp id] [by-clobber #t])
    (define defvar (vdef-of temp))
    (when (gphi? (mfn-stmt m temp)) (hash-set! visited (ssa-name-version defvar) #t))
    ;; the uses of the definition
    (define-values (defs fail?)
      (let scan ([work (list defvar)] [defs '()])
        (cond
          [(null? work) (values (reverse defs) #f)]
          [else
           (define dv (car work))
           (define-values (defs1 fail? more)
             (for/fold ([defs defs] [fail? #f] [more '()]) ([uid (in-list (mfn-use-ids m dv))])
               #:break fail?
               (set! cnt (add1 cnt))
               (define ug (mfn-stmt m uid))
               (cond
                 [(> cnt limit) (values defs #t more)]
                 [(gphi? ug)
                  (cond
                    [(= 1 (pvector-length (gphi-args ug))) (values defs #f (cons (gphi-result ug) more))]
                    [(hash-ref visited (ssa-name-version (gphi-result ug)) #f) (values defs #f more)]
                    [else (values (cons uid defs) #f more)])]
                 [(ref-maybe-used-by-stmt? st ug r)
                  (if (reads-no-live-byte? ug)
                      (values (if (stmt-vdef ug) (cons uid defs) defs) #f more)
                      (values defs #t more))]
                 [(eqv? uid id) (values defs #f more)]
                 [(stmt-vdef ug) (values (cons uid defs) #f more)]
                 [else (values defs #f more)])))
           (if fail? (values defs1 #t) (scan (append (cdr work) more) defs1))])))
    (cond
      [fail? (values (fail-status) by-clobber)]
      [(null? defs)
       (if (ref-may-alias-global? st r) (values 'live by-clobber) (values 'dead #f))]
      [else
       ;; definitions that kill the store, or whose vdef is unused, are done
       (define-values (rest by-clobber1)
         (for/fold ([rest '()] [bc by-clobber]) ([d (in-list defs)])
           (define dg (mfn-stmt m d))
           (define dv (vdef-of d))
           (cond
             [(and (not (gphi? dg)) (stmt-kills-ref? st dg r))
              (values rest (and bc (clobber? dg)))]
             [(mfn-zero-uses? m dv) (values rest bc)]
             [else (values (cons d rest) bc)])))
       (define rest1 (reverse rest))
       (cond
         [(and (not (null? rest)) (for/or ([d (in-list rest)]) (and (mfn-zero-uses? m (vdef-of d)) (ref-may-alias-global? st r))))
          (values 'live by-clobber1)]
         [(null? rest1) (values 'dead by-clobber1)]
         [(> (length rest1) 1) (values (fail-status) by-clobber1)]
         [else
          (define d (car rest1))
          (define dg (mfn-stmt m d))
          ;; track partial kills
          (when (and live (not (gphi? dg))) (clear-bytes-written-by! st m live dg r))
          (cond
            [(and live (zero? (unbox live))) (values 'dead (and by-clobber1 (clobber? dg)))]
            [else (loop d by-clobber1)])])])))

;; ------------------------------------------------------------
;; trimming
;; ------------------------------------------------------------

;; known_alignment of a bit offset (0: no constraint)
(define (known-alignment x) (if (zero? x) 0 (bitwise-and x (- x))))

;; ao_ref_alignment: (values align bitpos) in bits or (values #f #f)
(define (ao-ref-alignment st r)
  (define (type-align t) (or (and t (type-attr st t 'align #f)) 8))
  (define (decl-align d) (or (decl-flag st d 'align #f) (type-align (tree-type d))))
  (define base (ao-ref-base r))
  (define off (ao-ref-offset r))
  (define-values (align bitpos)
    (cond
      [(decl-p st base) (values (decl-align base) off)]
      [(and (eq? (tree-code base) 'mem_ref) (eq? (tree-code (tree-operand base 0)) 'addr_expr)
            (decl-p st (tree-operand (tree-operand base 0) 0)))
       (values (decl-align (tree-operand (tree-operand base 0) 0)) (+ off (* 8 (integer-cst-value (tree-operand base 1)))))]
      [(eq? (tree-code base) 'mem_ref)
       ;; an SSA pointer without alignment information: the access
       ;; type's alignment for a reference, a byte for a pointer and size
       (values (if (ao-ref-ref r) (max 8 (type-align (tree-type base))) 8)
               (+ off (* 8 (sext64 (integer-cst-value (tree-operand base 1))))))]
      [else (values #f #f)]))
  (if align (values align (modulo bitpos align)) (values #f #f)))

;; compute_trims: (values head tail) in bytes
(define (compute-trims st r live)
  (define align (known-alignment (ao-ref-offset r)))
  (cond
    [(or (and (> align 0) (< align 8)) (not (eqv? (ao-ref-size r) (ao-ref-max-size r)))) (values 0 0)]
    [else
     (define last-live (last-bit live))
     (define last-orig (sub1 (quotient (ao-ref-size r) 8)))
     (define tail0 (- last-orig last-live))
     (define base-size (let ([t (tree-type (ao-ref-base r))]) (and t (type-attr st t 'size-unit #f))))
     (define tail (if (and (not (zero? tail0)) (icst? base-size) (<= (integer-cst-value base-size) last-orig)) 0 tail0))
     (define first-live (first-bit live))
     (define head first-live)
     (define-values (abits bitpos) (ao-ref-alignment st r))
     (cond
       [(and (or (not (zero? head)) (not (zero? tail)))
             (>= (- last-live first-live) 2)
             abits (>= abits 32) (eqv? bitpos 0) (zero? (modulo abits 8)))
        (define align-units
          (let loop ([u (min 16 (quotient abits 8))])
            (if (> (bitwise-ior first-live (sub1 u)) last-live) (loop (arithmetic-shift u -1)) u)))
        (define head1
          (if (zero? head)
              head
              (let ([pos (bitwise-and first-live (sub1 align-units))])
                (let loop ([i 1])
                  (cond
                    [(> i align-units) head]
                    [else
                     (define mask (bitwise-not (sub1 i)))
                     (define bytes (- align-units (bitwise-and pos mask)))
                     (if (<= (popcount bytes) 1) (bitwise-and head mask) (loop (* i 2)))])))))
        (define tail1
          (if (zero? tail)
              tail
              (let ([pos (bitwise-and last-live (sub1 align-units))])
                (let loop ([i 1])
                  (cond
                    [(> i align-units) tail]
                    [else
                     (define mask (sub1 i))
                     (define bytes (add1 (bitwise-ior pos mask)))
                     (cond
                       [(> (bitwise-ior last-live mask) (+ last-live tail)) tail]
                       [(<= (popcount bytes) 1) (- tail (- (bitwise-ior last-live mask) last-live))]
                       [else (loop (* i 2))])])))))
        (values head1 tail1)]
       [else (values head tail)])]))
(define (popcount x) (let loop ([x x] [n 0]) (if (zero? x) n (loop (arithmetic-shift x -1) (+ n (bitwise-and x 1))))))

;; maybe_trim_memstar_call: rewrites call ID in place
(define (trim-memstar! st-box m id r live)
  (define g (mfn-stmt m id))
  (define st (unbox st-box))
  (define code (memstar-code st g))
  (define-values (head tail) (compute-trims st r live))
  (define strncpy? (member code '("BUILT_IN_STRNCPY" "BUILT_IN_STRNCPY_CHK")))
  (when (and strncpy? (> head 0)) (error 'dse "strncpy head trimming (get_range_strlen) is not ported"))
  (define memset? (member code '("BUILT_IN_MEMSET" "BUILT_IN_MEMSET_CHK")))
  (define args0 (pvector->list (gcall-args g)))
  ;; __*_chk: the object size shrinks with the head; an unknown one stops
  ;; the head trimming (the tail trimming is kept)
  (define chk-ok?
    (or (zero? head) (not (= 4 (length args0)))
        (let ([sz (list-ref args0 3)])
          (and (icst? sz)
               (or (all-ones? st sz) (>= (integer-cst-value sz) head))))))
  (define (count-minus args n)
    (define c (list-ref args 2))
    (list-set args 2 (build-int-cst st (tree-type c) (- (integer-cst-value c) n))))
  (define args1 (if (> tail 0) (count-minus args0 tail) args0))
  (cond
    [(and (> head 0) chk-ok?)
     (define args2
       (if (= 4 (length args1))
           (let ([sz (list-ref args1 3)])
             (if (all-ones? st sz) args1 (list-set args1 3 (build-int-cst st (tree-type sz) (- (integer-cst-value sz) head)))))
           args1))
     ;; increment_start_addr on the destination (and the source)
     (define lhs (gcall-lhs g))
     (when lhs
       (mfn-insert-after! m id (gassign (gcall-loc g) (hasheq) lhs (if (ssa-name? (car args2)) 'ssa_name (tree-code (car args2))) (car args2) #f #f)))
     (define dst (start-addr+ st-box m id (car args2) head))
     (define src (if memset? (cadr args2) (start-addr+ st-box m id (cadr args2) head)))
     (define args3 (count-minus (list* dst src (cddr args2)) head))
     (mfn-replace! m id (gcall (gcall-loc g) (gcall-flags g) #f (gcall-fn g) (list->pvector args3) (gcall-fntype g) (gcall-internal? g) (gcall-ecf g))
                   #:keep-stamp? (not (or lhs (ssa-name? (car args2)) (and (not memset?) (ssa-name? (cadr args2))))))]
    [(> tail 0)
     (mfn-replace! m id (gcall (gcall-loc g) (gcall-flags g) (gcall-lhs g) (gcall-fn g) (list->pvector args1) (gcall-fntype g) (gcall-internal? g) (gcall-ecf g))
                   #:keep-stamp? #t)]
    [else (void)]))
(define (all-ones? st t)
  (define p (or (type-attr st (tree-type t) 'precision #f) 64))
  (= (integer-cst-value t) (sub1 (expt 2 p))))
(define (list-set l i v) (for/list ([x (in-list l)] [k (in-naturals)]) (if (= k i) v x)))

;; increment_start_addr: an SSA pointer gets P + N in a new statement
;; before the call, an address becomes &MEM <char> [ADDR + N]
(define (start-addr+ st-box m id where n)
  (define st (unbox st-box))
  (cond
    [(ssa-name? where)
     (define-values (tem st1) (make-ssa-name st (tree-type where)))
     (set-box! st-box st1)
     (mfn-insert-before! m id (gassign (stmt-loc (mfn-stmt m id)) (hasheq) tem 'pointer_plus_expr where (build-int-cst st1 (sizetype st1) n) #f))
     tem]
    [else
     (define ch (char-type!))
     (define st1 (unbox st-box))
     (define mref (fold-build-mem-ref st1 ch where (build-int-cst st1 (ptr-type st1) n)))
     (strip-useless-conv st1 (addr-expr! mref))]))
;; build_fold_addr_expr with the pointer type added to the state
(define (addr-expr! t)
  (cond
    [(and (eq? (tree-code t) 'mem_ref) (integer-zerop (tree-operand t 1))) (tree-operand t 0)]
    [else
     (define b (current-st))
     (define-values (pt st1) (pointer-to (unbox b) (tree-type t)))
     (set-box! b st1)
     (make-tree 'addr_expr #:type pt #:ops (list t) #:attrs (list (cons 'constant (addr-operand-constant? (get-base-address* t)))))]))
(define (strip-useless-conv st t) t)

;; maybe_trim_partially_dead_store
(define (trim-partially-dead! st-box m id r live)
  (define g (mfn-stmt m id))
  (when (and (gassign? g) (not (eq? (tree-code (gassign-lhs g)) 'target_mem_ref)))
    (case (gassign-code g)
      [(constructor) (trim-constructor! st-box m id r live)]
      [(complex_cst) (trim-complex! st-box m id r live)]
      [else (void)])))

;; maybe_trim_constructor_store: LHS = {} becomes
;; MEM <char[N]> [(alias ptr)&LHS + HEAD] = {}
(define (trim-constructor! st-box m id r live)
  (define st (unbox st-box))
  (define g (mfn-stmt m id))
  (define ctor (gassign-rhs1 g))
  (unless (zero? (pvector-length (tree-attr ctor 'elts (pvector-empty))))
    (error 'dse "maybe_trim_constructor_store on a non-empty CONSTRUCTOR"))
  (define-values (head tail) (compute-trims st r live))
  (when (or (> head 0) (> tail 0))
    (define lhs (gassign-lhs g))
    (define lhs-addr (addr-expr! lhs))
    (define st (unbox st-box))
    (when (is-gimple-min-invariant st lhs-addr)
      (define count (- (quotient (ao-ref-size r) 8) head tail))
      (define-values (type st1) (char-array-type st count))
      (define-values (alias-type st2) (reference-alias-ptr-type st1 lhs))
      (set-box! st-box st2)
      (define exp (fold-build-mem-ref st2 type lhs-addr (build-int-cst st2 alias-type head)))
      (mfn-replace! m id (gassign (gassign-loc g) (gassign-flags g) exp 'constructor (make-tree 'constructor #:type type #:attrs (list (cons 'elts (pvector-empty)) (cons 'constant #t))) #f #f)
                    #:keep-stamp? #t))))

;; reference_alias_ptr_type of a store's lhs: a declaration's pointer
;; type, a MEM_REF's offset type
(define (reference-alias-ptr-type st lhs)
  (cond
    [(decl-p st lhs) (pointer-to st (type-main-variant st (tree-type lhs)))]
    [(eq? (tree-code lhs) 'mem_ref) (values (tree-type (tree-operand lhs 1)) st)]
    [else (error 'dse "reference_alias_ptr_type of a ~a lhs is not ported" (tree-code lhs))]))

;; maybe_trim_complex_store: only the real or the imaginary part would
;; stay (the COMPLEX_CST parts are not modelled: an error names it)
(define (trim-complex! st-box m id r live)
  (define-values (head tail) (compute-trims (unbox st-box) r live))
  (when (or (>= (* tail 2 8) (ao-ref-size r)) (>= (* head 2 8) (ao-ref-size r)))
    (error 'dse "maybe_trim_complex_store is not ported")))

;; gsi_remove + release_defs: the statement's definitions (the virtual
;; one first, SSA_OP_ALL_DEFS order) are released in the walk's order;
;; the store's vdef is unlinked first (unlink_stmt_vdef)
(define (remove-and-release! m id #:unlink? [unlink? #t])
  (define defs (stmt-defs-for-release (mfn-stmt m id)))
  (when unlink? (mfn-unlink-vdef! m id))
  (mfn-remove! m id)
  (for ([d (in-list defs)]) (log-ssa-release! (ssa-name-version d))))

;; delete_dead_or_redundant_call: a call with an lhs becomes LHS = PTR
(define (delete-dead-call! m id)
  (define g (mfn-stmt m id))
  (define lhs (gcall-lhs g))
  (cond
    [lhs
     (define ptr (pvector-ref (gcall-args g) 0))
     (mfn-unlink-vdef! m id)
     (mfn-replace! m id (gassign (gcall-loc g) (hasheq) lhs (if (ssa-name? ptr) 'ssa_name (tree-code ptr)) ptr #f #f))]
    [else (remove-and-release! m id)]))

(define (gassign-rhs1* g) (if (gassign? g) (gassign-rhs1 g) #f))

;; dse_optimize_call: a call to a function whose modref summary allows
;; DSE (try_dse: no side effects, no global or errno stores) is dead when
;; its value is unused and every store access of the summary, relative
;; to a pointer argument, is dead after the call (a null argument is
;; skipped); GCC 15 also keeps noreturn calls
(define ECF-NOVOPS 512)
(define (dse-optimize-call? st m dom id g)
  (define callee (gcall-fndecl g))
  (define ecf (call-ecf st g))
  (define lhs (gcall-lhs g))
  (and callee
       (not (and (not (zero? (bitwise-and ecf (bitwise-ior ECF-PURE ECF-CONST ECF-NOVOPS))))
                 (zero? (bitwise-and ecf ECF-LOOPING))))
       (not (and (>= (gcc-major-version st) 15) (not (zero? (bitwise-and ecf ECF-NORETURN)))))
       (not (and lhs (ssa-name? lhs) (not (mfn-zero-uses? m lhs))))
       (let ([stores (modref-try-dse-stores st callee)])
         (and stores
              (for/and ([a (in-list stores)])
                (define i (acc-parm-index* a))
                (define args (gcall-args g))
                (define arg (and (>= i 0) (< i (pvector-length args)) (pvector-ref args i)))
                (cond
                  [(not (and arg (pointer-type-p st (tree-type arg)))) #f]
                  [(and (eq? (tree-code arg) 'integer_cst) (zero? (integer-cst-value arg))) #t]
                  [else
                   (define r (acc-call-ao-ref st g a))
                   (and r (let-values ([(status _bc) (classify-store st m dom r id (setup-live r))]) (eq? status 'dead)))]))))))

(define (dse st fndecl cfg0)
  (define st-box (box (gs-set-fndecl st fndecl)))
  (define (S) (unbox st-box))
  (parameterize ([current-st st-box])
    (dse-body st-box S cfg0)))
(define (dse-body st-box S cfg0)
  (define cfg (cfg-clear-messages cfg0))
  (define m (gcfg->mfn cfg))
  (define dom (compute-dom (pvector-cons-left (pvector-cons-left (cfg-bbs cfg) EXIT) ENTRY) ENTRY
                           (lambda (i) (for/pvector ([e (in-pvector (cfg-succs cfg i))]) (GEdge-dest e)))))
  (define rpo (for/list ([b (in-pvector (dom-rpo dom))] #:unless (or (= b ENTRY) (= b EXIT))) b))
  (define cfg-changed #f)
  (for ([bb (in-list (reverse rpo))])
    (let loop ([id (mfn-last m bb)])
      (when id
        (define prev (mfn-prev m id))
        (define g (mfn-stmt m id))
        (cond
          [(stmt-vdef g) (dse-optimize-stmt! st-box m dom id g)]
          [else
           (define defs (stmt-def-names g))
           (when (and (= 1 (length defs)) (mfn-zero-uses? m (car defs))
                      (not (stmt-has-side-effects? (S) g)) (not (stmt-ends-bb? g)))
             (remove-and-release! m id #:unlink? #f))])
        ;; a trimmed head may insert statements before ID: they are not
        ;; visited (gsi_prev from the call)
        (loop prev)))
    ;; PHIs without uses
    (define removed?
      (for/fold ([removed? #f]) ([pid (in-list (mfn-phis m bb))])
        (cond
          [(mfn-zero-uses? m (gphi-result (mfn-stmt m pid)))
           (define res (gphi-result (mfn-stmt m pid)))
           (mfn-remove! m pid)
           (log-ssa-release! (ssa-name-version res))
           #t]
          [else removed?])))
    (when (and removed? (null? (mfn-phis m bb))) (set! cfg-changed #t)))
  (define cfg1 (mfn->gcfg m))
  (if cfg-changed (cleanup-tree-cfg (S) cfg1 print-cond-rhs) (values cfg1 (S))))

;; dse_optimize_stmt
(define (dse-optimize-stmt! st-box m dom id g)
  (define volatile-skip? (and (stmt-has-volatile-ops? g) (not (and (gassign? g) (tree-clobber-p (gassign-rhs1 g))
                                                                     (eq? (tree-code (gassign-lhs g)) 'mem_ref)))))
  (define r (and (not volatile-skip?) (dse-write-ref (unbox st-box) m g)))
  (define st (unbox st-box))
  (cond
    [volatile-skip? (void)]
    ;; not a store: dse_optimize_call through the callee's modref summary
    [(not r)
     (when (and (gcall? g) (dse-optimize-call? st m dom id g))
       (remove-and-release! m id))]
    [(memstar-code st g)
     (define size (pvector-ref (gcall-args g) 2))
     (cond
       [(and (icst? size) (zero? (integer-cst-value size))) (delete-dead-call! m id)]
       [else
        (define live (setup-live r))
        (define-values (status _bc) (classify-store st m dom r id live))
        (case status
          [(partial) (trim-memstar! st-box m id r (unbox live))]
          [(dead) (delete-dead-call! m id)]
          [else (void)])])]
    [(calloc-call? st g) (void)]
    [else
     (define self-copy? (and (gassign? g) (equal? (gassign-rhs1 g) (gassign-lhs g))))
     (define live (and (not self-copy?) (setup-live r)))
     (define-values (status by-clobber)
       (if self-copy? (values 'dead #f) (classify-store st m dom r id live)))
     (case status
       [(partial) (trim-partially-dead! st-box m id r (unbox live))]
       [(dead)
        (cond
          [(and (gassign? g) (tree-clobber-p (gassign-rhs1 g)) (not by-clobber)) (void)]
          [(and (gcall? g) (stmt-has-side-effects? st g))
           (mfn-replace! m id (gcall (gcall-loc g) (gcall-flags g) #f (gcall-fn g) (gcall-args g) (gcall-fntype g) (gcall-internal? g) (gcall-ecf g)))]
          [else (remove-and-release! m id)])]
       [else (void)])]))
