#lang racket/base

;; ============================================================
;; opt: pass_early_object_sizes / pass_object_sizes
;; (gcc/tree-object-size.cc object_sizes_execute, 12.5 and 15.2)
;; ============================================================
;;
;; (early-objsz-pass st fndecl cfg) -> (values cfg st)
;; (objsz-pass st fndecl cfg)       -> (values cfg st)
;;
;; Both walk the calls of __builtin_object_size and
;; __builtin_dynamic_object_size with a result in block and statement
;; order, with the object-size tables of object-size.rkt live for the
;; whole function (init_object_sizes .. fini_object_sizes).
;;
;; early_objsz: for types 1 and 3 of an ADDR_EXPR or SSA pointer whose
;; size is known, the call gets a new result TEM and its old result
;; becomes `LHS = MIN_EXPR <TEM, SIZE>' (MAX_EXPR for type 3) right
;; after it.
;;
;; objsz (objsz1): gimple_fold_stmt_to_constant (fold_builtin_object_size:
;; an ADDR_EXPR always, an SSA pointer when its size is known), else the
;; unknown size of the type; the value replaces every use of the result
;; (replace_uses_by: SET_USE, fold_stmt without following SSA edges,
;; update_stmt; PHI arguments only replaced).  GCC 15 then removes the
;; dead calls (simple_dce_from_worklist); GCC 12 leaves them.
;;
;; call_object_size: alloc_size positions (malloc, calloc, user
;; functions) and the alloca builtins with a constant size; GCC 15 also
;; strdup / strndup (1 + the length of a string constant, else the
;; source's size for the maximum types, 1 for the minimum ones, at most
;; N + 1 for strndup).  A pass-through call (fnspec returns_arg,
;; assume_aligned) has its argument's size.
;; Not ported (an error): __builtin_dynamic_object_size of an SSA
;; pointer in objsz, .ACCESS_WITH_SIZE, a name occurring in an abnormal
;; PHI.
;; ============================================================

(require racket/list
         racket/string
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "../object-size.rkt"
         (only-in "../builtin-fold.rkt" c-getstr)
         (only-in "../print.rkt" print-expr)
         "ssa-ops.rkt"
         "mfn.rkt"
         "fnspec.rkt"
         (only-in "simplify.rkt" fold-stmt follow-ssa-edges? simplify-state-box)
         (only-in "ccp.rkt" dce-from-worklist))

(provide early-objsz-pass objsz-pass)

(define (not-ported what) (error 'objsz "not ported: ~a" what))
(define (icst? t) (and (Tree? t) (eq? (tree-code t) 'integer_cst)))

;; alloc_object_size (12.5 / 15.2): #f when not a constant
(define (alloc-object-size st g ost)
  (define d (gcall-fndecl g))
  (define calltype (if d (tree-type d) (gcall-fntype g)))
  (define names (and calltype (type-attr st calltype 'attributes #f)))
  (define vals (and calltype (type-attr st calltype 'attribute-values #f)))
  (define text
    (and (list? names) (member "alloc_size" names) (list? vals) (= (length vals) (length names))
         (list-ref vals (- (length names) (length (member "alloc_size" names))))))
  (define positions
    (cond
      [(string? text) (map (lambda (s) (sub1 (string->number (string-trim s)))) (string-split text ","))]
      [(and d (member (call-builtin-code st g) '("BUILT_IN_ALLOCA" "BUILT_IN_ALLOCA_WITH_ALIGN" "BUILT_IN_ALLOCA_WITH_ALIGN_AND_MAX"))) '(0)]
      [else '()]))
  (define args (gcall-args g))
  (define (arg-size i)
    (define a (pvector-ref args i))
    (define ty (tree-type a))
    (cond
      [(not (and (integral-type-p st ty) (<= (type-attr st ty 'precision 64) 64))) 'unknown]
      [(icst? a) (bitwise-and (integer-cst-value a) M64)]
      [else #f]))
  (cond
    [(or (null? positions) (for/or ([i (in-list positions)]) (or (< i 0) (>= i (pvector-length args))))) (size-unknown ost)]
    [else
     (define sizes (map arg-size positions))
     (cond
       [(memq 'unknown sizes) (size-unknown ost)]
       [(andmap values sizes) (bitwise-and (apply * sizes) M64)]
       [else #f])]))

;; strdup_object_size (GCC 15)
(define (strdup-object-size st g ost strndup?)
  (define args (gcall-args g))
  (define src (pvector-ref args 0))
  (define n (and strndup? (let ([a (pvector-ref args 1)]) (if (icst? a) (bitwise-and (add1 (integer-cst-value a)) M64) 'nonconst))))
  (define min? (bitwise-bit-set? ost 1))
  ;; strdup: 1 + strlen (SRC) is not a constant
  (define sz0 (size-unknown ost))
  (define sz1
    (let* ([s (and (eq? (tree-code src) 'addr_expr)
                   (let loop ([t (tree-operand src 0)]) (if (handled-component-p t) (loop (tree-operand t 0)) t)))]
           [len (and s (eq? (tree-code s) 'string_cst) (let ([b (c-getstr src)]) (and b (bytes-length b))))])
      (if len (add1 len) sz0)))
  (define sz2
    (if (and (size-unknown? sz1 ost) (not min?))
        (let-values ([(_ok s) (compute-builtin-object-size st src ost)]) s)
        sz1))
  (define sz (if (and (size-unknown? sz2 ost) min?) 1 sz2))
  (cond
    [(eq? n 'nonconst) #f]
    [n (min n sz)]
    [else sz]))

(define (call-size st g ost)
  (define code (call-builtin-code st g))
  (cond
    [(and (gcall-internal? g) (equal? (gcall-fn g) "ACCESS_WITH_SIZE")) (not-ported ".ACCESS_WITH_SIZE")]
    [(and (>= (gcc-major-version st) 15) (member code '("BUILT_IN_STRDUP" "BUILT_IN_STRNDUP")))
     (strdup-object-size st g ost (equal? code "BUILT_IN_STRNDUP"))]
    [else (alloc-object-size st g ost)]))

;; pass_through_call
(define (pass-through st g)
  (define spec (call-fnspec st g))
  (define args (gcall-args g))
  (define n (and (fnspec-known? spec) (fnspec-returns-arg spec)))
  (cond
    [(and n (< n (pvector-length args))) (pvector-ref args n)]
    [(and (equal? (call-builtin-code st g) "BUILT_IN_ASSUME_ALIGNED") (positive? (pvector-length args))) (pvector-ref args 0)]
    [else #f]))

(define (object-size-call? st g)
  (and (gcall? g) (gcall-lhs g)
       (member (call-builtin-code st g) '("BUILT_IN_OBJECT_SIZE" "BUILT_IN_DYNAMIC_OBJECT_SIZE"))
       (= (pvector-length (gcall-args g)) 2)))

;; run BODY over the object-size calls: (body id g) -> next id or #f
(define (with-objsz st0 fndecl cfg0 body)
  (define st (gs-set-fndecl st0 fndecl))
  (define cfg (cfg-clear-messages cfg0))
  (define m (gcfg->mfn cfg))
  (define sbox (box st))
  (define msgs '())
  (define ctx (make-objsz #:def (lambda (name) (mfn-def-stmt m name))
                          #:call-size call-size #:pass-through pass-through
                          #:print (lambda (t) (print-expr (unbox sbox) t))
                          #:msg! (lambda (s) (set! msgs (cons s msgs)))))
  (parameterize ([current-objsz ctx] [simplify-state-box sbox])
    (for ([bb (in-pvector (cfg-bbs cfg))])
      (let loop ([id (mfn-first m bb)])
        (when id
          (define g (mfn-stmt m id))
          (loop (mfn-next m (if (object-size-call? (unbox sbox) g) (body m sbox id g) id)))))))
  (values m (unbox sbox) (reverse msgs)))

(define (add-messages cfg msgs) (for/fold ([c cfg]) ([s (in-list msgs)]) (cfg-add-message c s)))

;; early_object_sizes_execute_one
(define (early-objsz-pass st0 fndecl cfg0)
  (define-values (m st msgs)
    (with-objsz st0 fndecl cfg0
      (lambda (m sbox id g)
        (define st (unbox sbox))
        (define ptr (pvector-ref (gcall-args g) 0))
        (define ost-t (pvector-ref (gcall-args g) 1))
        (define ost (and (icst? ost-t) (integer-cst-value ost-t)))
        (cond
          [(and ost (memv ost '(1 3)) (memq (tree-code ptr) '(addr_expr ssa_name)))
           (define-values (ok bytes) (compute-builtin-object-size st ptr ost))
           (cond
             [ok
              (define lhs (gcall-lhs g))
              (define type (tree-type lhs))
              (define-values (tem st1) (make-ssa-name (unbox sbox) type))
              (set-box! sbox st1)
              (mfn-replace! m id (gcall (gcall-loc g) (gcall-flags g) tem (gcall-fn g) (gcall-args g)
                                        (gcall-fntype g) (gcall-internal? g) (gcall-ecf g)))
              (mfn-insert-after! m id (gassign #f (hasheq) lhs (if (= ost 3) 'max_expr 'min_expr)
                                               tem (build-int-cst st1 type bytes) #f))]
             [else id])]
          [else id]))))
  (values (add-messages (mfn->gcfg m) msgs) st))

;; object_sizes_execute (late)
(define (objsz-pass st0 fndecl cfg0)
  (define dce intbits-empty)
  (define-values (m st msgs)
    (with-objsz st0 fndecl cfg0
      (lambda (m sbox id g)
        (define st (unbox sbox))
        (when (equal? (call-builtin-code st g) "BUILT_IN_DYNAMIC_OBJECT_SIZE")
          (not-ported "__builtin_dynamic_object_size in objsz"))
        (define ptr (pvector-ref (gcall-args g) 0))
        (define ost-t (pvector-ref (gcall-args g) 1))
        (define ost (and (icst? ost-t) (integer-cst-value ost-t)))
        (define lhs (gcall-lhs g))
        ;; fold_builtin_object_size
        (define folded
          (and ost (<= 0 ost 3) (pointer-type-p st (tree-type ptr))
               (case (tree-code ptr)
                 [(addr_expr) (let-values ([(_ok s) (compute-builtin-object-size st ptr ost)]) s)]
                 [(ssa_name) (let-values ([(ok s) (compute-builtin-object-size st ptr ost)]) (and ok s))]
                 [else #f])))
        (define value
          (cond
            [folded folded]
            [(and ost (>= ost 0)) (cond [(bitwise-bit-set? ost 1) 0] [(< ost 8) M64] [else #f])]
            [else #f]))
        (when value
          (define result (build-int-cst st (tree-type lhs) value))
          ;; replace_uses_by
          (for ([uid (in-list (mfn-imm-uses m lhs))])
            (define ug (mfn-stmt m uid))
            (define (f t) (if (and (Tree? t) (eq? (tree-code t) 'ssa_name) (ssa-name=? t lhs)) result t))
            (cond
              [(gphi? ug) (mfn-replace! m uid (phi-set-args ug (for/pvector ([a (in-pvector (gphi-args ug))]) (cons (car a) (f (cdr a))))))]
              [else
               (mfn-replace! m uid (stmt-map-uses (unbox sbox) ug f))
               (parameterize ([follow-ssa-edges? #f]) (fold-stmt (unbox sbox) m uid values))]))
          (set! dce (intbits-set dce (ssa-name-version lhs))))
        id)))
  (define cfg1 (mfn->gcfg m))
  (values (add-messages (if (>= (gcc-major-version st) 14) (dce-from-worklist st cfg1 dce) cfg1) msgs) st))
