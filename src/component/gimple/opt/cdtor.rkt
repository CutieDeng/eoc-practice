#lang racket/base

;; ============================================================
;; opt: pass_ipa_cdtor_merge (ipa.cc ipa_cdtor_merge) on Darwin, 12.5 and
;; 15.2 alike
;; ============================================================
;;
;; aarch64-apple-darwin has targetm.have_ctors_dtors and
;; targetm.dtors_from_cxa_atexit, so the pass runs (its gate) and takes
;; build_cxa_atexit_fns:
;;
;; * the defined static constructors and destructors are recorded
;;   (record_cdtor_fn: DECL_DISREGARD_INLINE_LIMITS on each);
;; * the destructors, sorted by priority then DECL_UID
;;   (compare_cdtor_tu_order), lose DECL_STATIC_DESTRUCTOR and each
;;   priority level gets a new constructor whose body is one
;;   `__cxa_atexit (&DTOR, 0B, &__dso_handle)' per destructor
;;   (build_cxa_dtor_registrations; the __cxa_atexit FUNCTION_DECL and the
;;   __dso_handle VAR_DECL are built first, once); it joins the
;;   constructors;
;; * the constructors, sorted the same way, are grouped by priority
;;   (build_cdtor): a group of one is left alone (have_ctors_dtors),
;;   a larger one loses DECL_STATIC_CONSTRUCTOR and a new constructor
;;   calls its members in order.
;;
;; A new function (cgraph_build_static_cdtor_1) is `_sub_I_<prio>_<n>' with
;; n a counter over the pass, type void (void), static, artificial,
;; DECL_UNINLINABLE, a static constructor of that priority; its decl and
;; RESULT_DECL take the next decl uids.  The caller gimplifies, lowers and
;; runs the early passes on each new function in creation order
;; (cgraph_node::add_new_function in IPA_SSA state, then
;; process_new_functions).
;;
;; The constructor / destructor state is kept as declaration flags:
;; 'cdtor-cleared on an original whose attribute no longer counts,
;; 'static-ctor on a new constructor, 'uninlinable on a new function,
;; 'disregard-inline-limits on a recorded original.
;;
;; Not ported: priorities (the import keeps attribute names without
;; arguments: every constructor and destructor has the default priority
;; 65535).
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../cfg.rkt")

(provide ipa-cdtor-merge static-cdtor-p)

(define default-priority 65535)

(define (attrs d) (let ([a (tree-attr d 'attributes #f)]) (if (list? a) a '())))
;; DECL_STATIC_CONSTRUCTOR / DECL_STATIC_DESTRUCTOR
(define (static-ctor? st d)
  (and (not (decl-flag st d 'cdtor-cleared #f))
       (or (decl-flag st d 'static-ctor #f) (and (member "constructor" (attrs d)) #t))))
(define (static-dtor? st d)
  (and (not (decl-flag st d 'cdtor-cleared #f)) (and (member "destructor" (attrs d)) #t)))
(define (static-cdtor-p st d) (or (static-ctor? st d) (static-dtor? st d)))

;; a function type: RET (ARGS...), prototyped, the arg-types chain ending
;; in void
(define (function-type st ret args)
  (define void-t (void-type st))
  (define (chain ts)
    (make-tree 'tree_list #:attrs (list (cons 'purpose #f) (cons 'value (if (null? ts) void-t (car ts)))
                                        (cons 'chain (if (null? ts) #f (chain (cdr ts)))))))
  (define found
    (for/first ([u (in-range 1 (let-values ([(n _s) (fresh-type-uid st)]) n))]
                #:when (let ([t (with-handlers ([exn:fail? (lambda (e) #f)]) (type-ref st u))])
                         (and t (eq? (tree-code t) 'function_type) (eqv? (tree-type t) ret)
                              (equal? (let loop ([l (tree-attr t 'arg-types #f)])
                                        (if (and l (tree-attr l 'chain #f)) (cons (tree-attr l 'value) (loop (tree-attr l 'chain))) '()))
                                      args)
                              (let ([last (let loop ([l (tree-attr t 'arg-types #f)]) (if (and l (tree-attr l 'chain #f)) (loop (tree-attr l 'chain)) l))])
                                (and last (eqv? (tree-attr last 'value) void-t))))))
      u))
  (cond
    [found (values found st)]
    [else
     (let/st st ([uid (fresh-type-uid st)])
       (add-type st (make-tree 'function_type #:type ret
                               #:attrs (list (cons 'uid uid) (cons 'canonical-uid uid) (cons 'name #f) (cons 'quals 0)
                                             (cons 'align 32) (cons 'mode "SI") (cons 'prototype #t) (cons 'addressable #f)
                                             (cons 'arg-types (chain args))))))]))

;; the next symbol order / cgraph uid: one past the largest on any
;; declaration the unit refers to (variables and external functions are
;; symbols too)
(define (next-attr decls key)
  (add1 (for/fold ([m -1]) ([d (in-list decls)]) (max m (or (tree-attr d key #f) -1)))))
(define (referenced-decls cfgs fn-decls)
  (define seen (make-hasheqv))
  (define acc '())
  (define (note! d) (unless (hash-ref seen (decl-uid d) #f) (hash-set! seen (decl-uid d) #t) (set! acc (cons d acc))))
  (define (walk! x)
    (cond
      [(Tree? x)
       (when (and (memq (tree-code x) '(function_decl var_decl)) (tree-attr x 'uid #f)) (note! x))
       (for ([o (in-pvector (Tree-ops x))]) (walk! o))]
      [(pvector? x) (for ([o (in-pvector x)]) (walk! o))]
      [(vector? x) (for ([o (in-vector x)]) (walk! o))]
      [(pair? x) (walk! (car x)) (walk! (cdr x))]
      [(struct? x) (walk! (struct->vector x))]
      [else (void)]))
  (for-each note! fn-decls)
  (for* ([c (in-list cfgs)] [bb (in-pvector (cfg-bbs c))])
    (define b (cfg-block c bb))
    (for ([g (in-pvector (GBlock-phis b))]) (walk! (struct->vector g)))
    (for ([g (in-pvector (GBlock-stmts b))]) (walk! (struct->vector g))))
  acc)

;; (values st new) with NEW a list of (cons decl body) in creation order;
;; DECLS the defined functions (FOR_EACH_DEFINED_FUNCTION)
(define (ipa-cdtor-merge st0 decls [cfgs '()])
  (define ctors0 (for/list ([d (in-list decls)] #:when (static-ctor? st0 d)) d))
  (define dtors0 (for/list ([d (in-list decls)] #:when (static-dtor? st0 d)) d))
  ;; record_cdtor_fn
  (define st1 (for/fold ([st st0]) ([d (in-list (remove-duplicates (append ctors0 dtors0) eq?))])
                (set-decl-flag st d 'disregard-inline-limits #t)))
  (define counter 0)
  (define known (box (referenced-decls cfgs decls)))
  (define (by-uid ds) (sort ds < #:key decl-uid))
  (define new '())
  ;; cgraph_build_static_cdtor_1 ('I', BODY-CALLS, default priority)
  (define (build-ctor st calls)
    (define name (format "_sub_I_~a_~a" (~r5 default-priority) counter))
    (set! counter (add1 counter))
    (let*-values ([(fnty st) (function-type st (void-type st) '())]
                  [(uid st) (fresh-uid st)]
                  [(ruid st) (fresh-uid st)])
      (define result (make-tree 'result_decl #:type (void-type st)
                                #:attrs (list (cons 'uid ruid) (cons 'artificial #t) (cons 'ignored #t) (cons 'name #f)
                                              (cons 'context (cons 'function_decl uid)) (cons 'addressable #f) (cons 'external #f)
                                              (cons 'not-gimple-reg #f) (cons 'public #f) (cons 'readonly #f) (cons 'register #f)
                                              (cons 'size #f) (cons 'size-unit #f) (cons 'static #f) (cons 'used #f) (cons 'volatile #f))))
      (define decl (make-tree 'function_decl #:type fnty
                              #:attrs (list (cons 'uid uid) (cons 'name name) (cons 'result result) (cons 'arguments (pvector-empty))
                                            (cons 'artificial #t) (cons 'ignored #t) (cons 'static #t) (cons 'public #f) (cons 'external #f)
                                            (cons 'used #t) (cons 'addressable #f) (cons 'readonly #f) (cons 'register #f) (cons 'volatile #f)
                                            (cons 'size #f) (cons 'size-unit #f) (cons 'attributes '())
                                            ;; GCC 15's symtab uid counts every symbol, variables too,
                                            ;; one ahead of the order; GCC 12's cgraph uid counts functions
                                            (cons 'cgraph-uid (if (>= (gcc-major-version st) 15)
                                                                  (add1 (next-attr (unbox known) 'symbol-order))
                                                                  (next-attr (unbox known) 'cgraph-uid)))
                                            (cons 'symbol-order (next-attr (unbox known) 'symbol-order)))))
      (set-box! known (append (unbox known) (list decl)))
      (define body (make-tree 'statement_list #:type (void-type st)
                              #:attrs (list (cons 'side-effects #t) (cons 'stmts (list->pvector calls)))))
      (set! new (append new (list (cons decl body))))
      (values decl (for/fold ([st st]) ([k (in-list '(static-ctor uninlinable defined added-during-ipa))])
                     (set-decl-flag st decl k #t)))))
  ;; build_call_expr (FN, ARGS) with FN's address of type PTR-TYPE
  (define (call st fn ret args fnptr)
    (values (make-tree 'call_expr #:type ret
                       #:ops (append (list (build-int-cst st (sizetype st) (+ 3 (length args)))
                                           (make-tree 'addr_expr #:type fnptr #:ops (list fn) #:attrs (list (cons 'constant #t)))
                                           #f)
                                     args)
                       #:attrs (list (cons 'flags 0) (cons 'side-effects #t)))
            st))
  ;; build_cxa_dtor_registrations
  (define-values (st2 ctors1)
    (cond
      [(null? dtors0) (values st1 ctors0)]
      [else
       (define ptr (ptr-type st1))
       (let*-values ([(dtor-fnty st) (function-type st1 (void-type st1) (list ptr))]
                     [(dtor-ptr st) (pointer-to st dtor-fnty)]
                     [(atexit-ty st) (function-type st (integer-type st) (list dtor-ptr ptr ptr))]
                     [(atexit-ptr st) (pointer-to st atexit-ty)]
                     [(auid st) (fresh-uid st)]
                     [(huid st) (fresh-uid st)])
         (define atexit
           (make-tree 'function_decl #:type atexit-ty
                      #:attrs (list (cons 'uid auid) (cons 'name "__cxa_atexit") (cons 'public #t) (cons 'external #t)
                                    (cons 'artificial #t) (cons 'ignored #f) (cons 'static #f) (cons 'used #t) (cons 'addressable #t)
                                    (cons 'readonly #f) (cons 'register #f) (cons 'volatile #f) (cons 'result #f)
                                    (cons 'arguments (pvector-empty)) (cons 'size #f) (cons 'size-unit #f) (cons 'attributes '()))))
         (define dso
           (make-tree 'var_decl #:type ptr
                      #:attrs (list (cons 'uid huid) (cons 'name "__dso_handle") (cons 'public #t) (cons 'external #t)
                                    (cons 'artificial #t) (cons 'ignored #f) (cons 'static #f) (cons 'used #t) (cons 'addressable #t)
                                    (cons 'readonly #f) (cons 'register #f) (cons 'volatile #f) (cons 'not-gimple-reg #f) (cons 'initial #f)
                                    (cons 'size (build-int-cst st (sizetype st) 64)) (cons 'size-unit (build-int-cst st (sizetype st) 8)))))
         (define dso-ptr (make-tree 'addr_expr #:type ptr #:ops (list dso) #:attrs (list (cons 'constant #t))))
         (define-values (calls st*)
           (for/fold ([acc '()] [st st] #:result (values (reverse acc) st)) ([d (in-list (by-uid dtors0))])
             (define-values (c st1) (call st atexit (integer-type st)
                                          (list (make-tree 'addr_expr #:type ptr #:ops (list d) #:attrs (list (cons 'constant #t)))
                                                (build-int-cst st ptr 0)
                                                dso-ptr)
                                          atexit-ptr))
             (values (cons c acc) (set-decl-flag st1 d 'cdtor-cleared #t))))
         (define-values (reg st**) (build-ctor st* calls))
         (values st** (append ctors0 (list reg))))]))
  ;; build_cdtor (ctor_p): one group of the default priority
  (define st3
    (cond
      [(< (length ctors1) 2) st2]
      [else
       (define-values (calls st*)
         (for/fold ([acc '()] [st st2] #:result (values (reverse acc) st)) ([d (in-list (by-uid ctors1))])
           (define-values (fp st1) (pointer-to st (tree-type d)))
           (define-values (c st2) (call st1 d (void-type st1) '() fp))
           (values (cons c acc) (set-decl-flag st2 d 'cdtor-cleared #t))))
       (define-values (_d st**) (build-ctor st* calls))
       st**]))
  (values st3 new))

;; %.5d
(define (~r5 n) (let ([s (number->string n)]) (string-append (make-string (max 0 (- 5 (string-length s))) #\0) s)))
