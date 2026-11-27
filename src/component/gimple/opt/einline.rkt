#lang racket/base

;; ============================================================
;; opt: pass_early_inline (gcc/ipa-inline.cc early_inliner), 12.5 and
;; 15.2, at -O1
;; ============================================================
;;
;; early_inline_small_functions walks the callees list (newest edge
;; first: the calls in reverse statement order) once
;; (param_early_inliner_max_iterations is 1).  A call is inlined when
;; - the callee's body has gone through the early passes already (a
;;   summary exists: do_per_function_toporder visits callees first) and
;;   the call is not recursive;
; - the callee is DECL_DECLARED_INLINE_P (flag_inline_small_functions and
;;   flag_inline_functions are off at -O1) and inlinable (not noinline /
;;   DECL_UNINLINABLE);
;; - want_early_inline_function_p: DECL_DISREGARD_INLINE_LIMITS, or
;;   min growth <= param_early_inlining_insns (6) and growth <=
;;   param_max_inline_insns_size (0), or the edge is maybe hot, growth <=
;;   6 and, with N calls in the callee (num_calls: direct calls to
;;   functions that are not inexpensive builtins), growth * (N + 1) <= 6.
;;   Growth is the callee's size in the inlined context (estimate_edge_size,
;;   the ipa-fnsummary entries of opt/ipa.rkt's summarize) minus the call
;;   statement's size (estimate_num_insns).
;; optimize_inline_calls then expands the chosen calls (opt/inline.rkt),
;; with TODO_update_ssa | TODO_cleanup_cfg; the dump has "Iterations: N"
;; first, then update_ssa's symbol block and the CFG cleanup's lines.
;;
;; inline_always_inline_functions comes first: the always_inline
;; (DECL_DISREGARD_INLINE_LIMITS) callees are inlined without the
;; declared-inline and growth tests, and "Iterations" counts only the
;; incremental walk after it; GCC 12 does no incremental inlining (and
;; prints no "Iterations") in an always_inline function.  Both steps' calls
;; are expanded together (GCC expands the first step's before the walk; a
;; call inside such a body that the walk would take is an error).
;; The size entries' nonconst predicates ("parameter changed", known false
;; for an invariant argument) are ported in opt/ipa.rkt.  Not ported: the
;; block predicates (ipa-fnsummary conditions on parameters deciding
;; which blocks execute: every entry counts as executed),
;; inline_forbidden_p (alloca,
;; setjmp, va_start, ...), can_inline_edge_by_limits_p (stack and large
;; function growth), the profile-based hotness of the edge (a cold caller
;; or callee is not hot; everything else is), flatten.
;;
;; (early-inline st fndecl cfg) -> (values cfg st); the new local
;; declarations are left in the 'added-locals flag; the bodies of the
;; finished functions come from the early-bodies parameter (decl uid ->
;; (vector decl cfg locals ssa-version))
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "fnspec.rkt"
         "inline.rkt"
         (only-in "ipa.rkt" summarize estimate-num-insns fsum-min-size fsum-inlined-size fsum-calls))

(provide early-inline early-bodies)

(define early-bodies (make-parameter (hasheqv)))

(define param-early-inlining-insns 6)
(define param-max-inline-insns-size 0)

(define (attrs d) (let ([a (and d (tree-attr d 'attributes #f))]) (if (list? a) a '())))

;; is_inexpensive_builtin
(define inexpensive-codes
  '("BUILT_IN_ABS" "BUILT_IN_LABS" "BUILT_IN_LLABS" "BUILT_IN_IMAXABS" "BUILT_IN_ASSUME_ALIGNED"
    "BUILT_IN_BSWAP16" "BUILT_IN_BSWAP32" "BUILT_IN_BSWAP64" "BUILT_IN_BSWAP128"
    "BUILT_IN_CLZ" "BUILT_IN_CLZIMAX" "BUILT_IN_CLZL" "BUILT_IN_CLZLL"
    "BUILT_IN_CTZ" "BUILT_IN_CTZIMAX" "BUILT_IN_CTZL" "BUILT_IN_CTZLL"
    "BUILT_IN_FFS" "BUILT_IN_FFSIMAX" "BUILT_IN_FFSL" "BUILT_IN_FFSLL"
    "BUILT_IN_POPCOUNT" "BUILT_IN_POPCOUNTIMAX" "BUILT_IN_POPCOUNTL" "BUILT_IN_POPCOUNTLL"
    "BUILT_IN_PARITY" "BUILT_IN_PARITYIMAX" "BUILT_IN_PARITYL" "BUILT_IN_PARITYLL"
    "BUILT_IN_CLRSB" "BUILT_IN_CLRSBIMAX" "BUILT_IN_CLRSBL" "BUILT_IN_CLRSBLL"
    "BUILT_IN_FRAME_ADDRESS" "BUILT_IN_VA_END" "BUILT_IN_STACK_SAVE" "BUILT_IN_STACK_RESTORE"
    "BUILT_IN_EXPECT" "BUILT_IN_EXPECT_WITH_PROBABILITY" "BUILT_IN_ASSUME_ALIGNED"
    "BUILT_IN_CONSTANT_P" "BUILT_IN_OBJECT_SIZE" "BUILT_IN_DYNAMIC_OBJECT_SIZE"
    "BUILT_IN_UNREACHABLE" "BUILT_IN_UNREACHABLE_TRAP" "BUILT_IN_PREFETCH"
    "BUILT_IN_RETURN" "BUILT_IN_AGGREGATE_INCOMING_ADDRESS" "BUILT_IN_APPLY_ARGS"
    "BUILT_IN_EH_FILTER" "BUILT_IN_EH_POINTER" "BUILT_IN_EH_COPY_VALUES"))
(define (inexpensive-builtin? d)
  (define b (and d (tree-attr d 'built-in #f)))
  (or (equal? b "md") (and (string? b) (member b inexpensive-codes) #t)))

;; num_calls
(define (num-calls ccfg)
  (for*/sum ([bb (in-pvector (cfg-bbs ccfg))] [g (in-pvector (GBlock-stmts (cfg-block ccfg bb)))])
    (define d (and (gcall? g) (not (gcall-internal? g)) (gcall-fndecl g)))
    (if (and d (not (inexpensive-builtin? d))) 1 0)))

(define (early-inline st fndecl cfg)
  (cond
    ;; a function the cdtor merge adds during IPA (cgraph_node::add_new_function)
    ;; finds ipa_node_params_sum allocated: early_inliner returns at once
    [(decl-flag st fndecl 'added-during-ipa #f) (values (cfg-clear-messages cfg) st)]
    [else
     (define bodies (early-bodies))
     (define st0 (gs-set-fndecl st fndecl))
     (define calls
       (for*/list ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))]
                   #:when (and (gcall? g) (not (gcall-internal? g)) (gcall-fndecl g)))
         g))
     (define cold? (and (member "cold" (attrs fndecl)) #t))
     (define (disregard? d) (or (tree-attr d 'disregard-inline-limits #f) (member "always_inline" (attrs d))))
     (define (rec-of g) (hash-ref bodies (decl-uid (gcall-fndecl g)) #f))
     ;; inline_always_inline_functions: the DECL_DISREGARD_INLINE_LIMITS
     ;; callees that can_early_inline_edge_p accepts, callees list order
     (define always
       (for/list ([g (in-list (reverse calls))]
                  #:when (let ([rec (rec-of g)])
                           (and rec (disregard? (vector-ref rec 0)) (can-early-inline? st0 fndecl g rec))))
         g))
     ;; GCC 12: no incremental inlining into an always_inline function (and
     ;; no "Iterations" line)
     (define incremental? (not (and (< (gcc-major-version st0) 13) (disregard? fndecl) (member "always_inline" (attrs fndecl)))))
     ;; early_inline_small_functions: the callees list, newest edge first;
     ;; the always_inline calls are already inlined
     (define small
       (if incremental?
           (for/list ([g (in-list (reverse calls))]
                      #:unless (memq g always)
                      #:when (let ([rec (rec-of g)]) (and rec (want? st0 fndecl g rec cold?))))
             g)
           '()))
     ;; GCC expands the always_inline bodies first (optimize_inline_calls)
     ;; and then walks the callees again, the inlined bodies' calls included:
     ;; a call there that the walk could take is not ported
     (when incremental?
       (for ([g (in-list always)])
         (define ccfg (vector-ref (rec-of g) 1))
         (when (for*/or ([bb (in-pvector (cfg-bbs ccfg))] [h (in-pvector (GBlock-stmts (cfg-block ccfg bb)))])
                 (and (gcall? h) (not (gcall-internal? h)) (gcall-fndecl h)
                      (let ([rec (hash-ref bodies (decl-uid (gcall-fndecl h)) #f)]) (and rec (want? st0 fndecl h rec cold?)))))
           (error 'early-inline "a call inside an inlined always_inline body that the incremental walk would inline is not ported"))))
     (define chosen (for/list ([g (in-list (reverse calls))] #:when (or (memq g always) (memq g small))) g))
     (define c0 (if incremental?
                    (cfg-add-message (cfg-clear-messages cfg) (format "Iterations: ~a" (if (null? small) 0 1)))
                    (cfg-clear-messages cfg)))
     (cond
       [(null? chosen) (values c0 st)]
       [else
        (define plan (for/hasheqv ([g (in-list chosen)]) (let ([rec (hash-ref bodies (decl-uid (gcall-fndecl g)))]) (values (decl-uid (vector-ref rec 0)) rec))))
        (define locals0 (decl-flag st fndecl 'local-decls (pvector-empty)))
        (define-values (c1 locals1 st1)
          (inline-calls st fndecl c0 locals0 plan #:call-ok? (lambda (g) (and (memq g chosen) #t)) #:ssa-dump? #t))
        ;; the new local declarations (add_local_decl), after the existing ones
        (define added (for/list ([v (in-pvector locals1)] [i (in-naturals)] #:when (>= i (pvector-length locals0))) v))
        ;; optimize_inline_calls returns TODO_remove_unused_locals too: the
        ;; driver prunes the local declarations when 'einline-inlined is set
        (values c1 (set-decl-flag (set-decl-flag st1 fndecl 'added-locals (append (decl-flag st1 fndecl 'added-locals '()) added))
                                  fndecl 'einline-inlined #t))])]))

;; can_early_inline_edge_p (the callee's early passes are done: REC exists)
(define (can-early-inline? st fndecl g rec)
  (define callee (vector-ref rec 0))
  (define a (attrs callee))
  (cond
    [(= (decl-uid callee) (decl-uid fndecl)) #f]
    [(or (tree-attr callee 'uninlinable #f) (member "noinline" a) (decl-flag st callee 'uninlinable #f)) #f]
    [else #t]))

;; can_early_inline_edge_p + want_early_inline_function_p
(define (want? st fndecl g rec cold?)
  (define callee (vector-ref rec 0))
  (define ccfg (vector-ref rec 1))
  (define a (attrs callee))
  (cond
    [(= (decl-uid callee) (decl-uid fndecl)) #f]                          ; recursive
    [(not (or (tree-attr callee 'declared-inline #f) (tree-attr (gcall-fndecl g) 'declared-inline #f))) #f]
    [(or (tree-attr callee 'uninlinable #f) (member "noinline" a) (decl-flag st callee 'uninlinable #f)) #f]
    [(or (tree-attr callee 'disregard-inline-limits #f) (member "always_inline" a)) #t]
    [else
     (define s (summarize st callee ccfg))
     (define call-size (estimate-num-insns st g))
     (define min-growth (- (fsum-min-size s) call-size))
     (cond
       [(> min-growth param-early-inlining-insns) #f]
       [else
        (define growth (- (fsum-inlined-size s (pvector->list (gcall-args g))) call-size))
        (define n (num-calls ccfg))
        (cond
          [(<= growth param-max-inline-insns-size) #t]
          [(or cold? (member "cold" a)) #f]                                  ; !maybe_hot_p
          [(> growth param-early-inlining-insns) #f]
          [(and (positive? n) (> (* growth (add1 n)) param-early-inlining-insns)) #f]
          [else #t])])]))
