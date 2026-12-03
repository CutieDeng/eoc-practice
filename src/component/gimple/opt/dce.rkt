#lang racket/base

;; ============================================================
;; opt: pass_cd_dce / pass_dce (gcc/tree-ssa-dce.cc) at -O1, where
;; pass_cd_dce runs perform_tree_ssa_dce (aggressive = optimize >= 2)
;; = plain dead code elimination
;; ============================================================
;;
;;   1. obviously necessary statements: labels, predicts, returns,
;;      conditions and switches (non-aggressive), statements with side
;;      effects or that alter control flow, stores that may clobber
;;      global memory (stmt_may_clobber_global_p), i.e. every store
;;      through a pointer (no points-to information);
;;   2. propagate_necessity: the SSA operands of a necessary statement,
;;      and for a necessary load / call / return with a VUSE the
;;      reaching stores: an unaliased declaration's load marks the
;;      clobbering definitions up to a covering one
;;      (mark_aliased_reaching_defs_necessary), anything else marks all
;;      reaching definitions except stores to unaliased declarations
;;      (mark_all_reaching_defs_necessary);
;;   3. eliminate_unnecessary_stmts: unnecessary statements removed
;;      (clobbers stay unless an operand died), unused call results
;;      dropped (the name released at that point of the walk), dead
;;      PHIs removed, degenerate virtual PHIs propagated (their uses in
;;      immediate-use order).  The blocks come from a freshly computed
;;      dominator tree (sons in block-chain order); GCC reuses the
;;      dominators when they are available, whose son order reflects
;;      earlier incremental updates (not modelled).
;; Something removed -> TODO_cleanup_cfg; GCC >= 15 also asks for
;; TODO_remove_unused_locals (the pass table carries that).
;;
;; Not ported: the aggressive (control dependence) mode, allocation
;; pairs (malloc/free, new/delete; an unused malloc result is dropped
;; here, GCC keeps it: is_removable_allocation_p), atomics, the
;; chain-overflow heuristic, debug statements.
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
         (only-in "generic-fold.rkt" with-gs gf-convert gf-build2 utype-for icst? commutative-code?))

(provide dce)

(define (dce st fndecl cfg0)
  (define st0 (gs-set-fndecl st fndecl))
  ;; GCC >= 13 keeps degenerate virtual PHIs in loop-closed SSA
  (define keep-degenerate-vphis?
    (and (>= (gcc-major-version st0) 13) (memq 'lcssa (decl-flag st0 fndecl 'loops-state '())) #t))
  (define cfg (cfg-clear-messages cfg0))
  (define m (gcfg->mfn cfg))
  (define dom (compute-dom (pvector-cons-left (pvector-cons-left (cfg-bbs cfg) EXIT) ENTRY) ENTRY
                           (lambda (i) (for/pvector ([e (in-pvector (cfg-succs cfg i))]) (GEdge-dest e)))))
  (define necessary (make-hasheqv))       ; id -> #t
  (define processed (make-hasheqv))       ; version -> #t
  (define worklist '())
  (define (mark-necessary! id add?)
    (unless (hash-ref necessary id #f)
      (hash-set! necessary id #t)
      (when add? (set! worklist (cons id worklist)))))
  (define (mark-operand-necessary! op)
    (define v (ssa-name-version op))
    (unless (hash-ref processed v #f)
      (hash-set! processed v #t)
      (define id (mfn-def m op))
      (when (and id (not (hash-ref necessary id #f)))
        (hash-set! necessary id #t)
        (set! worklist (cons id worklist)))))
  (define (clobber? g) (and (gassign? g) (tree-clobber-p (gassign-rhs1 g))))

  ;; find_obviously_necessary_stmts
  (for* ([bb (in-pvector (cfg-bbs cfg))] [id (in-list (mfn-stmts m bb))])
    (define g (mfn-stmt m id))
    (cond
      [(or (gpredict? g) (glabel? g)) (mark-necessary! id #f)]
      [(greturn? g) (mark-necessary! id #t)]
      [(and (gcall? g) (stmt-flag g 'ctrl-altering #f)) (mark-necessary! id #t)]
      [(or (gcond? g) (gswitch? g)) (mark-necessary! id #t)]
      [(and (clobber? g) (pair? (stmt-real-uses g))) (void)]
      [(or (stmt-has-side-effects? st0 g) (stmt-ends-bb? g)) (mark-necessary! id #t)]
      [(stmt-may-clobber-global? st0 g) (mark-necessary! id #t)]
      [else (void)]))

  ;; propagate_necessity (aggressive = false)
  (define (mark-aliased-reaching-defs! g ref)
    (define r (make-ao-ref st0 ref))
    (walk-aliased-vdefs st0 m r (stmt-vuse g)
                        (lambda (vdef)
                          (define did (mfn-def m vdef))
                          (define dg (mfn-stmt m did))
                          (unless (clobber? dg) (mark-operand-necessary! vdef))
                          (define lhs (stmt-get-lhs dg))
                          (cond
                            [(and lhs (not (ssa-name? lhs)))
                             (define-values (base off size max-size) (get-ref-base-and-extent st0 lhs))
                             (and (equal? base (ao-ref-base r))
                                  (or (and (= size max-size) (known-subrange? (ao-ref-offset r) (ao-ref-max-size r) off size))
                                      (equal? (ao-ref-ref r) lhs)))]
                            [else #f]))
                        1000))
  (define (mark-all-reaching-defs! g)
    (walk-aliased-vdefs st0 m #f (stmt-vuse g)
                        (lambda (vdef)
                          (define dg (mfn-stmt m (mfn-def m vdef)))
                          (cond
                            [(and (gassign? dg) (gassign-single-p st0 dg) (not (ref-may-be-aliased? st0 (gassign-lhs dg)))) #f]
                            [else (unless (clobber? dg) (mark-operand-necessary! vdef)) #f]))
                        1000))
  (define (memory-operand? t)
    (and t (not (ssa-name? t)) (not (is-gimple-min-invariant st0 t)) (not (eq? (tree-code t) 'constructor))))
  (let loop ()
    (unless (null? worklist)
      (define id (car worklist))
      (set! worklist (cdr worklist))
      (define g (mfn-stmt m id))
      (cond
        [(and (gphi? g) (not (ssa-virtual? (gphi-result g))))
         (for ([a (in-list (phi-ssa-args g))]) (mark-operand-necessary! (cdr a)))]
        [(gphi? g) (void)]
        [else
         (for ([u (in-list (stmt-real-uses g))]) (mark-operand-necessary! u))
         (when (stmt-vuse g)
           (cond
             [(gcall? g)
              (for ([a (in-pvector (gcall-args g))] #:when (memory-operand? a))
                (unless (ref-may-be-aliased? st0 a) (mark-aliased-reaching-defs! g a)))
              (mark-all-reaching-defs! g)]
             [(and (gassign? g) (gassign-single-p st0 g))
              (define rhs (gassign-rhs1 g))
              (when (memory-operand? rhs)
                (if (ref-may-be-aliased? st0 rhs) (mark-all-reaching-defs! g) (mark-aliased-reaching-defs! g rhs)))]
             [(greturn? g)
              (define rhs (greturn-retval g))
              (when (memory-operand? rhs)
                (if (ref-may-be-aliased? st0 rhs) (mark-all-reaching-defs! g) (mark-aliased-reaching-defs! g rhs)))]
             [else (void)]))])
      (loop)))

  ;; eliminate_unnecessary_stmts: get_all_dominated_blocks of the entry
  ;; block's successor (breadth first; et_set_father makes the son added
  ;; last, in block chain order, the first son), popped from the end
  (define something-changed #f)
  (define st-cur st0)                     ; names made by maybe_optimize_arith_overflow
  ;; maybe_optimize_arith_overflow: the IMAGPART of a .ADD / SUB / MUL_OVERFLOW
  ;; result is never used, its REALPART is: the call becomes the plain
  ;; arithmetic in the unsigned type (GCC 12 build_nonstandard_integer_type,
  ;; GCC 15 unsigned_type_for: the same type), COMPLEX_EXPR <RESULT, 0>,
  ;; gimplified as force_gimple_operand does (operand 0 first, inner first).
  ;; a constant result gives __complex__ (R, 0).  Not ported: debug uses
  (define (maybe-optimize-arith-overflow! id g subcode)
    (define lhs (gcall-lhs g))
    (define uses (if (ssa-name? lhs) (mfn-use-ids m lhs) '()))
    (when (and (pair? uses)
               (for/and ([u (in-list uses)])
                 (define ug (mfn-stmt m u))
                 (and (gassign? ug) (eq? (gassign-code ug) 'realpart_expr)
                      (let ([x (tree-operand (gassign-rhs1 ug) 0)]) (and (ssa-name? x) (ssa-name=? x lhs))))))
      (define ctype (tree-type lhs))
      (define type (type-type st-cur ctype))
      (define-values (result st1)
        (with-gs st-cur
          (lambda ()
            (define ut (utype-for type))
            (gf-convert type (gf-build2 subcode ut (gf-convert ut (pvector-ref (gcall-args g) 0))
                                        (gf-convert ut (pvector-ref (gcall-args g) 1)))))))
      (when (icst? result)
        ;; a constant: build_complex (CTYPE, RESULT, 0)
        (set! st-cur st1)
        (mfn-replace! m id (gassign (gcall-loc g) (hasheq) lhs 'complex_cst
                                    (make-tree 'complex_cst #:type ctype
                                               #:attrs (list (cons 'real result) (cons 'imag (build-int-cst st-cur type 0))))
                                    #f #f)))
      (unless (icst? result)
        (set! st-cur st1)
        (define loc (gcall-loc g))
        (define pre '())
        (define (val! x)
          (cond
            [(is-gimple-val st-cur x) x]
            [else
             (define r (rhs! x))
             (define-values (n st2) (make-ssa-name st-cur (tree-type x)))
             (set! st-cur st2)
             (set! pre (cons (assign n r) pre))
             n]))
        (define (rhs! x)
          (if (is-gimple-val st-cur x)
              x
              (make-tree (tree-code x) #:type (tree-type x)
                         #:ops (for/list ([i (in-range (tree-operand-length x))]) (val! (tree-operand x i))))))
        (define (assign n r)
          (define code (tree-code r))
          (cond
            [(is-gimple-val st-cur r) (gassign loc (hasheq) n code r #f #f)]
            [(= (tree-operand-length r) 1) (gassign loc (hasheq) n code (tree-operand r 0) #f #f)]
            ;; maybe_fold_stmt: the canonical operand order of a
            ;; commutative operation
            [(and (commutative-code? code) (tree-swap-operands-p st-cur (tree-operand r 0) (tree-operand r 1)))
             (gassign loc (hasheq) n code (tree-operand r 1) (tree-operand r 0) #f)]
            [else (gassign loc (hasheq) n code (tree-operand r 0) (tree-operand r 1) #f)]))
        (define re (val! result))
        (for ([ng (in-list (reverse pre))]) (mfn-insert-before! m id ng))
        (mfn-replace! m id (gassign loc (hasheq) lhs 'complex_expr re (build-int-cst st-cur type 0) #f)))))
  (define released '())                   ; release_ssa_name order, reversed
  (define (release! g)
    (define vd (and (not (gphi? g)) (stmt-vdef g)))
    (for ([d (in-list (if (gphi? g) (list (gphi-result g)) (append (if vd (list vd) '()) (let ([l (stmt-ssa-lhs g)]) (if l (list l) '())))))])
      (set! released (cons (ssa-name-version d) released))))
  (define chain-pos (for/hasheqv ([b (in-pvector (cfg-bbs cfg))] [i (in-naturals)]) (values b i)))
  ;; the dominator tree GCC kept from an earlier pass (passes.rkt
  ;; 'dom-sons-kept: sons newest first) when it is the current one; else a
  ;; fresh computation (et_set_father in block chain order: the last block
  ;; in the chain is the first son)
  (define kept
    (let ([k (decl-flag st0 fndecl 'dom-sons-kept #f)])
      (and k (equal? (car k) (cfg-shape cfg)) (cdr k))))
  (define (fresh-sons bb)
    (sort (for/list ([c (in-pvector (dom-children dom (dom-index dom bb)))]) (dom-node dom c))
          > #:key (lambda (b) (hash-ref chain-pos b -1))))
  (define kept-ok?
    (and kept
         (for/and ([b (in-pvector (cfg-bbs cfg))] #:when (dom-index dom b))
           ;; EXIT is no node of GCC's tree (calculate_dominance_info
           ;; attaches FOR_EACH_BB_FN blocks only)
           (define fs (filter (lambda (x) (not (= x EXIT))) (fresh-sons b)))
           (define ks (hash-ref kept b '()))
           (and (= (length fs) (length ks)) (for/and ([x (in-list fs)]) (memv x ks)) #t))))
  (define blocks
    (let ([root (GEdge-dest (pvector-first (cfg-succs cfg ENTRY)))])
      (let bfs ([queue (list root)] [acc '()])
        (cond
          [(null? queue) acc]                          ; ACC is the reverse of the BFS order
          [else
           (define bb (car queue))
           (define sons (if kept-ok? (hash-ref kept bb '()) (fresh-sons bb)))
           (bfs (append (cdr queue) sons) (cons bb acc))]))))
  (for ([bb (in-list blocks)] #:unless (= bb EXIT))
    (let loop ([id (mfn-last m bb)])
      (when id
        (define prev (mfn-prev m id))
        (define g (mfn-stmt m id))
        (cond
          [(not (hash-ref necessary id #f))
           (define keep-clobber?
             (and (clobber? g)
                  (not (for/or ([u (in-list (stmt-real-uses g))])
                         (and (not (ssa-default-def? u)) (not (hash-ref processed (ssa-name-version u) #f)))))))
           (unless keep-clobber?
             (set! something-changed #t)
             (release! g)
             (mfn-unlink-vdef! m id)
             (mfn-remove! m id))]
          [(and (gcall? g) (ssa-name? (gcall-lhs g)) (not (hash-ref processed (ssa-name-version (gcall-lhs g)) #f)))
           ;; "Deleting LHS of call": gimple_call_set_lhs (NULL), then
           ;; release_ssa_name at this point of the walk
           (set! something-changed #t)
           (mfn-replace! m id (gcall (gcall-loc g) (gcall-flags g) #f (gcall-fn g) (gcall-args g) (gcall-fntype g) (gcall-internal? g) (gcall-ecf g)))
           (set! released (cons (ssa-name-version (gcall-lhs g)) released))]
          [(and (gcall? g) (gcall-internal? g) (gcall-fn g)
                (assoc (tree-attr (gcall-fn g) 'internal-fn #f)
                       '(("ADD_OVERFLOW" . plus_expr) ("SUB_OVERFLOW" . minus_expr) ("MUL_OVERFLOW" . mult_expr))))
           => (lambda (p) (maybe-optimize-arith-overflow! id g (cdr p)))]
          [else (void)])
        (loop prev)))
    ;; remove_dead_phis
    (for ([pid (in-list (mfn-phis m bb))])
      (define ph (mfn-stmt m pid))
      (define res (gphi-result ph))
      (define nec?
        (cond
          [(ssa-virtual? res)
           (define args (map cdr (pvector->list (gphi-args ph))))
           (cond
             [(and (not keep-degenerate-vphis?) (for/and ([a (in-list (cdr args))]) (equal? a (car args))))
              ;; degenerate: its uses take the argument
              (define vuse (car args))
              ;; FOR_EACH_IMM_USE_STMT order
              (for ([uid (in-list (mfn-imm-uses m res))])
                (define ug (mfn-stmt m uid))
                (define (f t) (if (and (ssa-name? t) (ssa-name=? t res)) vuse t))
                (mfn-replace! m uid
                              (cond
                                [(gphi? ug) (phi-set-args ug (for/pvector ([a (in-pvector (gphi-args ug))]) (cons (car a) (f (cdr a)))))]
                                [(stmt-vuse ug) (stmt-set-flag ug 'vuse (f (stmt-vuse ug)))]
                                [else ug])))
              (hash-ref necessary pid #f)]
             [else #t])]
          [else (hash-ref necessary pid #f)]))
      (unless nec?
        (set! something-changed #t)
        (release! ph)
        (mfn-remove! m pid))))
  (define cfg1 (mfn->gcfg m))
  (define st1 (for/fold ([st st-cur]) ([v (in-list (reverse released))]) (ssa-queue-release st v)))
  (if something-changed (cleanup-tree-cfg st1 cfg1 print-cond-rhs) (values cfg1 st1)))
