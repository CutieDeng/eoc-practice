#lang racket/base

;; ============================================================
;; opt: the frame of the loop optimizer pipeline (gcc/tree-ssa-loop.cc
;; pass_tree_loop / pass_tree_loop_init / pass_tree_no_loop) and the
;; loop-closed SSA form (gcc/tree-ssa-loop-manip.cc)
;; ============================================================
;;
;; Loop state between passes is a decl flag of the function:
;;   'loop-pipeline : #t once pass_tree_loop's gate held (the function
;;                    had a loop); the loop sub-passes and pass_tree_no_loop
;;                    gate on it
;;   'loops-state   : list of the loops_state flags that are set beyond
;;                    LOOPS_MAY_HAVE_MULTIPLE_LATCHES:
;;                    'preheaders 'simple-latches 'lcssa 'scev
;;                    (cleanup_tree_cfg protects preheaders / latches by
;;                    it and does not compact blocks while 'scev is set)
;;
;;   (function-has-loops? cfg)            gate_loop: number_of_loops > 1
;;   (in-loop-pipeline? st decl cfg)      gate of the sub-passes
;;   (not-in-loop-pipeline? st decl cfg)  gate of pass_tree_no_loop
;;   (no-loop-pass st decl cfg)           pass_tree_no_loop (provides PROP_loop_opts_done)
;;   (loop-opts-done? st decl)            PROP_loop_opts_done (set by loopdone / no_loop)
;;   (loop-pass st decl cfg)              pass_tree_loop (no execute)
;;   (loop-init-pass st decl cfg)         pass_tree_loop_init:
;;     loop_optimizer_init (LOOPS_NORMAL | LOOPS_HAVE_RECORDED_EXITS),
;;     rewrite_into_loop_closed_ssa (NULL, TODO_update_ssa), scev_initialize
;;   (rewrite-into-loop-closed-ssa st decl cfg) -> (values cfg st)
;;   (loop-done-pass st decl cfg)         pass_tree_loop_done:
;;     loop_optimizer_finalize (fn, true): clean_up_loop_closed_phi, the
;;     loops state back to LOOPS_MAY_HAVE_MULTIPLE_LATCHES; TODO_cleanup_cfg
;;
;; TODO_update_address_taken at the start of loopinit: passes.rkt
;; (todo-address-taken-start, addresses-taken.rkt).
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "ssa-ops.rkt"
         (only-in "mfn.rkt" stmt-use-names stmt-def-names)
         (only-in "range-info.rkt" copy-range-info)
         "loops.rkt"
         "gcc-sort.rkt"
         "update-ssa.rkt"
         (only-in "../print.rkt" print-cond-rhs))

(provide function-has-loops? in-loop-pipeline? not-in-loop-pipeline? no-loop-pass loop-opts-done? loop-pass loop-init-pass loop-done-pass
         rewrite-into-loop-closed-ssa loops-state set-loops-state set-use-everywhere)

(define (loops-state st decl) (decl-flag st decl 'loops-state '()))
(define (set-loops-state st decl flags) (set-decl-flag st decl 'loops-state flags))

(define (function-has-loops? cfg)
  (define-values (loops _b) (find-loops cfg (dom-of cfg)))
  (pair? loops))
(define (in-loop-pipeline? st decl cfg) (decl-flag st decl 'loop-pipeline #f))
(define (not-in-loop-pipeline? st decl cfg) (not (in-loop-pipeline? st decl cfg)))
(define (loop-opts-done? st decl) (decl-flag st decl 'loop-opts-done #f))
(define (no-loop-pass st decl cfg) (values cfg (set-decl-flag st decl 'loop-opts-done #t)))

(define (loop-pass st decl cfg)
  (values (cfg-clear-messages cfg) (set-decl-flag st decl 'loop-pipeline #t)))

(define (loop-init-pass st0 decl cfg0)
  (define-values (cfg1 st) (normalize-loops/st (gs-set-fndecl st0 decl) (cfg-clear-messages cfg0)))
  (define-values (cfg2 st2) (rewrite-into-loop-closed-ssa st decl cfg1))
  (values cfg2 (set-loops-state st2 decl '(preheaders simple-latches recorded-exits lcssa scev))))

;; ------------------------------------------------------------
;; rewrite_into_loop_closed_ssa_1 (NULL, TODO_update_ssa, SSA_OP_ALL_USES)
;; ------------------------------------------------------------

(define (rewrite-into-loop-closed-ssa st0 decl cfg)
  (define st st0)
  (define dom (dom-of cfg))
  (define-values (loops _b) (find-loops cfg dom))
  (define (block-phis bb) (GBlock-phis (cfg-block cfg bb)))
  (define (block-stmts bb) (GBlock-stmts (cfg-block cfg bb)))
  ;; definition block of every SSA name
  (define def-bb (make-hasheqv))
  (for ([bb (in-pvector (cfg-bbs cfg))])
    (for ([ph (in-pvector (block-phis bb))]) (hash-set! def-bb (ssa-name-version (gphi-result ph)) bb))
    (for* ([g (in-pvector (block-stmts bb))] [d (in-list (stmt-def-names g))]) (hash-set! def-bb (ssa-name-version d) bb)))
  (define (loop-father bb) (loop-of loops bb))        ; #f = the root
  (define (loop-by-num n) (findf (lambda (l) (= (Loop-num l) n)) loops))
  (define (depth l) (if l (Loop-depth l) 0))
  (define (outer l) (and l (Loop-parent l) (loop-by-num (Loop-parent l))))
  (define (inside? l bb) (or (not l) (loop-inside? l bb)))
  ;; flow_loop_nested_p (OUTER, LOOP): LOOP is strictly inside OUTER
  (define (nested? o l) (and l (let up ([x (outer l)]) (cond [(not x) (not o)] [(and o (= (Loop-num x) (Loop-num o))) #t] [else (up (outer x))]))))
  (define (same? a b) (or (and (not a) (not b)) (and a b (= (Loop-num a) (Loop-num b)))))
  (define (superloop-at-depth l d) (if (<= (depth l) d) l (superloop-at-depth (outer l) d)))
  ;; find_sibling_superloop
  (define (sibling-superloop use-loop def-loop)
    (define ud (depth use-loop)) (define dd (depth def-loop))
    (define u (if (> ud dd) (superloop-at-depth use-loop dd) use-loop))
    (define d (if (> dd ud) (superloop-at-depth def-loop ud) def-loop))
    (let loop ([u u] [d d])
      (if (same? (outer u) (outer d)) u (loop (outer u) (outer d)))))
  ;; find_uses_to_rename: blocks in chain order, the PHI arguments of the
  ;; successors first, then the statements
  (define use-blocks (make-hasheqv))
  (define names (make-hasheqv))
  ;; GCC <= 12 renames the real uses only (SSA_OP_USE), GCC >= 13 the
  ;; virtual operands too (SSA_OP_ALL_USES)
  (define virtuals? (>= (gcc-major-version st0) 13))
  (define (use! bb t)
    (when (and (ssa-name? t) (or virtuals? (not (ssa-virtual? t))))
      (define d (hash-ref def-bb (ssa-name-version t) #f))
      (define dl (and d (loop-father d)))
      (when (and dl (not (inside? dl bb)))
        (hash-set! names (ssa-name-version t) t)
        (hash-set! use-blocks (ssa-name-version t) (intbits-set (hash-ref use-blocks (ssa-name-version t) intbits-empty) bb)))))
  (for ([bb (in-pvector (cfg-bbs cfg))])
    (for* ([e (in-pvector (cfg-succs cfg bb))]
           #:when (cfg-block cfg (GEdge-dest e))
           [ph (in-pvector (block-phis (GEdge-dest e)))])
      (define a (for/first ([a (in-pvector (gphi-args ph))] #:when (= (car a) bb)) (cdr a)))
      (when a (use! bb a)))
    (for* ([g (in-pvector (block-stmts bb))] [u (in-list (stmt-use-names g))]) (use! bb u)))
  (cond
    [(zero? (hash-count names)) (values cfg st)]
    [else
     ;; add_exit_phis: GCC >= 13 sorts the (definition loop, version) pairs
     ;; by loop number with gcc_qsort (not stable: equal loops in a leaf of
     ;; 4 or 5 change order); GCC 12 takes the names in version order
     (define sorted
       (if virtuals?
           (map cdr (gcc-qsort (for/list ([v (in-list (sort (hash-keys names) <))])
                                 (cons (Loop-num (loop-father (hash-ref def-bb v))) v))
                               (lambda (a b) (- (car a) (car b)))))
           (sort (hash-keys names) <)))
     (define table '())
     (define multiple? #f)
     (define stamp (cfg-next-stamp cfg))
     (define (fresh-stamp!) (begin0 stamp (set! stamp (add1 stamp))))
     (for ([v (in-list sorted)])
       (define var (hash-ref names v))
       (define d (hash-ref def-bb v))
       (define def-loop (loop-father d))
       (define def-loop-exits
         (let up ([l def-loop] [s intbits-empty])
           (if (not l) s (up (outer l) (for/fold ([s s]) ([e (in-list (loop-exits cfg l))]) (intbits-set s (cdr e)))))))
       ;; compute_live_loop_exits
       (define live intbits-empty)
       (define work '())
       (for ([u (in-list (intbits->list (hash-ref use-blocks v)))])
         (define ul (loop-father u))
         (define ub (if (nested? ul def-loop) u (Loop-header (sibling-superloop ul def-loop))))
         (unless (intbits-ref live ub) (set! live (intbits-set live ub)) (set! work (cons ub work))))
       (let loop ()
         (unless (null? work)
           (define bb (car work)) (set! work (cdr work))
           (for ([p0 (in-pvector (cfg-preds cfg bb))])
             (define pl (loop-father p0))
             (define stop?
               (and (>= (depth pl) (depth def-loop))
                    (same? (if (> (depth pl) (depth def-loop)) (superloop-at-depth pl (depth def-loop)) pl) def-loop)))
             (unless stop?
               (define p (if (and (< (depth pl) (depth def-loop)) (not (nested? pl def-loop)))
                             (Loop-header (sibling-superloop pl def-loop))
                             p0))
               (define visited (intbits-ref live p))
               (set! live (intbits-set live p))
               (unless (or visited (dominates? dom bb p))
                 (set! work (cons p work)))))
           (loop)))
       (define exits (for/list ([b (in-list (intbits->list live))] #:when (intbits-ref def-loop-exits b)) b))
       (when (> (length exits) 1) (set! multiple? #t))
       ;; add_exit_phi: create_phi_node + create_new_def_for, one argument per predecessor
       (for ([x (in-list exits)])
         (define-values (n st1)
           (if (ssa-name-var var) (make-ssa-name st (ssa-name-var var)) (make-ssa-name st (tree-type var) #:name (tree-attr var 'identifier #f))))
         (set! st (copy-range-info st1 decl var n))
         (set! table (cons (cons n var) table))
         (define b (cfg-block cfg x))
         (define preds (cfg-preds cfg x))
         (set! cfg (set-block cfg (block-set-phis b (pvector-cons-right
                                                     (GBlock-phis b)
                                                     (gphi #f (hasheq 'arg-stamps (for/pvector ([p (in-pvector preds)]) (fresh-stamp!)))
                                                           (ssa-name-var var) n (for/pvector ([p (in-pvector preds)]) (cons p var)))))))))
     ;; GCC >= 13: TODO_update_ssa only when a name needed several LC PHIs
     ;; (need_phis_p), else TODO_update_ssa_no_phi; GCC 12 always TODO_update_ssa
     (update-ssa st decl cfg (reverse table) #:phis? (or (not virtuals?) multiple?))]))

;; ------------------------------------------------------------
;; pass_tree_loop_done
;; ------------------------------------------------------------

(define (loop-done-pass st0 decl cfg0)
  (define st (gs-set-fndecl st0 decl))
  (define cfg (cfg-clear-messages cfg0))
  (define state (loops-state st decl))
  ;; free_numbers_of_iterations_estimates, scev_finalize, then
  ;; loop_optimizer_finalize (fn, true)
  (define-values (cfg1 st1)
    (if (and (memq 'lcssa state) (memq 'recorded-exits state))
        (clean-up-loop-closed-phi st cfg)
        (values cfg st)))
  (define st2 (set-decl-flag (set-loops-state st1 decl '()) decl 'loop-opts-done #t))
  (cleanup-tree-cfg st2 cfg1 print-cond-rhs))

;; get_loop_exit_edges with LOOPS_HAVE_RECORDED_EXITS: record_loop_exits
;; (at loopinit) links each exit at the head of the loop's list while
;; walking the blocks in layout order, so the list runs backwards; the
;; fixtures' exits are not re-recorded afterwards
(define (recorded-exits cfg l)
  (reverse
   (for*/list ([bb (in-pvector (cfg-bbs cfg))] #:when (loop-inside? l bb)
               [e (in-pvector (cfg-succs cfg bb))] #:unless (loop-inside? l (GEdge-dest e)))
     (cons bb (GEdge-dest e)))))

;; FOR_EACH_IMM_USE_STMT (stmt, iter, LHS) FOR_EACH_IMM_USE_ON_STMT
;; SET_USE (use_p, RHS): only the replaced operands move, each to the head
;; of RHS's list, the uses taken newest first (the oldest ends up most
;; recent); the statements' other uses keep their places
(define (set-use-everywhere st cfg lhs rhs)
  (define v (ssa-name-version lhs))
  (define (is-lhs? t) (and (ssa-name? t) (= (ssa-name-version t) v)))
  (define sites
    (for*/fold ([acc '()]) ([bb (in-pvector (cfg-bbs cfg))])
      (define b (cfg-block cfg bb))
      (define acc1
        (for/fold ([acc acc]) ([ph (in-pvector (GBlock-phis b))] [k (in-naturals)])
          (define sts (or (phi-arg-stamps ph) (pvector-empty)))
          (for/fold ([acc acc]) ([a (in-pvector (gphi-args ph))] [j (in-naturals)] #:when (is-lhs? (cdr a)))
            (cons (list (or (and (< j (pvector-length sts)) (pvector-ref sts j)) 0) 'phi bb k j) acc))))
      (for/fold ([acc acc1]) ([g (in-pvector (GBlock-stmts b))] [k (in-naturals)]
                              #:when (for/or ([u (in-list (stmt-use-names g))]) (is-lhs? u)))
        (cons (list (or (use-stamp-of g lhs) 0) 'stmt bb k) acc))))
  (define n0 (cfg-next-stamp cfg))
  (define order (for/hash ([s (in-list (sort sites > #:key car))] [r (in-naturals)]) (values (cdr s) (+ n0 r))))
  (for/fold ([c cfg]) ([bb (in-pvector (cfg-bbs cfg))])
    (define b (cfg-block c bb))
    (define phis*
      (for/pvector ([ph (in-pvector (GBlock-phis b))] [k (in-naturals)])
        (define sts0 (or (phi-arg-stamps ph) (for/pvector ([a (in-pvector (gphi-args ph))]) #f)))
        (define-values (args sts)
          (for/fold ([args (gphi-args ph)] [sts sts0]) ([a (in-pvector (gphi-args ph))] [j (in-naturals)] #:when (is-lhs? (cdr a)))
            (values (pvector-set args j (cons (car a) rhs)) (pvector-set sts j (hash-ref order (list 'phi bb k j))))))
        (if (eq? args (gphi-args ph)) ph (stmt-set-flag (phi-set-args ph args) 'arg-stamps sts))))
    (define stmts*
      (for/pvector ([g (in-pvector (GBlock-stmts b))] [k (in-naturals)])
        (define n (hash-ref order (list 'stmt bb k) #f))
        (cond
          [(not n) g]
          [else
           (define g1 (stmt-map-uses st g (lambda (t) (if (is-lhs? t) rhs t))))
           (define g2 (if (is-lhs? (stmt-flag g1 'vuse #f)) (stmt-set-flag g1 'vuse rhs) g1))
           (relink-changed-uses g g2 n)])))
    (set-block c (block-set-stmts (block-set-phis b phis*) stmts*))))

;; clean_up_loop_closed_phi: the loops in loops_list (fn, 0) preorder;
;; the single-argument PHIs of the exits with a single predecessor are
;; replaced by their argument (replace_uses_by) and removed (their
;; results released).  GCC 12 keeps the virtual ones (may_propagate_copy
;; refuses a virtual destination); GCC >= 13 rewrites their uses with
;; SET_USE and removes them.
(define (clean-up-loop-closed-phi st0 cfg0)
  (define keep-virtual? (< (gcc-major-version st0) 13))
  (define-values (loops _b) (find-loops cfg0 (dom-of cfg0)))
  (for*/fold ([cfg cfg0] [st st0]) ([l (in-list (loops-preorder loops))]
                                    [e (in-list (recorded-exits cfg0 l))])
    (define dest (cdr e))
    (cond
      [(not (= 1 (pvector-length (cfg-preds cfg dest)))) (values cfg st)]
      [else
       (for/fold ([cfg cfg] [st st]) ([ph (in-pvector (GBlock-phis (cfg-block cfg dest)))]
                                      #:unless (and keep-virtual? (ssa-virtual? (gphi-result ph))))
         (define rhs (cdr (pvector-ref (gphi-args ph) 0)))
         (define lhs (gphi-result ph))
         ;; a virtual PHI: SET_USE on each use (GCC >= 13); else
         ;; replace_uses_by (may_propagate_copy: no abnormal PHIs here)
         (define c1 (if (ssa-virtual? lhs) (set-use-everywhere st cfg lhs rhs) (replace-uses-by st cfg lhs rhs)))
         (define b (cfg-block c1 dest))
         (define c2 (set-block c1 (block-set-phis b (for/pvector ([p (in-pvector (GBlock-phis b))]
                                                                  #:unless (= (ssa-name-version (gphi-result p)) (ssa-name-version lhs)))
                                                      p))))
         (values c2 (ssa-queue-release st (ssa-name-version lhs))))])))
