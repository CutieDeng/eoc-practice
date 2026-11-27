#lang racket/base

;; ============================================================
;; opt: natural loops (gcc/cfgloop.cc flow_loops_find) and the
;; LOOPS_NORMAL normalization of loop_optimizer_init
;; ============================================================
;;
;;   (find-loops cfg dom) -> (values loops back-edges)
;;     loops      : list of Loop in discovery order (num = position + 1,
;;                  loop 0 is the function); Loop (num header latches body
;;                  parent depth) with body an intbits of block indices
;;     back-edges : hash (src . dest) -> #t  (dest dominates src)
;;   (normalize-loops st cfg) -> cfg
;;     create_preheaders (CP_SIMPLE_PREHEADERS; a preheader moves after
;;     the entry source when the latch edge is a fallthru edge) then
;;     force_single_succ_latches, both through split-edge; a loop with
;;     several latch edges or several entry edges is left alone
;;     (make_forwarder_block is not ported)
;;   (normalize-loops/dom st cfg) -> (values cfg dom-sons)
;;     the same, with the dominator sons (bb -> sons, newest first) as
;;     split_edge leaves them when CDI_DOMINATORS is available on entry,
;;     taken as computed afresh on CFG (calculate_dominance_info order)
;;   (dfs-back-edges cfg) -> hash (src . dest) -> #t   (mark_dfs_back_edges)
;;   (loop-exits cfg loop) -> list of GEdge-like (cons src dest)
;;   (loop-of loops bb) -> the innermost Loop containing BB or #f
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         (only-in "ssa-ops.rkt" stmt-get-lhs))

;; Loop, find-loops, loop-inside?, loop-of live in cfg.rkt (CFG cleanup
;; protects loop headers, latches and preheaders)
(provide (struct-out Loop) find-loops normalize-loops normalize-loops/dom normalize-loops/st normalize-loops/dom/st
         make-forwarder-block dfs-back-edges loop-exits loop-of loop-latch-edge
         loop-preheader-edge loop-inside? loops-innermost-first loops-preorder)

;; loops_list walks (cfgloop.cc walk_loop_tree).  flow_loops_find adds
;; the loops in discovery order and flow_loop_tree_node_add puts each
;; at the head of its father's inner list, so the sons of a loop run in
;; descending number order.
;;   loops-preorder       : loops_list (fn, 0), a loop before its sons
;;   loops-innermost-first: loops_list (fn, LI_FROM_INNERMOST), postorder
(define (loop-sons loops parent)
  (sort (for/list ([l (in-list loops)] #:when (eqv? (Loop-parent l) parent)) l) > #:key Loop-rank))
(define (loops-preorder loops)
  (let walk ([p #f])
    (apply append (for/list ([l (in-list (loop-sons loops p))]) (cons l (walk (Loop-num l)))))))
(define (loops-innermost-first loops)
  (let walk ([p #f])
    (apply append (for/list ([l (in-list (loop-sons loops p))]) (append (walk (Loop-num l)) (list l))))))

;; get_loop_exit_edges: (cons src dest) for edges leaving the body, in block/edge order
(define (loop-exits cfg l)
  (for*/list ([src (in-list (intbits->list (Loop-body l)))]
              [e (in-pvector (cfg-succs cfg src))]
              #:unless (loop-inside? l (GEdge-dest e)))
    (cons src (GEdge-dest e))))

(define (loop-latch-edge l) (cons (car (Loop-latches l)) (Loop-header l)))
(define (loop-preheader-edge cfg l)
  (define h (Loop-header l))
  (define ps (for/list ([p (in-pvector (cfg-preds cfg h))] #:unless (memv p (Loop-latches l))) p))
  (and (= 1 (length ps)) (cons (car ps) h)))

;; mark_dfs_back_edges: a DFS from ENTRY in successor order
(define (dfs-back-edges cfg)
  (define back (make-hash))
  (define state (make-hasheqv))        ; bb -> 'open | 'done
  (let dfs ([bb ENTRY])
    (hash-set! state bb 'open)
    (for ([e (in-pvector (cfg-succs cfg bb))])
      (define d (GEdge-dest e))
      (case (hash-ref state d #f)
        [(open) (hash-set! back (cons bb d) #t)]
        [(done) (void)]
        [else (dfs d)]))
    (hash-set! state bb 'done))
  back)

;; ------------------------------------------------------------
;; loop_optimizer_init (LOOPS_NORMAL): preheaders, then simple latches
;; ------------------------------------------------------------

(define (normalize-loops st cfg0)
  (define-values (cfg _sons st1) (normalize-loops/dom/st st cfg0))
  (unless (eq? st1 st) (error 'normalize-loops "loop_optimizer_init allocated SSA names: use normalize-loops/st"))
  cfg)
(define (normalize-loops/dom st cfg0)
  (define-values (cfg sons st1) (normalize-loops/dom/st st cfg0))
  (unless (eq? st1 st) (error 'normalize-loops/dom "loop_optimizer_init allocated SSA names: use normalize-loops/dom/st"))
  (values cfg sons))
(define (normalize-loops/st st cfg0)
  (define-values (cfg _sons st1) (normalize-loops/dom/st st cfg0))
  (values cfg st1))

(define (dom-of cfg)
  (compute-dom (pvector-cons-left (pvector-cons-left (cfg-bbs cfg) EXIT) ENTRY) ENTRY
               (lambda (i) (for/pvector ([e (in-pvector (cfg-succs cfg i))]) (GEdge-dest e)))))

(define (dominates? d a b) (dom-dominates? d (dom-index d a) (dom-index d b)))
;; the latch edges of the loop headed by H: its predecessors dominated by H
(define (latch-srcs cfg dom h)
  (for/list ([p (in-pvector (cfg-preds cfg h))] #:when (and (not (= p ENTRY)) (dominates? dom h p))) p))

;; find_subloop_latch_edge: by profile never (no profile feedback: the
;; counts are not ipa ()), by ivs on GIMPLE
(define (subloop-latch cfg dom l h)
  (define latches (latch-srcs cfg dom h))
  (and (> (length latches) 1)
       (let* ([cand (for/fold ([c (car latches)]) ([e (in-list (cdr latches))]) (if (dominates? dom e c) e c))])
         (and (for/and ([e (in-list latches)]) (dominates? dom cand e))
              (let ([def-bb (make-hasheqv)])
                (for* ([bb (in-pvector (cfg-bbs cfg))]
                       [g (in-sequences (in-pvector (GBlock-phis (cfg-block cfg bb))) (in-pvector (GBlock-stmts (cfg-block cfg bb))))])
                  ;; SSA_NAME_DEF_STMT: a statement defines its VDEF too
                  (for ([d (in-list (if (gphi? g) (list (gphi-result g)) (list (stmt-get-lhs g) (stmt-flag g 'vdef #f))))])
                    (when (and d (Tree? d) (eq? (tree-code d) 'ssa_name)) (hash-set! def-bb (ssa-name-version d) bb))))
                (define body (loop-body-of cfg dom h))
                (for/and ([ph (in-pvector (GBlock-phis (cfg-block cfg h)))])
                  (define (arg src) (for/first ([a (in-pvector (gphi-args ph))] #:when (= (car a) src)) (cdr a)))
                  (define lop (arg cand))
                  (cond
                    [(not (and (Tree? lop) (eq? (tree-code lop) 'ssa_name))) #t]
                    [(= (ssa-name-version lop) (ssa-name-version (gphi-result ph))) #t]
                    [else
                     (define bb (hash-ref def-bb (ssa-name-version lop) #f))
                     (or (not bb) (not (memv bb body))
                         (for/and ([e (in-list latches)] #:unless (= e cand))
                           (let ([v (arg e)]) (not (and (Tree? v) (eq? (tree-code v) 'ssa_name)
                                                        (= (ssa-name-version v) (ssa-name-version lop)))))))])))
              cand))))
;; the blocks of the natural loop with header H (all its latches)
(define (loop-body-of cfg dom h)
  (let walk ([work (latch-srcs cfg dom h)] [seen (list h)])
    (cond
      [(null? work) seen]
      [(memv (car work) seen) (walk (cdr work) seen)]
      [else (walk (append (cdr work) (for/list ([p (in-pvector (cfg-preds cfg (car work)))]) p)) (cons (car work) seen))])))

;; disambiguate_loops_with_multiple_latches, loops_list (cfun, 0)
(define (disambiguate-latches st cfg0)
  (define-values (loops _b) (find-loops cfg0 (dom-of cfg0)))
  (for/fold ([cfg cfg0] [st st]) ([l (in-list (loops-preorder loops))]
                                  #:when (> (length (Loop-latches l)) 1))
    (define h0 (Loop-header l))
    (define cfg1 (cfg-add-message cfg (format "Disambiguating loop ~a with multiple latches" (Loop-num l))))
    ;; an entry edge from ENTRY is split first
    (define cfg2 (if (find-edge cfg1 ENTRY h0) (let-values ([(_nb c) (split-edge cfg1 ENTRY h0)]) c) cfg1))
    ;; form_subloop while find_subloop_latch_edge finds one
    (define-values (cfg3 st3)
      (let loop ([cfg cfg2] [st st])
        (define dom (dom-of cfg))
        (define latch (subloop-latch cfg dom l h0))
        (cond
          [(not latch) (values cfg st)]
          [else
           (define c (cfg-add-message cfg (format "Found latch edge ~a -> ~a using iv structure." latch h0)))
           (define others (for/list ([p (in-pvector (cfg-preds c h0))] #:unless (= p latch)) p))
           (define-values (_d nb c* st*) (make-forwarder-block st c h0 (lambda (src) (and (memv src others) #t))))
           ;; form_subloop: the loop keeps its header, a new loop (the next
           ;; number) is headed by the new block
           (define-values (_n c**) (loops-add c* nb #:latch latch))
           (loop c** st*)])))
    ;; merge_latch_edges
    (define latches (latch-srcs cfg3 (dom-of cfg3) h0))
    (cond
      [(<= (length latches) 1) (values cfg3 st3)]
      [else
       (define c (cfg-add-message cfg3 (format "Merged latch edges of loop ~a" (Loop-num l))))
       (define-values (_d nb c* st*) (make-forwarder-block st3 c h0 (lambda (src) (memv src latches))))
       ;; loop->header = latch->dest, loop->latch = latch->src
       (values (loops-move-header c* h0 nb #:latch h0) st*)])))

(define (normalize-loops/dom/st st00 cfg000)
  ;; loop_optimizer_init: fix_loop_structure first
  (define cfg00 (fix-loop-structure cfg000))
  (define-values (cfg0 st0) (disambiguate-latches st00 cfg00))
  (define-values (loops _back) (find-loops cfg0 (dom-of cfg0)))
  ;; create_preheaders (CP_SIMPLE_PREHEADERS), loops_list (cfun, 0)
  (define-values (cfg1 dt1 st1)
    (for/fold ([cfg cfg0] [dt (domtrack-fresh cfg0)] [st st0]) ([l (in-list (loops-preorder loops))])
      (define h (Loop-header l))
      (define entries (for/list ([p (in-pvector (cfg-preds cfg h))] #:unless (memv p (Loop-latches l))) p))
      (define latch-ft?
        (and (= 1 (length (Loop-latches l)))
             (let ([e (find-edge cfg (car (Loop-latches l)) h)]) (and e (edge-flag? e EDGE-FALLTHRU)))))
      (cond
        [(and (> (length entries) 1) (= 1 (length (Loop-latches l))))
         ;; make_forwarder_block (header, mfb_keep_just): every edge but the
         ;; latch stays on the old header, which becomes the preheader
         (define latch (car (Loop-latches l)))
         (define one-succ-pred (for/last ([p (in-list entries)] #:when (= 1 (pvector-length (cfg-succs cfg p)))) p))
         ;; mfb_keep_just compares edges: the entry edges stay (a self-loop's
         ;; latch edge leaves the new lower block after the split)
         (define-values (dummy nb c00 st*) (make-forwarder-block st cfg h (lambda (src) (and (memv src entries) #t))))
         ;; split_block's hook: the latch edge left DUMMY, the new block heads the loop
         (define c (loops-move-header c00 h nb #:latch (if (= latch h) nb latch)))
         (define c1
           (if latch-ft?
               (let ([after (or one-succ-pred (pvector-ref (cfg-preds c dummy) 0))])
                 (if (eqv? (bb-prev c dummy) after) c (link-block (unlink-block c dummy) dummy after)))
               c))
         (values (cfg-add-message c1 (format "Created preheader block for loop ~a" (Loop-num l)))
                 (domtrack-fresh c1) st*)]
        [(not (= 1 (length entries))) (values cfg dt st)]
        [else
         (define src (car entries))
         (define need?
           (or (= src ENTRY)
               (not (= 1 (pvector-length (cfg-succs cfg src))))
               (let ([last (bb-last-stmt cfg src)]) (and last (stmt-ends-bb? last)))))
         ;; create_preheader: "Created preheader block for loop N" whenever dump_file
         ;; split_edge (gimple_redirect_edge_and_branch): a switch source
         ;; sends the header's cases to a label of the preheader
         (if need?
             (let-values ([(nb c st*) (split-edge/st st cfg src h)])
               ;; a fallthru latch edge: move_block_after (preheader, the
               ;; entry source) keeps the latch's fallthru order
               (define c1 (if (and latch-ft? (not (eqv? (bb-prev c nb) src))) (link-block (unlink-block c nb) nb src) c))
               (values (cfg-add-message c1 (format "Created preheader block for loop ~a" (Loop-num l)))
                       (domtrack-split-edge dt c1 src h nb) st*))
             (values cfg dt st))])))
  ;; force_single_succ_latches, loops_list (cfun, 0)
  (define-values (loops1 _b1) (find-loops cfg1 (dom-of cfg1)))
  (for/fold ([cfg cfg1] [dt dt1] [st st1] #:result (values cfg (domtrack-sons dt) st)) ([l (in-list (loops-preorder loops1))])
    (cond
      [(not (= 1 (length (Loop-latches l)))) (values cfg dt st)]
      [else
       (define latch (car (Loop-latches l)))
       (if (and (not (= latch (Loop-header l))) (= 1 (pvector-length (cfg-succs cfg latch))))
           (values cfg dt st)
           (let-values ([(nb c st*) (split-edge/st st cfg latch (Loop-header l))])
             (values c (domtrack-split-edge dt c latch (Loop-header l) nb) st*)))])))
