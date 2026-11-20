#lang racket/base

;; ============================================================
;; opt: pass_early_thread_jumps "ethread" (gcc/tree-ssa-threadbackward.cc
;; back_threader with BT_NONE, gcc/tree-ssa-threadupdate.cc
;; back_jt_path_registry), pure at the boundary (GCfg in, GCfg out)
;; ============================================================
;;
;;   (ethread st fndecl cfg) -> (values cfg st)
;;
;; back_threader::thread_blocks: loop_optimizer_init
;; (AVOID_CFG_MODIFICATIONS: no preheaders, a loop with several latches
;; has none), a ranger over the unchanged function, then every block
;; with more than one successor and a final GIMPLE_COND / GIMPLE_SWITCH
;; is searched backwards for paths on which the branch is known:
;;
;;   GCC >= 13 (find_paths_to_names with OVERALL_PATHS): the imports start
;;   as the SSA operands of the branch (all of them gimple_range_ssa_p, or
;;   the block is skipped); a path of two or more blocks is first checked
;;   by possibly_profitable_path_p and, unless it is large for a non-FSM
;;   thread, maybe_register_path; else, staying in the loop of the
;;   path's exit and within param_max_jump_thread_paths (64) paths, the
;;   names defined in the block are replaced by their range-op operands
;;   (new imports, unwound on return) and the arguments of the local
;;   interesting PHIs on each predecessor edge.  The visited check comes
;;   first for 13 and 14 and is part of the continuation test for 15.
;;   GCC 13 also counts the non-virtual PHIs of a block with several
;;   predecessors and successors whose variable differs from the
;;   branch's first operand (as GCC 12 does).
;;   GCC 12 (find_paths_to_names with resolve_phi): the imports are
;;   path_range_query::compute_imports of the exit block (GORI imports,
;;   the operands of their assignments -- rhs1 is added but not followed
;;   -- and the PHI arguments on edges from the solver's previous path);
;;   profitable_path_p (param_max_fsm_thread_length 10, the PHI count)
;;   runs before the registration and again inside it; a PHI defined in
;;   the block sends the search through each argument's edge
;;   (resolve_phi adds the argument to the imports for good); a taken
;;   edge into a visited block counts as unreachable.
;;
;; find_taken_edge: the path_range_query without BT_RESOLVE (ranger.rkt
;; rg-path-query: names from outside the path have their global range)
;; folds the condition, or the switch index (find_case_label_range); an
;; UNDEFINED operand makes the path unreachable (the search stops in
;; that direction).  ethread optimizes for size (m_speed_p false): a
;; path is profitable only when at most one insn (estimate_num_insns,
;; eni_size_weights, minus the exit branch) is duplicated.
;; register_path builds the jump thread (EDGE_COPY_SRC_BLOCK edges, the
;; taken edge EDGE_NO_COPY_SRC_BLOCK) through cancel_invalid_paths.
;;
;; update_cfg: each path in m_paths order (unordered_remove), skipped
;; when its entry edge already started a thread or the path is no
;; longer connected; duplicate_thread_path copies the region after
;; split_edge_bb_loc (entry) (gimple_duplicate_bb: PHIs and statements
;; with new names, create_new_def_for in VDEF-then-def order; the
;; successor edges copied with their PHI slots), copy_bbs redirects the
;; edges between copies, the off-path edges of a copy go back to the
;; original blocks, the last copy loses its branch and keeps one
;; fallthru edge of probability always to the exit's destination, the
;; entry edge is redirected to the first copy (flush_pending_stmts: its
;; PHI arguments move along), add_phi_args_after_copy fills the copies'
;; outgoing PHI arguments from the original edges, and the remaining
;; paths starting with the same edge are cut after the shared prefix
;; (adjust_paths_after_duplication).  Edges are tracked as objects
;; (current source and destination) as GCC's edge pointers are.
;;
;; The pass's TODO_cleanup_cfg | TODO_update_ssa: cleanup_tree_cfg with
;; update_ssa after cleanup_control_flow_pre (the replacement table of
;; the copies' names).
;;
;; At -O1 the block counts are uninitialized here (profile_estimate runs
;; later), so duplicate_thread_path's count scaling never applies and is
;; not ported.  Not ported: GIMPLE_GOTO branches, abnormal edges,
;; can_copy_bbs_p (always true for these blocks), IFN_UNIQUE and
;; __builtin_constant_p on a path (an error).
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         (only-in "../ssa.rkt" stmt-vdef)
         (only-in "../print.rkt" print-cond-rhs)
         "ssa-ops.rkt"
         "mfn.rkt"
         "irange.rkt"
         (only-in "range-op.rkt" ro-fold ro-supported?)
         (only-in "range-info.rkt" copy-range-info)
         (only-in "ranger.rkt" make-ranger rg-path-query range-ssa? gimple-range-ssa-names rg-gori-imports)
         (only-in "ipa.rkt" estimate-num-insns)
         (only-in "update-ssa.rkt" update-ssa))

(provide ethread)

(define PARAM-MAX-JUMP-THREAD-PATHS 64)
(define PARAM-MAX-FSM-THREAD-LENGTH 10)            ; GCC 12
(define PARAM-FSM-SCALE-PATH-STMTS 2)
(define PARAM-FSM-SCALE-PATH-BLOCKS 3)             ; GCC 12
(define PARAM-MAX-JUMP-THREAD-DUPLICATION-STMTS 15)
(define MAXP 134217728)

(define (ver t) (ssa-name-version t))

;; ------------------------------------------------------------
;; the pass
;; ------------------------------------------------------------

(define (ethread st fndecl cfg0)
  (define st0 (gs-set-fndecl st fndecl))
  (define cfg (cfg-clear-messages cfg0))
  (define paths (find-thread-paths st0 fndecl cfg))
  (define-values (cfg1 st1 table) (if (null? paths) (values cfg st0 '()) (update-cfg st0 fndecl cfg paths)))
  (cleanup-tree-cfg st1 cfg1 print-cond-rhs
                    #:after-pre (lambda (st c pre) (if (null? table) (values c st) (update-ssa st fndecl c table #:released-before pre)))))

;; ------------------------------------------------------------
;; the search (back_threader::thread_blocks up to the registration)
;; -> the registered paths in order, each a list of (src . dest) edges
;; ------------------------------------------------------------

(define (find-thread-paths st fndecl cfg)
  (define major (gcc-major-version st))
  (define dom (cfg-dom cfg))
  (define-values (loops _back) (find-loops cfg dom))
  (define m (gcfg->mfn cfg))
  (define R (make-ranger st fndecl m dom))

  ;; ---- CFG and loops -------------------------------------------------
  (define (preds bb) (pvector->list (cfg-preds cfg bb)))
  (define (succs bb) (for/list ([e (in-pvector (cfg-succs cfg bb))]) (GEdge-dest e)))
  (define (loop-father bb) (or (loop-of loops bb) 'root))
  (define (loop-latch l)
    (cond [(eq? l 'root) EXIT]
          [(= 1 (length (Loop-latches l))) (car (Loop-latches l))]
          [else #f]))
  (define (loop-header l) (if (eq? l 'root) ENTRY (Loop-header l)))
  (define (loop-parent l)
    (cond [(eq? l 'root) #f]
          [(Loop-parent l) (findf (lambda (o) (= (Loop-num o) (Loop-parent l))) loops)]
          [else 'root]))
  ;; flow_loop_nested_p (OUTER, L): OUTER strictly encloses L
  (define (nested? outer l)
    (let loop ([p (loop-parent l)]) (cond [(not p) #f] [(eq? p outer) #t] [else (loop (loop-parent p))])))
  (define (in-loop? l bb) (or (eq? l 'root) (loop-inside? l bb)))
  (define (stmt-ids bb) (if (or (= bb ENTRY) (= bb EXIT)) '() (mfn-stmts m bb)))
  (define (phi-ids bb) (if (or (= bb ENTRY) (= bb EXIT)) '() (mfn-phis m bb)))
  (define (last-stmt bb) (let ([id (and (not (or (= bb ENTRY) (= bb EXIT))) (mfn-last m bb))]) (and id (mfn-stmt m id))))
  (define (def-bb name) (let ([id (mfn-def m name)]) (and id (mfn-bb m id))))
  (define (def-stmt name) (let ([id (mfn-def m name)]) (and id (mfn-stmt m id))))
  ;; empty_block_p
  (define (empty-block? bb)
    (and (null? (phi-ids bb))
         (for/and ([id (in-list (stmt-ids bb))])
           (define g (mfn-stmt m id))
           (or (glabel? g) (gnop? g) (gpredict? g)))))
  ;; determine_bb_domination_status (LOOP, BB) -> 'dominating / 'nondominating / 'broken
  (define (bb-domination-status l bb)
    (define header (loop-header l)) (define latch (loop-latch l))
    (cond
      [(not (memv header (preds bb))) 'nondominating]
      [(eqv? bb latch) 'dominating]
      [else
       ;; dfs_enumerate_from (latch, reverse) stopping at the header and BB
       (define seen (make-hasheqv))
       (define order
         (let walk ([todo (list latch)] [acc '()])
           (cond
             [(null? todo) (reverse acc)]
             [else
              (define b (car todo))
              (cond
                [(hash-ref seen b #f) (walk (cdr todo) acc)]
                [else
                 (hash-set! seen b #t)
                 (define next (for/list ([p (in-list (preds b))]
                                         #:unless (or (= p header) (= p bb) (hash-ref seen p #f) (not (in-loop? l p))))
                                p))
                 (walk (append (cdr todo) next) (cons b acc))])])))
       (let/ec k
         (define reachable
           (for*/fold ([r #f]) ([b (in-list order)] [p (in-list (preds b))])
             (when (= p header) (k 'nondominating))
             (or r (= p bb))))
         (if reachable 'dominating 'broken))]))

  ;; ---- the registry -----------------------------------------------------
  (define registered '())                  ; newest first
  ;; jt_path_registry::cancel_invalid_paths (PROP_loop_opts_done is clear) -> #t when cancelled
  (define (cancel-invalid-path? path)
    (define entry (first path)) (define exit (last path))
    (define l (loop-father (cdr entry)))
    (define latch (loop-latch l))
    (define-values (seen-latch crossed-latch loops-crossed crossed-header _cur)
      (for/fold ([sl #f] [cl #f] [lc 0] [ch #f] [cur l]) ([e (in-list path)])
        (define es (car e)) (define ed (cdr e))
        (define at-latch (and latch (or (eqv? latch es) (eqv? latch ed))))
        (define sl1 (or sl at-latch))
        (define cl1 (or cl (and at-latch (not (= es (car entry))))))
        (define df (loop-father ed))
        (define-values (lc1 cur1) (if (eq? df cur) (values lc cur) (values (add1 lc) df)))
        (define ch1 (or ch (and (Loop? df) (= (Loop-header df) ed) (not (nested? (loop-father (cdr exit)) df)))))
        (values sl1 cl1 lc1 ch1 cur1)))
    (cond
      [(and (= loops-crossed 1) (not crossed-latch) (nested? (loop-father (cdr exit)) (loop-father (car exit)))) #f]
      [(and seen-latch (empty-block? latch)) #t]
      [(> loops-crossed 0) #t]
      [(and (not (eq? (loop-father (car entry)) (loop-father (cdr exit))))
            (not (nested? (loop-father (car exit)) (loop-father (cdr entry)))))
       #t]
      [crossed-header #t]
      [else #f]))
  ;; back_threader_registry::register_path: PATH exit first
  (define (register-path! path taken)
    (define blocks (reverse path))
    (define edges (append (for/list ([a (in-list blocks)] [b (in-list (cdr blocks))]) (cons a b)) (list taken)))
    (cond
      [(cancel-invalid-path? edges) #f]
      [else (set! registered (cons edges registered)) #t]))

  ;; ---- find_taken_edge ----------------------------------------------------
  ;; -> (cons src dest), 'unreachable or #f
  (define (find-taken-edge path imports last)
    (define exit-bb (car path))
    (define deps (for/list ([v (in-list (sort (hash-keys imports) <))]) (name-by-version v)))
    (define-values (range-of unreachable?) (rg-path-query R (reverse path) deps #f))
    (cond
      [(gcond? last)
       (define code (gcond-code last))
       (define ra (range-of (gcond-lhs last) exit-bb))
       (define rb (range-of (gcond-rhs last) exit-bb))
       (define res (and ra rb (ro-supported? code) (ro-fold st code (boolean-type st) ra rb)))
       (cond
         [(unreachable?) 'unreachable]
         [(and res (not (ir-undefined? res)) (ir-singleton res))
          => (lambda (v)
               (define-values (te fe) (extract-true-false-edges cfg exit-bb))
               (cons exit-bb (GEdge-dest (if (= v 1) te fe))))]
         [else #f])]
      [(gswitch? last)
       (define r (range-of (gswitch-index last) exit-bb))
       (cond
         [(or (not r) (ir-undefined? r)) 'unreachable]
         [(ir-varying? r) #f]
         [(find-case-label-range st last r)
          => (lambda (cs) (cons exit-bb (label-to-block cfg (tree-operand cs 2))))]
         [else #f])]
      [else #f]))
  (define names (make-hasheqv))
  (for* ([bb (in-pvector (cfg-bbs cfg))] [id (in-sequences (in-list (phi-ids bb)) (in-list (stmt-ids bb)))])
    (define g (mfn-stmt m id))
    (for ([t (in-list (append (stmt-def-names g) (stmt-use-names g)))] #:when (ssa-name? t)) (hash-set! names (ver t) t)))
  (define (name-by-version v) (hash-ref names v))

  ;; ---- profitability ----------------------------------------------------
  ;; the insns of BB counted for duplication (gsi_after_labels, no NOPs)
  (define (block-insns bb)
    (for/sum ([id (in-list (stmt-ids bb))])
      (define g (mfn-stmt m id))
      (when (and (gcall? g) (memq (call-builtin-name g) '(__builtin_constant_p)))
        (error 'ethread "__builtin_constant_p on a threading path is not ported"))
      (if (or (gnop? g) (glabel? g)) 0 (estimate-num-insns st g))))
  ;; GCC <= 13: the non-virtual PHIs not associated with NAME in a block
  ;; with several predecessors and successors
  (define (phi-insns bb name)
    (cond
      [(and (> (length (succs bb)) 1) (> (length (preds bb)) 1) name (ssa-name? name))
       (for/sum ([pid (in-list (phi-ids bb))])
         (define dst (gphi-result (mfn-stmt m pid)))
         (if (and (not (ssa-name=? dst name))
                  (or (not (eq? (ssa-name-var dst) (ssa-name-var name))) (not (ssa-name-var dst)))
                  (not (ssa-virtual? dst)))
             1 0))]
      [else 0]))
  (define (multiway? g) (or (gswitch? g) (ggoto? g)))

  ;; GCC >= 13: back_threader_profitability state
  (define prof-threaded-multiway #f)
  (define prof-exit-benefit 0)
  (define prof-through-latch #f)
  (define prof-multiway-in-path #f)
  (define prof-n-insns 0)
  ;; possibly_profitable_path_p -> (values ok? large-non-fsm?)
  (define (possibly-profitable? path name)
    (cond
      [(<= (length path) 1) (values #f #f)]
      [else
       (define l (loop-father (car path)))
       (define latch (loop-latch l))
       (set! prof-n-insns 0) (set! prof-through-latch #f) (set! prof-multiway-in-path #f)
       (define n (length path))
       (for ([bb (in-list path)] [j (in-naturals)])
         (when (< j (sub1 n))
           (when (= major 13) (set! prof-n-insns (+ prof-n-insns (phi-insns bb name))))
           (set! prof-n-insns (+ prof-n-insns (block-insns bb)))
           (when (> j 0)
             (define g (last-stmt bb))
             (when (and g (multiway? g)) (set! prof-multiway-in-path #t))))
         (when (eqv? latch bb) (set! prof-through-latch #t)))
       (set! prof-n-insns (- prof-n-insns prof-exit-benefit))
       (cond
         [(> prof-n-insns 1) (values #f #f)]       ; optimizing for size
         [(and (or (not prof-threaded-multiway) (not latch) (= latch EXIT))
               (>= (* prof-n-insns PARAM-FSM-SCALE-PATH-STMTS) PARAM-MAX-JUMP-THREAD-DUPLICATION-STMTS))
          (values #f #f)]
         [else
          (values #t (and (not (and prof-through-latch prof-threaded-multiway))
                          (>= (* prof-n-insns PARAM-FSM-SCALE-PATH-STMTS) PARAM-MAX-JUMP-THREAD-DUPLICATION-STMTS)))])]))
  ;; profitable_path_p (after possibly_profitable_path_p)
  (define (profitable? path taken)
    (define l (loop-father (car path)))
    (define latch (loop-latch l))
    (define irreducible
      (and prof-through-latch (eq? l (loop-father (cdr taken)))
           (eq? (bb-domination-status l (cdr taken)) 'nondominating)))
    (cond
      [(> prof-n-insns 1) #f]
      [(and (not prof-threaded-multiway) irreducible) #f]
      [(and (not (and prof-through-latch prof-threaded-multiway))
            (>= (* prof-n-insns PARAM-FSM-SCALE-PATH-STMTS) PARAM-MAX-JUMP-THREAD-DUPLICATION-STMTS))
       #f]
      [(and (not prof-threaded-multiway) prof-multiway-in-path) #f]
      [(and (or prof-through-latch (eqv? (cdr taken) latch)) latch (empty-block? latch)) #f]
      [else #t]))

  ;; GCC 12: profitable_path_p (PATH, NAME, TAKEN)
  (define (profitable-12? path name taken)
    (define n (length path))
    (cond
      [(<= n 1) #f]
      [(> n PARAM-MAX-FSM-THREAD-LENGTH) #f]
      [else
       (define l (loop-father (car path)))
       (define latch (loop-latch l))
       (define-values (n-insns through-latch multiway-in-path threaded-multiway)
         (for/fold ([ni 0] [tl #f] [mw #f] [tm #f]) ([bb (in-list path)] [j (in-naturals)])
           (define-values (ni1 mw1 tm1)
             (cond
               [(< j (sub1 n))
                (define g (last-stmt bb))
                (define mway (and g (multiway? g)))
                (values (+ ni (phi-insns bb name) (block-insns bb))
                        (or mw (and mway (> j 0)))
                        (or tm (and mway (= j 0))))]
               [else (values ni mw tm)]))
           (values ni1 (or tl (eqv? latch bb)) mw1 tm1)))
       (define stmt-insns (estimate-num-insns st (last-stmt (car path))))
       (define insns (- n-insns stmt-insns))
       (define irreducible
         (and taken through-latch (eq? l (loop-father (cdr taken)))
              (eq? (bb-domination-status l (cdr taken)) 'nondominating)))
       (cond
         [(> insns 1) #f]
         [(and (not threaded-multiway) irreducible
               (> (* insns PARAM-FSM-SCALE-PATH-STMTS) (* n PARAM-FSM-SCALE-PATH-BLOCKS)))
          #f]
         [(and (not (and through-latch threaded-multiway))
               (>= (* insns PARAM-FSM-SCALE-PATH-STMTS) PARAM-MAX-JUMP-THREAD-DUPLICATION-STMTS))
          #f]
         [(and (not threaded-multiway) multiway-in-path) #f]
         [(and (or through-latch (and taken (eqv? (cdr taken) latch))) latch (empty-block? latch)) #f]
         [else #t])]))

  ;; ---- GCC >= 13: find_paths_to_names ------------------------------------
  (define imports (make-hasheqv))           ; m_imports
  (define visited (make-hasheqv))           ; m_visited_bbs
  (define m-path '())                       ; newest first: (reverse m-path) is GCC's m_path (exit first)
  (define m-last #f)
  (define m-name #f)
  (define (maybe-register-path)
    (define gpath (reverse m-path))
    (define taken (find-taken-edge gpath imports m-last))
    (cond
      [(and taken (not (eq? taken 'unreachable)))
       (if (and (profitable? gpath taken) (register-path! gpath taken)) taken #f)]
      [else taken]))
  (define (find-paths-to-names! bb interesting overall-paths)
    (cond
      [(and (<= 13 major 14) (hash-ref visited bb #f)) (void)]
      [else
       (when (<= 13 major 14) (hash-set! visited bb #t))
       (set! m-path (cons bb m-path))
       (define-values (stop? large)
         (cond
           [(> (length m-path) 1)
            (define-values (ok large) (possibly-profitable? (reverse m-path) m-name))
            (values (or (not ok) (and (not large) (maybe-register-path))) large)]
           [else (values #f #f)]))
       (define path0-loop (loop-father (last m-path)))
       (define overall (* overall-paths (length (preds bb))))
       (cond
         [stop? (void)]
         [(not (eq? (loop-father (last m-path)) (loop-father bb))) (void)]
         [(and (<= overall PARAM-MAX-JUMP-THREAD-PATHS)
               (or (<= major 14) (not (hash-ref visited bb #f))))
          (when (>= major 15) (hash-set! visited bb #t))
          (define new-interesting (make-hasheqv))
          (define new-imports '())
          (define interesting-phis '())        ; in discovery order
          (for ([i (in-list (sort (hash-keys interesting) <))])
            (define name (name-by-version i))
            (cond
              [(not (eqv? (def-bb name) bb)) (hash-set! new-interesting i #t)]
              [else
               (let work ([wl (list name)])
                 (unless (null? wl)
                   (define x (car wl))
                   (define rest (cdr wl))
                   (cond
                     [(not (eqv? (def-bb x) bb)) (hash-set! new-interesting (ver x) #t) (work rest)]
                     [(gphi? (def-stmt x))
                      (set! interesting-phis (append interesting-phis (list (def-stmt x))))
                      (work rest)]
                     [else
                      (define added
                        (for/list ([rhs (in-list (gimple-range-ssa-names st (def-stmt x)))]
                                   #:unless (hash-ref imports (ver rhs) #f))
                          (hash-set! imports (ver rhs) #t)
                          (set! new-imports (cons (ver rhs) new-imports))
                          rhs))
                      ;; worklist.safe_push in operand order, popped last first
                      (work (append (reverse added) rest))])))]))
          (when (or (positive? (hash-count new-interesting)) (pair? interesting-phis))
            (for ([src (in-list (preds bb))])
              (unless (and (pair? interesting-phis) (not (eq? path0-loop (loop-father src))))
                (define unwind '()) (define imports-unwind '())
                (for ([ph (in-list interesting-phis)])
                  (define def (phi-arg-for-pred ph src))
                  (when (and (ssa-name? def) (not (hash-ref new-interesting (ver def) #f)))
                    (hash-set! new-interesting (ver def) #t)
                    (unless (hash-ref imports (ver def) #f)
                      (hash-set! imports (ver def) #t)
                      (set! imports-unwind (cons (ver def) imports-unwind)))
                    (set! unwind (cons (ver def) unwind))))
                (find-paths-to-names! src new-interesting overall)
                (for ([d (in-list unwind)]) (hash-remove! new-interesting d))
                (for ([d (in-list imports-unwind)]) (hash-remove! imports d)))))
          (for ([j (in-list new-imports)]) (hash-remove! imports j))
          (when (>= major 15) (hash-remove! visited bb))]
         [else (void)])
       (set! m-path (cdr m-path))
       (when (<= 13 major 14) (hash-remove! visited bb))]))
  (define (maybe-thread-block! bb)
    (define g (last-stmt bb))
    (when (and g (or (gcond? g) (gswitch? g)))
      (define uses (stmt-real-uses g))
      (when (for/and ([u (in-list uses)]) (range-ssa? st u))
        (set! m-last g)
        (hash-clear! visited)
        (set! m-path '())
        (hash-clear! imports)
        (for ([u (in-list uses)]) (hash-set! imports (ver u) #t))
        (set! m-name (if (gcond? g) (gcond-lhs g) (gswitch-index g)))
        (set! prof-threaded-multiway (gswitch? g))
        (set! prof-exit-benefit (estimate-num-insns st g))
        (find-paths-to-names! bb (hash-copy imports) 1))))

  ;; ---- GCC 12: find_paths_to_names / resolve_phi ------------------------
  (define solver-path '())                  ; the blocks of the solver's last path, kept across searches
  (define (compute-imports-12 exit-bb)
    (define imps (make-hasheqv))
    (for ([v (in-list (hash-keys (rg-gori-imports* exit-bb)))]) (hash-set! imps v #t))
    (define (add! x) (and (ssa-name? x) (range-supported? x) (not (hash-ref imps (ver x) #f)) (begin (hash-set! imps (ver x) #t) #t)))
    (let work ([wl (for/list ([v (in-list (sort (hash-keys imps) <))]) (name-by-version v))])
      (unless (null? wl)
        ;; worklist.pop: the last pushed first
        (define x (last wl))
        (define rest (drop-right wl 1))
        (define g (def-stmt x))
        (cond
          [(and g (gassign? g))
           (add! (gassign-rhs1 g))
           (define pushed
             (for/list ([y (list (gassign-rhs2 g) (gassign-rhs3 g))] #:when (and y (add! y))) y))
           (work (append rest pushed))]
          [(and g (gphi? g))
           (define bb (def-bb x))
           (define pushed
             (for/list ([pa (in-pvector (gphi-args g))]
                        #:when (and (ssa-name? (cdr pa)) (memv (car pa) solver-path) (add! (cdr pa))))
               (cdr pa)))
           (work (append rest pushed))]
          [else (work rest)])))
    imps)
  (define (range-supported? x) (let ([ty (tree-type x)]) (and ty (or (integral-type-p st ty) (pointer-type-p st ty)))))
  (define (rg-gori-imports* bb) (rg-gori-imports R bb))
  (define (maybe-register-path-12)
    (define gpath (reverse m-path))
    (set! solver-path m-path)
    (define taken (find-taken-edge gpath imports m-last))
    (cond
      [(and taken (not (eq? taken 'unreachable)))
       (cond
         [(hash-ref visited (cdr taken) #f) 'unreachable]
         [(profitable-12? gpath m-name taken) (register-path! gpath taken) taken]
         [else #f])]
      [else taken]))
  (define (find-paths-to-names-12! bb interesting)
    (unless (hash-ref visited bb #f)
      (hash-set! visited bb #t)
      (set! m-path (cons bb m-path))
      (cond
        [(and (> (length m-path) 1)
              (or (not (profitable-12? (reverse m-path) m-name #f)) (maybe-register-path-12)))
         (void)]
        [else
         (define processed (make-hasheqv))
         (define phi
           (let loop ([wl (sort (hash-keys interesting) >)])   ; populate_worklist ascending, popped from the end
             (cond
               [(null? wl) #f]
               [else
                (define i (car wl))
                (define name (name-by-version i))
                (define g (def-stmt name))
                (cond
                  [(and (eqv? (def-bb name) bb) (not (hash-ref processed i #f)))
                   (hash-set! processed i #t)
                   (if (gphi? g) g (loop (cdr wl)))]
                  [else (loop (cdr wl))])])))
         (cond
           [phi (resolve-phi-12! phi interesting)]
           [else
            (for ([i (in-list (hash-keys processed))]) (hash-remove! interesting i))
            (when (positive? (hash-count interesting))
              (for ([src (in-list (preds bb))]) (find-paths-to-names-12! src interesting)))])
         (for ([i (in-list (hash-keys processed))]) (hash-set! interesting i #t))])
      (set! m-path (cdr m-path))
      (hash-remove! visited bb)))
  (define (resolve-phi-12! phi interesting)
    (for ([pa (in-pvector (gphi-args phi))])
      (define src (car pa)) (define arg (cdr pa))
      (when (eq? (loop-father (last m-path)) (loop-father src))
        (define v (and (ssa-name? arg) (not (hash-ref interesting (ver arg) #f)) (ver arg)))
        (when v (hash-set! interesting v #t) (hash-set! imports v #t))
        (find-paths-to-names-12! src interesting)
        (when v (hash-remove! interesting v)))))
  (define (maybe-thread-block-12! bb)
    (define g (last-stmt bb))
    (when (and g (or (gcond? g) (gswitch? g)))
      (set! m-last g)
      (hash-clear! visited)
      (set! m-path '())
      (set! m-name (if (gcond? g) (gcond-lhs g) (gswitch-index g)))
      (hash-clear! imports)
      (for ([(v _) (in-hash (compute-imports-12 bb))]) (hash-set! imports v #t))
      (find-paths-to-names-12! bb (hash-copy imports))))

  (for ([bb (in-pvector (cfg-bbs cfg))] #:when (> (length (succs bb)) 1))
    (if (>= major 13) (maybe-thread-block! bb) (maybe-thread-block-12! bb)))
  (reverse registered))

;; the called builtin's name, if any
(define (call-builtin-name g)
  (define d (gcall-fndecl g))
  (and d (let ([n (tree-attr d 'name #f)]) (and (string? n) (string->symbol n)))))

;; find_case_label_range (tree-cfg.cc): the one label whose range holds
;; R, the default when R is outside every case, else #f
(define (find-case-label-range st sw r)
  (define cases (pvector->list (gswitch-cases sw)))
  (define ti* (irange-ti r))
  (define (lo cs) (from-pattern (integer-cst-value (tree-operand cs 0)) ti*))
  (define (hi cs) (let ([h (tree-operand cs 1)]) (if h (from-pattern (integer-cst-value h) ti*) (lo cs))))
  (define rmin (ir-lower r)) (define rmax (ir-upper r))
  ;; find_case_label_range (sw, min, max, &i, &j): the cases overlapping [rmin, rmax]
  (define overlapping (for/list ([cs (in-list cases)] #:unless (or (< (hi cs) rmin) (> (lo cs) rmax))) cs))
  (cond
    [(null? cases) (gswitch-default-case sw)]
    [(null? overlapping) (gswitch-default-case sw)]
    [(null? (cdr overlapping))
     (define cs (car overlapping))
     (define-values (lr _c) (ir-intersect (ir-set ti* (lo cs) (hi cs)) r))
     (and (ir-equal? lr r) cs)]
    [else
     (define-values (lr _c) (ir-intersect (ir-set ti* (lo (first cases)) (hi (last cases))) r))
     (and (ir-undefined? lr) (gswitch-default-case sw))]))

;; ------------------------------------------------------------
;; back_jt_path_registry::update_cfg
;; -> (values cfg st table)
;; ------------------------------------------------------------

;; an edge object: its current source and destination (#f once removed)
(struct ed ([src #:mutable] [dest #:mutable]))

(define (update-cfg st0 fndecl cfg0 paths0)
  (define st st0)
  ;; the threaded edge's probability (always) needs a profile record
  (define cfg (if (GCfg-profile cfg0) cfg0 (cfg-set-profile cfg0 (GProf intmap-empty (hash)))))
  (define stamp (cfg-next-stamp cfg0))
  (define (fresh-stamp!) (begin0 stamp (set! stamp (add1 stamp))))
  (define dom (cfg-dom cfg0))
  (define-values (loops _back) (find-loops cfg0 dom))
  (define orig-of (make-hasheqv))                ; copy -> original (for loop_father of copies)
  (define (orig bb) (hash-ref orig-of bb bb))
  (define (loop-father bb) (or (loop-of loops (orig bb)) 'root))

  ;; ---- edge objects ---------------------------------------------------------
  (define edges (make-hash))                     ; (src . dest) -> ed
  (define (edge-obj src dest) (hash-ref! edges (cons src dest) (lambda () (ed src dest))))
  (define (move-edge-obj! src old new)
    (define e (hash-ref edges (cons src old) #f))
    (when e
      (hash-remove! edges (cons src old))
      (set-ed-dest! e new)
      (hash-set! edges (cons src new) e)))
  (define (drop-edge-obj! src dest)
    (define e (hash-ref edges (cons src dest) #f))
    (when e (hash-remove! edges (cons src dest)) (set-ed-src! e #f) (set-ed-dest! e #f)))

  ;; ---- CFG helpers -------------------------------------------------------------
  (define (block bb) (cfg-block cfg bb))
  (define (phis bb) (GBlock-phis (block bb)))
  (define (set-phis! bb v) (set! cfg (set-block cfg (block-set-phis (block bb) v))))
  (define (succ-dests bb) (for/list ([e (in-pvector (cfg-succs cfg bb))]) (GEdge-dest e)))
  (define (prob src dest) (prof-prob cfg src dest))
  (define (set-prob! src dest p)
    (define pf (GCfg-profile cfg))
    (set! cfg (cfg-set-profile cfg (GProf (GProf-counts pf) (if p (hash-set (GProf-probs pf) (cons src dest) p) (hash-remove (GProf-probs pf) (cons src dest)))))))
  ;; reserve_phi_args_for_new_edge
  (define (append-phi-slot! dest src)
    (set-phis! dest (for/pvector ([ph (in-pvector (phis dest))])
                      (define stamps (or (phi-arg-stamps ph) (for/pvector ([a (in-pvector (gphi-args ph))]) #f)))
                      (gphi (gphi-loc ph) (hash-set (gphi-flags ph) 'arg-stamps (pvector-cons-right stamps #f))
                            (gphi-var ph) (gphi-result ph) (pvector-cons-right (gphi-args ph) (cons src #f))))))
  ;; add_phi_arg of the K-th PHI of DEST for the edge from SRC
  (define (set-phi-arg! dest src k v)
    (set-phis! dest (for/pvector ([ph (in-pvector (phis dest))] [i (in-naturals)])
                      (cond
                        [(not (= i k)) ph]
                        [else
                         (define j (for/first ([a (in-pvector (gphi-args ph))] [x (in-naturals)] #:when (= (car a) src)) x))
                         (define stamps (or (phi-arg-stamps ph) (for/pvector ([a (in-pvector (gphi-args ph))]) #f)))
                         (gphi (gphi-loc ph) (hash-set (gphi-flags ph) 'arg-stamps (pvector-set stamps j (and (ssa-name? v) (fresh-stamp!))))
                               (gphi-var ph) (gphi-result ph) (pvector-set (gphi-args ph) j (cons src v)))]))))
  ;; unchecked_make_edge
  (define (make-edge! src dest flags p)
    (define-values (_ok c) (make-edge cfg src dest flags))
    (set! cfg c)
    (set-prob! src dest p)
    (append-phi-slot! dest src))
  ;; redirect_edge_and_branch(_force): the PHI arguments of the old
  ;; destination for the edge are dropped (ssa_redirect_edge), the new
  ;; destination gets a slot unless the edge merged into an existing one
  (define (redirect! src old new)
    (define merged? (and (find-edge cfg src new) #t))
    (define-values (c st1) (redirect-edge-and-branch st cfg src old new))
    (set! cfg c) (set! st st1)
    (cond
      [merged? (drop-edge-obj! src old)]
      [else
       (move-edge-obj! src old new)
       (append-phi-slot! new src)]))
  (define (remove-edge! src dest)
    (set! cfg (remove-edge cfg src dest))
    (drop-edge-obj! src dest))

  ;; ---- names (create_new_def_for) -------------------------------------------
  (define table '())
  (define (new-def-for! old)
    (define var (ssa-name-var old))
    (define-values (nn st1) (if var (make-ssa-name st var) (make-ssa-name st (tree-type old) #:name (tree-attr old 'identifier #f))))
    (set! st (copy-range-info st1 fndecl old nn))
    (set! table (cons (cons nn old) table))
    nn)
  (define (copy-stmt g)
    (define g1 (if (stmt-vdef g) (stmt-set-flag g 'vdef (new-def-for! (stmt-vdef g))) g))
    (define g2
      (cond
        [(and (gassign? g1) (ssa-name? (gassign-lhs g1)))
         (gassign (gassign-loc g1) (gassign-flags g1) (new-def-for! (gassign-lhs g1)) (gassign-code g1) (gassign-rhs1 g1) (gassign-rhs2 g1) (gassign-rhs3 g1))]
        [(and (gcall? g1) (gcall-lhs g1) (ssa-name? (gcall-lhs g1)))
         (gcall (gcall-loc g1) (gcall-flags g1) (new-def-for! (gcall-lhs g1)) (gcall-fn g1) (gcall-args g1) (gcall-fntype g1) (gcall-internal? g1) (gcall-ecf g1))]
        [else g1]))
    (stmt-set-flag g2 'stamp (fresh-stamp!)))

  ;; ---- duplicate_thread_path -------------------------------------------------
  (define m-paths (list->vector paths0))
  (define np (vector-length m-paths))
  (define (unordered-remove! i) (set! np (sub1 np)) (vector-set! m-paths i (vector-ref m-paths np)))

  ;; adjust_paths_after_duplication (0) with COPY-OF the copy tables
  (define (adjust-paths-after-duplication! copy-of)
    (define curr (vector-ref m-paths 0))
    (let loop ([k 0])
      (when (< k np)
        (cond
          [(= k 0) (loop 1)]
          [else
           (define cand (vector-ref m-paths k))
           (cond
             [(not (eq? (car cand) (car curr))) (loop (add1 k))]
             [else
              (define minlen (min (length curr) (length cand)))
              ;; rewire_first_differing_edge: the copy of the edge's source to its destination
              (define (rewire j)
                (define e (list-ref cand j))
                (define src-copy (hash-ref copy-of (ed-src e) #f))
                (define ne (and src-copy (find-edge cfg src-copy (ed-dest e)) (edge-obj src-copy (ed-dest e))))
                (and ne (list-set cand j ne)))
              (define-values (j cand1)
                (let scan ([j 0])
                  (cond
                    [(= j minlen)
                     (if (> (length cand) minlen) (values j (rewire j)) (values j cand))]
                    [(not (eq? (list-ref cand j) (list-ref curr j))) (values j (rewire j))]
                    [else (scan (add1 j))])))
              (cond
                [(not cand1) (unordered-remove! k) (loop k)]
                [(and (> j 0) (= j (length cand1))) (unordered-remove! k) (loop k)]
                [else
                 (vector-set! m-paths k (if (and (> j 0) (> (- (length cand1) j) 1)) (drop cand1 j) cand1))
                 (loop (add1 k))])])]))))

  (define (duplicate-thread-path! entry exit region)
    (define loop0 (loop-father (ed-dest entry)))
    (cond
      [(not (for/and ([bb (in-list region)]) (eq? (loop-father bb) loop0))) #f]
      [else
       (define entry-src (ed-src entry)) (define entry-dest (ed-dest entry))
       (define exit-src (ed-src exit)) (define exit-dest (ed-dest exit))
       ;; "Redirect the entry": threading into the loop's header removes the loop
       (when (and (Loop? loop0) (= (Loop-header loop0) entry-dest))
         (set! cfg (loops-mark-removed cfg entry-dest)))
       ;; split_edge_bb_loc (entry)
       (define after0
         (let ([dp (bb-prev cfg entry-dest)])
           (if (and dp (let ([e (find-edge cfg dp entry-dest)]) (and e (not (edge-flag? e EDGE-COMPLEX)))))
               entry-src
               dp)))
       ;; copy_bbs: duplicate_block for each block, placed in order
       (define copy-of (make-hasheqv))                ; get_bb_copy
       (define original (make-hasheqv))               ; get_bb_original
       (define in-region (for/hasheqv ([bb (in-list region)]) (values bb #t)))
       (define copies
         (let loop ([bbs region] [after after0] [acc '()])
           (cond
             [(null? bbs) (reverse acc)]
             [else
              (define bb (car bbs))
              ;; copy_bbs -> duplicate_block's loop update
              (set! cfg (loops-duplicate-block cfg bb))
              (define new-phis (for/pvector ([ph (in-pvector (phis bb))])
                                 (gphi (gphi-loc ph) (hasheq 'arg-stamps (pvector-empty)) (gphi-var ph) (new-def-for! (gphi-result ph)) (pvector-empty))))
              (define new-stmts (for/pvector ([g (in-pvector (GBlock-stmts (block bb)))] #:unless (glabel? g)) (copy-stmt g)))
              (define-values (nb c) (create-bb cfg new-stmts after))
              (set! cfg c)
              (set-phis! nb new-phis)
              (hash-set! orig-of nb (orig bb))
              (hash-set! copy-of bb nb)
              (hash-set! original nb bb)
              (for ([d (in-list (succ-dests bb))])
                (define e (find-edge cfg bb d))
                (make-edge! nb d (GEdge-flags e) (prob bb d)))
              (loop (cdr bbs) nb (cons nb acc))])))
       ;; redirect the edges into copied blocks
       (for ([nb (in-list copies)])
         (for ([d (in-list (succ-dests nb))])
           (when (hash-ref in-region d #f)
             (redirect! nb d (hash-ref copy-of d)))))
       ;; edges leaving the path go back to the original blocks
       (define n (length copies))
       (for ([nb (in-list copies)] [i (in-naturals)])
         (cond
           [(= 1 (length (succ-dests nb))) (void)]
           [(= i (sub1 n))
            (for ([d (in-list (succ-dests nb))])
              (define o (hash-ref original d #f))
              (when o (redirect! nb d o)))]
           [else
            (define next (list-ref copies (add1 i)))
            (for ([d (in-list (succ-dests nb))] #:unless (= d next))
              (define o (hash-ref original d #f))
              (when o (redirect! nb d o)))]))
       ;; remove_ctrl_stmt_and_useless_edges on the last copy
       (define lastc (last copies))
       (define g (bb-last-stmt cfg lastc))
       (when (and g (or (gcond? g) (gswitch? g) (ggoto? g)))
         (set! cfg (bb-remove-last-stmt cfg lastc)))
       (for ([d (in-list (succ-dests lastc))])
         (if (= d exit-dest) (set-prob! lastc d MAXP) (remove-edge! lastc d)))
       (define fe (find-edge cfg lastc exit-dest))
       (set! cfg (set-edge-flags* cfg lastc exit-dest
                                  (bitwise-ior EDGE-FALLTHRU (bitwise-and (GEdge-flags fe) (bitwise-not (bitwise-ior EDGE-TRUE-VALUE EDGE-FALSE-VALUE EDGE-ABNORMAL*))))))
       (set-prob! lastc exit-dest MAXP)
       ;; redirect the entry, flush_pending_stmts
       (define first-copy (hash-ref copy-of entry-dest))
       (define pending (for/list ([ph (in-pvector (phis entry-dest))]) (phi-arg-for-pred ph entry-src)))
       (redirect! entry-src entry-dest first-copy)
       (for ([v (in-list pending)] [k (in-naturals)]) (set-phi-arg! first-copy entry-src k v))
       ;; add_phi_args_after_copy
       (for ([nb (in-list copies)])
         (define ob (hash-ref original nb))
         (for ([d (in-list (succ-dests nb))])
           (unless (zero? (pvector-length (phis d)))
             (define od (hash-ref original d d))
             (define oe-dest (if (find-edge cfg ob od) od
                                 (for/first ([x (in-list (succ-dests ob))] #:when (eqv? (hash-ref original x #f) od)) x)))
             (for ([ph (in-pvector (phis oe-dest))] [k (in-naturals)])
               (set-phi-arg! d nb k (phi-arg-for-pred ph ob))))))
       (adjust-paths-after-duplication! copy-of)
       #t]))

  ;; the loop of update_cfg
  (define visited-starting (make-hasheq))
  (for ([i (in-range np)])
    (vector-set! m-paths i (for/list ([e (in-list (vector-ref m-paths i))]) (edge-obj (car e) (cdr e)))))
  (let loop ()
    (when (> np 0)
      (define path (vector-ref m-paths 0))
      (define entry (car path))
      (cond
        [(or (hash-ref visited-starting entry #f)
             (not (for/and ([a (in-list path)] [b (in-list (cdr path))]) (and (ed-dest a) (eqv? (ed-dest a) (ed-src b)))))
             (not (ed-src entry)))
         (unordered-remove! 0)]
        [else
         (define region (for/list ([e (in-list (drop-right path 1))]) (ed-dest e)))
         (when (duplicate-thread-path! entry (last path) region)
           (hash-set! visited-starting entry #t))
         (unordered-remove! 0)])
      (loop)))
  (values cfg st (reverse table)))

(define EDGE-ABNORMAL* 2)                          ; cfg.rkt's EDGE-ABNORMAL
(define (set-edge-flags* c src dest f)
  (define succs (cfg-succs c src))
  (define k (for/first ([e (in-pvector succs)] [i (in-naturals)] #:when (= (GEdge-dest e) dest)) i))
  (define e (pvector-ref succs k))
  (set-succs c src (pvector-set succs k (GEdge (GEdge-dest e) f (GEdge-goto-locus e)))))
