#lang racket/base

;; ============================================================
;; cfg: pass_build_cfg (gcc/tree-cfg.cc) and the -O0 subset of
;; cleanup_tree_cfg (gcc/tree-cfgcleanup.cc), pure
;; ============================================================
;;
;; Port of GCC trunk (17.0.0) over the persistent GCfg of
;; kernel/ir/gimple/types.rkt:
;;   blocks : intmap index -> GBlock (index stmts prev next preds)
;;   edges  : intmap src -> pvector of GEdge (dest flags goto-locus)
;; An edge is identified by (src, dest); make_edge keeps that unique.
;; Every GCC function becomes `cfg -> cfg` (plus the state when a label
;; may be created or a LABEL_DECL_UID assigned).
;;
;; execute_build_cfg:
;;   make_blocks, cleanup_dead_labels, group_case_labels, make_edges,
;;   assign_discriminators, cleanup_dead_labels, cleanup_tree_cfg
;;   (cleanup_control_flow_pre; forwarder removal / merging with the
;;   -O0 location checks; end_recording_case_labels; compact_blocks)
;;
;; Orderings the dump exposes are reproduced exactly: the block chain
;; (prev/next), succ vectors (push on creation, unordered_remove on
;; removal), pred vectors likewise, LABEL_DECL_UID in statement order.
;;
;; Not ported: abnormal/EH edges, computed goto, setjmp,
;; generate_range_test in convert_single_case_switch, dominator-based
;; parts (there are no PHIs at this point).
;; ============================================================

(require racket/list
         "../../kernel/data/data.rkt"
         "../../kernel/ir/gimple/types.rkt"
         "state.rkt"
         "tree.rkt"
         "gimple.rkt"
         "../../driver/dominance/dom.rkt"
         (only-in "domfix.rkt" iterate-fix-dominators!)
         (only-in "gimplify.rkt" tree-swap-operands-p))

(provide unlink-vdef-uses keep-real-use-positions stmt-defs-for-release build-cfg cleanup-tree-cfg current-loop-father-override loops-rerank make-forwarder-block fix-loop-structure loops-move-header loops-move-latch loops-duplicate-block loops-mark-removed loops-add loops-header? loops-num-of cfg-set-loops find-taken-edge stmt-ends-bb? cfg-next-stamp cfg-clear-messages cfg-add-message
         cfg-set-profile prof-count prof-count-zero? prof-prob split-edge label-to-block make-edge remove-edge create-bb set-edge-flags
         EDGE-FALLTHRU EDGE-TRUE-VALUE EDGE-FALSE-VALUE EDGE-COMPLEX
         cfg-bbs cfg-block cfg-succs cfg-preds bb-last-stmt find-fallthru-edge extract-true-false-edges
         set-block block-set-phis block-set-stmts ENTRY EXIT
         split-block set-succs set-preds prof-move-edge assign-label-uid register-label link-block unlink-block
         bb-next bb-prev
         redirect-edge-succ find-edge edge-flag? single-succ-p single-pred-p single-succ last-basic-block block-set-preds
         split-edge/st split-edges-for-insertion
         cfg-dom (struct-out Loop) find-loops loop-inside? loop-of connect-infinite-loops-to-exit replace-uses-by bb-set-last-stmt delete-basic-block replace-uses-folder
         cleanup-dead-labels redirect-edge-and-branch bb-remove-last-stmt loop-protected-forwarder? label-nonlocal?
         domtrack-sons domtrack-fresh domtrack-split-edge cfg-shape)

;; ------------------------------------------------------------
;; Edge flags (subset of EDGE_*; values are our own)
;; ------------------------------------------------------------
(define EDGE-FALLTHRU     1)
(define EDGE-ABNORMAL     2)
(define EDGE-EH           4)
(define EDGE-TRUE-VALUE   8)
(define EDGE-FALSE-VALUE 16)
(define EDGE-COMPLEX (bitwise-ior EDGE-ABNORMAL EDGE-EH))
(define (flag? f bit) (not (zero? (bitwise-and f bit))))

(define ENTRY 0)
(define EXIT 1)

;; ------------------------------------------------------------
;; GCfg field updates
;; ------------------------------------------------------------

(define (cfg-set-blocks c v) (GCfg v (GCfg-edges c) (GCfg-label->bb c) (GCfg-next-label-uid c) (GCfg-messages c) (GCfg-altered c) (GCfg-touched c) (GCfg-profile c) (GCfg-last-bb c) (GCfg-loops c)))
(define (cfg-set-edges c v) (GCfg (GCfg-blocks c) v (GCfg-label->bb c) (GCfg-next-label-uid c) (GCfg-messages c) (GCfg-altered c) (GCfg-touched c) (GCfg-profile c) (GCfg-last-bb c) (GCfg-loops c)))
(define (cfg-set-label->bb c v) (GCfg (GCfg-blocks c) (GCfg-edges c) v (GCfg-next-label-uid c) (GCfg-messages c) (GCfg-altered c) (GCfg-touched c) (GCfg-profile c) (GCfg-last-bb c) (GCfg-loops c)))
(define (cfg-set-next-label-uid c v) (GCfg (GCfg-blocks c) (GCfg-edges c) (GCfg-label->bb c) v (GCfg-messages c) (GCfg-altered c) (GCfg-touched c) (GCfg-profile c) (GCfg-last-bb c) (GCfg-loops c)))
(define (cfg-set-altered c v) (GCfg (GCfg-blocks c) (GCfg-edges c) (GCfg-label->bb c) (GCfg-next-label-uid c) (GCfg-messages c) v (GCfg-touched c) (GCfg-profile c) (GCfg-last-bb c) (GCfg-loops c)))
(define (cfg-set-touched c v) (GCfg (GCfg-blocks c) (GCfg-edges c) (GCfg-label->bb c) (GCfg-next-label-uid c) (GCfg-messages c) (GCfg-altered c) v (GCfg-profile c) (GCfg-last-bb c) (GCfg-loops c)))
(define (dump c fmt . args)
  (GCfg (GCfg-blocks c) (GCfg-edges c) (GCfg-label->bb c) (GCfg-next-label-uid c)
        (pvector-cons-right (GCfg-messages c) (apply format fmt args)) (GCfg-altered c) (GCfg-touched c) (GCfg-profile c) (GCfg-last-bb c) (GCfg-loops c)))

(define (altered c i) (cfg-set-altered c (intbits-set (GCfg-altered c) i)))
(define (cfg-add-message c m) (dump c "~a" m))
(define (cfg-set-profile c pf) (GCfg (GCfg-blocks c) (GCfg-edges c) (GCfg-label->bb c) (GCfg-next-label-uid c) (GCfg-messages c) (GCfg-altered c) (GCfg-touched c) pf (GCfg-last-bb c) (GCfg-loops c)))
;; a block count is an integer (a guessed local count) or 'zero, the
;; precise profile_count::zero () (determine_unlikely_bbs), printed
;; "[count: 0]"; prof-count reads 'zero as 0
(define (prof-count c bb)
  (let* ([pf (GCfg-profile c)] [v (and pf (intmap-ref (GProf-counts pf) bb #f))])
    (if (eq? v 'zero) 0 v)))
(define (prof-count-zero? c bb)
  (let ([pf (GCfg-profile c)]) (and pf (eq? (intmap-ref (GProf-counts pf) bb #f) 'zero))))
(define (prof-prob c src dest) (let ([pf (GCfg-profile c)]) (and pf (hash-ref (GProf-probs pf) (cons src dest) #f))))
;; edge probabilities follow their edge
(define (prof-remove-edge c src dest)
  (define pf (GCfg-profile c))
  (if pf (cfg-set-profile c (GProf (GProf-counts pf) (hash-remove (GProf-probs pf) (cons src dest)))) c))
(define (prof-move-edge c src old new)
  (define pf (GCfg-profile c))
  (cond
    [(and pf (hash-ref (GProf-probs pf) (cons src old) #f))
     => (lambda (p) (cfg-set-profile c (GProf (GProf-counts pf) (hash-set (hash-remove (GProf-probs pf) (cons src old)) (cons src new) p))))]
    [else c]))
;; the edge SRC -> DEST now leaves NEW (split_block moves the successors)
(define (prof-move-src c src new dest)
  (define pf (GCfg-profile c))
  (cond
    [(and pf (hash-ref (GProf-probs pf) (cons src dest) #f))
     => (lambda (p) (cfg-set-profile c (GProf (GProf-counts pf) (hash-set (hash-remove (GProf-probs pf) (cons src dest)) (cons new dest) p))))]
    [else c]))
;; a pass starts with an empty dump_file: the messages belong to one pass
(define (cfg-clear-messages c)
  (GCfg (GCfg-blocks c) (GCfg-edges c) (GCfg-label->bb c) (GCfg-next-label-uid c) (pvector-empty) (GCfg-altered c) (GCfg-touched c) (GCfg-profile c) (GCfg-last-bb c) (GCfg-loops c)))

;; ------------------------------------------------------------
;; Blocks and the chain
;; ------------------------------------------------------------

(define (cfg-block c i) (intmap-ref (GCfg-blocks c) i #f))
(define (set-block c b) (cfg-set-blocks c (intmap-set (GCfg-blocks c) (GBlock-index b) b)))
(define (block-set-stmts b s) (GBlock (GBlock-index b) (GBlock-phis b) s (GBlock-prev b) (GBlock-next b) (GBlock-preds b)))
(define (block-set-prev b p) (GBlock (GBlock-index b) (GBlock-phis b) (GBlock-stmts b) p (GBlock-next b) (GBlock-preds b)))
(define (block-set-next b n) (GBlock (GBlock-index b) (GBlock-phis b) (GBlock-stmts b) (GBlock-prev b) n (GBlock-preds b)))
(define (block-set-phis b p) (GBlock (GBlock-index b) p (GBlock-stmts b) (GBlock-prev b) (GBlock-next b) (GBlock-preds b)))
(define (block-set-preds b p) (GBlock (GBlock-index b) (GBlock-phis b) (GBlock-stmts b) (GBlock-prev b) (GBlock-next b) p))
(define (set-stmts c i s) (set-block c (block-set-stmts (cfg-block c i) s)))
(define (stmts c i) (GBlock-stmts (cfg-block c i)))
(define (bb-next c i) (GBlock-next (cfg-block c i)))
(define (bb-prev c i) (GBlock-prev (cfg-block c i)))
;; last_basic_block: never decreases before compact_blocks; the watermark
;; is kept once a block is created after a deletion (#f: maximum index + 1)
(define (last-basic-block c) (max (add1 (car (intmap-max-entry (GCfg-blocks c)))) (or (GCfg-last-bb c) 0)))
(define (cfg-set-last-bb c v)
  (GCfg (GCfg-blocks c) (GCfg-edges c) (GCfg-label->bb c) (GCfg-next-label-uid c) (GCfg-messages c) (GCfg-altered c) (GCfg-touched c) (GCfg-profile c) v (GCfg-loops c)))

;; FOR_EACH_BB_FN: the chain between ENTRY and EXIT, as indices
(define (cfg-bbs c)
  (let loop ([i (bb-next c ENTRY)] [acc (pvector-empty)])
    (if (= i EXIT) acc (loop (bb-next c i) (pvector-cons-right acc i)))))

;; link_block / unlink_block
(define (link-block c i after)
  (define nxt (bb-next c after))
  (let* ([c (set-block c (block-set-next (block-set-prev (cfg-block c i) after) nxt))]
         [c (set-block c (block-set-next (cfg-block c after) i))]
         [c (set-block c (block-set-prev (cfg-block c nxt) i))])
    c))
(define (unlink-block c i)
  (define b (cfg-block c i))
  (let* ([c (set-block c (block-set-prev (cfg-block c (GBlock-next b)) (GBlock-prev b)))]
         [c (set-block c (block-set-next (cfg-block c (GBlock-prev b)) (GBlock-next b)))]
         [c (set-block c (block-set-prev (block-set-next (cfg-block c i) #f) #f))])
    c))

;; create_bb: a new index, linked after AFTER: (values index cfg)
(define (create-bb c stmts after)
  (define i (last-basic-block c))
  (define c1 (cfg-set-last-bb (cfg-set-blocks c (intmap-set (GCfg-blocks c) i (GBlock i (pvector-empty) stmts #f #f (pvector-empty)))) (add1 i)))
  (values i (link-block c1 i after)))

;; expunge_block
(define (expunge-block c i)
  (define c1 (unlink-block c i))
  (cfg-set-edges (cfg-set-blocks c1 (intmap-remove (GCfg-blocks c1) i)) (intmap-remove (GCfg-edges c1) i)))

;; ------------------------------------------------------------
;; Statements in blocks
;; ------------------------------------------------------------

;; gimple_set_bb for a label: LABEL_DECL_UID on first assignment (state),
;; label_to_block_map entry (cfg)
(define (assign-label-uid st c l)
  (cond
    [(decl-flag st l 'label-uid #f) (values st c)]
    [else (values (set-decl-flag st l 'label-uid (GCfg-next-label-uid c))
                  (cfg-set-next-label-uid c (add1 (GCfg-next-label-uid c))))]))
(define (register-label c l i) (cfg-set-label->bb c (intmap-set (GCfg-label->bb c) (decl-uid l) i)))
(define (note-stmt-bb st c g i)
  (cond
    [(glabel? g)
     (define-values (st1 c1) (assign-label-uid st c (glabel-label g)))
     (values st1 (register-label c1 (glabel-label g) i))]
    [else (values st c)]))

(define (bb-append-stmt st c i g)
  (define-values (st1 c1) (note-stmt-bb st c g i))
  (values st1 (set-stmts c1 i (pvector-cons-right (stmts c1 i) g))))
;; insert at position POS: (values st cfg)
(define (bb-insert-stmt-at st c i pos g)
  (define-values (st1 c1) (note-stmt-bb st c g i))
  (define s (stmts c1 i))
  (values st1 (set-stmts c1 i (pvector-append (pvector-cons-right (pvector-take s pos) g) (pvector-drop s pos)))))
(define (bb-remove-stmt-at c i pos)
  (define s (stmts c i))
  (set-stmts c i (pvector-append (pvector-take s pos) (pvector-drop s (add1 pos)))))
(define (bb-remove-last-stmt c i) (set-stmts c i (pvector-drop-right (stmts c i) 1)))
(define (bb-set-last-stmt c i g) (set-stmts c i (seq-replace-last (stmts c i) g)))

(define (bb-last-stmt c i) (seq-last (stmts c i)))
(define (bb-first-stmt c i) (seq-first (stmts c i)))
(define (bb-first-non-label-stmt c i) (for/first ([g (in-pvector (stmts c i))] #:unless (glabel? g)) g))
(define (bb-leading-label-count c i)
  (define s (stmts c i))
  (let loop ([k 0]) (if (and (< k (pvector-length s)) (glabel? (pvector-ref s k))) (loop (add1 k)) k)))

(define (label-to-block c l) (intmap-ref (GCfg-label->bb c) (decl-uid l) #f))

;; ------------------------------------------------------------
;; Edges
;; ------------------------------------------------------------

(define (cfg-succs c i) (intmap-ref (GCfg-edges c) i (pvector-empty)))
(define (set-succs c i v) (cfg-set-edges c (intmap-set (GCfg-edges c) i v)))
(define (cfg-preds c i) (GBlock-preds (cfg-block c i)))
(define (set-preds c i v) (set-block c (block-set-preds (cfg-block c i) v)))

(define (pvector-unordered-remove v k)
  (define n (pvector-length v))
  (if (= k (sub1 n)) (pvector-drop-right v 1) (pvector-drop-right (pvector-set v k (pvector-last v)) 1)))

(define (edge-index c src dest)
  (for/first ([e (in-pvector (cfg-succs c src))] [k (in-naturals)] #:when (= (GEdge-dest e) dest)) k))
(define (find-edge c src dest)
  (define k (edge-index c src dest))
  (and k (pvector-ref (cfg-succs c src) k)))
(define (set-edge c src e)
  (set-succs c src (pvector-set (cfg-succs c src) (edge-index c src (GEdge-dest e)) e)))
(define (edge-set-flags e f) (GEdge (GEdge-dest e) f (GEdge-goto-locus e)))
(define (edge-set-locus e l) (GEdge (GEdge-dest e) (GEdge-flags e) l))
(define (set-edge-locus c src dest l) (set-edge c src (edge-set-locus (find-edge c src dest) l)))
(define (set-edge-flags c src dest f) (set-edge c src (edge-set-flags (find-edge c src dest) f)))
(define (or-edge-flags c src dest f)
  (define e (find-edge c src dest))
  (set-edge c src (edge-set-flags e (bitwise-ior (GEdge-flags e) f))))

;; make_edge: (values new? cfg); an existing edge only gets the flags ORed
(define (make-edge c src dest flags)
  (cond
    [(find-edge c src dest) (values #f (or-edge-flags c src dest flags))]
    [else
     (let* ([c (set-succs c src (pvector-cons-right (cfg-succs c src) (GEdge dest flags #f)))]
            [c (set-preds c dest (pvector-cons-right (cfg-preds c dest) src))])
       (values #t c))]))

;; the next use-list stamp of a function (see gimple.rkt restamp)
(define (cfg-next-stamp c)
  (add1 (for*/fold ([mx 0]) ([i (in-pvector (cfg-bbs c))]
                             [g (in-sequences (in-pvector (GBlock-phis (cfg-block c i))) (in-pvector (GBlock-stmts (cfg-block c i))))])
          (max mx (stmt-max-stamp g)))))
;; restamp a block's PHIs against their previous versions, (values phis next)
(define (restamp-phis old-phis new-phis n0)
  (for/fold ([acc (pvector-empty)] [n n0] #:result (values acc n)) ([old (in-pvector old-phis)] [new (in-pvector new-phis)])
    (define-values (g n1) (restamp old new n))
    (values (pvector-cons-right acc g) n1)))

;; gimple_split_block: the statements from index K on move to a new
;; block placed right after BB, which takes over BB's successor edges
;; (their PHI arguments keep their slots), with a fallthru edge BB -> NEW.
;; The new block starts with BB's count.
(define (split-block c bb k)
  (define b (cfg-block c bb))
  (define all (GBlock-stmts b))
  (define head (for/pvector ([g (in-pvector all)] [i (in-naturals)] #:when (< i k)) g))
  (define tail (for/pvector ([g (in-pvector all)] [i (in-naturals)] #:when (>= i k)) g))
  (define-values (nb c1) (create-bb (set-block c (block-set-stmts b head)) tail bb))
  (define succs (cfg-succs c1 bb))
  ;; move the successor edges
  (define c2
    (for/fold ([c (set-succs (set-succs c1 nb succs) bb (pvector-empty))]) ([e (in-pvector succs)])
      (define d (GEdge-dest e))
      (define db (cfg-block c d))
      (define pk (pvector-index-of (GBlock-preds db) bb))
      (let* ([c (prof-move-src c bb nb d)]
             [c (set-block c (block-set-preds (block-set-phis db (for/pvector ([ph (in-pvector (GBlock-phis db))])
                                                                   (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph)
                                                                         (for/pvector ([a (in-pvector (gphi-args ph))])
                                                                           (if (= (car a) bb) (cons nb (cdr a)) a)))))
                                               (pvector-set (GBlock-preds db) pk nb)))])
        c)))
  (define-values (_n c3) (make-edge c2 bb nb EDGE-FALLTHRU))
  (define pf (GCfg-profile c3))
  (define c4
    (if pf
        ;; split_block: new_bb->count = bb->count (an uninitialized count stays so)
        (cfg-set-profile c3 (GProf (let ([n (intmap-ref (GProf-counts pf) bb #f)])
                                     (if n (intmap-set (GProf-counts pf) nb n) (GProf-counts pf)))
                                   (hash-set (GProf-probs pf) (cons bb nb) 134217728)))
        c3))
  (values nb c4))

;; remove_edge (disconnect_src + disconnect_dest, both unordered_remove);
;; the PHI arguments of DEST for the edge go with it (remove_phi_args,
;; same unordered removal so arguments stay aligned with the preds)
(define (remove-edge c0 src dest)
  ;; remove_edge: LOOPS_NEED_FIXUP (irreducible regions are not marked)
  (define c (prof-remove-edge (loops-need-fixup c0) src dest))
  (define k (pvector-index-of (cfg-preds c dest) src))
  (define b (cfg-block c dest))
  (define-values (phis* _n)
    (restamp-phis (GBlock-phis b)
                  (for/pvector ([ph (in-pvector (GBlock-phis b))])
                    (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph)
                          (pvector-unordered-remove (gphi-args ph) k)))
                  (cfg-next-stamp c)))
  (let* ([c (set-succs c src (pvector-unordered-remove (cfg-succs c src) (edge-index c src dest)))]
         [c (set-block c (block-set-preds (block-set-phis b phis*)
                                          (pvector-unordered-remove (GBlock-preds b) k)))])
    c))

;; redirect_edge_succ: the edge keeps its slot in SRC's succs
;; (disconnect_dest + connect_dest)
(define (redirect-edge-succ c0 src old new)
  (define c (prof-move-edge c0 src old new))
  (define k (edge-index c src old))
  (define e (pvector-ref (cfg-succs c src) k))
  (define pk (pvector-index-of (cfg-preds c old) src))
  (define ob (cfg-block c old))
  (define-values (phis* _n)
    (restamp-phis (GBlock-phis ob)
                  (for/pvector ([ph (in-pvector (GBlock-phis ob))])
                    (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph)
                          (pvector-unordered-remove (gphi-args ph) pk)))
                  (cfg-next-stamp c)))
  (let* ([c (set-block c (block-set-preds (block-set-phis ob phis*)
                                           (pvector-unordered-remove (GBlock-preds ob) pk)))]
         [c (set-succs c src (pvector-set (cfg-succs c src) k (GEdge new (GEdge-flags e) (GEdge-goto-locus e))))]
         [c (set-preds c new (pvector-cons-right (cfg-preds c new) src))])
    c))

;; redirect_edge_succ_nodup: an existing edge to NEW takes E's flags and
;; probability (profile_probability operator+: never is the identity,
;; uninitialized absorbs, the sum is capped)
(define (redirect-edge-succ-nodup c src old new)
  (define s (find-edge c src new))
  (cond
    [(and s (not (= old new)))
     (define e (find-edge c src old))
     (define pf (GCfg-profile c))
     (define ps (prof-prob c src new)) (define pe (prof-prob c src old))
     (define sum (cond [(eqv? pe 0) ps] [(eqv? ps 0) pe] [(not (and ps pe)) #f] [else (min (+ ps pe) 134217728)]))
     (define c1 (if pf
                    (cfg-set-profile c (GProf (GProf-counts pf) (if sum (hash-set (GProf-probs pf) (cons src new) sum) (hash-remove (GProf-probs pf) (cons src new)))))
                    c))
     (remove-edge (or-edge-flags c1 src new (GEdge-flags e)) src old)]
    [else (redirect-edge-succ c src old new)]))

(define (single-succ-p c i) (= 1 (pvector-length (cfg-succs c i))))
(define (single-pred-p c i) (= 1 (pvector-length (cfg-preds c i))))
(define (single-succ-edge c i) (pvector-first (cfg-succs c i)))
(define (single-succ c i) (GEdge-dest (single-succ-edge c i)))
(define (single-pred c i) (pvector-first (cfg-preds c i)))
(define (edge-flag? e f) (flag? (GEdge-flags e) f))

(define (find-fallthru-edge c i)
  (for/first ([e (in-pvector (cfg-succs c i))] #:when (edge-flag? e EDGE-FALLTHRU)) e))

;; extract_true_false_edges_from_block
(define (extract-true-false-edges c i)
  (define e0 (pvector-ref (cfg-succs c i) 0))
  (define e1 (pvector-ref (cfg-succs c i) 1))
  (if (edge-flag? e0 EDGE-TRUE-VALUE) (values e0 e1) (values e1 e0)))

;; ------------------------------------------------------------
;; Statement predicates (tree-cfg.cc)
;; ------------------------------------------------------------

(define (label-nonlocal? st l) (decl-flag st l 'nonlocal #f))
(define (label-forced? st l) (decl-flag st l 'forced #f))
(define (ctrl-altering? g) (and (gcall? g) (stmt-flag g 'ctrl-altering #f)))
;; is_ctrl_stmt / stmt_ends_bb_p
(define (ctrl-stmt? g) (or (gcond? g) (gswitch? g) (ggoto? g) (greturn? g)))
(define (stmt-ends-bb? g) (or (ctrl-stmt? g) (ctrl-altering? g)))

;; stmt_starts_bb_p
(define (stmt-starts-bb? st g prev)
  (cond
    [(glabel? g)
     (define l (glabel-label g))
     (cond
       [(or (label-nonlocal? st l) (label-forced? st l)) #t]
       [(glabel? prev)
        (define p (glabel-label prev))
        (or (label-nonlocal? st p) (not (decl-flag st p 'artificial)))]
       [else #t])]
    [(gcall? g) (flag? (gcall-ecf g) ECF-RETURNS-TWICE)]
    [else #f]))

;; ------------------------------------------------------------
;; make_blocks
;; ------------------------------------------------------------

(define (make-blocks st c body)
  (for/fold ([c c] [st st] [b ENTRY] [start-new #t] [prev #f] #:result (values c st))
            ([g0 (in-pvector body)])
    ;; gimple_call_initialize_ctrl_altering (C subset: noreturn only)
    (define g (if (and (gcall? g0) (gimple-call-noreturn-p g0)) (stmt-set-flag g0 'ctrl-altering #t) g0))
    (define new? (or start-new (stmt-starts-bb? st g prev)))
    (define-values (b1 c1) (if new? (create-bb c (pvector-empty) b) (values b c)))
    (define-values (st2 c2) (bb-append-stmt st c1 b1 g))
    (values c2 st2 b1 (stmt-ends-bb? g) g)))

;; ------------------------------------------------------------
;; cleanup_dead_labels
;; ------------------------------------------------------------

(define (cleanup-dead-labels st c)
  ;; main label per block: the first label, or the first user label after an artificial one
  (define main
    (for/fold ([main intmap-empty]) ([i (in-pvector (cfg-bbs c))])
      (let loop ([k 0] [main main])
        (define s (stmts c i))
        (cond
          [(not (and (< k (pvector-length s)) (glabel? (pvector-ref s k)))) main]
          [else
           (define l (glabel-label (pvector-ref s k)))
           (cond
             [(not (intmap-ref main i #f)) (loop (add1 k) (intmap-set main i l))]
             [(and (not (decl-flag st l 'artificial)) (decl-flag st (intmap-ref main i) 'artificial)) (intmap-set main i l)]
             [else (loop (add1 k) main)])]))))
  ;; main_block_label: (values label main used)
  (define (main-block-label l main used)
    (define i (label-to-block c l))
    (define main1 (if (intmap-ref main i #f) main (intmap-set main i l)))
    (values (intmap-ref main1 i) main1 (intbits-set used i)))
  ;; redirect every reference to the main label of its block
  (define-values (c1 main1 used1)
    (for/fold ([c c] [main main] [used intbits-empty] #:result (values c main used)) ([i (in-pvector (cfg-bbs c))])
      (define g (bb-last-stmt c i))
      (cond
        [(gcond? g)
         (define-values (t main1 used1) (if (gcond-true-label g) (main-block-label (gcond-true-label g) main used) (values #f main used)))
         (define-values (f main2 used2) (if (gcond-false-label g) (main-block-label (gcond-false-label g) main1 used1) (values #f main1 used1)))
         (values (bb-set-last-stmt c i (gcond (gcond-loc g) (gcond-flags g) (gcond-code g) (gcond-lhs g) (gcond-rhs g) t f)) main2 used2)]
        [(gswitch? g)
         (define-values (dc main1 used1)
           (let-values ([(l m u) (main-block-label (case-label (gswitch-default-case g)) main used)])
             (values (tree-set-operand (gswitch-default-case g) 2 l) m u)))
         (define-values (cases main2 used2)
           (for/fold ([acc (pvector-empty)] [main main1] [used used1] #:result (values acc main used)) ([cs (in-pvector (gswitch-cases g))])
             (define-values (l m u) (main-block-label (case-label cs) main used))
             (values (pvector-cons-right acc (tree-set-operand cs 2 l)) m u)))
         (values (bb-set-last-stmt c i (gswitch (gswitch-loc g) (gswitch-flags g) (gswitch-index g) dc cases)) main2 used2)]
        [(ggoto? g)
         (define-values (l main1 used1) (main-block-label (ggoto-dest g) main used))
         (values (bb-set-last-stmt c i (ggoto (ggoto-loc g) (ggoto-flags g) l)) main1 used1)]
        [else (values c main used)])))
  ;; purge the dead leading labels
  (for/fold ([c c1]) ([i (in-pvector (cfg-bbs c1))])
    (define keep (and (intbits-ref used1 i) (intmap-ref main1 i #f)))
    (cond
      [(not (intmap-ref main1 i #f)) c]
      [else
       (define n (bb-leading-label-count c i))
       (define s (stmts c i))
       (define kept
         (for/pvector ([g (in-pvector (pvector-take s n))]
                       #:when (let ([l (glabel-label g)])
                                (or (and keep (decl-eq? l keep)) (not (decl-flag st l 'artificial))
                                    (label-nonlocal? st l) (label-forced? st l))))
           g))
       (set-stmts c i (pvector-append kept (pvector-drop s n)))])))

;; ------------------------------------------------------------
;; group_case_labels
;; ------------------------------------------------------------

;; group_case_labels_stmt; our gswitch keeps the default separately, so
;; GCC's index i is (sub1 i) in `cases`.  Returns the new statement.
(define (group-case-labels-stmt c g)
  (define default-bb (label-to-block c (case-label (gswitch-default-case g))))
  (define old (gswitch-cases g))
  (define old-size (pvector-length old))
  (define new
    (let loop ([i 0] [acc (pvector-empty)])
      (cond
        [(>= i old-size) acc]
        [else
         (define base (pvector-ref old i))
         (define base-bb (label-to-block c (case-label base)))
         (cond
           [(or (not base-bb) (= base-bb default-bb)) (loop (add1 i) acc)]
           [else
            (define-values (next base*)
              (let merge ([j (add1 i)] [high (or (case-high base) (case-low base))] [base base])
                (cond
                  [(>= j old-size) (values j base)]
                  [else
                   (define m (pvector-ref old j))
                   (cond
                     [(and (eqv? (label-to-block c (case-label m)) base-bb)
                           (= (integer-cst-value (case-low m)) (add1 (integer-cst-value high))))
                      (define h (or (case-high m) (case-low m)))
                      (merge (add1 j) h (tree-set-operand base 1 h))]
                     [else (values j base)])])))
            (loop next (pvector-cons-right acc base*))])])))
  (if (< (pvector-length new) old-size)
      (gswitch (gswitch-loc g) (gswitch-flags g) (gswitch-index g) (gswitch-default-case g) new)
      g))

(define (group-case-labels c)
  (for/fold ([c c]) ([i (in-pvector (cfg-bbs c))])
    (define g (bb-last-stmt c i))
    (if (gswitch? g) (bb-set-last-stmt c i (group-case-labels-stmt c g)) c)))

;; ------------------------------------------------------------
;; make_edges
;; ------------------------------------------------------------

(define (make-edges c)
  (define-values (_n c1) (make-edge c ENTRY (bb-next c ENTRY) EDGE-FALLTHRU))
  (for/fold ([c c1]) ([i (in-pvector (cfg-bbs c1))]) (make-edges-bb c i)))

(define (stmt-location g) (and g (stmt-loc g)))

(define (make-edges-bb c i)
  (define last (bb-last-stmt c i))
  (define (with-locus c dest l) (set-edge-locus c i dest l))
  (cond
    [(not last) c]
    [(ggoto? last)                        ; make_goto_expr_edges (simple goto)
     (define dest (label-to-block c (ggoto-dest last)))
     (define-values (_n c1) (make-edge c i dest EDGE-FALLTHRU))
     (bb-remove-last-stmt (with-locus c1 dest (stmt-loc last)) i)]
    [(greturn? last)
     (define-values (_n c1) (make-edge c i EXIT 0))
     (with-locus c1 EXIT (stmt-loc last))]
    [(gcond? last) (make-cond-expr-edges c i last)]
    [(gswitch? last)
     (for/fold ([c c]) ([cs (in-pvector (pvector-cons-left (gswitch-cases last) (gswitch-default-case last)))])
       (define-values (_n c1) (make-edge c i (label-to-block c (case-label cs)) 0))
       c1)]
    [(and (gcall? last) (gimple-call-noreturn-p last)) c]
    [else
     (define-values (_n c1) (make-edge c i (bb-next c i) EDGE-FALLTHRU))
     c1]))

;; make_cond_expr_edges
(define (make-cond-expr-edges c i g)
  (define then-bb (label-to-block c (gcond-true-label g)))
  (define else-bb (label-to-block c (gcond-false-label g)))
  (define-values (_n1 c1) (make-edge c i then-bb EDGE-TRUE-VALUE))
  (define c2 (set-edge-locus c1 i then-bb (stmt-location (bb-first-stmt c1 then-bb))))
  (define-values (new2 c3) (make-edge c2 i else-bb EDGE-FALSE-VALUE))
  (define c4 (if new2 (set-edge-locus c3 i else-bb (stmt-location (bb-first-stmt c3 else-bb))) c3))
  (bb-set-last-stmt c4 i (gcond (gcond-loc g) (gcond-flags g) (gcond-code g) (gcond-lhs g) (gcond-rhs g) #f #f)))

;; ------------------------------------------------------------
;; assign_discriminators (trunk version, 385d9937f0e)
;; ------------------------------------------------------------

;; assign_discriminator: LOCATION_LINE of a location without a locus is 0.
;; MAP: immutable hash line -> (cons bb-id discrim).  (values loc map)
(define (assign-discriminator loc bb-id map)
  (define line (let ([s (gloc-spot loc)]) (if s (cadr s) 0)))
  (define e (hash-ref map line #f))
  (cond
    [(not e) (values loc (hash-set map line (cons bb-id 0)))]
    [else
     (define e* (if (= (car e) bb-id) e (cons bb-id (add1 (cdr e)))))
     (define map* (if (eq? e e*) map (hash-set map line e*)))
     (values (if (zero? (cdr e*)) loc (location-with-discriminator loc (cdr e*))) map*)]))

(define (assign-discriminators c)
  (for/fold ([c c] [map (hash)] [bb-id 0] #:result c) ([i (in-pvector (cfg-bbs c))])
    ;; statements
    (define-values (s* map1 bb-id1)
      (for/fold ([acc (pvector-empty)] [map map] [bb-id bb-id] [prev-loc #f] [prev-rep #f]
                 #:result (values acc map bb-id))
                ([g (in-pvector (stmts c i))])
        (define loc (stmt-loc g))
        (cond
          [(not loc) (values (pvector-cons-right acc g) map bb-id prev-loc prev-rep)]
          [else
           (define-values (rep map1 prev-loc1)
             (if (equal? loc prev-loc)
                 (values prev-rep map loc)
                 (let-values ([(r m) (assign-discriminator loc bb-id map)]) (values r m loc))))
           (define g* (stmt-set-loc g rep))
           ;; break basic blocks after each call
           (if (gcall? g)
               (values (pvector-cons-right acc g*) map1 (add1 bb-id) #f rep)
               (values (pvector-cons-right acc g*) map1 bb-id prev-loc1 rep))])))
    (define c1 (set-stmts c i s*))
    (define bb-id2 (if (single-succ-p c1 i) bb-id1 (add1 bb-id1)))
    ;; successor edges
    (define-values (succs* map2 bb-id3)
      (for/fold ([acc (pvector-empty)] [map map1] [bb-id bb-id2] #:result (values acc map bb-id)) ([e (in-pvector (cfg-succs c1 i))])
        (define-values (e* map*)
          (if (GEdge-goto-locus e)
              (let-values ([(l m) (assign-discriminator (GEdge-goto-locus e) bb-id map)]) (values (edge-set-locus e l) m))
              (values e map)))
        (values (pvector-cons-right acc e*) map* (add1 bb-id))))
    (values (set-succs c1 i succs*) map2 (add1 bb-id3))))

;; ------------------------------------------------------------
;; cleanup_tree_cfg (tree-cfgcleanup.cc, -O0, no loops, no PHIs)
;; ------------------------------------------------------------

;; remove_bb + delete_basic_block
(define (delete-basic-block c i)
  ;; remove_bb: the statements from last to first (release_defs: the VDEF,
  ;; then the LHS), then the PHI results (remove_phi_nodes) are released
  (for* ([g (in-list (reverse (pvector->list (stmts c i))))] [d (in-list (stmt-defs-for-release g))]) (log-ssa-release! (ssa-name-version d)))
  (for ([ph (in-pvector (GBlock-phis (cfg-block c i)))]) (log-ssa-release! (ssa-name-version (gphi-result ph))))
  (let* ([c (dump c "Removing basic block ~a" i)]
         ;; delete_basic_block: a removed header marks its loop for removal
         ;; (the block is gone, so fix_loop_structure prints nothing for it)
         [c (loops-forget-block (loops-delete-block c i) i)]
         [c (set-stmts c i (pvector-empty))]
         [c (for/fold ([c c]) ([src (in-pvector (cfg-preds c i))]) (remove-edge c src i))]
         [c (for/fold ([c c]) ([e (in-pvector (cfg-succs c i))]) (remove-edge c i (GEdge-dest e)))])
    (expunge-block c i)))

;; ---- cleanup_control_flow_bb ----------------------------------------

;; gimple_simplify on a GIMPLE_COND, constant-operand subset
(define (cond-constant-value st g)
  (define l (gcond-lhs g)) (define r (gcond-rhs g))
  (and (eq? (tree-code l) 'integer_cst) (eq? (tree-code r) 'integer_cst)
       (let ([a (integer-cst-value l)] [b (integer-cst-value r)])
         (define v
           (case (gcond-code g)
             [(eq_expr) (= a b)] [(ne_expr) (not (= a b))]
             [(lt_expr) (< a b)] [(le_expr) (<= a b)] [(gt_expr) (> a b)] [(ge_expr) (>= a b)]
             [else 'unknown]))
         (and (boolean? v) (build-int-cst st (boolean-type st) (if v 1 0))))))

;; find_case_label_for_value: linear scan over the sorted cases, default otherwise
(define (find-case-label-for-value g v)
  (define n (integer-cst-value v))
  (or (for/first ([cs (in-pvector (gswitch-cases g))]
                  #:when (let ([lo (integer-cst-value (case-low cs))]
                               [hi (integer-cst-value (or (case-high cs) (case-low cs)))])
                           (<= lo n hi)))
        cs)
      (gswitch-default-case g)))

;; find_taken_edge: the GEdge or #f
(define (find-taken-edge st c i val)
  (define g (bb-last-stmt c i))
  (cond
    [(gcond? g)
     (define v (or val (cond-constant-value st g)))
     (cond
       [(not (and v (eq? (tree-code v) 'integer_cst))) #f]
       [else (define-values (t f) (extract-true-false-edges c i)) (if (integer-zerop v) f t)])]
    [(gswitch? g)
     (define taken
       (cond
         [(pvector-empty? (gswitch-cases g)) (gswitch-default-case g)]
         [else
          (define v (or val (gswitch-index g)))
          (and (eq? (tree-code v) 'integer_cst) (find-case-label-for-value g v))]))
     (and taken (find-edge c i (label-to-block c (case-label taken))))]
    [else (and (single-succ-p c i) (single-succ-edge c i))]))

;; convert_single_case_switch: (values converted? cfg)
(define (convert-single-case-switch st c i g)
  (cond
    [(not (= 1 (pvector-length (gswitch-cases g)))) (values #f c)]
    [else
     (define index (gswitch-index g))
     (define cs (pvector-first (gswitch-cases g)))
     (when (case-high cs)
       (error 'convert-single-case-switch "range case needs generate_range_test (not ported)"))
     (define default-bb (label-to-block c (case-label (gswitch-default-case g))))
     (define case-bb (label-to-block c (case-label cs)))
     (define cnd (gimple-build-cond 'eq_expr index (fold-convert st (tree-type index) (case-low cs)) #f #f (stmt-loc g)))
     (let* ([c (bb-set-last-stmt c i cnd)]
            [c (or-edge-flags c i case-bb EDGE-TRUE-VALUE)]
            [c (or-edge-flags c i default-bb EDGE-FALSE-VALUE)])
       (values #t c))]))

;; canonicalize_bool_cond: (values swapped? cfg)
(define (canonicalize-bool-cond st c i g cond->string)
  (define t (tree-type (gcond-lhs g)))
  (define code (gcond-code g))
  (cond
    [(not (memq code '(eq_expr ne_expr))) (values #f c)]
    [(not (or (boolean-type-p st t) (and (integral-type-p st t) (eqv? (type-attr st t 'precision) 1)))) (values #f c)]
    [(and (eq? code 'eq_expr) (not (integer-zerop (gcond-rhs g)))) (values #f c)]
    [(and (eq? code 'ne_expr) (not (integer-onep (gcond-rhs g)))) (values #f c)]
    [else
     (define n (gimple-build-cond 'ne_expr (gcond-lhs g) (build-zero-cst st t) #f #f (stmt-loc g)))
     (define succs* (for/pvector ([e (in-pvector (cfg-succs c i))])
                      (edge-set-flags e (bitwise-xor (GEdge-flags e) (bitwise-ior EDGE-TRUE-VALUE EDGE-FALSE-VALUE)))))
     ;; print_gimple_expr (TDF_RHS_ONLY) of a cond: "lhs op rhs"
     (values #t (dump (set-succs (bb-set-last-stmt c i n) i succs*) "  Swapped '~a'" (cond->string st n)))]))

;; cleanup_control_expr_graph: (values changed? cfg)
(define (cleanup-control-expr-graph st c i cond->string)
  (define-values (taken retval c1)
    (cond
      [(not (single-succ-p c i))
       (define-values (_cv c1) (if (gswitch? (bb-last-stmt c i)) (convert-single-case-switch st c i (bb-last-stmt c i)) (values #f c)))
       (define-values (_sw c2) (if (gcond? (bb-last-stmt c1 i)) (canonicalize-bool-cond st c1 i (bb-last-stmt c1 i) cond->string) (values #f c1)))
       (define g (bb-last-stmt c2 i))
       (define val (cond [(gcond? g) (cond-constant-value st g)] [(gswitch? g) (gswitch-index g)] [else #f]))
       (define te (find-taken-edge st c2 i val))
       (cond
         [(not te) (values #f #f c2)]
         [else
          ;; remove all the edges except the one that is always executed
          (define-values (c3 removed)
            (let loop ([c c2] [k 0] [removed #f])
              (define succs (cfg-succs c i))
              (cond
                [(>= k (pvector-length succs)) (values c removed)]
                [(= (GEdge-dest (pvector-ref succs k)) (GEdge-dest te)) (loop c (add1 k) removed)]
                [else
                 ;; taken_edge->probability += e->probability
                 (define d (GEdge-dest (pvector-ref succs k)))
                 (define pf (GCfg-profile c))
                 (define pt (prof-prob c i (GEdge-dest te))) (define pe (prof-prob c i d))
                 (define c* (if (and pf pt pe)
                                (cfg-set-profile c (GProf (GProf-counts pf) (hash-set (GProf-probs pf) (cons i (GEdge-dest te)) (min (+ pt pe) 134217728))))
                                c))
                 (loop (remove-edge c* i d) k #t)])))
          (values te removed c3)])]
      [else (values (single-succ-edge c i) #f c)]))
  (cond
    [(not taken) (values #f c1)]
    [else
     (define dest (GEdge-dest taken))
     (let* ([c (altered c1 i)]
            [c (bb-remove-last-stmt c i)]
            [e (find-edge c i dest)]
            [c (set-edge c i (edge-set-flags e (bitwise-ior EDGE-FALLTHRU
                                                            (bitwise-and (GEdge-flags e) (bitwise-not (bitwise-ior EDGE-TRUE-VALUE EDGE-FALSE-VALUE))))))])
       (values retval c))]))

;; cleanup_call_ctrl_altering_flag: a control-altering call ending a block
;; loses the flag when it is const / pure (not looping) or leaf; GCC 13
;; and later keep it on a noreturn call
(define (clear-ctrl-altering? st g)
  (define flags (call-ecf st g))
  (define d (gcall-fndecl g))
  (define leaf? (let ([a (and d (tree-attr d 'attributes #f))]) (and (list? a) (member "leaf" a) #t)))
  (and (or (< (gcc-major-version st) 13) (zero? (bitwise-and flags ECF-NORETURN)))
       (or (and (not (zero? (bitwise-and flags (bitwise-ior ECF-CONST ECF-PURE))))
                (zero? (bitwise-and flags ECF-LOOPING)))
           leaf?)))
;; cleanup_control_flow_bb: (values changed? cfg)
(define (cleanup-control-flow-bb st c0 i cond->string)
  (define g0 (bb-last-stmt c0 i))
  (define g (if (and g0 (ctrl-altering? g0) (clear-ctrl-altering? st g0)) (stmt-set-flag g0 'ctrl-altering #f) g0))
  (define c (if (eq? g g0) c0 (bb-set-last-stmt c0 i g)))
  (cond
    [(not g) (values #f c)]
    [(or (gcond? g) (gswitch? g)) (cleanup-control-expr-graph st c i cond->string)]
    ;; gimple_call_noreturn_p reads the callee's current flags: a callee
    ;; local-pure-const found noreturn makes its existing calls noreturn
    [(and (gcall? g) (not (zero? (bitwise-and (call-ecf st g) ECF-NORETURN))))
     ;; remove_fallthru_edge (the flag is left as it is; GCC 13 and later
     ;; never clear it on a noreturn call)
     (define ft (find-fallthru-edge c i))
     (define c1 (if ft (remove-edge c i (GEdge-dest ft)) c))
     (values (and ft #t) (if (< (gcc-major-version st) 13) c1 (bb-set-last-stmt c1 i (stmt-set-flag g 'ctrl-altering #t))))]
    [else (values #f c)]))

;; ---- cleanup_control_flow_pre -----------------------------------------

(define (cleanup-control-flow-pre st c cond->string)
  ;; pre-order DFS over successor edges, as an explicit stack of (succs . index)
  (define-values (c1 visited retval)
    (let loop ([c c] [stack (list (cons (cfg-succs c ENTRY) 0))] [visited intbits-empty] [retval #f])
      (cond
        [(null? stack) (values c visited retval)]
        [else
         (define top (car stack))
         (define dest (GEdge-dest (pvector-ref (car top) (cdr top))))
         (cond
           [(and (not (= dest EXIT)) (not (intbits-ref visited dest)))
            (define-values (ch c1) (cleanup-control-flow-bb st c dest cond->string))
            (define succs (cfg-succs c1 dest))
            (loop c1 (if (pvector-empty? succs) stack (cons (cons succs 0) stack))
                  (intbits-set visited dest) (or ch retval))]
           [(< (add1 (cdr top)) (pvector-length (car top)))
            (loop c (cons (cons (car top) (add1 (cdr top))) (cdr stack)) visited retval)]
           [else (loop c (cdr stack) visited retval)])])))
  ;; remove all unreachable blocks, by index
  (for/fold ([c c1] [retval retval] #:result (values retval c)) ([i (in-range 2 (last-basic-block c1))])
    (if (and (cfg-block c i) (not (intbits-ref visited i)))
        (values (delete-basic-block c i) #t)
        (values c retval))))

;; ---- merging ------------------------------------------------------------

;; gimple_can_merge_blocks_p (== want_merge_blocks_p here: counts are uninitialized)
(define (can-merge-blocks? st c a b)
  (and (single-succ-p c a)
       (not (edge-flag? (single-succ-edge c a) EDGE-COMPLEX))
       (= (single-succ c a) b)
       (single-pred-p c b)
       (not (= a ENTRY))
       (not (= b EXIT))
       (let ([last (bb-last-stmt c a)]) (not (and last (stmt-ends-bb? last))))
       ;; labels at the beginning of B: user labels block the merge at -O0,
       ;; forced labels always
       (for/and ([g (in-pvector (stmts c b))] #:break (not (glabel? g)))
         (or (decl-flag st (glabel-label g) 'artificial)
             (and (optimize? st) (not (label-forced? st (glabel-label g))))))
       ;; -O0: don't merge if we'd lose goto_locus
       (or (optimize? st)
           (let ([gl (GEdge-goto-locus (single-succ-edge c a))])
             (or (not gl)
                 (let ([prev (bb-last-stmt c a)] [next (bb-first-non-label-stmt c b)])
                   (or (and prev (equal? (stmt-loc prev) gl))
                       (and next (equal? (stmt-loc next) gl)))))))))

;; the argument a PHI receives from predecessor PRED
(define (phi-arg ph pred) (for/first ([a (in-pvector (gphi-args ph))] #:when (= (car a) pred)) (cdr a)))

;; replace_uses_by: every use of NAME (statements and PHI arguments) becomes VAL
(define (commutative-tree-code code)
  (and (memq code '(plus_expr mult_expr mult_highpart_expr min_expr max_expr bit_ior_expr bit_xor_expr bit_and_expr
                    ne_expr eq_expr unordered_expr ordered_expr uneq_expr ltgt_expr truth_and_expr truth_xor_expr truth_or_expr
                    widen_mult_expr)) #t))
(define (comparison-code? code)
  (and (memq code '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr unordered_expr ordered_expr unlt_expr unle_expr ungt_expr unge_expr uneq_expr ltgt_expr)) #t))
(define (swap-tree-comparison code)
  (case code
    [(lt_expr) 'gt_expr] [(gt_expr) 'lt_expr] [(le_expr) 'ge_expr] [(ge_expr) 'le_expr]
    [(unlt_expr) 'ungt_expr] [(ungt_expr) 'unlt_expr] [(unle_expr) 'unge_expr] [(unge_expr) 'unle_expr]
    [else code]))

(define (replace-uses-by st c name val)
  (define v (ssa-name-version name))
  ;; fold_stmt on each changed statement: the operand-order canonicalization
  ;; of gimple_resimplify2 / fold_stmt_1 (GIMPLE_COND)
  (define (canonicalize g)
    (cond
      [(and (gcond? g) (tree-swap-operands-p st (gcond-lhs g) (gcond-rhs g)))
       (gcond (gcond-loc g) (gcond-flags g) (swap-tree-comparison (gcond-code g)) (gcond-rhs g) (gcond-lhs g)
              (gcond-true-label g) (gcond-false-label g))]
      [(and (gassign? g) (gassign-rhs2 g) (not (gassign-rhs3 g))
            (or (commutative-tree-code (gassign-code g)) (comparison-code? (gassign-code g)))
            (tree-swap-operands-p st (gassign-rhs1 g) (gassign-rhs2 g)))
       (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) (swap-tree-comparison (gassign-code g))
                (gassign-rhs2 g) (gassign-rhs1 g) #f)]
      [else g]))
  (define (f t)
    (cond
      [(not t) #f]
      [(eq? (tree-code t) 'ssa_name) (if (eqv? (ssa-name-version t) v) val t)]
      [(pvector-empty? (tree-ops t)) t]
      [else (tree-set-ops t (for/pvector ([o (in-pvector (tree-ops t))]) (f o)))]))
  (define (fs g)
    (cond
      [(gassign? g)
       (define lhs (gassign-lhs g))
       (define rhs1 (f (gassign-rhs1 g)))
       ;; a GIMPLE_SINGLE_RHS keeps gimple_assign_rhs_code = TREE_CODE (rhs1)
       (define code (if (eq? (gassign-code g) (tree-code (gassign-rhs1 g))) (tree-code rhs1) (gassign-code g)))
       (gassign (gassign-loc g) (gassign-flags g) (if (eq? (tree-code lhs) 'ssa_name) lhs (f lhs)) code
                rhs1 (f (gassign-rhs2 g)) (f (gassign-rhs3 g)))]
      [(gcall? g)
       (define lhs (gcall-lhs g))
       (gcall (gcall-loc g) (gcall-flags g) (if (or (not lhs) (eq? (tree-code lhs) 'ssa_name)) lhs (f lhs)) (f (gcall-fn g))
              (for/pvector ([x (in-pvector (gcall-args g))]) (f x)) (gcall-fntype g) (gcall-internal? g) (gcall-ecf g))]
      [(gcond? g) (gcond (gcond-loc g) (gcond-flags g) (gcond-code g) (f (gcond-lhs g)) (f (gcond-rhs g))
                         (gcond-true-label g) (gcond-false-label g))]
      [(gswitch? g) (gswitch (gswitch-loc g) (gswitch-flags g) (f (gswitch-index g)) (gswitch-default-case g) (gswitch-cases g))]
      [(greturn? g) (greturn (greturn-loc g) (greturn-flags g) (f (greturn-retval g)))]
      [else g]))
  ;; SET_USE on each replaced PHI argument, update_stmt on each changed
  ;; statement.  FOR_EACH_IMM_USE_STMT visits NAME's uses newest first and
  ;; each one is relinked at the head of VAL's list, so the changed sites
  ;; get fresh stamps in the order of their old stamps, newest first
  ;; (the oldest use ends up most recent).
  (define (fv g)
    ;; the virtual operands live in the flags: a removed virtual PHI's
    ;; result is replaced in VUSEs too
    (let* ([g (if (stmt-flag g 'vuse #f) (stmt-set-flag g 'vuse (f (stmt-flag g 'vuse #f))) g)]
           [g (if (stmt-flag g 'vdef #f) (stmt-set-flag g 'vdef (f (stmt-flag g 'vdef #f))) g)])
      g))
  ;; the rewritten blocks and the changed sites: (list old-stamp key)
  (define-values (rewritten sites)
    (for/fold ([acc '()] [sites '()]) ([i (in-pvector (cfg-bbs c))])
      (define b (cfg-block c i))
      (define-values (phis* sites1)
        (for/fold ([ps (pvector-empty)] [sites sites]) ([ph (in-pvector (GBlock-phis b))] [k (in-naturals)])
          (define stamps (or (phi-arg-stamps ph) (pvector-empty)))
          (define-values (args* sites2)
            (for/fold ([as (pvector-empty)] [sites sites]) ([arg (in-pvector (gphi-args ph))] [j (in-naturals)])
              (define nv (f (cdr arg)))
              (values (pvector-cons-right as (cons (car arg) nv))
                      (if (equal? nv (cdr arg)) sites
                          (cons (list (or (and (< j (pvector-length stamps)) (pvector-ref stamps j)) 0) (list 'phi i k j)) sites)))))
          (values (pvector-cons-right ps (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph) args*)) sites2)))
      (define-values (stmts* sites3)
        (for/fold ([gs (pvector-empty)] [sites sites1]) ([g (in-pvector (GBlock-stmts b))] [k (in-naturals)])
          (define g1 (fs g))
          (define g2 (fv (if (equal? (stmt-core g1) (stmt-core g)) g1 (fold-replaced st g1 canonicalize))))
          ;; a statement whose VUSE alone was replaced is updated too
          ;; (update_stmt relinks all of its uses)
          (values (pvector-cons-right gs g2)
                  (if (and (equal? (stmt-core g2) (stmt-core g))
                           (equal? (stmt-flag g2 'vuse #f) (stmt-flag g 'vuse #f))
                           (equal? (stmt-flag g2 'vdef #f) (stmt-flag g 'vdef #f)))
                      sites
                      (cons (list (or (stmt-stamp g) 0) (list 'stmt i k)) sites)))))
      (values (cons (list i phis* stmts*) acc) sites3)))
  (define n0 (cfg-next-stamp c))
  (define new-stamp
    (for/hash ([s (in-list (sort (reverse sites) > #:key car))] [r (in-naturals)])
      (values (cadr s) (+ n0 r))))
  (for/fold ([c c]) ([r (in-list (reverse rewritten))])
    (define i (car r))
    (define b (cfg-block c i))
    (define phis*
      (for/pvector ([ph (in-pvector (cadr r))] [old (in-pvector (GBlock-phis b))] [k (in-naturals)])
        (define stamps0 (or (phi-arg-stamps old) (for/pvector ([a (in-pvector (gphi-args old))]) #f)))
        (define stamps
          (for/pvector ([j (in-range (pvector-length (gphi-args ph)))])
            (hash-ref new-stamp (list 'phi i k j) (lambda () (and (< j (pvector-length stamps0)) (pvector-ref stamps0 j))))))
        (stmt-set-flag ph 'arg-stamps stamps)))
    (define stmts*
      (for/pvector ([g (in-pvector (caddr r))] [old (in-pvector (GBlock-stmts b))] [k (in-naturals)])
        (stmt-set-flag g 'stamp (hash-ref new-stamp (list 'stmt i k) (lambda () (stmt-stamp old))))))
    (define c1 (set-block c (block-set-stmts (block-set-phis b phis*) stmts*)))
    ;; "Mark the block if we changed the last stmt in it"
    ;; (cfgcleanup_altered_bbs; outside cleanup_tree_cfg the set is reset
    ;; before use)
    (define last-k (sub1 (pvector-length stmts*)))
    (if (and (>= last-k 0) (hash-ref new-stamp (list 'stmt i last-k) #f) (stmt-ends-bb? (pvector-ref stmts* last-k)))
        (altered c1 i)
        c1)))

;; fold_stmt (no SSA edges followed) on a statement whose uses were
;; replaced: the folder installed by the pass driver
;; (replace-uses-folder: st g -> g), else the operand-order
;; canonicalization alone
(define replace-uses-folder (make-parameter #f))
(define (fold-replaced st g canonicalize)
  (define f (replace-uses-folder))
  (if (and f (or (gassign? g) (gcond? g))) (f st g) (canonicalize g)))

;; gimple_merge_blocks + cfghooks merge_blocks
;; unlink_stmt_vdef: FOR_EACH_IMM_USE_STMT (VDEF) FOR_EACH_IMM_USE_ON_STMT
;; SET_USE (VUSE).  Only the virtual operands move, each to the head of
;; VUSE's list, VDEF's uses taken newest first; a statement's real uses
;; keep their places (no update_stmt, no folding)
(define (unlink-vdef-uses c vdef vuse)
  (define v (ssa-name-version vdef))
  (define (is-vdef? t) (and (Tree? t) (eq? (tree-code t) 'ssa_name) (= (ssa-name-version t) v)))
  (define (vuse-pos g)
    (define us (stmt-flag g 'use-stamps #f))
    (or (and us (eqv? (car us) (stmt-stamp g)) (hash-ref (cdr us) v #f)) (stmt-stamp g) 0))
  (define sites
    (for*/fold ([acc '()]) ([bb (in-pvector (cfg-bbs c))])
      (define b (cfg-block c bb))
      (define acc1
        (for/fold ([acc acc]) ([ph (in-pvector (GBlock-phis b))] [k (in-naturals)])
          (define sts (or (phi-arg-stamps ph) (pvector-empty)))
          (for/fold ([acc acc]) ([a (in-pvector (gphi-args ph))] [j (in-naturals)] #:when (is-vdef? (cdr a)))
            (cons (list (or (and (< j (pvector-length sts)) (pvector-ref sts j)) 0) 'phi bb k j) acc))))
      (for/fold ([acc acc1]) ([g (in-pvector (GBlock-stmts b))] [k (in-naturals)] #:when (is-vdef? (stmt-flag g 'vuse #f)))
        (cons (list (vuse-pos g) 'stmt bb k) acc))))
  (define n0 (cfg-next-stamp c))
  (define order (for/hash ([s (in-list (sort sites > #:key car))] [r (in-naturals)]) (values (cdr s) (+ n0 r))))
  (for/fold ([c c]) ([bb (in-pvector (cfg-bbs c))])
    (define b (cfg-block c bb))
    (define phis*
      (for/pvector ([ph (in-pvector (GBlock-phis b))] [k (in-naturals)])
        (define sts0 (or (phi-arg-stamps ph) (for/pvector ([a (in-pvector (gphi-args ph))]) #f)))
        (define-values (args sts)
          (for/fold ([args (gphi-args ph)] [sts sts0]) ([a (in-pvector (gphi-args ph))] [j (in-naturals)] #:when (is-vdef? (cdr a)))
            (values (pvector-set args j (cons (car a) vuse)) (pvector-set sts j (hash-ref order (list 'phi bb k j))))))
        (if (eq? args (gphi-args ph))
            ph
            (stmt-set-flag (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph) args) 'arg-stamps sts))))
    (define stmts*
      (for/pvector ([g (in-pvector (GBlock-stmts b))] [k (in-naturals)])
        (define n (hash-ref order (list 'stmt bb k) #f))
        (if n (keep-real-use-positions g (stmt-set-flag g 'vuse vuse) n) g)))
    (set-block c (block-set-stmts (block-set-phis b phis*) stmts*))))

;; NEW (OLD with only its virtual operands replaced) relinked at STAMP:
;; the real SSA uses keep their immediate-use positions (the 'use-stamps
;; table of opt/ssa-ops.rkt: version -> stamp, valid while 'stamp is STAMP)
(define (keep-real-use-positions old new stamp)
  (define old-stamp (stmt-flag old 'stamp #f))
  (define us (stmt-flag old 'use-stamps #f))
  (define (pos v) (or (and us (eqv? (car us) old-stamp) (hash-ref (cdr us) v #f)) old-stamp))
  (define versions '())
  (define (walk! x)
    (cond
      [(Tree? x)
       (if (eq? (tree-code x) 'ssa_name)
           (set! versions (cons (ssa-name-version x) versions))
           (for ([o (in-pvector (Tree-ops x))]) (walk! o)))]
      [(pvector? x) (for ([o (in-pvector x)]) (walk! o))]
      [(pair? x) (walk! (car x)) (walk! (cdr x))]
      [else (void)]))
  ;; the operand fields (the location and the flags, which hold the
  ;; virtual operands, are the first two)
  (for ([f (in-vector (struct->vector old) 3)]) (walk! f))
  (define kept (for/fold ([h (hasheqv)]) ([v (in-list versions)]) (let ([p (pos v)]) (if p (hash-set h v p) h))))
  (define g (stmt-set-flag new 'stamp stamp))
  (if (hash-empty? kept) g (stmt-set-flag g 'use-stamps (cons stamp kept))))

(define (merge-blocks st c00 a b)
  ;; gimple_merge_blocks: with the same loop father the larger count is kept
  ;; (profile_count::merge; all counts here have the same quality)
  (define c
    (let ([pf (GCfg-profile c00)])
      (cond
        [(not pf) c00]
        [else
         (define-values (loops _b) (find-loops c00 (cfg-dom c00)))
         (define la (loop-of loops a)) (define lb (loop-of loops b))
         (define ca (prof-count c00 a)) (define cb (prof-count c00 b))
         ;; loop_father is the recorded loop tree: B heading a loop marked
         ;; for removal (mark_loop_for_removal keeps the blocks' loop_father
         ;; until fix_loop_structure), or still recorded as the live header
         ;; of a loop the CFG no longer has, is in that loop, A is not
         (define t (GCfg-loops c00))
         (define stale-header?
           (and t (or (for/or ([(n h) (in-hash (GLoops-removed t))]) (eqv? h b))
                      (and (loops-header? c00 b) (not (for/or ([l (in-list loops)]) (= (Loop-header l) b)))))))
         (if (and (not stale-header?) (eqv? (and la (Loop-num la)) (and lb (Loop-num lb))) ca cb (> cb ca))
             (cfg-set-profile c00 (GProf (intmap-set (GProf-counts pf) a cb) (GProf-probs pf)))
             c00)])))
  ;; V_i = PHI <V_j> in B: V_j replaces V_i everywhere (A is B's only pred);
  ;; remove_phi_node (.., true) releases V_i.  A virtual PHI's result is
  ;; propagated by SET_USE alone (12.5 and 15.2 gimple_merge_blocks: no
  ;; folding, no update_stmt, so the real uses keep their immediate-use
  ;; positions); any other by replace_uses_by
  (define (virtual-name? t) (let ([d (ssa-name-var t)]) (and d (tree-attr d 'virtual #f) #t)))
  (define c0
    (for/fold ([c (dump c "Merging blocks ~a and ~a" a b)]) ([ph (in-pvector (GBlock-phis (cfg-block c b)))])
      (log-ssa-release! (ssa-name-version (gphi-result ph)))
      (define arg (cdr (pvector-first (gphi-args ph))))
      (if (virtual-name? (gphi-result ph))
          (unlink-vdef-uses c (gphi-result ph) arg)
          (replace-uses-by st c (gphi-result ph) arg))))
  ;; cfghooks merge_blocks: two headers merged kill B's loop; a header
  ;; merged into its predecessor moves to it
  (define c0h (cond
                [(not (loops-header? c0 b)) c0]
                [(loops-header? c0 a) (loops-forget-block (loops-mark-removed c0 b) b)]
                [else (loops-move-header c0 b a)]))
  ;; a latch merged into its predecessor: loop->latch = A
  (define c0* (loops-move-latch c0h b a))
  (define c1 (link-block (unlink-block (set-block c0* (block-set-phis (cfg-block c0* b) (pvector-empty))) b) b a))
  ;; B's labels are dropped (a FORCED_LABEL moves to the start of A)
  (define-values (c2 kept)
    (for/fold ([c c1] [acc (pvector-empty)] #:result (values c acc)) ([g (in-pvector (stmts c1 b))])
      (cond
        [(glabel? g)
         (if (label-forced? st (glabel-label g))
             (values (register-label (set-stmts c a (pvector-cons-left (stmts c a) g)) (glabel-label g) a) acc)
             (values c acc))]
        [else (values c (pvector-cons-right acc g))])))
  (let* ([c (set-stmts c2 a (pvector-append (stmts c2 a) kept))]
         [c (set-stmts c b (pvector-empty))]
         [c (altered c a)]
         ;; cfghooks.cc merge_blocks: A takes over B's successor edges (the
         ;; edges keep their probabilities)
         [c (for/fold ([c c]) ([e (in-pvector (cfg-succs c a))]) (remove-edge c a (GEdge-dest e)))]
         [c (for/fold ([c c]) ([e (in-pvector (cfg-succs c b))])
              (define d (GEdge-dest e))
              (define pf (GCfg-profile c))
              (define p (and pf (hash-ref (GProf-probs pf) (cons b d) #f)))
              (if p
                  (cfg-set-profile c (GProf (GProf-counts pf) (hash-set (hash-remove (GProf-probs pf) (cons b d)) (cons a d) p)))
                  c))]
         [c (for/fold ([c c]) ([e (in-pvector (cfg-succs c b))])
              (define d (GEdge-dest e))
              (define db (cfg-block c d))
              ;; the PHI arguments of D keep their slots; only the predecessor index changes
              (set-block c (block-set-preds (block-set-phis db (for/pvector ([ph (in-pvector (GBlock-phis db))])
                                                                 (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph)
                                                                       (for/pvector ([x (in-pvector (gphi-args ph))])
                                                                         (if (= (car x) b) (cons a (cdr x)) x)))))
                                            (pvector-set (GBlock-preds db) (pvector-index-of (GBlock-preds db) b) a))))]
         [c (set-succs c a (cfg-succs c b))]
         [c (set-succs c b (pvector-empty))]
         [c (set-preds c b (pvector-empty))])
    (expunge-block c b)))

;; ---- edge redirection ------------------------------------------------------

;; gimple_block_label: (values label cfg st)
(define (gimple-block-label st c i)
  (define n (bb-leading-label-count c i))
  (define found
    (for/first ([k (in-range n)] #:unless (label-nonlocal? st (glabel-label (pvector-ref (stmts c i) k)))) k))
  (cond
    [found
     (define g (pvector-ref (stmts c i) found))
     (define c1 (if (zero? found) c (set-stmts c i (pvector-cons-left (pvector-append (pvector-take (stmts c i) found) (pvector-drop (stmts c i) (add1 found))) g))))
     (values (glabel-label g) c1 st)]
    [else
     (let/st st ([l (create-artificial-label st)])
       (define-values (st1 c1) (bb-insert-stmt-at st c i 0 (gimple-build-label l)))
       (values l c1 st1))]))

;; gimple_try_redirect_by_replacing_jump: (values ok? cfg)
(define (try-redirect-by-replacing-jump c src old target)
  (define succs (cfg-succs c src))
  (cond
    [(not (= 2 (pvector-length succs))) (values #f c)]
    [(not (= target (GEdge-dest (let ([e0 (pvector-ref succs 0)]) (if (= (GEdge-dest e0) old) (pvector-ref succs 1) e0)))))
     (values #f c)]
    [else
     (define g (bb-last-stmt c src))
     (cond
       [(or (gcond? g) (gswitch? g))
        (let* ([c (bb-remove-last-stmt c src)]
               [c (redirect-edge-succ-nodup c src old target)]
               [c (set-edge-flags c src target EDGE-FALLTHRU)])
          (values #t c))]
       [else (values #f c)])]))

;; gimple_redirect_edge_and_branch (normal edges only): (values cfg st)
(define (redirect-edge-and-branch st c src old dest)
  (cond
    [(= old dest) (values c st)]
    [else
     (define-values (ok? c1) (if (= src ENTRY) (values #f c) (try-redirect-by-replacing-jump c src old dest)))
     (cond
       [ok? (values c1 st)]
       [else
        (define g (bb-last-stmt c1 src))
        (define-values (c2 st2)
          (cond
            [(gswitch? g)
             (let-values ([(label c st) (gimple-block-label st c1 dest)])
               (define g* (bb-last-stmt c src))
               (define (fix cs) (if (eqv? (label-to-block c (case-label cs)) old) (tree-set-operand cs 2 label) cs))
               (define g2 (gswitch (gswitch-loc g*) (gswitch-flags g*) (gswitch-index g*) (fix (gswitch-default-case g*))
                                   (for/pvector ([cs (in-pvector (gswitch-cases g*))]) (fix cs))))
               (values (cfg-set-touched (bb-set-last-stmt c src g2) (intbits-set (GCfg-touched c) src)) st))]
            [(ggoto? g) (error 'redirect-edge-and-branch "simple gotos were removed by make_edges")]
            [else (values c1 st)]))
        (values (redirect-edge-succ-nodup c2 src old dest) st2)])]))

;; split_edge (cfghooks + gimple_split_edge): a new empty block on the edge
;; SRC -> DEST, placed after split_edge_bb_loc; DEST's PHI arguments keep
;; their slot (the new edge takes the old one).  (values new-bb cfg)
(define (split-edge c src dest)
  (define-values (nb c*) (split-edge* c src dest))
  ;; cfghooks split_edge: splitting the latch edge makes the new block the latch
  (define n (loops-num-of-latch c* src))
  (values nb (if (and n (eqv? (hash-ref (GLoops-live (GCfg-loops c*)) n #f) dest)) (loops-move-latch c* src nb) c*)))
(define (split-edge* c src dest)
  (define dest-prev (bb-prev c dest))
  (define after
    (if (and dest-prev (let ([e (find-edge c dest-prev dest)]) (and e (not (edge-flag? e EDGE-COMPLEX)))))
        src
        (or dest-prev src)))
  (define-values (nb c1) (create-bb c (pvector-empty) after))
  (define-values (_new c2) (make-edge c1 nb dest EDGE-FALLTHRU))
  (define pk (pvector-index-of (cfg-preds c2 dest) src))
  ;; redirect: the pred slot of SRC becomes NB (unordered_remove moves the last, i.e. NB, into it)
  (define e (find-edge c2 src dest))
  (define db (cfg-block c2 dest))
  (define c3
    (let* ([c (prof-move-edge c2 src dest nb)]
           ;; gimple_split_edge hides DEST's PHIs while redirecting: the
           ;; argument keeps its slot and its use-list position (no restamp)
           [c (set-block c (block-set-preds (block-set-phis db (for/pvector ([ph (in-pvector (GBlock-phis db))])
                                                                 (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph)
                                                                       (for/pvector ([a (in-pvector (gphi-args ph))])
                                                                         (if (= (car a) src) (cons nb (cdr a)) a)))))
                                             (pvector-unordered-remove (GBlock-preds db) pk)))]
           [c (set-succs c src (pvector-set (cfg-succs c src) (edge-index c src dest) (GEdge nb (GEdge-flags e) (GEdge-goto-locus e))))]
           [c (set-preds c nb (pvector-cons-right (cfg-preds c nb) src))])
      c))
  ;; the new block's count is the edge count (src count scaled by the
  ;; probability, RDIV) and its single successor edge is always taken
  (define pf (GCfg-profile c3))
  (define c4
    (cond
      [pf
       (define src-count (intmap-ref (GProf-counts pf) src #f))
       (define pr (hash-ref (GProf-probs pf) (cons src nb) #f))   ; moved there by prof-move-edge
       ;; apply_probability keeps a precise zero
       (define cnt (cond [(eq? src-count 'zero) 'zero]
                         [else (and src-count pr (quotient (+ (* src-count pr) (quotient 134217728 2)) 134217728))]))
       (cfg-set-profile c3 (GProf (if cnt (intmap-set (GProf-counts pf) nb cnt) (GProf-counts pf))
                                  (hash-set (GProf-probs pf) (cons nb dest) 134217728)))]
      [else c3]))
  (values nb c4))

;; gimple_split_edge for any source: a switch source sends the cases of
;; DEST to a label of the new block (gimple_redirect_edge_and_branch with
;; gimple_block_label); (values nb cfg st)
(define (split-edge/st st c src dest)
  (define g (bb-last-stmt c src))
  (define-values (nb c1) (split-edge c src dest))
  (cond
    [(gswitch? g)
     (define-values (label c2 st2) (gimple-block-label st c1 nb))
     (define (fix cs) (if (eqv? (label-to-block c2 (case-label cs)) dest) (tree-set-operand cs 2 label) cs))
     (define g2 (gswitch (gswitch-loc g) (gswitch-flags g) (gswitch-index g) (fix (gswitch-default-case g))
                         (for/pvector ([cs (in-pvector (gswitch-cases g))]) (fix cs))))
     (values nb (cfg-set-touched (bb-set-last-stmt c2 src g2) (intbits-set (GCfg-touched c2) src)) st2)]
    [else (values nb c1 st)]))

;; split_critical_edges (true): critical edges, and the edges out of a
;; control statement into a block with several predecessors, PHIs or the
;; exit (for_edge_insertion_p); every block of the chain, new ones included
(define (split-edges-for-insertion st c0 #:for-insertion? [for-insertion? #t])
  (let loop ([bb ENTRY] [c c0] [st st])
    (cond
      [(not bb) (values c st)]
      [else
       (define-values (c1 st1)
         (let eloop ([k 0] [c c] [st st])
           (define ss (cfg-succs c bb))
           (cond
             [(>= k (pvector-length ss)) (values c st)]
             [else
              (define e (pvector-ref ss k))
              (define d (GEdge-dest e))
              (define critical (and (>= (pvector-length ss) 2) (>= (pvector-length (cfg-preds c d)) 2)))
              (define last (and (not (= bb ENTRY)) (not (= bb EXIT)) (bb-last-stmt c bb)))
              (define insertion
                (and for-insertion?
                     (or (not (= 1 (pvector-length (cfg-preds c d))))
                         (and (cfg-block c d) (not (pvector-empty? (GBlock-phis (cfg-block c d)))))
                         (= d EXIT))
                     (not (= bb ENTRY))
                     last (stmt-ends-bb? last) (not (greturn? last))))
              (cond
                [(and (not (edge-flag? e EDGE-ABNORMAL)) (or critical insertion))
                 (define-values (_nb c2 st2) (split-edge/st st c bb d))
                 (eloop (add1 k) c2 st2)]
                [else (eloop (add1 k) c st)])])))
       (loop (if (= bb EXIT) #f (or (bb-next c1 bb) EXIT)) c1 st1)])))

;; ---- natural loops ----------------------------------------------------------

;; ---- the kept loop array (GCfg-loops) ----
(define (loops-header? c bb)
  (let ([t (GCfg-loops c)]) (and t (for/or ([(n h) (in-hash (GLoops-live t))]) (eqv? h bb)))))
(define (loops-num-of c bb)
  (let ([t (GCfg-loops c)]) (and t (for/first ([(n h) (in-hash (GLoops-live t))] #:when (eqv? h bb)) n))))
(define (loops-num-of-latch c bb)
  (let ([t (GCfg-loops c)])
    (and t bb (for/first ([(n l) (in-hash (GLoops-latches t))] #:when (and (eqv? l bb) (hash-ref (GLoops-live t) n #f))) n))))
;; the ranks of the loops still in LIVE
(define (loops-set c live removed next latches)
  (define t (GCfg-loops c))
  (define ranks (if t (for/hasheqv ([(n r) (in-hash (GLoops-ranks t))] #:when (hash-ref live n #f)) (values n r)) (hasheqv)))
  (cfg-set-loops c (GLoops live removed next latches ranks (and t (GLoops-fixup t)))))
;; loop->header = TO for the loop headed by FROM (#:latch: loop->latch too)
(define (loops-move-header c from to #:latch [latch 'keep])
  (define t (GCfg-loops c))
  (define n (loops-num-of c from))
  (if n
      (loops-set c (hash-set (GLoops-live t) n to) (GLoops-removed t) (GLoops-next t)
                 (if (eq? latch 'keep) (GLoops-latches t) (hash-set (GLoops-latches t) n latch)))
      c))
;; loop->latch = TO for the loop whose latch is FROM
(define (loops-move-latch c from to)
  (define t (GCfg-loops c))
  (define n (loops-num-of-latch c from))
  (if n (loops-set c (GLoops-live t) (GLoops-removed t) (GLoops-next t) (hash-set (GLoops-latches t) n to)) c))
;; duplicate_block without copying the loop (cfghooks): a copied header
;; marks its loop for removal, a copied latch clears loop->latch
(define (loops-duplicate-block c bb)
  (cond
    [(loops-num-of c bb) (loops-mark-removed c bb)]
    [(loops-num-of-latch c bb) (loops-move-latch c bb #f)]
    [else c]))
;; mark_loop_for_removal of loop N (former header: its header)
(define (loops-mark-removed-num c n)
  (define t (GCfg-loops c))
  (define h (hash-ref (GLoops-live t) n))
  (loops-set c (hash-remove (GLoops-live t) n) (hash-set (GLoops-removed t) n h) (GLoops-next t) (hash-remove (GLoops-latches t) n)))
;; mark_loop_for_removal of the loop headed by BB
(define (loops-mark-removed c bb)
  (define n (loops-num-of c bb))
  (if n (loops-mark-removed-num c n) c))
;; delete_basic_block: the loop whose header or latch is BB is marked
(define (loops-delete-block c bb)
  (define n (or (loops-num-of c bb) (loops-num-of-latch c bb)))
  (if n (loops-mark-removed-num c n) c))
;; BB is deleted: a removed loop's former header no longer exists
(define (loops-forget-block c bb)
  (define t (GCfg-loops c))
  (if (and t (for/or ([(n h) (in-hash (GLoops-removed t))]) (eqv? h bb)))
      (loops-set c (GLoops-live t) (for/hasheqv ([(n h) (in-hash (GLoops-removed t))]) (values n (if (eqv? h bb) #f h)))
                 (GLoops-next t) (GLoops-latches t))
      c))
;; alloc_loop + place_new_loop for a new loop headed by BB -> (values num cfg)
(define (loops-add c bb #:latch [latch #f])
  (define t (GCfg-loops c))
  (cond
    [(not t) (values #f c)]
    [else (define n (GLoops-next t))
          (define c1 (loops-set c (hash-set (GLoops-live t) n bb) (GLoops-removed t) (add1 n) (hash-set (GLoops-latches t) n latch)))
          ;; flow_loop_tree_node_add prepends: after a reordering the new
          ;; loop takes the largest key
          (values n (loops-rank-new c1 (list n)))]))
;; give NUMS (in order) keys above every existing one, when the table has
;; reordered keys
(define (loops-rank-new c nums)
  (define t (GCfg-loops c))
  (define ranks (GLoops-ranks t))
  (cond
    [(hash-empty? ranks) c]
    [else
     (define top (for/fold ([m 0]) ([(n r) (in-hash ranks)]) (max m r n)))
     (define top* (for/fold ([m top]) ([n (in-hash-keys (GLoops-live t))]) (max m n)))
     (cfg-set-loops c (GLoops (GLoops-live t) (GLoops-removed t) (GLoops-next t) (GLoops-latches t)
                              (for/fold ([h ranks]) ([n (in-list nums)] [i (in-naturals 1)]) (hash-set h n (+ top* i)))
                              (GLoops-fixup t)))]))
;; flow_loops_find rebuilding the loop tree (repair_loop_structures after
;; copy_cfg_body): the headers are added in RPO, each prepended to its
;; parent's inner list, so siblings end up in reverse RPO
(define (loops-rerank c)
  (define t (GCfg-loops c))
  (cond
    [(not t) c]
    [else
     (define-values (loops _b) (find-loops c (cfg-dom c)))
     (cfg-set-loops c (GLoops (GLoops-live t) (GLoops-removed t) (GLoops-next t) (GLoops-latches t)
                              (for/hasheqv ([l (in-list loops)] [i (in-naturals 1)]) (values (Loop-num l) i))
                              (GLoops-fixup t)))]))
(define (cfg-set-loops c v)
  (GCfg (GCfg-blocks c) (GCfg-edges c) (GCfg-label->bb c) (GCfg-next-label-uid c) (GCfg-messages c) (GCfg-altered c) (GCfg-touched c) (GCfg-profile c) (GCfg-last-bb c) v))

;; fix_loop_structure (loop-init.cc, 12.5 / 15.2; also the first
;; flow_loops_find when the array is #f): the loops are found again; a
;; loop whose header no longer heads a loop is removed, a header without
;; a loop gets a new number; for each removed loop (number order) whose
;; former header still exists the dump says whether it was rediscovered
;; or became part of a new loop.  loop->latch is the single latch.
(define (fix-loop-structure c)
  (define t (GCfg-loops c))
  (define-values (loops _b) (find-loops c (cfg-dom c)))
  (define live (for/hasheqv ([l (in-list loops)]) (values (Loop-num l) (Loop-header l))))
  (define latches (for/hasheqv ([l (in-list loops)]) (values (Loop-num l) (and (= 1 (length (Loop-latches l))) (car (Loop-latches l))))))
  (cond
    [(not t) (cfg-set-loops c (GLoops live (hasheqv) (add1 (length loops)) latches (hasheqv) #f))]
    [else
     (define old-n (GLoops-next t))
     (define next (for/fold ([m old-n]) ([l (in-list loops)]) (max m (add1 (Loop-num l)))))
     (define removed
       (append (for/list ([(n h) (in-hash (GLoops-removed t))]) (cons n h))
               (for/list ([(n h) (in-hash (GLoops-live t))] #:unless (hash-ref live n #f)) (cons n h))))
     (define c1
       (for/fold ([c c]) ([r (in-list (sort removed < #:key car))])
         (define f (cdr r))
         (define headed (and f (cfg-block c f) (findf (lambda (l) (eqv? (Loop-header l) f)) loops)))
         (define inner (and f (cfg-block c f) (not headed) (loop-of loops f)))
         (cond
           [headed (dump c "fix_loop_structure: rediscovered removed loop ~a as loop ~a with old header ~a" (car r) (Loop-num headed) f)]
           [(and inner (>= (Loop-num inner) old-n))
            (dump c "fix_loop_structure: header ~a of removed loop ~a is part of the newly discovered loop ~a with header ~a"
                  f (car r) (Loop-num inner) (Loop-header inner))]
           [else c])))
     (cond
       ;; LOOPS_NEED_FIXUP: fix_loop_structure runs flow_loops_find on the
       ;; existing structures, which removes every loop from the tree and
       ;; adds them again in RPO, each prepended to its parent's inner
       ;; list: siblings in reverse RPO
       [(GLoops-fixup t)
        (cfg-set-loops c1 (GLoops live (hasheqv) next latches
                                  (for/hasheqv ([l (in-list loops)] [i (in-naturals 1)]) (values (Loop-num l) i)) #f))]
       [else
        (define ranks (for/hasheqv ([(n r) (in-hash (GLoops-ranks t))] #:when (hash-ref live n #f)) (values n r)))
        (define c2 (cfg-set-loops c1 (GLoops live (hasheqv) next latches ranks #f)))
        ;; the newly discovered loops (in RPO) after the reordered ones
        (loops-rank-new c2 (for/list ([l (in-list loops)] #:unless (hash-ref (GLoops-live t) (Loop-num l) #f)) (Loop-num l)))])]))
;; loops_state_set (LOOPS_NEED_FIXUP)
(define (loops-need-fixup c)
  (define t (GCfg-loops c))
  (if (and t (not (GLoops-fixup t)))
      (cfg-set-loops c (GLoops (GLoops-live t) (GLoops-removed t) (GLoops-next t) (GLoops-latches t) (GLoops-ranks t) #t))
      c))

;; dominators over block indices (ENTRY first)
(define (cfg-dom c)
  (compute-dom (pvector-cons-left (pvector-cons-left (cfg-bbs c) EXIT) ENTRY) ENTRY
               (lambda (i) (for/pvector ([e (in-pvector (cfg-succs c i))]) (GEdge-dest e)))))

;;   (find-loops cfg dom) -> (values loops back-edges)
;;     loops      : list of Loop in discovery order (num = position + 1,
;;                  loop 0 is the function); Loop (num header latches body
;;                  parent depth) with body an intbits of block indices
;;     back-edges : hash (src . dest) -> #t  (dest dominates src)
;;   (loop-of loops bb) -> the innermost Loop containing BB or #f
;; rank: the order key among siblings (GLoops ranks, else the number)
(struct Loop (num header latches body parent depth rank) #:transparent)

(define (dominates? dom a b) (dom-dominates? dom (dom-index dom a) (dom-index dom b)))

;; flow_loops_find: headers in RPO, bodies by the backward walk from the latches
(define (find-loops cfg dom)
  (define back (make-hash))
  (define rpo (for/list ([b (in-pvector (dom-rpo dom))] #:unless (or (= b ENTRY) (= b EXIT))) b))
  (define headers
    (for/list ([bb (in-list rpo)]
               #:when (for/or ([src (in-pvector (cfg-preds cfg bb))])
                        (and (not (= src ENTRY)) (dom-reachable? dom src) (dominates? dom bb src))))
      bb))
  ;; flow_loops_find on the kept loop array: a header that still heads its
  ;; loop keeps the number, a new one takes the next free number (RPO)
  (define nums
    (let ([t (GCfg-loops cfg)])
      (cond
        [(not t) (for/list ([h (in-list headers)] [i (in-naturals 1)]) i)]
        [else
         (define by-header (for/hasheqv ([(n h) (in-hash (GLoops-live t))]) (values h n)))
         (let loop ([hs headers] [next (GLoops-next t)] [acc '()])
           (cond
             [(null? hs) (reverse acc)]
             [(hash-ref by-header (car hs) #f) => (lambda (n) (loop (cdr hs) next (cons n acc)))]
             [else (loop (cdr hs) (add1 next) (cons next acc))]))])))
  (define loops
    (for/list ([h (in-list headers)] [i (in-list nums)])
      (define latches (for/list ([src (in-pvector (cfg-preds cfg h))]
                                 #:when (and (not (= src ENTRY)) (dom-reachable? dom src) (dominates? dom h src)))
                        (hash-set! back (cons src h) #t)
                        src))
      ;; flow_loop_nodes_find: everything that reaches a latch without passing the header
      (define body
        (let loop ([work latches] [seen (intbits-set intbits-empty h)])
          (cond
            [(null? work) seen]
            [(intbits-ref seen (car work)) (loop (cdr work) seen)]
            [else
             (define b (car work))
             (loop (append (cdr work) (for/list ([p (in-pvector (cfg-preds cfg b))] #:unless (= p ENTRY)) p))
                   (intbits-set seen b))])))
      (Loop i h latches body #f 0 i)))
  ;; nesting: the parent is the innermost other loop whose body contains the header
  (define with-parents
    (for/list ([l (in-list loops)])
      (define candidates
        (for/list ([o (in-list loops)]
                   #:when (and (not (eq? o l)) (intbits-ref (Loop-body o) (Loop-header l))))
          o))
      (define parent
        (and (pair? candidates)
             (argmin (lambda (o) (intbits-count (Loop-body o))) candidates)))
      (Loop (Loop-num l) (Loop-header l) (Loop-latches l) (Loop-body l) (and parent (Loop-num parent)) 0 (Loop-rank l))))
  (define (depth-of l)
    (let loop ([l l] [d 1])
      (if (Loop-parent l) (loop (findf (lambda (o) (= (Loop-num o) (Loop-parent l))) with-parents) (add1 d)) d)))
  (values (for/list ([l (in-list with-parents)])
            (Loop (Loop-num l) (Loop-header l) (Loop-latches l) (Loop-body l) (Loop-parent l) (depth-of l)
                  (let ([t (GCfg-loops cfg)]) (if t (hash-ref (GLoops-ranks t) (Loop-num l) (Loop-num l)) (Loop-num l)))))
          back))

(define (loop-inside? l bb) (intbits-ref (Loop-body l) bb))

;; the innermost loop containing BB
(define (loop-of loops bb)
  (define cs (filter (lambda (l) (loop-inside? l bb)) loops))
  (and (pair? cs) (argmax Loop-depth cs)))

;; connect_infinite_loops_to_exit (cfganal.cc, 12.5 and 15.2 alike): the
;; sources of the fake edges to EXIT in creation order.  First every block
;; without successors (add_noreturn_fake_exit_edges, chain order); then,
;; while the reverse depth-first walk from EXIT leaves a block unvisited,
;; the last such block in chain order gives the dead end
;; dfs_find_deadend finds from it: follow the first successor (inside a
;; loop, the first edge of the block leaving its innermost loop) until a
;; block without successors or the block before the first revisited one.
;; LOOPS: find-loops of CFG.
(define (connect-infinite-loops-to-exit cfg loops)
  (define bbs (pvector->list (cfg-bbs cfg)))
  (define (succs b) (for/list ([e (in-pvector (cfg-succs cfg b))]) (GEdge-dest e)))
  (define noreturn (for/list ([b (in-list bbs)] #:when (null? (succs b))) b))
  (define visited (make-hasheqv))
  (define (walk! start)
    (hash-set! visited start #t)
    (let loop ([stack (list start)])
      (unless (null? stack)
        (define more (for/list ([p (in-pvector (cfg-preds cfg (car stack)))]
                                #:unless (or (= p ENTRY) (hash-ref visited p #f)))
                       (hash-set! visited p #t) p))
        (loop (append more (cdr stack))))))
  (walk! EXIT)
  (for ([b (in-list noreturn)] #:unless (hash-ref visited b #f)) (walk! b))
  (define (deadend b0)
    (let loop ([bb b0] [next b0] [seen (hasheqv)])
      (define ss (succs next))
      (cond
        [(null? ss) next]
        [(hash-ref seen next #f) bb]
        [else
         (define l (loop-of loops next))
         (define nx (or (and l (for/first ([d (in-list ss)] #:unless (loop-inside? l d)) d)) (car ss)))
         (loop next nx (hash-set seen next #t))])))
  (define rev (reverse bbs))
  (let loop ([fakes (reverse noreturn)])
    (define unvisited (for/first ([b (in-list rev)] #:unless (hash-ref visited b #f)) b))
    (cond
      [(not unvisited) (reverse fakes)]
      [else
       (define d (deadend unvisited))
       (walk! d)
       (loop (cons d fakes))])))


;; a block -> the header of its stale loop_father (or 'root), #f when
;; its loop_father is its innermost loop (see loop-protected-forwarder?)
(define current-loop-father-override (make-parameter #f))

;; tree_forwarder_block_p's current_loops part: BB (a forwarder to DEST)
;; is kept when it is a loop header, a simple latch or a preheader the
;; loop state asks for ('loops-state of the function: 'simple-latches,
;; 'preheaders), or another edge into a loop header
(define (loop-protected-forwarder? st c bb dest)
  (define state (let ([d (GS-fndecl st)]) (if d (decl-flag st d 'loops-state '()) '())))
  (define-values (loops _b) (find-loops c (cfg-dom c)))
  (define (header-of b) (findf (lambda (l) (= (Loop-header l) b)) loops))
  (define (num l) (and l (Loop-num l)))
  ;; bb->loop_father: a block copy_cfg_body made still has the call
  ;; site's loop (the header of that loop, or 'root) until the cleanup's
  ;; repair_loop_structures
  (define stale (let ([f (current-loop-father-override)]) (and f (f bb))))
  (cond
    [(null? loops) #f]
    [(header-of bb) #t]
    [(header-of dest)
     => (lambda (dl)
          (define bl (cond [(eq? stale 'root) #f]
                           [(and stale (header-of stale)) => values]
                           [else (loop-of loops bb)]))
          (cond
            [(eqv? (num bl) (num dl)) (and (memq 'simple-latches state) #t)]
            [(eqv? (num bl) (Loop-parent dl)) (and (memq 'preheaders state) #t)]
            [else #t]))]
    [else #f]))

;; release_defs: the SSA definitions of a statement (VDEF first, then the lhs)
(define (stmt-defs-for-release g)
  (define vd (stmt-flag g 'vdef #f))
  (define lhs (cond [(gassign? g) (gassign-lhs g)] [(gcall? g) (gcall-lhs g)] [else #f]))
  (append (if (and vd (eq? (tree-code vd) 'ssa_name)) (list vd) '())
          (if (and lhs (eq? (tree-code lhs) 'ssa_name)) (list lhs) '())))

;; ---- forwarder blocks -------------------------------------------------------

;; maybe_remove_forwarder_block (no PHIs, no loops, no abnormal edges):
;; (values removed? cfg st)
(define (maybe-remove-forwarder-block st c i)
  (cond
    [(not (single-succ-p c i)) (values #f c st)]
    ;; tree_forwarder_block_p (bb, phi_wanted = false): no PHI nodes
    [(not (pvector-empty? (GBlock-phis (cfg-block c i)))) (values #f c st)]
    [(= (single-succ c i) EXIT) (values #f c st)]
    [(= (single-succ c i) i) (values #f c st)]
    [(edge-flag? (single-succ-edge c i) EDGE-ABNORMAL) (values #f c st)]
    [else
     (define locus (GEdge-goto-locus (single-succ-edge c i)))
     (define dest (single-succ c i))
     ;; remove_forwarder_block: BB's single predecessor, taken before the
     ;; redirections (NULL with several)
     (define pred0 (and (single-pred-p c i) (single-pred c i)))
     (cond
       [(for/or ([src (in-pvector (cfg-preds c i))])
          (define e (find-edge c src i))
          (or (= src ENTRY)
              (edge-flag? e EDGE-EH)
              ;; -O0: a differing goto_locus on any incoming edge keeps the block
              (and (not (optimize? st))
                   (or (loc-has-location? (GEdge-goto-locus e)) (loc-has-location? locus))
                   (not (equal? (GEdge-goto-locus e) locus)))))
        (values #f c st)]
       ;; trunk (GCC 16, 40c037adb36): leave single-pred/single-succ chains to block merging
       [(and (>= (gcc-major-version st) 16) (single-pred-p c i) (single-succ-p c (single-pred c i))) (values #f c st)]
       [(let ([f (bb-first-stmt c dest)]) (and (glabel? f) (label-nonlocal? st (glabel-label f)))) (values #f c st)]
       [(not (for/and ([g (in-pvector (stmts c i))])
               (and (glabel? g)
                    (not (label-nonlocal? st (glabel-label g)))
                    (not (and (not (optimize? st))
                              (or (stmt-has-location? g) (loc-has-location? locus))
                              (not (equal? (stmt-loc g) locus)))))))
        (values #f c st)]
       [(loop-protected-forwarder? st c i dest) (values #f c st)]
       ;; PHIs in DEST: a predecessor that already reaches DEST must agree
       ;; on every PHI argument (phi_alternatives_equal); the split-edge
       ;; fallback is not ported
       [(and (not (pvector-empty? (GBlock-phis (cfg-block c dest))))
             (for/or ([src (in-pvector (cfg-preds c i))])
               (and (find-edge c src dest)
                    (not (for/and ([ph (in-pvector (GBlock-phis (cfg-block c dest)))])
                           (equal? (phi-arg ph src) (phi-arg ph i)))))))
        (values #f c st)]
       [else
        ;; the PHI arguments DEST receives along the edge from this block
        (define bb-args (for/list ([ph (in-pvector (GBlock-phis (cfg-block c dest)))]) (phi-arg ph i)))
        ;; redirect all predecessors to DEST; a new edge gets this block's PHI arguments
        (define-values (c1 st1)
          (let loop ([c c] [st st])
            (cond
              [(pvector-empty? (cfg-preds c i)) (values c st)]
              [else
               (define src (pvector-first (cfg-preds c i)))
               (define had-edge? (and (find-edge c src dest) #t))
               (define-values (c1 st1) (redirect-edge-and-branch st (altered c src) src i dest))
               (define c2
                 (if had-edge?
                     c1
                     (let ([b (cfg-block c1 dest)])
                       (define-values (phis* _n)
                         (restamp-phis (GBlock-phis b)
                                       (for/pvector ([ph (in-pvector (GBlock-phis b))] [arg (in-list bb-args)])
                                         (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph)
                                               (pvector-cons-right (gphi-args ph) (cons src arg))))
                                       (cfg-next-stamp c1)))
                       (set-block c1 (block-set-phis b phis*)))))
               (loop c2 st1)])))
        ;; move user / forced / nonlocal labels to the start of DEST
        (define moved
          (for/pvector ([g (in-pvector (stmts c1 i))]
                        #:when (let ([l (glabel-label g)])
                                 (or (label-nonlocal? st1 l) (label-forced? st1 l) (not (decl-flag st1 l 'artificial)))))
            g))
        (let* ([c (for/fold ([c c1]) ([g (in-pvector moved)]) (register-label c (glabel-label g) dest))]
               [c (set-stmts c dest (pvector-append moved (stmts c dest)))]
               [c (set-stmts c i (pvector-filter-not (stmts c i) (lambda (g) (pvector-index-of moved g))))]
               [c (altered c dest)]
               ;; "Adjust latch infomation of BB's parent loop": the forwarder
               ;; latch hands loop->latch to its predecessor before deletion
               [c (loops-move-latch c i pred0)]
               [c (delete-basic-block c i)])
          (values #t c st1))])]))

;; cleanup_tree_cfg_bb: (values changed? cfg st)
(define (cleanup-tree-cfg-bb st c i)
  (define-values (removed? c1 st1) (maybe-remove-forwarder-block st c i))
  (cond
    [removed? (values #t c1 st1)]
    [(and (single-pred-p c1 i) (can-merge-blocks? st1 c1 (single-pred c1 i) i))
     (values #f (altered c1 (single-pred c1 i)) st1)]
    [(and (single-succ-p c1 i) (can-merge-blocks? st1 c1 i (single-succ c1 i)))
     (values #t (merge-blocks st1 c1 i (single-succ c1 i)) st1)]
    [else (values #f c1 st1)]))

;; compact_blocks: renumber along the chain from 2
(define (compact-blocks c)
  (define order (cfg-bbs c))
  (define remap (for/fold ([m (intmap-set (intmap-set intmap-empty ENTRY ENTRY) EXIT EXIT)])
                          ([i (in-pvector order)] [k (in-naturals 2)])
                  (intmap-set m i k)))
  (define (r i) (and i (intmap-ref remap i)))
  (define blocks
    (for/fold ([m intmap-empty]) ([p (in-list (intmap->literal-datum (GCfg-blocks c)))])
      (define b (cdr p))
      (intmap-set m (r (GBlock-index b))
                  (GBlock (r (GBlock-index b))
                          (for/pvector ([ph (in-pvector (GBlock-phis b))])
                            (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph)
                                  (for/pvector ([x (in-pvector (gphi-args ph))]) (cons (r (car x)) (cdr x)))))
                          (GBlock-stmts b) (r (GBlock-prev b)) (r (GBlock-next b))
                          (for/pvector ([s (in-pvector (GBlock-preds b))]) (r s))))))
  (define edges
    (for/fold ([m intmap-empty]) ([p (in-list (intmap->literal-datum (GCfg-edges c)))])
      (intmap-set m (r (car p))
                  (for/pvector ([e (in-pvector (cdr p))]) (GEdge (r (GEdge-dest e)) (GEdge-flags e) (GEdge-goto-locus e))))))
  (define l->bb
    (for/fold ([m intmap-empty]) ([p (in-list (intmap->literal-datum (GCfg-label->bb c)))])
      (define k (intmap-ref remap (cdr p) #f))
      (if k (intmap-set m (car p) k) m)))
  (define prof
    (let ([pf (GCfg-profile c)])
      (and pf
           (GProf (for/fold ([m intmap-empty]) ([p (in-list (intmap->literal-datum (GProf-counts pf)))])
                    (define k (intmap-ref remap (car p) #f))
                    (if k (intmap-set m k (cdr p)) m))
                  (for/fold ([h (hash)]) ([(k v) (in-hash (GProf-probs pf))])
                    (define a (intmap-ref remap (car k) #f)) (define b (intmap-ref remap (cdr k) #f))
                    (if (and a b) (hash-set h (cons a b) v) h))))))
  ;; the loop array's blocks follow the renumbering
  (define loops
    (let ([t (GCfg-loops c)])
      (and t (GLoops (for/hasheqv ([(n h) (in-hash (GLoops-live t))]) (values n (intmap-ref remap h h)))
                     (for/hasheqv ([(n h) (in-hash (GLoops-removed t))]) (values n (and h (intmap-ref remap h #f))))
                     (GLoops-next t)
                     (for/hasheqv ([(n l) (in-hash (GLoops-latches t))]) (values n (and l (intmap-ref remap l #f))))
                     (GLoops-ranks t) (GLoops-fixup t)))))
  (GCfg blocks edges l->bb (GCfg-next-label-uid c) (GCfg-messages c) intbits-empty intbits-empty prof #f loops))

;; ------------------------------------------------------------
;; The dominator tree as cleanup_tree_cfg leaves it (son order).
;; GCC keeps CDI_DOMINATORS as et-forest nodes: et_set_father makes a
;; node the newest son of its father, and first_dom_son / next_dom_son
;; iterate newest first.  cleanup_tree_cfg_noloop computes the tree
;; (calculate_dominance_info: et_set_father in FOR_ALL_BB_FN order) once
;; cleanup_control_flow_pre is done (that phase frees it whenever it
;; changes anything; the passes before the cleanups here free theirs),
;; then remove_forwarder_block (set_immediate_dominator of the
;; destination, then delete_basic_block) and merge_blocks
;; (redirect_immediate_dominators: the sons of B, first to last, each
;; become the newest son of A) update it in place.  idom: bb -> bb;
;; sons: bb -> sons, newest first.  A CFG change in the altered-block
;; loop (cleanup_control_flow_bb: remove_edge_and_dominated_blocks,
;; iterate_fix_dominators) is modelled by domtrack-remove-edge
;; (domfix.rkt); the tree is dropped when that model does not fit.
(struct domtrack (idom sons))
(define (domtrack-fresh c)
  (define d (cfg-dom c))
  (for/fold ([idom (hasheqv)] [sons (hasheqv)] #:result (domtrack idom sons)) ([b (in-pvector (cfg-bbs c))])
    (define p (dom-idom-node d b))
    (if p (values (hash-set idom b p) (hash-set sons p (cons b (hash-ref sons p '())))) (values idom sons))))
(define (domtrack-set-idom t b p)
  (define old (hash-ref (domtrack-idom t) b #f))
  (define sons (if old (hash-set (domtrack-sons t) old (remv b (hash-ref (domtrack-sons t) old '()))) (domtrack-sons t)))
  (domtrack (hash-set (domtrack-idom t) b p) (hash-set sons p (cons b (hash-ref sons p '())))))
(define (domtrack-dominated? t x d)
  (let loop ([x x]) (cond [(not x) #f] [(eqv? x d) #t] [else (loop (hash-ref (domtrack-idom t) x #f))])))
;; split_edge (cfghooks.cc) with dominators available: the new block NB
;; becomes the newest son of SRC; DEST's immediate dominator becomes NB
;; when it was SRC and DEST dominates every other predecessor of DEST.
;; C is the CFG after the split.
(define (domtrack-split-edge t c src dest nb)
  (define t1 (domtrack-set-idom t nb src))
  (if (and (eqv? (hash-ref (domtrack-idom t1) dest #f) src)
           (for/and ([p (in-pvector (cfg-preds c dest))] #:unless (eqv? p nb)) (domtrack-dominated? t1 p dest)))
      (domtrack-set-idom t1 dest nb)
      t1))
(define (domtrack-delete t b)
  (define old (hash-ref (domtrack-idom t) b #f))
  (define sons (if old (hash-set (domtrack-sons t) old (remv b (hash-ref (domtrack-sons t) old '()))) (domtrack-sons t)))
  (domtrack (hash-remove (domtrack-idom t) b) (hash-remove sons b)))
(define (domtrack-nca t a b)
  (define (chain x) (let loop ([x x] [acc '()]) (if x (loop (hash-ref (domtrack-idom t) x #f) (cons x acc)) (reverse acc))))
  (define ca (chain a))
  (for/first ([x (in-list (chain b))] #:when (memv x ca)) x))
;; remove_forwarder_block's update for the removed forwarder BB into DEST
(define (domtrack-forwarder t bb dest)
  (define dombb (hash-ref (domtrack-idom t) bb #f))
  (define domdest (hash-ref (domtrack-idom t) dest #f))
  (define dom (if (eqv? domdest bb) dombb (domtrack-nca t domdest dombb)))
  (domtrack-delete (if dom (domtrack-set-idom t dest dom) t) bb))
;; merge_blocks (A, B)
(define (domtrack-merge t a b)
  (domtrack-delete (for/fold ([t t]) ([s (in-list (hash-ref (domtrack-sons t) b '()))]) (domtrack-set-idom t s a)) b))
;; remove_edge_and_dominated_blocks (tree-cfg.cc, 12.5 and 15.2 alike for
;; the dominators) of the edge SRC -> DEST.  C-BEFORE: the CFG with the
;; edge; C-AFTER: without it and without the blocks GCC deletes.  When
;; DEST has a predecessor other than SRC it does not dominate, nothing is
;; deleted and DF_IDOM is {idom (DEST)}; else the blocks DEST dominates
;; (get_all_dominated_blocks: breadth first, sons newest first) go and
;; DF_IDOM holds the immediate dominators of their other successors.
;; The sons of the DF_IDOM blocks (ascending index, newest first) are fixed
;; by iterate_fix_dominators (conservative).  -> the new tree, or #f when
;; C-AFTER disagrees about the deleted blocks
(define (domtrack-remove-edge t c-before c-after src dest)
  (cond
    [(= dest EXIT) t]
    [else
     (define idom (domtrack-idom t))
     (define none-removed?
       (for/or ([p (in-pvector (cfg-preds c-before dest))] #:unless (= p src)) (not (domtrack-dominated? t p dest))))
     (define removed
       (if none-removed?
           '()
           (let bfs ([queue (list dest)] [acc '()])
             (if (null? queue) (reverse acc)
                 (bfs (append (cdr queue) (hash-ref (domtrack-sons t) (car queue) '())) (cons (car queue) acc))))))
     (define df-idom
       (if none-removed?
           (list (hash-ref idom dest #f))
           (let* ([df (for*/list ([b (in-list removed)] [e (in-pvector (cfg-succs c-before b))]
                                  #:unless (= (GEdge-dest e) EXIT) #:unless (memv (GEdge-dest e) removed))
                        (GEdge-dest e))])
             (remove-duplicates (for/list ([b (in-list df)]) (hash-ref idom b #f))))))
     (cond
       [(or (memv #f df-idom) (for/or ([b (in-list removed)]) (cfg-block c-after b))) #f]
       [else
        (define t1 (for/fold ([t t]) ([b (in-list (reverse removed))]) (domtrack-delete t b)))
        (define T (cons (hash-copy (domtrack-idom t1)) (hash-copy (domtrack-sons t1))))
        (define fix (for*/list ([x (in-list (sort df-idom <))] [s (in-list (hash-ref (domtrack-sons t1) x '()))]) s))
        (iterate-fix-dominators! T
                                 (lambda (b) (for/list ([p (in-pvector (cfg-preds c-after b))]) p))
                                 (lambda (a b) (and (find-edge c-after a b) #t))
                                 ENTRY fix)
        (domtrack (for/hasheqv ([(k v) (in-hash (car T))]) (values k v))
                  (for/hasheqv ([(k v) (in-hash (cdr T))]) (values k v)))])]))

;; the blocks in chain order with their successors (the CFG shape a kept
;; dominator tree belongs to)
(define (cfg-shape c)
  (for/list ([b (in-pvector (cfg-bbs c))])
    (cons b (for/list ([e (in-pvector (cfg-succs c b))]) (GEdge-dest e)))))
;; a dominator tree from its son lists (sons newest first)
(define (domtrack-from-sons sons)
  (domtrack (for*/hasheqv ([(p ss) (in-hash sons)] [s (in-list ss)]) (values s p)) sons))

;; the CFG's edges as (src . dest) pairs, per block in chain order
(define (edge-pairs c)
  (for*/list ([b (in-pvector (cfg-bbs c))] [e (in-pvector (cfg-succs c b))]) (cons b (GEdge-dest e))))

;; compact_blocks' renumbering
(define (domtrack-remap t r)
  (domtrack (for/hasheqv ([(k v) (in-hash (domtrack-idom t))]) (values (r k) (r v)))
            (for/hasheqv ([(k v) (in-hash (domtrack-sons t))]) (values (r k) (map r v)))))

;; cleanup_tree_cfg_noloop: (values cfg st).  Not ported: the
;; loop-header forwarder blocks created at its start
;; (make_forwarder_block for headers with several entries) and
;; repair_loop_structures (LOOPS_NEED_FIXUP, then LCSSA repair).
;; AFTER-PRE: the SSA update of the TODO flags, run once the control
;; flow is cleaned (cleanup_tree_cfg_noloop's update_ssa):
;; (st cfg pre-released) -> (values cfg st), PRE-RELEASED the versions
;; the pre phase released (removed blocks), in order
;; ------------------------------------------------------------
;; make_forwarder_block (cfghooks.cc) with gimple_make_forwarder_block
;; (tree-cfg.cc), the same in 12.5 and 15.2: split HEADER after its
;; labels (split_block_after_labels: the statements go to a new block NB
;; placed after it, with the fallthru edge HEADER -> NB); every
;; predecessor edge for which KEEP? (of its source) is false is
;; redirected to NB (redirect_edge_and_branch_force; the walk keeps its
;; position over the unordered removal).  HEADER (the "dummy") keeps the
;; PHIs, each with a new result (copy_ssa_name); NB gets a PHI per PHI
;; with the original result, its fallthru argument the new name and the
;; redirected edges' arguments as redirect_edge_var_map saved them
;; (flush_pending_stmts).  The use-list stamps follow the add_phi_arg
;; order.  HEADER's count becomes the sum of the kept edges' counts.
;; (values dummy nb cfg st)
;; ------------------------------------------------------------
(define (make-forwarder-block st c0 header keep?)
  (define nlabels (for/sum ([g (in-pvector (GBlock-stmts (cfg-block c0 header)))] #:break (not (glabel? g))) 1))
  (define-values (nb c1) (split-block c0 header nlabels))
  (define phis0 (GBlock-phis (cfg-block c1 header)))
  (define (arg-of ph src) (for/first ([a (in-pvector (gphi-args ph))] #:when (= (car a) src)) (cdr a)))
  ;; the kept edges' counts, before redirecting
  (define (edge-count c src dest)
    (define pf (GCfg-profile c))
    (and pf
         (let ([sc (intmap-ref (GProf-counts pf) src #f)] [pr (hash-ref (GProf-probs pf) (cons src dest) #f)])
           (cond [(eq? sc 'zero) 0]
                 [(and (exact-integer? sc) pr) (quotient (+ (* sc pr) (quotient 134217728 2)) 134217728)]
                 [else #f]))))
  (define-values (c2 st2 saved kept-sum)
    (let loop ([c c1] [st st] [i 0] [saved '()] [sum 0])
      (define preds (cfg-preds c header))
      (cond
        [(>= i (pvector-length preds)) (values c st (reverse saved) sum)]
        [else
         (define src (pvector-ref preds i))
         (cond
           ;; KEEP? sees the edge's source before the split (redirect_edge_p
           ;; tests the edge itself): a self-loop edge of HEADER now leaves NB
           [(keep? (if (= src nb) header src))
            (define ec (edge-count c src header))
            (loop c st (add1 i) saved (and sum ec (+ sum ec)))]
           [else
            (define args (for/list ([ph (in-pvector (GBlock-phis (cfg-block c header)))]) (arg-of ph src)))
            (define-values (c* st*) (redirect-edge-and-branch st c src header nb))
            (loop c* st* i (cons (cons src args) saved) sum)])])))
  (define c3
    (let ([pf (GCfg-profile c2)])
      (if pf
          (cfg-set-profile c2 (GProf (if (exact-integer? kept-sum)
                                         (intmap-set (GProf-counts pf) header (if (zero? kept-sum) 'zero kept-sum))
                                         (GProf-counts pf))
                                     (GProf-probs pf)))
          c2)))
  (cond
    [(= 1 (pvector-length (cfg-preds c3 nb))) (values header nb c3 st2)]
    [else
     (define dphis (GBlock-phis (cfg-block c3 header)))
     (define nphis (pvector-length dphis))
     (define-values (names st3)
       (for/fold ([acc '()] [st st2] #:result (values (reverse acc) st)) ([ph (in-pvector dphis)])
         (define r (gphi-result ph))
         (define-values (n st*) (make-ssa-name st (or (ssa-name-var r) (tree-type r)) #:name (ssa-name-identifier r)))
         (values (cons n acc) st*)))
     (define n0 (cfg-next-stamp c3))
     (define npreds (cfg-preds c3 nb))
     (define new-phis
       (for/pvector ([ph (in-pvector dphis)] [nm (in-list names)] [k (in-naturals)])
         (define args
           (for/pvector ([src (in-pvector npreds)])
             (if (= src header) (cons header nm) (cons src (list-ref (cdr (assv src saved)) k)))))
         (define stamps
           (for/pvector ([src (in-pvector npreds)] [j (in-naturals)])
             (if (= src header) (+ n0 k) (+ n0 (* nphis j) k))))
         (stmt-set-flag (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph) args) 'arg-stamps stamps)))
     (define renamed
       (for/pvector ([ph (in-pvector dphis)] [nm (in-list names)])
         (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) nm (gphi-args ph))))
     (define c4 (set-block (set-block c3 (block-set-phis (cfg-block c3 header) renamed))
                           (block-set-phis (cfg-block c3 nb) new-phis)))
     (values header nb c4 st3)]))

;; cleanup_tree_cfg_noloop's first step (tree-cfgcleanup.cc, the same in
;; 12.5 and 15.2): every loop whose header has a latch and more than one
;; entry edge (none abnormal) gets a forwarder: make_forwarder_block
;; (header, mfb_keep_latches) keeps the entry edges on the old header and
;; moves the latch edges to the new block, which becomes the header.  No
;; dump message.  A latch edge is one whose source the header dominates
;; (GCC: dominance when available, else EDGE_DFS_BACK; the same on
;; reducible loops).  A predecessor unreachable from ENTRY is an entry
;; edge: mark_dfs_back_edges never marks its edges (after jump threading
;; the dominators are freed, so cleanup takes that route).  (values cfg st)
(define (ensure-single-loop-entries st c0)
  ;; only with loop structures (current_loops): not in build_cfg's cleanup,
  ;; which runs before loop_optimizer_init (the loop array is #f until then)
  (define-values (loops _b) (if (GCfg-loops c0) (find-loops c0 (cfg-dom c0)) (values '() #f)))
  (for/fold ([c c0] [st st]) ([l (in-list loops)])
    (define h (Loop-header l))
    (cond
      [(not (cfg-block c h)) (values c st)]
      [else
       (define dom (cfg-dom c))
       (define preds (pvector->list (cfg-preds c h)))
       (define (latch? p) (and (not (= p ENTRY)) (dom-reachable? dom p) (dominates? dom h p)))
       (define abnormal? (for/or ([p (in-list preds)])
                           (let ([e (find-edge c p h)]) (and e (not (zero? (bitwise-and (GEdge-flags e) EDGE-ABNORMAL)))))))
       (define n (for/sum ([p (in-list preds)] #:unless (latch? p)) 1))
       (if (and (ormap latch? preds) (not abnormal?) (> n 1))
           (let-values ([(_d nb c* st*) (let ([entries (filter (lambda (p) (not (latch? p))) preds)])
                                           (make-forwarder-block st c h (lambda (src) (and (memv src entries) #t))))])
             ;; loop->header = fallthru->dest (a self-loop's latch edge now
             ;; leaves the new block)
             (values (loops-move-header c* h nb #:latch (if (memv h preds) nb 'keep)) st*))
           (values c st))])))

(define (cleanup-tree-cfg st0 c cond->string #:after-pre [after-pre #f])
  (define-values (cfe st0*) (ensure-single-loop-entries st0 c))
  (define c0 (cfg-set-altered cfe intbits-empty))
  (define (logged) (let ([b (ssa-pass-log)]) (if b (hash-ref (unbox b) 'released '()) '())))
  (define logged0 (length (logged)))
  (define-values (_changed c1a) (cleanup-control-flow-pre st0* c0 cond->string))
  ;; the names released by the pre phase, in release order: the hook
  ;; (update_ssa) releases the unregistered ones before its own
  (define pre-released (let ([l (logged)]) (reverse (take l (- (length l) logged0)))))
  (define-values (c1 st) (if after-pre (after-pre st0* c1a pre-released) (values c1a st0*)))
  ;; calculate_dominance_info when they are not available: a tree kept
  ;; from earlier (passes.rkt 'dom-sons-kept, for this very CFG shape)
  ;; survives unless cleanup_control_flow_pre changed something (it then
  ;; frees them); update_ssa or the merging loop computes it otherwise
  (define kept
    (let* ([fn0 (GS-fndecl st0*)] [k (and fn0 (decl-flag st0* fn0 'dom-sons-kept #f))])
      (and k (equal? (car k) (cfg-shape c0)) (equal? (cfg-shape c0) (cfg-shape c1)) (cdr k))))
  (define dt (if kept (domtrack-from-sons kept) (domtrack-fresh c1)))
  ;; cleanup_tree_cfg_bb, the dominator tree updated as GCC does
  (define (tracked-bb st c i)
    (define succ (and (single-succ-p c i) (single-succ c i)))
    (define-values (ch c* st*) (cleanup-tree-cfg-bb st c i))
    (when dt
      (cond
        [(not (cfg-block c* i)) (set! dt (and succ (domtrack-forwarder dt i succ)))]
        [(and succ (not (cfg-block c* succ))) (set! dt (domtrack-merge dt i succ))]
        [else (void)]))
    (values ch c* st*))
  (define-values (c2 st2)
    (for/fold ([c c1] [st st] #:result (values c st)) ([i (in-range 2 (last-basic-block c1))])
      (cond
        [(cfg-block c i) (let-values ([(_ch c st) (tracked-bb st c i)]) (values c st))]
        [else (values c st)])))
  ;; the worklist of altered blocks, smallest index first
  (define-values (c3 st3)
    (let loop ([c c2] [st st2])
      (cond
        [(intbits-empty? (GCfg-altered c)) (values c st)]
        [else
         (define i (intbits-first (GCfg-altered c)))
         (define c1 (cfg-set-altered c (intbits-clear (GCfg-altered c) i)))
         (cond
           [(and (>= i 2) (cfg-block c1 i))
            (define-values (_ch c2) (cleanup-control-flow-bb st c1 i cond->string))
            ;; cleanup_control_expr_graph / remove_fallthru_edge remove the
            ;; edges one by one through remove_edge_and_dominated_blocks
            (unless (equal? (GCfg-edges c2) (GCfg-edges c1))
              (define gone (for/list ([e (in-pvector (cfg-succs c1 i))] #:unless (find-edge c2 i (GEdge-dest e))) (GEdge-dest e)))
              (set! dt
                    (and dt
                         (let loop ([t dt] [c c1] [gone gone])
                           (cond
                             [(not t) #f]
                             [(null? gone) (and (equal? (edge-pairs c) (edge-pairs c2)) t)]
                             [else
                              (define c-next
                                (let ([c (remove-edge c i (car gone))])
                                  (for/fold ([c c]) ([b (in-range 2 (last-basic-block c))] #:when (and (cfg-block c b) (not (cfg-block c2 b))))
                                    (delete-basic-block c b))))
                              (loop (domtrack-remove-edge t c c-next i (car gone)) c-next (cdr gone))])))))
            (define-values (_ch2 c3 st3) (tracked-bb st c2 i))
            (loop c3 st3)]
           [else (loop c1 st)])])))
  ;; end_recording_case_labels
  (define c4
    (for/fold ([c c3]) ([i (in-list (intbits->list (GCfg-touched c3)))])
      (define g (and (cfg-block c i) (bb-last-stmt c i)))
      (if (gswitch? g) (bb-set-last-stmt c i (group-case-labels-stmt c g)) c)))
  ;; compact_blocks unless the SCEV cache (indexed by block number) is active
  (define scev? (let ([d (GS-fndecl st3)]) (and d (memq 'scev (decl-flag st3 d 'loops-state '())))))
  (define dt* (and dt (if scev? dt
                          (let ([remap (for/hasheqv ([b (in-pvector (cfg-bbs c4))] [k (in-naturals 2)]) (values b k))])
                            (domtrack-remap dt (lambda (b) (hash-ref remap b b)))))))
  ;; the function's dominator son order (newest first), for update_ssa's walk
  (define fn (GS-fndecl st3))
  (define st4 (if fn (set-decl-flag st3 fn 'dom-sons (and dt* (domtrack-sons dt*))) st3))
  ;; cleanup_tree_cfg_noloop: a change sets LOOPS_NEED_FIXUP;
  ;; repair_loop_structures
  (define changed? (not (and (equal? (GCfg-edges c) (GCfg-edges c4)) (equal? (cfg-bbs c) (cfg-bbs c4)))))
  (define c5 (if changed? (loops-need-fixup c4) c4))
  (values (fix-loop-structure (if scev? c5 (compact-blocks c5))) st4))

;; ------------------------------------------------------------
;; Entry point: execute_build_cfg: (values cfg st)
;; ------------------------------------------------------------

(define (build-cfg st fndecl body #:cond->string [cond->string (lambda (st g) "<cond>")])
  (define st0 (gs-set-fndecl st fndecl))
  (define blocks (intmap-set (intmap-set intmap-empty ENTRY (GBlock ENTRY (pvector-empty) (pvector-empty) #f EXIT (pvector-empty)))
                             EXIT (GBlock EXIT (pvector-empty) (pvector-empty) ENTRY #f (pvector-empty))))
  (define c0 (GCfg blocks intmap-empty intmap-empty 0 (pvector-empty) intbits-empty intbits-empty #f #f #f))
  (define-values (c1 st1) (make-blocks st0 c0 body))
  (define c2 (if (= (bb-next c1 ENTRY) EXIT) (let-values ([(_i c) (create-bb c1 (pvector-empty) ENTRY)]) c) c1))
  (let* ([c (cleanup-dead-labels st1 c2)]
         [c (group-case-labels c)]
         [c (make-edges c)]
         [c (assign-discriminators c)]
         [c (cleanup-dead-labels st1 c)])
    (cleanup-tree-cfg st1 c cond->string)))
