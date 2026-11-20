#lang racket/base

;; ============================================================
;; opt: pass_merge_phi "mergephi" (gcc/tree-cfgcleanup.cc), the same in
;; GCC 12.5 and 15.2 apart from debug statements
;; ============================================================
;;
;;   (mergephi st fndecl cfg) -> (values cfg st)
;;
;; A forwarder block with PHI nodes (tree_forwarder_block_p with
;; phi_wanted: one successor, not EXIT or itself, only labels, no edge
;; from ENTRY, not a protected loop block) whose successor DEST has PHI
;; nodes is queued when it does not dominate DEST, or when every PHI
;; result it defines is unused or used once, by DEST's PHI argument on
;; the edge from the block.  The queue is drained last first
;; (remove_forwarder_block_with_phi): each predecessor edge is
;; redirected to DEST; a predecessor that already reaches DEST is
;; merged when DEST's PHI arguments agree on both edges
;; (phi_alternatives_equal), else the edge is split first; the new edge
;; takes DEST's argument on the forwarder edge, a result of the
;; forwarder's PHIs replaced by that PHI's argument on the redirected
;; edge (the edge variable map).  The block is then deleted
;; ("Removing basic block N").
;;
;; Not ported: the reset of a loop's iteration bounds when a new latch
;; edge reaches a loop header, debug statements.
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
         "mfn.rkt")

(provide mergephi)

(define (mergephi st0 fndecl cfg0)
  (define st (gs-set-fndecl st0 fndecl))
  (define cfg (cfg-clear-messages cfg0))
  (define dom (cfg-dom cfg))
  (define (dominated-by? a b) (dom-dominates? dom (dom-index dom b) (dom-index dom a)))
  (define m (gcfg->mfn cfg))
  (define (phis c bb) (GBlock-phis (cfg-block c bb)))
  (define (stmts c bb) (GBlock-stmts (cfg-block c bb)))
  ;; tree_forwarder_block_p (BB, true)
  (define (forwarder-with-phis? c bb)
    (and (single-succ-p c bb)
         (not (pvector-empty? (phis c bb)))
         (let ([dest (single-succ c bb)])
           (and (not (= dest EXIT))
                (not (= dest bb))
                (not (edge-flag? (find-edge c bb dest) EDGE-COMPLEX))
                (for/and ([src (in-pvector (cfg-preds c bb))]) (not (= src ENTRY)))
                (for/and ([g (in-pvector (stmts c bb))])
                  (and (glabel? g) (not (label-nonlocal? st (glabel-label g)))))
                (not (loop-protected-forwarder? st c bb dest))))))
  ;; the worklist, in block order
  (define worklist
    (for/list ([bb (in-pvector (cfg-bbs cfg))]
               #:when (forwarder-with-phis? cfg bb)
               #:when (not (pvector-empty? (phis cfg (single-succ cfg bb))))
               #:when (let ([dest (single-succ cfg bb)])
                        (or (not (dominated-by? dest bb))
                            (for/and ([ph (in-pvector (phis cfg bb))])
                              (define res (gphi-result ph))
                              (define uses (mfn-use-ids m res))
                              (or (= 0 (mfn-num-uses m res))
                                  (and (= 1 (mfn-num-uses m res))
                                       (let ([ug (mfn-stmt m (car uses))])
                                         (and (gphi? ug) (= (mfn-bb m (car uses)) dest)
                                              (let ([a (phi-arg-for-pred ug bb)]) (and (ssa-name? a) (ssa-name=? a res)))))))))))
      bb))
  (define-values (cfg1 st1)
    (for/fold ([c cfg] [st st]) ([bb (in-list (reverse worklist))])
      (remove-forwarder-block-with-phi st c bb)))
  (values cfg1 st1))

;; phi_alternatives_equal (DEST, E1, E2)
(define (phi-alternatives-equal? c dest src1 src2)
  (for/and ([ph (in-pvector (GBlock-phis (cfg-block c dest)))])
    (equal? (phi-arg-for-pred ph src1) (phi-arg-for-pred ph src2))))

;; remove_forwarder_block_with_phi -> (values cfg st)
(define (remove-forwarder-block-with-phi st c0 bb)
  (define dest (single-succ c0 bb))
  ;; BB's single predecessor, recorded before the redirections
  (define pred0 (and (= 1 (pvector-length (cfg-preds c0 bb))) (pvector-ref (cfg-preds c0 bb) 0)))
  (define loops+ (let-values ([(loops _b) (find-loops c0 (cfg-dom c0))]) loops))
  (define (loop-header? b) (for/or ([l (in-list loops+)]) (= (Loop-header l) b)))
  (define first-dest (let ([s (GBlock-stmts (cfg-block c0 dest))]) (and (not (pvector-empty? s)) (pvector-first s))))
  (cond
    [(= dest bb) (values c0 st)]
    [(loop-header? bb) (values c0 st)]
    [(and first-dest (glabel? first-dest) (label-nonlocal? st (glabel-label first-dest))) (values c0 st)]
    [else
     (let loop ([c c0] [st st])
       (cond
         [(pvector-empty? (cfg-preds c bb))
          ;; "Adjust latch infomation of BB's parent loop": loop->latch = pred
          (values (delete-basic-block (loops-move-latch c bb pred0) bb) st)]
         [else
          (define src (pvector-first (cfg-preds c bb)))
          (cond
            [(and (find-edge c src dest) (phi-alternatives-equal? c dest src bb))
             (define-values (c1 st1) (redirect-edge-and-branch st c src bb dest))
             (loop c1 st1)]
            [else
             ;; an edge to DEST with other PHI arguments: split the edge first
             (define-values (from c1)
               (if (find-edge c src dest)
                   (let-values ([(nb c1) (split-edge c src bb)]) (values nb c1))
                   (values src c)))
             ;; the edge variable map: BB's PHI results and their arguments on the edge
             (define var-map
               (for/list ([ph (in-pvector (GBlock-phis (cfg-block c1 bb)))])
                 (cons (gphi-result ph) (phi-arg-for-pred ph from))))
             (define dest-args
               (for/list ([ph (in-pvector (GBlock-phis (cfg-block c1 dest)))])
                 (define def (phi-arg-for-pred ph bb))
                 (cond
                   [(and (ssa-name? def) (findf (lambda (p) (ssa-name=? (car p) def)) var-map)) => cdr]
                   [else def])))
             (define-values (c2 st2) (redirect-edge-and-branch st c1 from bb dest))
             ;; add_phi_arg on the new edge FROM -> DEST
             (define b (cfg-block c2 dest))
             (define c3
               (let-values ([(phis* _n)
                             (for/fold ([acc (pvector-empty)] [next (cfg-next-stamp c2)]) ([ph (in-pvector (GBlock-phis b))] [v (in-list dest-args)])
                               (define ph2 (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (gphi-result ph)
                                                 (pvector-cons-right (gphi-args ph) (cons from v))))
                               (define-values (ph3 next2) (restamp ph ph2 next))
                               (values (pvector-cons-right acc ph3) next2))])
                 (set-block c2 (block-set-phis b phis*))))
             (loop c3 st2)])]))]))
