#lang racket/base

;; ============================================================
;; opt: pass_fixup_cfg (gcc/tree-cfg.cc execute_fixup_cfg), the instance
;; at the start of the local optimization passes (dump "fixup_cfg2")
;; ============================================================
;;
;; Every call whose callee is now known const / pure / looping gets
;; update_stmt: its virtual operands are rebuilt (a const call loses
;; VUSE and VDEF, a pure call its VDEF; the uses of a dropped VDEF move
;; to the VUSE and the name is released) and its use operands relinked
;; (a fresh use-list stamp); TODO_cleanup_cfg follows.
;;
;; Profile scaling against the IPA count (node->count): fixup_cfg3 runs
;; right after inline_transform, which set ENTRY to node->count, so its
;; ENTRY count is recorded as the node count (record-node-count).  A
;; later pass may re-estimate the profile (GCC >= 14 pass_rebuild_frequencies
;; rewrites ENTRY to the estimate); the execute_fixup_cfg of
;; pass_cleanup_cfg_post_optimizing (dump "optimized") then scales every
;; count by node->count / ENTRY and sets ENTRY to node->count
;; (scale-to-node-count).
;;
;; A noreturn call without the control-altering flag gets it
;; (fixup_noreturn_call; splitting a block after a call that is not last
;; and removing the call's lhs are not ported).
;;
;; Not ported: write-only store removal,
;; __builtin_unreachable for blocks without successors.
;; ============================================================

(require "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "../print.rkt"
         "ssa-ops.rkt"
         "mfn.rkt")

(provide fixup-cfg-pass fixup-cfg* record-node-count scale-to-node-count)

;; cgraph_node::count: the ENTRY count after fixup_cfg3
(define (record-node-count st fndecl cfg)
  (define e (prof-count cfg ENTRY))
  (if (exact-integer? e) (set-decl-flag st fndecl 'node-count e) st))

;; profile_count::apply_scale after adjust_for_ipa_scaling; a count is an
;; integer or 'zero (profile_count::zero (), kept)
(define max-count (- (arithmetic-shift 1 61) 2))
(define (count-apply-scale v num den)
  (cond [(not (exact-integer? v)) v]
        [(zero? v) v]
        [(zero? num) 0]
        [(= num den) v]
        [else (min max-count (quotient (+ (* v num) (quotient den 2)) den))]))
(define (scale-to-node-count st fndecl cfg)
  (define num0 (decl-flag st fndecl 'node-count #f))
  (define den0 (prof-count cfg ENTRY))
  (define pf (GCfg-profile cfg))
  (cond
    [(and pf (exact-integer? num0) (exact-integer? den0) (not (= num0 den0)))
     ;; adjust_for_ipa_scaling: a zero DEN forces both to nonzero
     (define-values (num den)
       (if (and (zero? den0) (not (zero? num0))) (values num0 1) (values num0 den0)))
     (cfg-set-profile cfg (GProf (for/fold ([m (GProf-counts pf)]) ([(k v) (in-intmap (GProf-counts pf))])
                                   (intmap-set m k (if (= k ENTRY) num0 (count-apply-scale v num den))))
                                 (GProf-probs pf)))]
    [else cfg]))

(define (fixup-cfg-pass st fndecl cfg0)
  (fixup-cfg* st fndecl (cfg-clear-messages cfg0)))
;; execute_fixup_cfg keeping CFG's messages (the pass that changed a
;; declaration returns it: local-pure-const, modref)
(define (fixup-cfg* st fndecl cfg)
  (define st0* (gs-set-fndecl st fndecl))
  (define m (gcfg->mfn cfg))
  (define released '())                         ; versions in release order (statement walk)
  (define todo #f)
  (for* ([bb (in-pvector (cfg-bbs cfg))] [id (in-list (mfn-stmts m bb))])
    (define g (mfn-stmt m id))
    (when (and (gcall? g) (gcall-fndecl g))
      (define flags (call-ecf st0* g))
      (when (not (zero? (bitwise-and flags (bitwise-ior ECF-CONST ECF-PURE ECF-LOOPING))))
        (set! todo #t)
        ;; update_stmt: rebuild the virtual operands
        (define const? (not (zero? (bitwise-and flags ECF-CONST))))
        (define pure? (not (zero? (bitwise-and flags ECF-PURE))))
        (define g1
          (cond
            ;; a store lhs keeps the VDEF (get_expr_operands of the lhs)
            [(and (or const? pure?) (stmt-vdef g)
                  (not (let ([l (gcall-lhs g)]) (and l (not (ssa-name? l)) (tree-touches-memory? st0* l)))))
             (mfn-unlink-vdef! m id)
             (mfn-release-name! m (stmt-vdef g))
             (set! released (cons (ssa-name-version (stmt-vdef g)) released))
             (stmt-set-flag g 'vdef #f)]
            [else g]))
        ;; a const call keeps the VUSE its arguments / lhs read through
        ;; (an aggregate passed by value is a memory operand)
        (define reads-memory?
          (or (for/or ([a (in-pvector (gcall-args g1))]) (tree-touches-memory? st0* a))
              (let ([l (gcall-lhs g1)]) (and l (not (ssa-name? l)) (tree-touches-memory? st0* l)))))
        (define g2 (if (and const? (stmt-vuse g1) (not reads-memory?)) (stmt-set-flag g1 'vuse #f) g1))
        ;; the statement is relinked even when its real operands did not change
        (mfn-replace! m id g2)
        (mfn-relink! m id))
      ;; fixup_noreturn_call: a noreturn call not marked control-altering
      ;; (GCC 12's CFG cleanup clears the flag on leaf calls, and a callee
      ;; local-pure-const found noreturn has calls without it) gets the
      ;; flag back without update_stmt, and TODO_cleanup_cfg follows
      (when (not (zero? (bitwise-and flags ECF-NORETURN)))
        (define g3 (mfn-stmt m id))
        (unless (or (stmt-flag g3 'ctrl-altering #f)
                    (equal? (tree-attr (gcall-fndecl g3) 'built-in #f) "BUILT_IN_RETURN"))
          (mfn-replace! m id (stmt-set-flag g3 'ctrl-altering #t) #:keep-stamp? #t)
          (set! todo #t)))))
  (define cfg1 (mfn->gcfg m))
  (define st0 (for/fold ([st st0*]) ([v (in-list (reverse released))]) (ssa-queue-release st v)))
  (if todo (cleanup-tree-cfg st0 cfg1 print-cond-rhs) (values cfg1 st0)))
