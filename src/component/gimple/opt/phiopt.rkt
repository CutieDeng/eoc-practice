#lang racket/base

;; ============================================================
;; opt: pass_phiopt (tree-ssa-phiopt.cc at the 12.5.0 / 15.2.0 release
;; tags), dumps phiopt1 (early) .. phiopt4: the driver and
;; match_simplify_replacement
;; ============================================================
;;
;; Driver.  The blocks in single_pred_before_succ_order (cfganal.cc); a
;; block ending in a GIMPLE_COND whose successors form a half-diamond
;; (one successor falls through into the other) or, GCC 15
;; (execute_over_cond_phis), a diamond; the middle block falls through.
;; In the merge block single_non_singleton_phi_for_edges picks the only
;; PHI whose arguments on the two edges differ (none if a virtual PHI
;; differs).  12.5 (tree_ssa_phiopt_worker) leaves diamonds to cselim /
;; hoisting (off here).
;;
;; match_simplify_replacement: gimple_simplify_phiopt builds the COND_EXPR
;; "cond ? arg_true : arg_false" (the condition as a GENERIC comparison)
;; and resimplifies it with a sequence; if that fails or the early
;; instance rejects the result (phiopt_early_allow) the sequence is
;; discarded (gimple_seq_discard: release_defs in sequence order) and the
;; inverted condition with the swapped arguments is tried.  GCC 15 pushes
;; the final result into the sequence before checking phiopt_early_allow
;; (so a rejected result still takes a name), 12.5 only when accepted.
;; An accepted sequence goes before the condition, the PHI argument of the
;; condition's edge becomes the result (replace_phi_edge_with_variable:
;; the middle block deleted, or both empty arms of a GCC 15 diamond, or
;; the condition made constant when the other arm has more predecessors),
;; GCC 15 then runs simple_dce_from_worklist over the condition's operands
;; and the new names.  TODO_cleanup_cfg follows a change.
;;
;; The match.pd rules ported: "(cond @0 INTEGER_CST@1 INTEGER_CST@2)",
;; its branches a ? 1 : 0 -> (convert (convert:boolean @0)) and
;; a ? 0 : 1 -> (convert (bit_xor (convert:boolean @0) true)), the latter
;; through "(bit_xor (cmp @0 @1) integer_truep)" -> the inverted
;; comparison.  The sequences they build (seen in GCC 15's
;; -fdump-tree-phiopt-details-folding and in the SSA free lists of both
;; versions): the condition as a statement first when it is an operand of
;; a conversion or bit_xor, then the inverted comparison, then the
;; conversion to the PHI type (none when that is useless).
;;
;; Not ported (the candidate is left alone; GCC may transform it or take
;; and release names): factor_out_conditional_conversion (12.5) /
;; factor_out_conditional_operation (15), value_replacement,
;; two_value_replacement (12.5), cond_removal_in_builtin_zero_pattern,
;; minmax_replacement, spaceship_replacement, abs_replacement (12.5),
;; hoist_adjacent_loads (-O2), the other match.pd COND_EXPR rules (the
;; a ? -1 : 0 and power-of-two arms included), a middle statement moved
;; with the result.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "../print.rkt"
         "ssa-ops.rkt"
         (only-in "simplify.rkt" invert-tree-comparison)
         (only-in "range-info.rkt" range-info copy-range-info range-type?))

(provide phiopt)

(define EDGE-ABNORMAL 2)
(define PROB-ALWAYS 134217728)

;; single_pred_before_succ_order (cfganal.cc)
(define (single-pred-before-succ-order c)
  (define bbs (pvector->list (cfg-bbs c)))
  (define order (make-vector (length bbs) #f))
  (define visited (make-hasheqv))
  (hash-set! visited ENTRY #t)
  (define (chain? y) (and (single-pred-p c y) (not (hash-ref visited (single-pred c y) #f))))
  (let loop ([xs bbs] [n (length bbs)])
    (unless (null? xs)
      (define x (car xs))
      (cond
        [(hash-ref visited x #f) (loop (cdr xs) n)]
        [else
         (define np (let walk ([y x] [np 1]) (if (chain? y) (walk (single-pred c y) (add1 np)) np)))
         (let walk ([y x] [i (- n np)])
           (cond
             [(chain? y) (vector-set! order i y) (hash-set! visited y #t) (walk (single-pred c y) (add1 i))]
             [else (vector-set! order i y) (hash-set! visited y #t)]))
         (loop (cdr xs) (- n np))])))
  (filter values (vector->list order)))

(define (single-pred c i) (pvector-first (cfg-preds c i)))
(define (succs c i) (if (= i EXIT) (pvector-empty) (cfg-succs c i)))
(define (phi-arg ph src) (for/first ([a (in-pvector (gphi-args ph))] #:when (= (car a) src)) (cdr a)))
(define (icst? t) (and (Tree? t) (eq? (tree-code t) 'integer_cst)))
(define (same-arg? a b)
  (or (eq? a b)
      (and (ssa-name? a) (ssa-name? b) (ssa-name=? a b))
      (and (icst? a) (icst? b) (eqv? (integer-cst-value a) (integer-cst-value b)) (eqv? (tree-type a) (tree-type b)))))

;; single_non_singleton_phi_for_edges
(define (single-non-singleton-phi c merge src0 src1)
  (let/ec k
    (for/fold ([found #f]) ([ph (in-pvector (GBlock-phis (cfg-block c merge)))])
      (cond
        [(same-arg? (phi-arg ph src0) (phi-arg ph src1)) found]
        [(ssa-virtual? (gphi-result ph)) (k #f)]
        [found (k #f)]
        [else ph]))))

;; ------------------------------------------------------------
;; gimple_simplify_phiopt, the ported rules
;; ------------------------------------------------------------
;; One attempt on COND ? TV : FV: #f when no rule applies, else
;; (values pre final) where PRE are the statements built before the final
;; result, as (type code a b), and FINAL is (list 'stmt type code a b) to
;; push or (list 'pre k) for the K-th statement's name.
(define (cond-rule st type code a b tv fv)
  (define bool (boolean-type st))
  (define useless? (eqv? (type-main-variant st type) (type-main-variant st bool)))
  (define (cmp-operands-plain?) (let ([t (tree-type a)]) (or (integral-type-p st t) (pointer-type-p st t))))
  (cond
    [(not (and (icst? tv) (icst? fv))) (values #f #f)]
    ;; a ? 1 : 0 -> (convert (convert:boolean_type_node @0))
    [(and (integer-zerop fv) (integer-onep tv))
     (if useless?
         (values '() (list 'stmt bool code a b))
         (values (list (list bool code a b)) (list 'convert type 0)))]
    ;; a ? 0 : 1 -> (convert (bit_xor (convert:boolean_type_node @0) true))
    [(and (integer-zerop tv) (integer-onep fv) (invert-tree-comparison code) (cmp-operands-plain?))
     (define pre (list (list bool code a b) (list bool (invert-tree-comparison code) a b)))
     (values pre (if useless? (list 'pre 1) (list 'convert type 1)))]
    [else (values #f #f)]))

;; phiopt_early_allow on the result: none of the ported results is an
;; SSA_NAME / constant / MIN / MAX / ABS / NEGATE, so the early instance
;; rejects them all (both versions)
(define (early-allow? pre final) #f)

;; -> (values result-name stmts st) or (values #f '() st); discarded names
;; are queued for release
(define (gimple-simplify-phiopt st major early? type cond-g tv fv)
  (define bool (boolean-type st))
  (define (attempt st code tv fv)
    (define-values (pre final) (cond-rule st type code (gcond-lhs cond-g) (gcond-rhs cond-g) tv fv))
    (cond
      [(not final) (values #f '() st)]
      [else
       ;; the statements built before the final result
       (define-values (names stmts st1)
         (for/fold ([names '()] [stmts '()] [st st] #:result (values (reverse names) (reverse stmts) st))
                   ([p (in-list pre)] [k (in-naturals)])
           (define-values (n st*) (make-ssa-name st (car p)))
           (values (cons n names) (cons (gassign (stmt-loc cond-g) (hasheq) n (cadr p) (caddr p) (cadddr p) #f) stmts) st*)))
       (define allowed (or (not early?) (early-allow? pre final)))
       ;; maybe_push_res_to_seq: GCC 15 before the check, 12.5 when allowed
       (define push? (or allowed (>= major 15)))
       (define-values (result stmts2 st2)
         (cond
           [(not push?) (values #f stmts st1)]
           [(eq? (car final) 'pre) (values (list-ref names (cadr final)) stmts st1)]
           [(eq? (car final) 'convert)
            (define-values (n st*) (make-ssa-name st1 (cadr final)))
            (values n (append stmts (list (gassign (stmt-loc cond-g) (hasheq) n 'nop_expr (list-ref names (caddr final)) #f #f))) st*)]
           [else
            (define-values (n st*) (make-ssa-name st1 (cadr final)))
            (values n (append stmts (list (gassign (stmt-loc cond-g) (hasheq) n (caddr final) (cadddr final) (list-ref final 4) #f))) st*)]))
       (cond
         [allowed (values result stmts2 st2)]
         [else
          ;; gimple_seq_discard: release_defs in sequence order
          (values #f '() (for/fold ([st st2]) ([g (in-list stmts2)]) (ssa-queue-release st (ssa-name-version (gassign-lhs g)))))])]))
  (define-values (r1 s1 st1) (attempt st (gcond-code cond-g) tv fv))
  (cond
    [r1 (values r1 s1 st1)]
    [(invert-tree-comparison (gcond-code cond-g))
     => (lambda (ic) (attempt st1 ic fv tv))]
    [else (values #f '() st1)]))

;; ------------------------------------------------------------
;; the pass
;; ------------------------------------------------------------
(define ((phiopt early?) st0 fndecl cfg0)
  (define st00 (gs-set-fndecl st0 fndecl))
  (define major (gcc-major-version st00))
  (define changed #f)
  (define-values (cfg st)
    (for/fold ([c (cfg-clear-messages cfg0)] [st st00]) ([bb (in-list (single-pred-before-succ-order cfg0))])
      (define g (and (cfg-block c bb) (bb-last-stmt c bb)))
      (define ss (and g (gcond? g) (cfg-succs c bb)))
      (cond
        [(not (and ss (= 2 (pvector-length ss)))) (values c st)]
        [(for/or ([e (in-pvector ss)]) (not (zero? (bitwise-and (GEdge-flags e) EDGE-ABNORMAL)))) (values c st)]
        [else
         (define d1 (GEdge-dest (pvector-ref ss 0))) (define d2 (GEdge-dest (pvector-ref ss 1)))
         (cond
           [(or (pvector-empty? (succs c d1)) (pvector-empty? (succs c d2))) (values c st)]
           [else
            (define (s0 x) (GEdge-dest (pvector-first (succs c x))))
            (define-values (bb1 bb2 diamond?)
              (cond
                [(= (s0 d1) d2) (values d1 d2 #f)]
                [(= (s0 d2) d1) (values d2 d1 #f)]
                [(and (>= major 15) (= (s0 d1) (s0 d2)) (single-succ-p c d2)
                      (edge-flag? (pvector-first (succs c d2)) EDGE-FALLTHRU))
                 (values d1 d2 #t)]
                [else (values #f #f #f)]))
            (cond
              [(not bb1) (values c st)]
              [(not (and (single-succ-p c bb1) (edge-flag? (pvector-first (succs c bb1)) EDGE-FALLTHRU))) (values c st)]
              [(and diamond? (not (and (single-pred-p c bb1) (single-pred-p c bb2)))) (values c st)]
              [else
               (define merge (if diamond? (s0 bb2) bb2))
               ;; the PHI edges: e0 from the middle block, e1 from the
               ;; condition (or the other arm of a diamond)
               (define src0 bb1) (define src1 (if diamond? bb2 bb))
               (define ph (and (not (pvector-empty? (GBlock-phis (cfg-block c merge))))
                               (single-non-singleton-phi c merge src0 src1)))
               (cond
                 [(not ph) (values c st)]
                 [else
                  (define-values (c* st* ok?) (match-simplify-replacement st c major early? bb bb1 (and diamond? bb2) merge src0 src1 ph))
                  (when ok? (set! changed #t))
                  (values c* st*)])])])])))
  (if changed
      (cleanup-tree-cfg st cfg print-cond-rhs)
      (values cfg st)))

;; empty_block_p (no PHIs, nothing but labels).  GCC also accepts a middle
;; block whose one statement feeds the PHI (12.5 match_simplify_replacement,
;; 15 empty_bb_or_one_feeding_into_p); the argument is then that
;; statement's result, which the ported rules (constant arguments) never
;; simplify, so the outcome is the same
(define (middle-ok? c bb)
  (define b (cfg-block c bb))
  (and (pvector-empty? (GBlock-phis b))
       (for/and ([g (in-pvector (GBlock-stmts b))]) (glabel? g))))

(define (match-simplify-replacement st c major early? cond-bb mid alt merge src0 src1 ph)
  (define arg0 (phi-arg ph src0)) (define arg1 (phi-arg ph src1))
  (define cond-g (bb-last-stmt c cond-bb))
  (cond
    [(same-arg? arg0 arg1) (values c st #f)]
    [(not (middle-ok? c mid)) (values c st #f)]
    [(and alt (not (middle-ok? c alt))) (values c st #f)]
    [else
     ;; arg_true / arg_false: the true edge leaves COND-BB to MID (then the
     ;; middle block's edge) or straight to the merge block
     (define-values (te fe) (extract-true-false-edges c cond-bb))
     (define true-src (if (= (GEdge-dest te) mid) mid cond-bb))
     (define-values (tv fv) (if (= true-src src0) (values arg0 arg1) (values arg1 arg0)))
     (define type (tree-type (gphi-result ph)))
     (define-values (result stmts st1) (gimple-simplify-phiopt st major early? type cond-g tv fv))
     (cond
       [(not result) (values c st1 #f)]
       [else
        ;; the sequence before the condition, stamped in order
        (define n0 (cfg-next-stamp c))
        (define stamped (for/list ([g (in-list stmts)] [i (in-naturals)]) (stmt-set-flag g 'stamp (+ n0 i))))
        (define b (cfg-block c cond-bb))
        (define body (GBlock-stmts b))
        (define body* (let ([l (pvector->list body)])
                        (for/pvector ([g (in-list (append (drop-right l 1) stamped (list (last l))))]) g)))
        (define c1 (set-block c (block-set-stmts b body*)))
        (define-values (c2 st2) (replace-phi-edge-with-variable st1 c1 major cond-bb merge src1 ph result))
        ;; GCC 15: simple_dce_from_worklist over the condition's operands
        ;; and the new names
        (define-values (c3 st3)
          (if (>= major 15)
              (simple-dce st2 c2 (append (for/list ([t (list (gcond-lhs cond-g) (gcond-rhs cond-g))]
                                                    #:when (and (ssa-name? t) (not (ssa-default-def? t))))
                                           t)
                                         (map gassign-lhs stmts)))
              (values c2 st2)))
        (values c3 st3 #t)])]))

;; replace_phi_edge_with_variable.  An SSA name result defined in COND-BB
;; (the ported results always are: the sequence goes there) of a merge
;; block with two predecessors takes the PHI result's global range when it
;; has none (duplicate_ssa_name_range_info, both versions), silently
(define (replace-phi-edge-with-variable st00 c0 major cond-bb merge src ph new)
  (define fndecl (GS-fndecl st00))
  (define res (gphi-result ph))
  (define st
    (if (and (ssa-name? new) (= 2 (pvector-length (cfg-preds c0 merge)))
             (range-type? st00 (tree-type res))
             (not (range-info st00 fndecl new)) (range-info st00 fndecl res))
        (copy-range-info st00 fndecl res new)
        st00))
  ;; SET_USE of the argument on the edge SRC -> MERGE
  (define mb (cfg-block c0 merge))
  (define phis*
    (for/pvector ([p (in-pvector (GBlock-phis mb))])
      (if (eq? p ph)
          (let-values ([(p2 _n) (restamp p (gphi (gphi-loc p) (gphi-flags p) (gphi-var p) (gphi-result p)
                                                 (for/pvector ([a (in-pvector (gphi-args p))]) (if (= (car a) src) (cons src new) a)))
                                         (cfg-next-stamp c0))])
            p2)
          p)))
  (define c (set-block c0 (block-set-phis mb phis*)))
  (define ss (cfg-succs c cond-bb))
  (define dests (for/list ([e (in-pvector ss)]) (GEdge-dest e)))
  (define (make-fallthru c src dest)
    (define c1 (set-succs c src (for/pvector ([e (in-pvector (cfg-succs c src))])
                                  (if (= (GEdge-dest e) dest)
                                      (GEdge dest (bitwise-and (bitwise-ior (GEdge-flags e) EDGE-FALLTHRU)
                                                               (bitwise-not (bitwise-ior EDGE-TRUE-VALUE EDGE-FALSE-VALUE)))
                                             (GEdge-goto-locus e))
                                      e))))
    (define pf (GCfg-profile c1))
    (if pf (cfg-set-profile c1 (GProf (GProf-counts pf) (hash-set (GProf-probs pf) (cons src dest) PROB-ALWAYS))) c1))
  (define (remove-cond c) (bb-remove-last-stmt c cond-bb))
  (cond
    ;; a successor of COND-BB is the merge block: the other one goes
    [(memv merge dests)
     (define other (for/first ([d (in-list dests)] #:unless (= d merge)) d))
     (cond
       [(= 1 (pvector-length (cfg-preds c other)))
        (values (remove-cond (delete-basic-block (make-fallthru c cond-bb merge) other)) st)]
       [else (values (make-cond-const st c cond-bb (edge-flag? (find-edge c cond-bb other) EDGE-TRUE-VALUE)) st)])]
    ;; GCC 15, a diamond: both arms go when empty with one predecessor
    [else
     (define keep src)                     ; the arm whose edge carries the result
     (define drop (for/first ([d (in-list dests)] #:unless (= d keep)) d))
     (cond
       [(and (>= major 15) (single-pred-p c keep) (single-pred-p c drop) (single-succ-p c keep) (single-succ-p c drop)
             (pvector-empty? (GBlock-stmts (cfg-block c keep))) (pvector-empty? (GBlock-stmts (cfg-block c drop))))
        ;; redirect COND-BB -> KEEP to the merge block, the new edge takes
        ;; the argument of KEEP -> MERGE (copy_phi_arg_into_existing_phi)
        (define-values (c1 st1) (redirect-edge-and-branch st c cond-bb keep merge))
        (define mb1 (cfg-block c1 merge))
        (define c2 (set-block c1 (block-set-phis mb1 (for/pvector ([p (in-pvector (GBlock-phis mb1))])
                                                       (define v (phi-arg p keep))
                                                       (gphi (gphi-loc p) (gphi-flags p) (gphi-var p) (gphi-result p)
                                                             (if (phi-arg p cond-bb)
                                                                 (for/pvector ([a (in-pvector (gphi-args p))]) (if (= (car a) cond-bb) (cons cond-bb v) a))
                                                                 (pvector-cons-right (gphi-args p) (cons cond-bb v))))))))
        (define c3 (make-fallthru c2 cond-bb merge))
        (values (remove-cond (delete-basic-block (delete-basic-block c3 keep) drop)) st1)]
       [else (values (make-cond-const st c cond-bb (edge-flag? (find-edge c cond-bb drop) EDGE-TRUE-VALUE)) st)])]))

;; gimple_cond_make_false (0 != 0) / gimple_cond_make_true (1 != 0) for the
;; edge that goes away
(define (make-cond-const st c cond-bb removed-is-true?)
  (define g (bb-last-stmt c cond-bb))
  (define bool (boolean-type st))
  (bb-set-last-stmt c cond-bb
                    (gcond (stmt-loc g) (stmt-flags g) 'ne_expr
                           (build-int-cst st bool (if removed-is-true? 0 1)) (build-int-cst st bool 0)
                           (gcond-true-label g) (gcond-false-label g))))

;; simple_dce_from_worklist on NAMES (versions ascending): a statement
;; without side effects whose result has no use is removed, its name
;; released and its operands queued
(define (simple-dce st c0 names)
  (define (uses c v)
    (for*/sum ([bb (in-pvector (cfg-bbs c))]
               [g (in-sequences (in-pvector (GBlock-phis (cfg-block c bb))) (in-pvector (GBlock-stmts (cfg-block c bb))))])
      (define us (if (gphi? g) (for/list ([a (in-pvector (gphi-args g))] #:when (ssa-name? (cdr a))) (cdr a)) (stmt-real-uses g)))
      (for/sum ([u (in-list us)]) (if (= (ssa-name-version u) v) 1 0))))
  (define (def-of c v)
    (for*/first ([bb (in-pvector (cfg-bbs c))] [g (in-pvector (GBlock-stmts (cfg-block c bb)))]
                 #:when (and (gassign? g) (ssa-name? (gassign-lhs g)) (= (ssa-name-version (gassign-lhs g)) v)))
      (cons bb g)))
  (let loop ([wl (sort (remove-duplicates (map ssa-name-version names)) <)] [c c0] [st st])
    (cond
      [(null? wl) (values c st)]
      [else
       (define v (car wl))
       (define d (def-of c v))
       (cond
         [(or (not d) (> (uses c v) 0) (stmt-has-side-effects? st (cdr d))) (loop (cdr wl) c st)]
         [else
          (define b (cfg-block c (car d)))
          (define c1 (set-block c (block-set-stmts b (for/pvector ([g (in-pvector (GBlock-stmts b))] #:unless (eq? g (cdr d))) g))))
          (define more (for/list ([u (in-list (stmt-real-uses (cdr d)))] #:unless (ssa-default-def? u)) (ssa-name-version u)))
          (loop (sort (remove-duplicates (append (cdr wl) more)) <) c1 (ssa-queue-release st v))])])))
