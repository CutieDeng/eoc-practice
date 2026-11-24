#lang racket/base

;; ============================================================
;; opt: pass_tree_ifcombine (gcc/tree-ssa-ifcombine.cc), the and / or
;; combination of two adjacent conditions (12.5 and 15.2)
;; ============================================================
;;
;; Blocks are visited in reverse single_pred_before_succ_order.  For a
;; block ending in a condition (the inner one) with a single predecessor
;; ending in a condition (the outer one), without side effects
;; (bb_no_side_effects_p: GCC 12 also rejects loads, GCC 15 stores and
;; signed division, both calls and trapping statements), the four
;; if-then-else shapes of tree_ssa_ifcombine_bb_1 (a common else block:
;; &&, a common then block: ||, either with the outer condition negated,
;; same PHI arguments on the two edges into the common block) and the
;; forwarder variants go to ifcombine_ifandif's comparison case:
;;   - the conditions, inverted as needed, are combined by
;;     maybe_fold_and_comparisons (same operands: combine_comparisons;
;;     one SSA name against two integer constants: the range
;;     intersection when it is one comparison, one value or empty);
;;   - otherwise LOGICAL_OP_NON_SHORT_CIRCUIT (aarch64: unpredictable
;;     branch cost 3 >= 2) builds t1 && t2 when the inner block holds
;;     only the condition (GCC 15: or up to two conversions defining its
;;     operands); the inverted form !(t1 && t2) gimplifies to
;;     n1 = !t1; n2 = !t2; n3 = n1 | n2 before the inner condition.
;; The inner condition takes the result, the outer one becomes a
;; constant leading to the inner block, update_profile_after_ifcombine
;; moves the counts, range information of the inner block's definitions
;; is reset, and CFG cleanup removes the dead edge.  The dump line is
;; "optimizing two comparisons to T" (GCC 12: T after the inversion and
;; gimplification; GCC 15: the condition before them).
;;
;; Not ported: the single-bit and bits tests (recognize_single_bit_test,
;; recognize_bits_test), GCC 15's noncontiguous combinations (walking
;; past intervening blocks, ifcombine_replace_cond's statement motion)
;; and fold_truth_andor_for_ifcombine (field merging), and_comparisons_1
;; through boolean SSA definitions, floating-point comparisons.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "../print.rkt"
         (only-in "../gimplify.rkt" is-gimple-min-invariant)
         "ssa-ops.rkt"
         "mfn.rkt"
         (only-in "simplify.rkt" invert-tree-comparison swap-tree-comparison)
         (only-in "range-info.rkt" reset-range-info)
         (only-in "phiopt.rkt" single-pred-before-succ-order)
         (only-in "fold.rkt" type-unsigned?* type-precision*)
         (only-in "../gimplify.rkt" unsigned-type-for))

(provide ifcombine-pass)

(define MAXP 134217728)
(define (prob* a b) (quotient (+ (* a b) (quotient MAXP 2)) MAXP))

(define (icst? t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst)))

(define (ifcombine-pass st0 fndecl cfg0)
  (define st (gs-set-fndecl st0 fndecl))
  (define major (gcc-major-version st))
  (define cfg (cfg-clear-messages cfg0))
  (define m (gcfg->mfn cfg))
  (define msgs '())
  (define (msg! s) (set! msgs (cons s msgs)))
  (define prob-updates '())               ; list of thunks on the final cfg
  (define changed #f)
  (define reset-bbs '())

  ;; ---- CFG queries (the CFG shape does not change in the pass) ----------
  (define (succ-list bb) (for/list ([e (in-pvector (cfg-succs cfg bb))]) e))
  (define (preds bb) (pvector->list (cfg-preds cfg bb)))
  (define (last-cond bb) (let ([id (mfn-last m bb)]) (and id (let ([g (mfn-stmt m id)]) (and (gcond? g) g)))))
  ;; recognize_if_then_else: (values then else) or #f
  (define (if-then-else bb then0 else0)
    (define es (succ-list bb))
    (cond
      [(not (= 2 (length es))) (values #f #f)]
      [else
       (define-values (te fe) (extract-true-false-edges cfg bb))
       (cond
         [(not (and (edge-flag? te EDGE-TRUE-VALUE) (edge-flag? fe EDGE-FALSE-VALUE))) (values #f #f)]
         [(and then0 (not (= (GEdge-dest te) then0))) (values #f #f)]
         [(and else0 (not (= (GEdge-dest fe) else0))) (values #f #f)]
         [else (values (GEdge-dest te) (GEdge-dest fe))])]))
  (define (recognizes? bb then0 else0) (let-values ([(t e) (if-then-else bb then0 else0)]) (and t #t)))
  (define (phi-arg ph src) (for/first ([a (in-pvector (gphi-args ph))] #:when (= (car a) src)) (cdr a)))
  (define (same-phi-args? bb1 bb2 dest)
    (for/and ([pid (in-list (mfn-phis m dest))])
      (equal? (phi-arg (mfn-stmt m pid) bb1) (phi-arg (mfn-stmt m pid) bb2))))
  (define (empty-block? bb) (and (null? (mfn-phis m bb))
                                 (for/and ([id (in-list (mfn-stmts m bb))]) (glabel? (mfn-stmt m id)))))
  (define (forwarder-block-to? bb to)
    (and (empty-block? bb) (= 1 (length (succ-list bb))) (= (GEdge-dest (car (succ-list bb))) to)))

  ;; ---- bb_no_side_effects_p ------------------------------------------
  (define (tree-could-trap? t)
    (cond
      [(not t) #f]
      [(or (ssa-name? t) (is-gimple-min-invariant st t)) #f]
      [else
       (case (tree-code t)
         [(mem_ref target_mem_ref)
          (define base (tree-operand t 0))
          (cond
            [(and (eq? (tree-code t) 'mem_ref) (eq? (tree-code base) 'addr_expr))
             (define obj (tree-operand base 0))
             (define off (integer-cst-value (tree-operand t 1)))
             (define size (tree-attr obj 'size-unit #f))
             (or (< off 0) (not size) (not (eq? (tree-code size) 'integer_cst)) (<= (integer-cst-value size) off))]
            [else #t])]
         [(array_ref array_range_ref) #t]
         [(component_ref realpart_expr imagpart_expr bit_field_ref view_convert_expr) (tree-could-trap? (tree-operand t 0))]
         [else #f])]))
  (define (operation-could-trap? code fp? div)
    (case code
      [(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr
        trunc_mod_expr ceil_mod_expr floor_mod_expr round_mod_expr)
       (or fp? (not div) (not (eq? (tree-code div) 'integer_cst)) (zero? (integer-cst-value div)))]
      [(rdiv_expr) fp?]
      [(lt_expr le_expr gt_expr ge_expr ltgt_expr) fp?]
      [else (and fp? (memq code '(plus_expr minus_expr mult_expr negate_expr fix_trunc_expr float_expr)) #t)]))
  (define (stmt-could-trap? g)
    (cond
      [(gassign? g)
       (define code (gassign-code g))
       (or (for/or ([t (list (gassign-lhs g) (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g))]) (tree-could-trap? t))
           (let ([t (if (eq? (tree-code-class st code) 'tcc_comparison) (tree-type (gassign-rhs1 g)) (tree-type (gassign-lhs g)))])
             (operation-could-trap? code (scalar-float-type-p st t) (gassign-rhs2 g))))]
      [(gcond? g) (operation-could-trap? (gcond-code g) (scalar-float-type-p st (tree-type (gcond-lhs g))) #f)]
      [else #f]))
  (define (undefined-use? t)
    (and (ssa-name? t) (ssa-default-def? t) (not (ssa-virtual? t))
         (let ([v (ssa-name-var t)]) (not (and v (memq (tree-code v) '(parm_decl result_decl)))))))
  ;; mark_ssa_maybe_undefs (GCC 15): undefined default definitions, and
  ;; PHI results with a maybe-undefined argument
  (define maybe-undef
    (let ([h (make-hasheqv)])
      (let loop ()
        (define changed? #f)
        (for* ([bb (in-pvector (cfg-bbs cfg))] [pid (in-list (mfn-phis m bb))])
          (define ph (mfn-stmt m pid))
          (define r (gphi-result ph))
          (when (and (not (ssa-virtual? r)) (not (hash-ref h (ssa-name-version r) #f))
                     (for/or ([a (in-pvector (gphi-args ph))])
                       (define v (cdr a))
                       (and (ssa-name? v) (or (undefined-use? v) (hash-ref h (ssa-name-version v) #f)))))
            (hash-set! h (ssa-name-version r) #t)
            (set! changed? #t)))
        (when changed? (loop)))
      h))
  (define (maybe-undef? u) (or (undefined-use? u) (hash-ref maybe-undef (ssa-name-version u) #f)))
  (define (bb-no-side-effects? bb)
    (for/and ([id (in-list (mfn-stmts m bb))])
      (define g (mfn-stmt m id))
      (cond
        [(glabel? g) #t]
        [else
         (not (or (stmt-has-side-effects? st g)
                  (stmt-could-trap? g)
                  (gcall? g)
                  (if (< major 13)
                      (or (stmt-vuse g) (for/or ([u (in-list (stmt-use-names g))]) (undefined-use? u)))
                      (or (stmt-vdef g)
                          (and (gassign? g) (memq (gassign-code g) '(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr))
                               (integral-type-p st (tree-type (gassign-lhs g)))
                               (not (type-unsigned?* st (tree-type (gassign-lhs g))))
                               (not (and (icst? (gassign-rhs2 g)) (= -1 (integer-cst-value (gassign-rhs2 g))))))
                          (for/or ([u (in-list (stmt-use-names g))]) (and (not (ssa-virtual? u)) (maybe-undef? u)))))))])))

  ;; ---- maybe_fold_and_comparisons ---------------------------------------
  (define (bool-cst v) (build-int-cst st (boolean-type st) (if v 1 0)))
  (define (cmp code a b) (make-tree code #:type (boolean-type st) #:ops (list a b)))
  ;; combine_comparisons (TRUTH_ANDIF_EXPR) for integer operands
  (define code-mask (hasheq 'lt_expr 1 'eq_expr 2 'le_expr 3 'gt_expr 4 'ne_expr 5 'ge_expr 6))
  (define (mask-code k) (for/first ([(c v) (in-hash code-mask)] #:when (= v k)) c))
  (define (and-same-operands c1 c2 a b)
    (define k (bitwise-and (hash-ref code-mask c1) (hash-ref code-mask c2)))
    (cond [(zero? k) (bool-cst #f)] [(= k 7) (bool-cst #t)] [else (cmp (mask-code k) a b)]))
  ;; the value set of X CODE C as (lo . hi) bounds (#f = unbounded) or ne
  (define (and-constants c1 k1 c2 k2 x)
    (define (range c k)
      (case c [(eq_expr) (cons k k)] [(lt_expr) (cons #f (sub1 k))] [(le_expr) (cons #f k)]
        [(gt_expr) (cons (add1 k) #f)] [(ge_expr) (cons k #f)] [else #f]))
    (define (holds? c k v)
      (case c [(eq_expr) (= v k)] [(ne_expr) (not (= v k))] [(lt_expr) (< v k)] [(le_expr) (<= v k)]
        [(gt_expr) (> v k)] [(ge_expr) (>= v k)]))
    (define type (tree-type x))
    (define (c* v) (build-int-cst st type v))
    (cond
      [(eq? c1 'eq_expr) (if (holds? c2 k2 k1) (cmp 'eq_expr x (c* k1)) (bool-cst #f))]
      [(eq? c2 'eq_expr) (if (holds? c1 k1 k2) (cmp 'eq_expr x (c* k2)) (bool-cst #f))]
      [(and (eq? c1 'ne_expr) (eq? c2 'ne_expr)) (and (= k1 k2) (cmp 'ne_expr x (c* k1)))]
      [(or (eq? c1 'ne_expr) (eq? c2 'ne_expr))
       (define-values (kn c k) (if (eq? c1 'ne_expr) (values k1 c2 k2) (values k2 c1 k1)))
       (cond
         [(not (holds? c k kn)) (cmp c x (c* k))]
         ;; x != C && x <= C -> x <= C - 1, x != C && x >= C -> x >= C + 1
         [(and (eq? c 'le_expr) (= kn k)) (cmp 'le_expr x (c* (sub1 k)))]
         [(and (eq? c 'ge_expr) (= kn k)) (cmp 'ge_expr x (c* (add1 k)))]
         [(and (eq? c 'lt_expr) (= kn (sub1 k))) (cmp 'le_expr x (c* (- k 2)))]
         [(and (eq? c 'gt_expr) (= kn (add1 k))) (cmp 'ge_expr x (c* (+ k 2)))]
         [else #f])]
      [else
       (define r1 (range c1 k1)) (define r2 (range c2 k2))
       (define lo (cond [(and (car r1) (car r2)) (max (car r1) (car r2))] [else (or (car r1) (car r2))]))
       (define hi (cond [(and (cdr r1) (cdr r2)) (min (cdr r1) (cdr r2))] [else (or (cdr r1) (cdr r2))]))
       (cond
         [(and lo hi (> lo hi)) (bool-cst #f)]
         [(and lo hi (= lo hi)) (cmp 'eq_expr x (c* lo))]
         [(not lo) (cmp (if (eq? (if (cdr r1) (if (and (cdr r2) (< (cdr r2) (cdr r1))) c2 c1) c2) 'lt_expr) 'lt_expr 'le_expr) x
                        (c* (if (eq? (if (cdr r1) (if (and (cdr r2) (< (cdr r2) (cdr r1))) c2 c1) c2) 'lt_expr) (add1 hi) hi)))]
         [(not hi) (cmp (if (eq? (if (car r1) (if (and (car r2) (> (car r2) (car r1))) c2 c1) c2) 'gt_expr) 'gt_expr 'ge_expr) x
                        (c* (if (eq? (if (car r1) (if (and (car r2) (> (car r2) (car r1))) c2 c1) c2) 'gt_expr) (sub1 lo) lo)))]
         ;; lo <= x <= hi: (unsigned) x + -lo <= hi - lo (GCC 15 adds a
         ;; no-op conversion of the sum; the names are allocated for the
         ;; conversion, the outer conversion, then the sum)
         [else (range-test x lo hi)])]))
  (define pre-stmts '())                  ; statements a fold introduced
  (define (range-test x lo hi)
    (define type (tree-type x))
    (define utype (if (type-unsigned?* st type) type (let-values ([(u st1) (unsigned-type-for st type)]) (set! st st1) u)))
    (define prec (type-precision* st utype))
    (define (new-name) (let-values ([(n st1) (make-ssa-name st utype)]) (set! st st1) n))
    (define n1 (if (eq? utype type) x (new-name)))
    (define n3 (and (>= major 13) (new-name)))
    (define n2 (new-name))
    (define cst (build-int-cst st utype (modulo (- lo) (arithmetic-shift 1 prec))))
    (set! pre-stmts
          (append (if (eq? n1 x) '() (list (gassign #f (hasheq) n1 'nop_expr x #f #f)))
                  (list (gassign #f (hasheq) n2 'plus_expr n1 cst #f))
                  (if n3 (list (gassign #f (hasheq) n3 'nop_expr n2 #f #f)) '())))
    (cmp 'le_expr (or n3 n2) (build-int-cst st utype (- hi lo))))
  ;; the folded comparison with an integer constant in fold's canonical
  ;; form: X < C as X <= C - 1, X >= C as X > C - 1
  (define (canon t)
    (cond
      [(and t (not (icst? t)) (memq (tree-code t) '(lt_expr ge_expr)) (icst? (tree-operand t 1)))
       (define k (integer-cst-value (tree-operand t 1)))
       (define ty (tree-type (tree-operand t 1)))
       (cmp (if (eq? (tree-code t) 'lt_expr) 'le_expr 'gt_expr) (tree-operand t 0) (build-int-cst st ty (sub1 k)))]
      [else t]))
  (define (fold-and-comparisons . args) (canon (apply fold-and-comparisons* args)))
  (define (fold-and-comparisons* c1 a1 b1 c2 a2 b2)
    (cond
      [(or (scalar-float-type-p st (tree-type a1)) (scalar-float-type-p st (tree-type a2))) #f]
      [(and (equal? a1 a2) (equal? b1 b2)) (and-same-operands c1 c2 a1 b1)]
      [(and (equal? a1 b2) (equal? b1 a2)) (and-same-operands c1 (swap-tree-comparison c2) a1 b1)]
      [(and (ssa-name? a1) (equal? a1 a2) (icst? b1) (icst? b2)
            (memq c1 '(eq_expr ne_expr lt_expr le_expr gt_expr ge_expr))
            (memq c2 '(eq_expr ne_expr lt_expr le_expr gt_expr ge_expr)))
       (and-constants c1 (integer-cst-value b1) c2 (integer-cst-value b2) a1)]
      [else #f]))

  ;; ---- ifcombine_ifandif (the comparison case) ---------------------------
  (define (only-condition? bb g-lhs g-rhs)
    (define ids (filter (lambda (id) (not (glabel? (mfn-stmt m id)))) (mfn-stmts m bb)))
    (cond
      [(= 1 (length ids)) #t]
      [(< major 15) #f]
      ;; can_combine_bbs_with_short_circuit: up to two conversions
      ;; defining the condition's operands
      [(> (length ids) 3) #f]
      [else
       (for/and ([id (in-list (drop-right ids 1))])
         (define g (mfn-stmt m id))
         (and (gassign? g) (memq (gassign-code g) '(nop_expr convert_expr))
              (or (equal? (gassign-lhs g) g-lhs) (equal? (gassign-lhs g) g-rhs))))]))
  (define (invert code) (invert-tree-comparison code))
  (define (ifandif! inner inner-inv outer outer-inv result-inv0)
    (define ig (last-cond inner)) (define og (last-cond outer))
    (cond
      [(not (and ig og)) #f]
      [(not (and (eq? (tree-code-class st (gcond-code ig)) 'tcc_comparison)
                 (eq? (tree-code-class st (gcond-code og)) 'tcc_comparison)))
       #f]
      [else
       (define ic (if inner-inv (invert (gcond-code ig)) (gcond-code ig)))
       (define oc (if outer-inv (invert (gcond-code og)) (gcond-code og)))
       (cond
         [(or (not ic) (not oc) (eq? ic 'error_mark)) #f]
         [else
          (define folded (fold-and-comparisons ic (gcond-lhs ig) (gcond-rhs ig) oc (gcond-lhs og) (gcond-rhs og)))
          ;; GCC 15: result_inv is inner_inv (ifcombine_replace_cond, contiguous blocks)
          (define result-inv (if (>= major 13) inner-inv result-inv0))
          (cond
            [folded
             (define t (if result-inv (invert-cond folded) folded))
             (finish! inner ig outer og outer-inv t
                      (print-cond (if (>= major 13) folded t)) '())]
            [(not (only-condition? inner (gcond-lhs ig) (gcond-rhs ig))) #f]
            [else
             ;; t1 = fold_build2 (inner), t2 = fold_build2 (outer); t = t1 && t2,
             ;; inverted when RESULT-INV (fold_truth_not_expr: !t1 || !t2),
             ;; then gimplified operand by operand
             (define (op-of c a b) (fold-bool-cmp c a b))
             (define (neg o)
               (case (car o)
                 [(cmp) (list 'cmp (invert (cadr o)) (caddr o) (cadddr o))]
                 [(name) (list 'not (cadr o))]
                 [(not) (list 'name (cadr o))]))
             (define o1* (op-of ic (gcond-lhs ig) (gcond-rhs ig)))
             (define o2* (op-of oc (gcond-lhs og) (gcond-rhs og)))
             (define-values (o1 o2 op) (if result-inv (values (neg o1*) (neg o2*) 'bit_ior_expr) (values o1* o2* 'bit_and_expr)))
             ;; gimplify an operand to a value: a comparison or a negation
             ;; becomes a new boolean temporary
             (define new '())
             (define (val! o)
               (case (car o)
                 [(name) (cadr o)]
                 [else
                  (define-values (n st1) (make-ssa-name st (boolean-type st)))
                  (set! st st1)
                  (set! new (append new (list (if (eq? (car o) 'cmp)
                                                  (gassign #f (hasheq) n (cadr o) (caddr o) (cadddr o) #f)
                                                  (gassign #f (hasheq) n 'bit_not_expr (cadr o) #f #f)))))
                  n]))
             (define v1 (val! o1))
             (define v2 (val! o2))
             (define-values (n3 st3) (make-ssa-name st (boolean-type st)))
             (set! st st3)
             (define-values (x y) (if (> (ssa-name-version v1) (ssa-name-version v2)) (values v2 v1) (values v1 v2)))
             (set! new (append new (list (gassign #f (hasheq) n3 op x y #f))))
             (define (show o)
               (case (car o)
                 [(cmp) (print-cond (cmp (cadr o) (caddr o) (cadddr o)))]
                 [(name) (print-expr st (cadr o))]
                 [(not) (string-append "!" (print-expr st (cadr o)))]))
             (define shown (if (>= major 13) (format "~a && ~a" (show o1*) (show o2*)) (print-expr st n3)))
             (finish! inner ig outer og outer-inv (cmp 'ne_expr n3 (build-int-cst st (boolean-type st) 0)) shown new)])])]))
  ;; fold_binary_loc on EQ_EXPR / NE_EXPR with a BOOLEAN_TYPE operand:
  ;; bool != 0 and bool == 1 are the operand, bool == 0 and bool != 1 its
  ;; negation (TRUTH_NOT_EXPR)
  (define (fold-bool-cmp c a b)
    (cond
      [(and (memq c '(eq_expr ne_expr)) (ssa-name? a) (eq? (type-code st (tree-type a)) 'boolean_type) (icst? b)
            (memv (integer-cst-value b) '(0 1)))
       (if (eq? (eq? c 'ne_expr) (zero? (integer-cst-value b))) (list 'name a) (list 'not a))]
      [else (list 'cmp c a b)]))
  (define (invert-cond t)
    (cond
      [(icst? t) (bool-cst (zero? (integer-cst-value t)))]
      [else (cmp (invert (tree-code t)) (tree-operand t 0) (tree-operand t 1))]))
  (define (print-cond t)
    (if (icst? t) (print-expr st t) (format "~a ~a ~a" (print-expr st (tree-operand t 0)) (cmp-op (tree-code t)) (print-expr st (tree-operand t 1)))))
  (define (cmp-op c) (case c [(eq_expr) "=="] [(ne_expr) "!="] [(lt_expr) "<"] [(le_expr) "<="] [(gt_expr) ">"] [(ge_expr) ">="] [else "?"]))
  ;; set the conditions, the profile and the dump line
  (define (finish! inner ig outer og outer-inv t shown new)
    (define iid (mfn-last m inner)) (define oid (mfn-last m outer))
    ;; statements of the fold: GCC 15 before the outer condition, GCC 12
    ;; with the gimplification before the inner one
    (for ([g (in-list pre-stmts)]) (mfn-insert-before! m (if (>= major 13) oid iid) g))
    (set! pre-stmts '())
    (for ([g (in-list new)]) (mfn-insert-before! m iid g))
    (define-values (code a b)
      (if (icst? t)
          (values 'ne_expr t (build-int-cst st (boolean-type st) 0))
          (values (tree-code t) (tree-operand t 0) (tree-operand t 1))))
    (mfn-replace! m iid (gcond (gcond-loc ig) (gcond-flags ig) code a b (gcond-true-label ig) (gcond-false-label ig)))
    (mfn-replace! m oid (gcond (gcond-loc og) (gcond-flags og) 'ne_expr (bool-cst (not outer-inv))
                               (build-int-cst st (boolean-type st) 0) (gcond-true-label og) (gcond-false-label og)))
    (set! reset-bbs (cons inner reset-bbs))
    (set! prob-updates (cons (cons inner outer) prob-updates))
    (msg! (format "optimizing two comparisons to ~a" shown))
    #t)

  ;; ---- tree_ssa_ifcombine_bb_1 / tree_ssa_ifcombine_bb -------------------
  (define (bb-1 inner outer then else phi-pred)
    (cond
      [(and (not (= phi-pred else)) (recognizes? outer inner else) (same-phi-args? outer phi-pred else))
       (ifandif! inner #f outer #f #f)]
      [(and (not (= phi-pred else)) (recognizes? outer else inner) (same-phi-args? outer phi-pred else))
       (ifandif! inner #f outer #t #f)]
      [(and (not (= phi-pred then)) (recognizes? outer then inner) (same-phi-args? outer phi-pred then))
       (ifandif! inner #t outer #t #t)]
      [(and (not (= phi-pred then)) (recognizes? outer inner then) (same-phi-args? outer phi-pred then))
       (ifandif! inner #t outer #f #t)]
      [else #f]))
  (define (known-succ? bb)
    (define g (last-cond bb))
    (or (not g) (and (icst? (gcond-lhs g)) (icst? (gcond-rhs g)))))
  (define (ifcombine-bb! inner)
    (define-values (then else) (if-then-else inner #f #f))
    (and then
         (= 1 (length (preds inner)))
         (bb-no-side-effects? inner)
         (let ([outer (car (preds inner))])
           (and (not (= outer ENTRY))
                (last-cond outer)
                (not (and (>= major 13) (known-succ? outer)))
                (or (bb-1 inner outer then else inner)
                    (cond
                      [(forwarder-block-to? else then) (bb-1 inner outer else then else)]
                      [(forwarder-block-to? then else) (bb-1 inner outer else then then)]
                      [else #f]))))))

  (define order (single-pred-before-succ-order cfg))
  (for ([bb (in-list (reverse order))])
    (when (and (last-cond bb) (ifcombine-bb! bb))
      (set! changed #t)))
  (cond
    [(not changed) (values (for/fold ([c (mfn->gcfg m)]) ([l (in-list (reverse msgs))]) (cfg-add-message c l)) st)]
    [else
     (define c1 (mfn->gcfg m))
     ;; update_profile_after_ifcombine
     (define c2
       (for/fold ([c c1]) ([pu (in-list (reverse prob-updates))])
         (update-profile c (car pu) (cdr pu))))
     ;; reset_flow_sensitive_info_in_bb
     (define st* (for*/fold ([s st]) ([bb (in-list reset-bbs)] [g (in-pvector (block-stmts* c2 bb))]
                                      [d (in-list (stmt-def-names g))] #:unless (ssa-virtual? d))
                   (reset-range-info s fndecl d)))
     (define c3 (for/fold ([c c2]) ([l (in-list (reverse msgs))]) (cfg-add-message c l)))
     (cleanup-tree-cfg st* c3 print-cond-rhs)]))

(define (block-stmts* c bb) (GBlock-stmts (cfg-block c bb)))

(define (update-profile c inner outer)
  (define pf (GCfg-profile c))
  (cond
    [(not pf) c]
    [else
     (define probs (GProf-probs pf))
     (define (p s d) (hash-ref probs (cons s d) #f))
     (define outer-succs (for/list ([e (in-pvector (cfg-succs c outer))]) (GEdge-dest e)))
     (define outer2 (for/first ([d (in-list outer-succs)] #:unless (= d inner)) d))
     (define inner-succs (for/list ([e (in-pvector (cfg-succs c inner))]) (GEdge-dest e)))
     (define taken (for/first ([d (in-list inner-succs)] #:when (= d outer2)) d))
     (define not-taken (for/first ([d (in-list inner-succs)] #:unless (= d outer2)) d))
     (define pt (p inner taken)) (define po2 (p outer outer2)) (define poi (p outer inner))
     (cond
       [(not (and taken not-taken pt po2 poi)) c]
       [else
        (define new-taken (if (= pt MAXP) pt (min MAXP (+ po2 (prob* poi pt)))))
        (define probs1 (hash-set* probs (cons inner taken) new-taken (cons inner not-taken) (- MAXP new-taken)
                                  (cons outer inner) MAXP (cons outer outer2) 0))
        (define counts (GProf-counts pf))
        (define oc (intmap-ref counts outer #f))
        (define counts1 (if oc (intmap-set counts inner oc) counts))
        (cfg-set-profile c (GProf counts1 probs1))])]))
