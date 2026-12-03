#lang racket/base

;; ============================================================
;; opt: pass_phiopt (tree-ssa-phiopt.cc at the 12.5.0 / 15.2.0 release
;; tags), dumps phiopt1 (early) .. phiopt4: the driver,
;; value_replacement, match_simplify_replacement and minmax_replacement
;; ============================================================
;;
;; Driver.  The blocks in single_pred_before_succ_order (cfganal.cc); a
;; block ending in a GIMPLE_COND whose successors form a half-diamond
;; (one successor falls through into the other) or, GCC 15
;; (execute_over_cond_phis), a diamond; the middle block falls through.
;; Late instances first try value_replacement on every PHI of the merge
;; block (12.5: half-diamonds only reach here; 15: not on diamonds).
;; Then single_non_singleton_phi_for_edges picks the only PHI whose
;; arguments on the two edges differ (none if a virtual PHI differs) and
;; match_simplify_replacement, then minmax_replacement are tried.
;;
;; match_simplify_replacement: the middle block is empty or holds one
;; cheap statement feeding the PHI (12.5: last_and_only_stmt; 15:
;; empty_bb_or_one_feeding_into_p, also for the other arm of a diamond).
;; gimple_simplify_phiopt resimplifies "cond ? arg_true : arg_false" (the
;; condition as a GENERIC comparison, SSA definitions followed) with a
;; sequence; if no rule applies or the early instance rejects the result
;; (phiopt_early_allow) the sequence is discarded (gimple_seq_discard:
;; release_defs in sequence order) and the inverted condition with the
;; swapped arguments is tried.  Inner result operations are built into the
;; sequence while the result is resimplified; GCC 15 also pushes the final
;; result before checking phiopt_early_allow (so a rejected result still
;; takes a name), 12.5 only when accepted.  An accepted sequence goes
;; before the condition; the middle statement moves before it (12.5 only
;; when the result uses it or it gained another use; GCC 15 always, then
;; simple_dce_from_worklist removes it if dead) and loses its range.
;;
;; The match.pd COND_EXPR rules ported, in match.pd order (a matched
;; pattern whose conditions fail falls through to the next one):
;;   12.5: (cond @0 INTEGER_CST INTEGER_CST) a ? 1 : 0 / a ? 0 : 1;
;;     (cond (cmp (convert1? x) c1) (convert2? x) c2) -> min / max;
;;     the (cmp @0 zerop) group: A ==/!= 0 ? A : -A / 0, A >=/> 0 ? A : -A
;;     -> abs, A <=/< 0 ? A : -A -> -abs.
;;   15.2: (x <= 0 ? -x : 0) -> max; (zero_one ==/!= 0) ? y : z op y;
;;     the value-replacement rules (a == 0 ? b : b op a and friends,
;;     a != 0 ? a op b : 0); the constant rule as above; the minmax rule
;;     with minmax_from_comparison (also !=); (a > 1) ? 0 : (cast) a;
;;     A cmp B ? A : B -> min / max / A / B; the (a != b) ? (a op b) : ...
;;     group; (a CMP b) ? minmax<a, c> : minmax<b, c>; (a CMP c1) ?
;;     max<a, c2> : a; (cond @0 zero_one zero_one) -> bit_and / bit_ior;
;;     the (cmp @0 zerop) group (bitwise_equal_p).
;; Inner operations are resimplified with the port's GIMPLE rules
;; (simplify.rkt).
;;
;; minmax_replacement: smaller / larger from an order comparison (EQ / NE
;; of an extreme value turned into one, CST +- 1 alternatives, the
;; (signed) x < 0 special case); an empty middle block gives MIN / MAX of
;; the PHI arguments; a middle MIN / MAX bounded on the right side is
;; moved before the condition and combined; GCC 15 also a diamond with
;; a MIN / MAX in each arm (with the BIT_NOT form).  The result is
;; gimple_build: simplified, else a statement in the original operand
;; order.
;;
;; value_replacement: (x == y) ? x : y and the bit_and / bit_ior of
;; comparisons forms, the "maybe equal" form decided by the PHI result's
;; single use, the PHI arguments made equal when the middle block stays,
;; and (x != C) ? x op y : y with neutral / absorbing elements through up
;; to two preparation statements (moved before the condition), subject to
;; the profitability test on guessed profiles.
;;
;; factor_out_conditional_conversion (12.5: a cast on the selected PHI of
;; a half-diamond) / factor_out_conditional_operation (15: a one-operand
;; operation on every PHI, diamonds too, is_factor_profitable): the
;; operation moves after a new PHI of its operands (a constant argument
;; converted, PR71016 limits).
;;
;; Not ported (the candidate is left alone; GCC may transform it or take
;; and release names): two_value_replacement (12.5),
;; cond_removal_in_builtin_zero_pattern, spaceship_replacement,
;; hoist_adjacent_loads (-O2), jump_function_from_stmt, the remaining
;; match.pd COND_EXPR rules (the A == C1 ? A : C2 case of the minmax rule,
;; the two-valued range rule, the
;; (A - B) zerop group, abs and negate / bit_not with constants,
;; ...), VIEW_CONVERT / REALPART / IMAGPART and calls in factor_out,
;; floating-point MIN / MAX, calls as the
;; moved statement, mark_ssa_maybe_undefs propagation through PHIs (only
;; default definitions of locals count as maybe undefined).
;; ============================================================

(require racket/list
         (only-in "could-trap.rkt" assign-op-could-trap? float-type?)
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         (only-in "../../../driver/dominance/dom.rkt" dom-dominates? dom-index)
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "../print.rkt"
         "ssa-ops.rkt"
         (only-in "../gimplify.rkt" unsigned-type-for)
         (only-in "simplify.rkt" invert-tree-comparison swap-tree-comparison simplify-assign-rhs materialize-hook
                  tree-expr-nonzero?)
         (only-in "fold.rkt" type-precision* type-unsigned?*)
         (only-in "fnspec.rkt" builtin-code)
         (only-in "irange.rkt" tinfo ir-lower ir-upper ir-undefined? ir-union ir-set)
         (only-in "range-info.rkt" range-info copy-range-info range-type? reset-range-info gimple-range-global
                  set-range-info))

(provide phiopt single-pred-before-succ-order)

(define EDGE-ABNORMAL 2)
(define PROB-ALWAYS 134217728)
(define PROB-EVEN (quotient PROB-ALWAYS 2))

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
(define (ival t) (integer-cst-value t))
;; operand_equal_for_phi_arg_p
(define (same-arg? a b)
  (or (eq? a b)
      (and (ssa-name? a) (ssa-name? b) (ssa-name=? a b))
      (and (icst? a) (icst? b) (eqv? (ival a) (ival b)) (eqv? (tree-type a) (tree-type b)))))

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
;; SSA definitions and uses on the CFG
;; ------------------------------------------------------------
(define (stmt-def g) (cond [(gphi? g) (gphi-result g)] [else (stmt-ssa-lhs g)]))
(define (block-stmts* c bb)
  (define b (cfg-block c bb))
  (in-sequences (in-pvector (GBlock-phis b)) (in-pvector (GBlock-stmts b))))
;; version -> (cons bb stmt)
(define (def-table c)
  (for*/fold ([h (hasheqv)]) ([bb (in-pvector (cfg-bbs c))] [g (block-stmts* c bb)])
    (define d (stmt-def g))
    (if (ssa-name? d) (hash-set h (ssa-name-version d) (cons bb g)) h)))
(define ((def-proc tab) t)
  (and (ssa-name? t) (let ([d (hash-ref tab (ssa-name-version t) #f)]) (and d (cdr d)))))
(define (stmt-uses* g)
  (if (gphi? g)
      (for/list ([a (in-pvector (gphi-args g))] #:when (ssa-name? (cdr a))) (cdr a))
      (stmt-real-uses g)))
;; the statements using T, once per use
(define (use-stmts c t)
  (for*/list ([bb (in-pvector (cfg-bbs c))] [g (block-stmts* c bb)] [u (in-list (stmt-uses* g))] #:when (ssa-name=? u t)) g))
;; single_imm_use: the using statement or #f
(define (single-imm-use c t)
  (define us (use-stmts c t))
  (and (= 1 (length us)) (car us)))

;; ssa_name_maybe_undef_p / ssa_undefined_value_p: a default definition of
;; a local
(define (maybe-undef? t)
  (and (ssa-name? t) (ssa-default-def? t)
       (let ([var (ssa-name-var t)]) (not (and var (memq (tree-code var) '(parm_decl result_decl)))))))

;; gimple_could_trap_p of an assignment whose operands are values
(define (assign-could-trap? st g) (assign-op-could-trap? st g))
;; an assignment of values only (no memory operand: no VUSE)
(define (value-operand? t) (or (not t) (ssa-name? t) (and (Tree? t) (memq (tree-code t) '(integer_cst real_cst)) #t)))
(define (register-assign? g)
  (and (gassign? g) (ssa-name? (gassign-lhs g))
       (value-operand? (gassign-rhs1 g)) (value-operand? (gassign-rhs2 g)) (value-operand? (gassign-rhs3 g))))

;; ------------------------------------------------------------
;; type helpers
;; ------------------------------------------------------------
(define (tprec st t) (type-precision* st t))
(define (tuns? st t) (type-unsigned?* st t))
(define (tmin st t) (if (tuns? st t) 0 (- (arithmetic-shift 1 (sub1 (tprec st t))))))
(define (tmax st t) (if (tuns? st t) (sub1 (arithmetic-shift 1 (tprec st t))) (sub1 (arithmetic-shift 1 (sub1 (tprec st t))))))
(define (fits? st n t) (and (<= (tmin st t) n) (<= n (tmax st t))))
(define (types-match? st a b) (or (eqv? a b) (types-compatible-p st a b)))
(define (int-type? st t) (integral-type-p st t))
(define (overflow-undefined? st t) (and (int-type? st t) (not (tuns? st t))))
(define (integer-all-onesp st t) (and (icst? t) (= (ival t) (if (tuns? st (tree-type t)) (tmax st (tree-type t)) -1))))
;; unsigned_type_for (may create the type: the state goes to the box)
(define (utype-of stb t) (let-values ([(u st1) (unsigned-type-for (unbox stb) t)]) (set-box! stb st1) u))

;; fold_build2 (LE / GE) on two operands -> #t when known true
(define (known-le? st a b)
  (cond
    [(and (icst? a) (icst? b)) (<= (ival a) (ival b))]
    [else (same-arg? a b)]))
(define (known-ge? st a b) (known-le? st b a))

;; ------------------------------------------------------------
;; gimple_simplify_phiopt
;; ------------------------------------------------------------
;; A result expression: a value (an SSA name / constant tree) or an E
;; node.  Inner nodes become statements of the sequence; the outermost
;; one is the final result op.
(struct E (type code a b) #:transparent)

;; invert_tree_comparison (CODE, HONOR_NANS): for a float operand with
;; flag_trapping_math only EQ / NE / ORDERED / UNORDERED invert
(define (invert-cmp st code ty)
  (if (float-type? st ty)
      (case code
        [(eq_expr) 'ne_expr] [(ne_expr) 'eq_expr]
        [(ordered_expr) 'unordered_expr] [(unordered_expr) 'ordered_expr]
        [else #f])
      (invert-tree-comparison code)))

;; One attempt on COND ? TV : FV for the constant arms: (values pre final)
;; where PRE are the statements built before the final result, as (type
;; code a b) with operands that may be (list 'ref k), the K-th statement's
;; name, and FINAL is (list 'stmt type code a b) to push or (list 'pre k)
;; for the K-th statement's name, or (list 'convert type k).
;; match.pd's "a ? CST1 : CST2" (GIMPLE): with a zero FV, a ? 1 : 0,
;; a ? -1 : 0 and a ? 2^k : 0 (12.5 tests 2^k before -1); with a zero TV the
;; same on !a, the bit_xor with true that resimplifies to the inverted
;; comparison when it inverts (the first comparison is then dead) and to
;; BIT_NOT_EXPR of it otherwise
(define (const-rule st type code a b tv fv)
  (define bool (boolean-type st))
  (define major (gcc-major-version st))
  (define useless? (eqv? (type-main-variant st type) (type-main-variant st bool)))
  (define int-type? (and (integral-type-p st type) (not (boolean-type-p st type))))
  (define (pow2 t) (let ([v (ival t)]) (and (> v 0) (= v (arithmetic-shift 1 (sub1 (integer-length v)))) (sub1 (integer-length v)))))
  (define (all-ones? t) (integer-all-onesp st t))
  ;; the condition as a boolean: (values pre k) with K the index of its name
  (define (cond-bool) (values (list (list bool code a b)) 0))
  (define (not-cond)
    (define ic (invert-cmp st code (tree-type a)))
    (if ic
        (values (list (list bool code a b) (list bool ic a b)) 1)
        (values (list (list bool code a b) (list bool 'bit_not_expr '(ref 0) #f)) 1)))
  ;; (convert BOOL) then OP: lshift by SHIFT or negate
  (define (via pre k op shift)
    (define pre1 (append pre (list (list type 'nop_expr (list 'ref k) #f))))
    (define k1 (sub1 (length pre1)))
    (values pre1 (if (eq? op 'negate_expr)
                     (list 'stmt type 'negate_expr (list 'ref k1) #f)
                     (list 'stmt type 'lshift_expr (list 'ref k1) (build-int-cst st (integer-type st) shift)))))
  (define (arms zero-other? cst make-bool one-ok?)
    (define-values (pre k) (make-bool))
    (define n1 (and int-type? (pow2 cst)))
    (define m1 (and int-type? (all-ones? cst)))
    (cond
      [(integer-onep cst)
       (cond [(not one-ok?) (values #f #f)]
             [useless? (values pre (list 'pre k))]
             [else (values pre (list 'convert type k))])]
      [(and (< major 15) n1) (via pre k 'lshift_expr n1)]
      [m1 (if (= 1 (tprec st type)) (values #f #f) (via pre k 'negate_expr #f))]
      [n1 (via pre k 'lshift_expr n1)]
      [else (values #f #f)]))
  (cond
    [(not (and (icst? tv) (icst? fv))) (values #f #f)]
    ;; a ? 1 : 0 -> (convert (convert:boolean_type_node @0)): a statement of its own
    [(and (integer-zerop fv) (integer-onep tv))
     (if useless?
         (values '() (list 'stmt bool code a b))
         (values (list (list bool code a b)) (list 'convert type 0)))]
    [(integer-zerop fv) (arms #f tv cond-bool #t)]
    ;; a ? 0 : 1 -> (convert (bit_xor (convert:boolean_type_node @0) true))
    [(integer-zerop tv) (arms #t fv not-cond #t)]
    [else (values #f #f)]))

;; minmax_from_comparison (fold-const.cc; 12.5's minmax rule has the same
;; code without the != cases)
(define (minmax-from-comparison st major cmp exp0 exp1 exp2 exp3)
  (cond
    [(not (same-arg? exp0 exp2)) #f]
    [else
     (define adj
       (and (icst? exp1) (icst? exp3)
            (let* ([v1 (ival exp1)] [v3 (ival exp3)]
                   [a (and (= v1 (- v3 1))
                           (case cmp
                             [(le_expr) 'lt] [(gt_expr) 'ge]
                             [(ne_expr) (and (>= major 15) (ssa-name? exp0)
                                             (= (range-bound st exp0 #t) v1) 'max_expr)]
                             [else #f]))]
                   [b (and (= v1 (+ v3 1))
                           (case cmp
                             [(lt_expr) 'le] [(ge_expr) 'gt]
                             [(ne_expr) (and (>= major 15) (ssa-name? exp0)
                                             (= (range-bound st exp0 #f) v1) 'min_expr)]
                             [else #f]))])
              (or b a))))
     (cond
       [(or adj (same-arg? exp1 exp3))
        (case cmp
          [(lt_expr le_expr) 'min_expr]
          [(gt_expr ge_expr) 'max_expr]
          [else (and (memq adj '(min_expr max_expr)) adj)])]
       [else #f])]))
;; the global range's lower / upper bound (varying when unknown)
(define (range-bound st t lower?)
  (define r (gimple-range-global st (GS-fndecl st) t))
  (cond
    [(ir-undefined? r) (if lower? (tmin st (tree-type t)) (tmax st (tree-type t)))]
    [lower? (ir-lower r)]
    [else (ir-upper r)]))

;; zero_one_valued_p
(define (zero-one? st t)
  (define ty (tree-type t))
  (and (int-type? st ty) (or (tuns? st ty) (> (tprec st ty) 1))
       (cond
         [(icst? t) (and (memv (ival t) '(0 1)) #t)]
         [(ssa-name? t)
          (or (= 1 (tprec st ty))
              (let ([r (range-info st (GS-fndecl st) t)])
                (and r (not (ir-undefined? r)) (>= (ir-lower r) 0) (<= (ir-upper r) 1))))]
         [else #f])))

;; The match.pd rules on (cond (CODE X Y) TV FV) of TYPE with non-constant
;; arms: (values result-expression-or-#f st).  D: SSA name -> defining
;; statement.
(define (cond-rules st major D type code x y tv fv)
  (define stb (box st))
  (define r (cond-rules* st stb major D type code x y tv fv))
  (values r (unbox stb)))
(define (cond-rules* st stb major D type code x y tv fv)
  (define (def t) (let ([g (D t)]) (and g (gassign? g) g)))
  ;; (op ...) of T: (list a b) when T's definition has CODE in CODES
  (define (op-args t . codes)
    (define g (def t))
    (and g (memq (gassign-code g) codes) (list (gassign-code g) (gassign-rhs1 g) (gassign-rhs2 g))))
  (define (strip-convert t)
    (define g (def t))
    (and g (memq (gassign-code g) '(nop_expr convert_expr)) (gassign-rhs1 g)))
  (define (conv-alts t) (cons t (let ([s (strip-convert t)]) (if s (list s) '()))))
  (define (eqv-arg? a b) (same-arg? a b))
  ;; T = (CODE A B), commutative: B given A, or #f
  (define (other-of t code a)
    (define o (op-args t code))
    (and o (cond [(eqv-arg? (cadr o) a) (caddr o)] [(eqv-arg? (caddr o) a) (cadr o)] [else #f])))
  (define ity? (int-type? st type))
  (define zero-y? (integer-zerop y))
  ;; (cmp:c X Y): the operand orders with the code they match as
  ;; (genmatch commutates a comparison with the swapped code)
  (define (comm-orders cmp-pat)
    (append (if (eq? code cmp-pat) (list (cons x y)) '())
            (if (eq? code (swap-tree-comparison cmp-pat)) (list (cons y x)) '())))
  ;; the minmax rule (cond (cmp (convert1? @1) INTEGER_CST@3) (convert2? @1) INTEGER_CST@2)
  (define (minmax-const cmps)
    (and (memq code cmps) (icst? y) (icst? fv)
         (for*/or ([v1 (in-list (conv-alts x))]
                   #:when (for/or ([v2 (in-list (conv-alts tv))]) (eqv-arg? v2 v1)))
           (define from (tree-type v1))
           (define c1t (tree-type y)) (define c2t (tree-type fv))
           (define (ok-type? ct) (or (types-match? st ct from)
                                     (and (> (tprec st ct) (tprec st from))
                                          (or (tuns? st from) (eq? (tuns? st ct) (tuns? st from))))))
           (define mcode
             (and (int-type? st from) (fits? st (ival fv) from) (ok-type? c1t) (ok-type? c2t)
                  (not (eq? code 'eq_expr))
                  (minmax-from-comparison st major code v1 y v1 fv)))
           (and mcode
                (E type 'nop_expr (E from mcode v1 (build-int-cst st from (ival fv))) #f)))))
  ;; the (cmp @0 zerop) group
  (define (zerop-group)
    (and ity? zero-y?
         (cond
           [(< major 15)
            (case code
              [(eq_expr)
               (cond
                 [(and (eqv-arg? tv x) (let ([n (op-args fv 'negate_expr)]) (and n (eqv-arg? (cadr n) x)))) fv]
                 [(and (integer-zerop tv) (let ([n (op-args fv 'negate_expr)]) (and n (eqv-arg? (cadr n) x)))) fv]
                 [else #f])]
              [(ne_expr)
               (cond
                 [(and (eqv-arg? tv x) (let ([n (op-args fv 'negate_expr)]) (and n (eqv-arg? (cadr n) x)))) x]
                 [(and (eqv-arg? tv x) (integer-zerop fv)) x]
                 [else #f])]
              [(ge_expr gt_expr)
               (and (eqv-arg? tv x) (let ([n (op-args fv 'negate_expr)]) (and n (eqv-arg? (cadr n) x)))
                    (not (tuns? st type))
                    (E type 'abs_expr x #f))]
              [(le_expr lt_expr)
               (and (eqv-arg? tv x) (let ([n (op-args fv 'negate_expr)]) (and n (eqv-arg? (cadr n) x)))
                    (not (tuns? st type))
                    (let ([u (utype-of stb type)])
                      (E type 'nop_expr (E u 'negate_expr (E u 'absu_expr x #f) #f) #f)))]
              [else #f])]
           [else
            (define (neg-of t) (let ([n (op-args t 'negate_expr)]) (and n (cadr n))))
            (case code
              [(eq_expr)
               (cond
                 [(and (neg-of fv) (eqv-arg? tv (neg-of fv)) (eqv-arg? x tv)) fv]
                 [(and (integer-zerop tv) (neg-of fv) (eqv-arg? x (neg-of fv))) fv]
                 [else #f])]
              [(ne_expr)
               (cond
                 [(and (neg-of fv) (eqv-arg? (neg-of fv) tv) (eqv-arg? x tv)) tv]
                 [(and (integer-zerop fv) (eqv-arg? x tv)) tv]
                 [else #f])]
              [(ge_expr gt_expr le_expr lt_expr)
               (for/or ([a1 (in-list (conv-alts x))])
                 (define t1 (tree-type a1))
                 (define t2 (tree-type tv))
                 (and (neg-of fv) (eqv-arg? (neg-of fv) tv)
                      (not (tuns? st t1)) (<= (tprec st t1) (tprec st (tree-type x))) (eqv-arg? a1 tv)
                      (if (memq code '(ge_expr gt_expr))
                          (if (tuns? st t2) #f (E type 'abs_expr tv #f))
                          (if (or (overflow-undefined? st t2) (tuns? st t2))
                              (and (not (tuns? st t2)) (types-match? st (tree-type x) t2)
                                   (let ([u (utype-of stb t2)])
                                     (E type 'nop_expr (E u 'negate_expr (E u 'absu_expr x #f) #f) #f)))
                              (E type 'nop_expr (E t2 'negate_expr (E t2 'abs_expr tv #f) #f) #f)))))]
              [else #f])])))
  (cond
    [(not (or ity? (pointer-type-p st type))) #f]
    [(< major 15)
     (or (minmax-const '(lt_expr le_expr gt_expr ge_expr eq_expr))
         (zerop-group))]
    [else
     (or
      ;; (x <= 0 ? -x : 0) -> max (-x, 0)
      (and (eq? code 'le_expr) zero-y? (integer-zerop fv) (eqv? (tree-type fv) (tree-type y))
           (let ([n (op-args tv 'negate_expr)]) (and n (eqv-arg? (cadr n) x)))
           (overflow-undefined? st type)
           (E type 'max_expr tv y))
      ;; (zero_one ==/!= 0) ? y : z <op> y -> ((type) zero_one * z) <op> y
      (and zero-y? ity? (> (tprec st type) 1) (int-type? st (tree-type x)) (zero-one? st x)
           (case code
             [(eq_expr)
              (for/or ([op (in-list '(bit_xor_expr bit_ior_expr plus_expr))])
                (define z (other-of fv op tv))
                (and z (E type op (E type 'mult_expr (E type 'nop_expr x #f) z) tv)))]
             [(ne_expr)
              (for/or ([op (in-list '(bit_xor_expr bit_ior_expr plus_expr))])
                (define z (other-of tv op fv))
                (and z (E type op (E type 'mult_expr (E type 'nop_expr x #f) z) fv)))]
             [else #f]))
      ;; ?: value replacement
      (and (eq? code 'eq_expr)
           (or (and zero-y? (for/or ([op (in-list '(plus_expr bit_ior_expr bit_xor_expr))]) (and (eqv-arg? (other-of fv op tv) x) fv)))
               (and zero-y? (for/or ([op (in-list '(lrotate_expr rrotate_expr lshift_expr rshift_expr minus_expr pointer_plus_expr))])
                              (let ([o (op-args fv op)]) (and o (eqv-arg? (cadr o) tv) (eqv-arg? (caddr o) x) fv))))
               (and (integer-onep y) (for/or ([op (in-list '(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr))])
                                       (let ([o (op-args fv op)]) (and o (eqv-arg? (cadr o) tv) (eqv-arg? (caddr o) x) fv))))
               (and (integer-onep y) (eqv-arg? (other-of fv 'mult_expr tv) x) fv)
               (and (integer-all-onesp st y) (eqv-arg? (other-of fv 'bit_and_expr tv) x) fv)))
      (and (eq? code 'ne_expr) zero-y? (integer-zerop fv)
           (or (for/or ([op (in-list '(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr))])
                 (let ([o (op-args tv op)]) (and o (eqv-arg? x (cadr o)) (tree-expr-nonzero? st (caddr o)) tv)))
               (for/or ([op (in-list '(mult_expr bit_and_expr))])
                 (let ([o (op-args tv op)])
                   (and o (or (eqv-arg? x (caddr o)) (eqv-arg? x (cadr o))) tv)))))
      ;; (a > 1) ? 0 : (cast) a -> (cast) (a == 1)
      (and (eq? code 'gt_expr) (integer-onep y) (integer-zerop tv) (tuns? st (tree-type x))
           (for/or ([a (in-list (conv-alts fv))]) (eqv-arg? a x))
           (E type 'nop_expr (E (boolean-type st) 'eq_expr x y) #f))
      (minmax-const '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr))
      ;; A cmp B ? A : B -> min / max / A / B
      (for*/or ([cmp-pat (in-list '(eq_expr ne_expr le_expr lt_expr ge_expr gt_expr))]
                [o (in-list (comm-orders cmp-pat))])
        (define a (car o)) (define b (cdr o))
        (and (for/or ([t (in-list (conv-alts tv))]) (eqv-arg? t a))
             (for/or ([t (in-list (conv-alts fv))]) (eqv-arg? t b))
             (or (and ity? (<= (tprec st (tree-type a)) (tprec st type)) (<= (tprec st (tree-type b)) (tprec st type)))
                 (and (types-match? st type (tree-type a)) (types-match? st type (tree-type b))))
             (case cmp-pat
               [(eq_expr) (E type 'nop_expr b #f)]
               [(ne_expr) (E type 'nop_expr a #f)]
               [(le_expr lt_expr) (E type 'nop_expr (E (tree-type a) 'min_expr a b) #f)]
               [else (E type 'nop_expr (E (tree-type a) 'max_expr a b) #f)])))
      ;; (a != b) ? (a op b) : ...
      (for/or ([o (in-list (comm-orders 'ne_expr))])
        (define a (car o)) (define b (cdr o))
        (define (op= t op) (let ([g (op-args t op)]) (and g (eqv-arg? (cadr g) a) (eqv-arg? (caddr g) b))))
        (define (op=c t op) (let ([g (op-args t op)]) (and g (or (and (eqv-arg? (cadr g) a) (eqv-arg? (caddr g) b))
                                                                 (and (eqv-arg? (cadr g) b) (eqv-arg? (caddr g) a))))))
        (cond
          [(and (op= tv 'minus_expr) (integer-zerop fv)) tv]
          [(and (op= tv 'bit_xor_expr) (integer-zerop fv)) tv]
          [(and (for/or ([op (in-list '(bit_and_expr bit_ior_expr min_expr max_expr))]) (op=c tv op)) (eqv-arg? fv a)) tv]
          [(and ity? (for/or ([op (in-list '(mult_expr plus_expr))])
                       (and (op= tv op) (let ([g (op-args fv op)]) (and g (eqv-arg? (cadr g) a) (eqv-arg? (caddr g) a))))))
           tv]
          [(and (op=c tv 'plus_expr)
                (let ([g (op-args fv 'mult_expr)]) (and g (eqv-arg? (cadr g) a) (icst? (caddr g)) (= 2 (ival (caddr g))))))
           tv]
          [else #f]))
      ;; (a CMP b) ? minmax<a, c> : minmax<b, c> -> minmax<min/max<a, b>, c>
      (for*/or ([mm (in-list '(min_expr max_expr))]
                [cmp-pat (in-list '(lt_expr le_expr gt_expr ge_expr ne_expr))]
                [o (in-list (comm-orders cmp-pat))])
        (define a1 (car o)) (define a3 (cdr o))
        (define c4 (let ([g (op-args tv mm)]) (and g (cond [(eqv-arg? (cadr g) a1) (caddr g)] [(eqv-arg? (caddr g) a1) (cadr g)] [else #f]))))
        (define a2 (and c4 (let ([g (op-args fv mm)]) (and g (cond [(eqv-arg? (caddr g) c4) (cadr g)] [(eqv-arg? (cadr g) c4) (caddr g)] [else #f])))))
        (define mc (and a2 (minmax-from-comparison st major cmp-pat a1 a2 a1 a3)))
        (and (memq mc '(min_expr max_expr)) (E type mm (E (tree-type a1) mc a1 a2) c4)))
      ;; (a CMP c1) ? max<a, c2> : a
      (for*/or ([pr (in-list '((gt_expr . min_expr) (ge_expr . min_expr) (lt_expr . max_expr) (le_expr . max_expr)))]
                [o (in-list (comm-orders (car pr)))])
        (define cmp-pat (car pr)) (define mm (cdr pr))
        (define a0 (car o)) (define a1 (cdr o))
        (define a3 (let ([g (op-args tv mm)]) (and g (cond [(eqv-arg? (cadr g) a0) (caddr g)] [(eqv-arg? (caddr g) a0) (cadr g)] [else #f]))))
        (define mc (and a3 (minmax-from-comparison st major cmp-pat a0 a1 a0 fv)))
        (cond
          [(and mc (memq cmp-pat '(lt_expr le_expr)) (eq? mc 'min_expr) (known-le? st a3 fv)) (E type 'min_expr tv fv)]
          [(and mc (memq cmp-pat '(gt_expr ge_expr)) (eq? mc 'max_expr) (known-ge? st a3 fv)) (E type 'max_expr tv fv)]
          [else #f]))
      ;; (cond @0 zero_one_valued_p@1 zero_one_valued_p@2) -> bit_and /
      ;; bit_ior of the (converted) condition
      (and ity? (zero-one? st tv) (zero-one? st fv)
           (let ([c0 (E type 'nop_expr (E (boolean-type st) code x y) #f)])
             (cond
               [(integer-zerop fv) (E type 'bit_and_expr c0 tv)]
               [(integer-zerop tv) (E type 'bit_and_expr (E type 'bit_xor_expr c0 (build-int-cst st type 1)) fv)]
               [(integer-onep tv) (E type 'bit_ior_expr c0 fv)]
               [(integer-onep fv) (E type 'bit_ior_expr (E type 'bit_xor_expr c0 fv) tv)]
               [else #f])))
      (zerop-group))]))

;; phiopt_early_allow on the final op FIN (a value or (list type code a b))
;; and the sequence SEQ built so far
(define (early-allow? major seq fin)
  (define allowed '(min_expr max_expr abs_expr absu_expr negate_expr))
  (define fin-code (if (pair? fin) (cadr fin) 'value))
  (cond
    [(null? seq) (or (eq? fin-code 'value) (and (memq fin-code allowed) #t))]
    [(and (>= major 15) (memq fin-code '(min_expr max_expr)))
     (and (= 1 (length seq)) (memq (gassign-code (car seq)) '(min_expr max_expr)) #t)]
    [(not (and (eq? fin-code 'value) (ssa-name? fin))) #f]
    [(not (= 1 (length seq))) #f]
    [(not (ssa-name=? (gassign-lhs (car seq)) fin)) #f]
    [else (and (memq (gassign-code (car seq)) allowed) #t)]))

;; Build NODE: (values result stmts st), result #f when rejected (the
;; sequence's names released)
(define (realize st0 major early? D loc node)
  (define st st0)
  (define seq '())                        ; newest first
  (define (push! type code a b)
    (define-values (n st1) (make-ssa-name st type))
    (set! st st1)
    (set! seq (cons (gassign loc (hasheq) n code a b #f) seq))
    n)
  ;; the new statements' definitions are followed too
  (define (D* t)
    (or (and (ssa-name? t) (for/first ([g (in-list seq)] #:when (ssa-name=? (gassign-lhs g) t)) g))
        (D t)))
  ;; a (convert X) whose conversion is useless is X itself, not built
  ;; (genmatch's expr::gen_transform for CONVERT_EXPR)
  (define (simp type code a b)
    (cond
      [(and (eq? code 'nop_expr) (useless-type-conversion-p st type (tree-type a))) (list (tree-code a) a #f #f)]
      [else
       (parameterize ([materialize-hook (lambda (code type x [y #f]) (push! type code x y))])
         (or (simplify-assign-rhs st D* values type code a b #f) (list code a b #f)))]))
  (define (single? r) (eq? (gimple-rhs-class st (car r)) 'single))
  (define (inner n)
    (cond
      [(E? n)
       (define a (inner (E-a n))) (define b (and (E-b n) (inner (E-b n))))
       (define r (simp (E-type n) (E-code n) a b))
       (if (single? r) (cadr r) (push! (E-type n) (car r) (cadr r) (caddr r)))]
      [else n]))
  (define fin
    (cond
      [(E? node)
       (define a (inner (E-a node))) (define b (and (E-b node) (inner (E-b node))))
       (define r (simp (E-type node) (E-code node) a b))
       (if (single? r) (cadr r) (list (E-type node) (car r) (cadr r) (caddr r)))]
      [else node]))
  (define allowed (or (not early?) (early-allow? major (reverse seq) fin)))
  (define push? (or allowed (>= major 15)))
  (define result (cond [(not (pair? fin)) fin] [push? (push! (car fin) (cadr fin) (caddr fin) (cadddr fin))] [else #f]))
  (cond
    [allowed (values result (reverse seq) st)]
    [else (values #f '() (for/fold ([st st]) ([g (in-list (reverse seq))]) (ssa-queue-release st (ssa-name-version (gassign-lhs g)))))]))

;; -> (values result-name stmts st) or (values #f '() st)
(define (gimple-simplify-phiopt st major early? D type cond-g tv fv)
  (define loc (stmt-loc cond-g))
  (define (attempt st code tv fv)
    (cond
      [(and (icst? tv) (icst? fv)) (attempt-const st code tv fv)]
      [else
       (define-values (node st1) (cond-rules st major D type code (gcond-lhs cond-g) (gcond-rhs cond-g) tv fv))
       (if node (realize st1 major early? D loc node) (values #f '() st1))]))
  (define (attempt-const st code tv fv)
    (define-values (pre final) (const-rule st type code (gcond-lhs cond-g) (gcond-rhs cond-g) tv fv))
    (cond
      [(not final) (values #f '() st)]
      [else
       ;; the statements built before the final result
       (define-values (names stmts st1)
         (for/fold ([names '()] [stmts '()] [st st] #:result (values (reverse names) (reverse stmts) st))
                   ([p (in-list pre)])
           (define (res x) (if (and (pair? x) (eq? (car x) 'ref)) (list-ref (reverse names) (cadr x)) x))
           (define-values (n st*) (make-ssa-name st (car p)))
           (values (cons n names) (cons (gassign loc (hasheq) n (cadr p) (res (caddr p)) (res (cadddr p)) #f) stmts) st*)))
       ;; none of these results is allowed early
       (define allowed (not early?))
       ;; maybe_push_res_to_seq: GCC 15 before the check, 12.5 when allowed
       (define push? (or allowed (>= major 15)))
       (define-values (result stmts2 st2)
         (cond
           [(not push?) (values #f stmts st1)]
           [(eq? (car final) 'pre) (values (list-ref names (cadr final)) stmts st1)]
           [(eq? (car final) 'convert)
            (define-values (n st*) (make-ssa-name st1 (cadr final)))
            (values n (append stmts (list (gassign loc (hasheq) n 'nop_expr (list-ref names (caddr final)) #f #f))) st*)]
           [else
            (define-values (n st*) (make-ssa-name st1 (cadr final)))
            (define (res x) (if (and (pair? x) (eq? (car x) 'ref)) (list-ref names (cadr x)) x))
            (values n (append stmts (list (gassign loc (hasheq) n (caddr final) (res (cadddr final)) (res (list-ref final 4)) #f))) st*)]))
       (cond
         [allowed (values result stmts2 st2)]
         [else
          ;; gimple_seq_discard: release_defs in sequence order
          (values #f '() (for/fold ([st st2]) ([g (in-list stmts2)]) (ssa-queue-release st (ssa-name-version (gassign-lhs g)))))])]))
  (define-values (r1 s1 st1) (attempt st (gcond-code cond-g) tv fv))
  (cond
    [r1 (values r1 s1 st1)]
    ;; the inverted comparison with the arms swapped (invert_tree_comparison
    ;; with HONOR_NANS of the condition's operand)
    [(invert-cmp st (gcond-code cond-g) (tree-type (gcond-lhs cond-g)))
     => (lambda (ic) (attempt st1 ic fv tv))]
    [else (values #f '() st1)]))

;; gimple_build of (CODE A B) in TYPE: (values value-or-name stmts st); a
;; statement keeps the original operand order unless a rule rewrote it
(define (gimple-build st D loc type code a b)
  (define new '())
  (define stv st)
  (define (push! type code x y)
    (define-values (n st1) (make-ssa-name stv type))
    (set! stv st1)
    (set! new (cons (gassign loc (hasheq) n code x y #f) new))
    n)
  (define r (parameterize ([materialize-hook (lambda (code type x [y #f]) (push! type code x y))])
              (simplify-assign-rhs st D values type code a b #f)))
  (cond
    [(and r (eq? (gimple-rhs-class st (car r)) 'single)) (values (cadr r) (reverse new) stv)]
    [(and r (not (and (eq? (car r) code) (same-arg? (cadr r) b) (same-arg? (caddr r) a))))
     (define n (push! type (car r) (cadr r) (caddr r)))
     (values n (reverse new) stv)]
    [else (define n (push! type code a b)) (values n (reverse new) stv)]))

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
               (define-values (c* st* ok?) (phiopt-candidate st c major early? bb bb1 (and diamond? bb2) merge src0 src1))
               (when ok? (set! changed #t))
               (values c* st*)])])])))
  (if changed
      (cleanup-tree-cfg st cfg print-cond-rhs)
      (values cfg st)))

;; the per-candidate work of tree_ssa_phiopt_worker (12.5) / the lambda of
;; pass_phiopt::execute (15) -> (values c st changed?)
(define (phiopt-candidate st c0 major early? cond-bb mid alt merge src0 src1)
  (define diamond? (and alt #t))
  (cond
    ;; GCC 15 returns when the merge block has no PHIs
    [(and (>= major 15) (pvector-empty? (GBlock-phis (cfg-block c0 merge)))) (values c0 st #f)]
    [else
     ;; GCC 15: factor_out_conditional_operation on every PHI, from the
     ;; first one again after a change
     (define-values (cf stf)
       (cond
         [(and (>= major 15) (single-pred-p c0 mid) (= 2 (pvector-length (cfg-preds c0 merge))))
          (let loop ([i 0] [c c0] [st st])
            (define phis (GBlock-phis (cfg-block c merge)))
            (cond
              [(>= i (pvector-length phis)) (values c st)]
              [else
               (define-values (c1 st1 nph) (factor-out st c major cond-bb mid alt merge src0 src1 (pvector-ref phis i)))
               (if nph (loop 0 c1 st1) (loop (add1 i) c st1))]))]
         [else (values c0 st)]))
     ;; value_replacement on every PHI (late)
     (define-values (c st1 done?)
       (cond
         [(or early? diamond?) (values cf stf #f)]
         [else
          (let loop ([i 0] [c cf] [st stf])
            (define phis (GBlock-phis (cfg-block c merge)))
            (cond
              [(>= i (pvector-length phis)) (values c st #f)]
              [else
               (define ph (pvector-ref phis i))
               (define-values (r c1 st1) (value-replacement st c major cond-bb mid merge src0 src1 ph))
               (if (= r 2) (values c1 st1 #t) (loop (add1 i) c1 st1))]))]))
     (cond
       [done? (values c st1 #t)]
       [else
        (define ph0 (and (not (pvector-empty? (GBlock-phis (cfg-block c merge))))
                         (single-non-singleton-phi c merge src0 src1)))
        ;; GCC 12: factor_out_conditional_conversion on that PHI
        (define-values (cx stx ph)
          (cond
            [(and ph0 (< major 15) (single-pred-p c mid))
             (define-values (c1 s1 nph) (factor-out st1 c major cond-bb mid alt merge src0 src1 ph0))
             (if nph (values c1 s1 nph) (values c st1 ph0))]
            [else (values c st1 ph0)]))
        (cond
          [(not ph) (values cx stx (not (eq? cx c)))]
          [else
           (define-values (c2 st2 ok?) (match-simplify-replacement stx cx major early? cond-bb mid alt merge src0 src1 ph))
           (cond
             [ok? (values c2 st2 #t)]
             [else (minmax-replacement st2 c2 major cond-bb mid alt merge src0 src1 ph)])])])]))

;; ------------------------------------------------------------
;; factor_out_conditional_conversion (12.5) / factor_out_conditional_operation
;; (15) -> (values c st new-phi-or-#f)
;; ------------------------------------------------------------
(define CAST-CODES '(nop_expr convert_expr fix_trunc_expr))
;; the one operand of a unary operation (15: gimple_extract_op with one
;; operand; VIEW_CONVERT / REALPART / IMAGPART not ported) -> (cons code op).
;; 15: a call to a built-in function with one argument is the operation
;; (call "BUILT_IN_...") (gimple_call_combined_fn; internal functions not
;; ported)
(define (unary-op st g major)
  (cond
    [(and g (>= major 15) (gcall? g) (gcall-lhs g) (ssa-name? (gcall-lhs g)) (not (gcall-internal? g))
          (= 1 (pvector-length (gcall-args g))))
     (define b (builtin-code (call-fndecl g)))
     (and b (cons (list 'call b) (pvector-ref (gcall-args g) 0)))]
    [else
     (and g (gassign? g) (ssa-name? (gassign-lhs g))
          (let ([code (gassign-code g)] [cls (gimple-rhs-class st (gassign-code g))])
            (cond
              [(< major 15) (and (memq code CAST-CODES) (cons code (gassign-rhs1 g)))]
              [(eq? cls 'unary) (cons code (gassign-rhs1 g))]
              [(and (eq? cls 'single) (ssa-name? (gassign-rhs1 g))) (cons 'ssa_name (gassign-rhs1 g))]
              [else #f])))]))

(define (factor-out st c major cond-bb mid alt merge src0* src1* ph)
  (define (no) (values c st #f))
  (define tab (def-table c))
  (define (def-site t) (and (ssa-name? t) (hash-ref tab (ssa-name-version t) #f)))
  ;; the definition is conditional: in an arm (it does not dominate the merge block)
  (define (conditional? bb) (or (eqv? bb mid) (and alt (eqv? bb alt))))
  (define (uses t) (length (use-stmts c t)))
  (define cond-g (bb-last-stmt c cond-bb))
  (define a0* (phi-arg ph src0*)) (define a1* (phi-arg ph src1*))
  (define swap? (not (ssa-name? a0*)))
  (define-values (arg0 arg1 src0 src1) (if swap? (values a1* a0* src1* src0*) (values a0* a1* src0* src1*)))
  (define d0 (def-site arg0))
  (define op0 (and d0 (unary-op st (cdr d0) major)))
  (cond
    [(not (= 2 (pvector-length (gphi-args ph)))) (no)]
    [(and (>= major 15) (or (ssa-virtual? (gphi-result ph)) (same-arg? a0* a1*))) (no)]
    [(not (and (ssa-name? arg0) (or (ssa-name? arg1) (icst? arg1)))) (no)]
    [(not op0) (no)]
    [(and (>= major 15) (not (= 1 (uses arg0)))) (no)]
    [(and (>= major 15) (not (factor-profitable? st c merge (car d0) (cdr d0) (cdr op0) conditional?))) (no)]
    [else
     (define code (car op0))
     (define new0 (cdr op0))
     (define d1 (and (ssa-name? arg1) (def-site arg1)))
     (define new1
       (cond
         [(ssa-name? arg1)
          (define op1 (and d1 (unary-op st (cdr d1) major)))
          (cond
            [(not (and op1 (equal? (car op1) code))) #f]
            [(< major 15)
             ;; one of the definitions is conditional
             (and (or (conditional? (car d0)) (conditional? (car d1))) (cdr op1))]
            [(not (= 1 (uses arg1))) #f]
            [(not (factor-profitable? st c merge (car d1) (cdr d1) (cdr op1) conditional?)) #f]
            [else (cdr op1)])]
         [else (factor-constant st c major cond-g merge src0 src1 d0 code new0 arg1 conditional?)]))
     (cond
       [(not new1) (no)]
       [(and (< major 15) (or (not (= 1 (uses arg0))) (and d1 (not (= 1 (uses arg1)))))) (no)]
       [(not (types-match? st (tree-type new0) (tree-type new1))) (no)]
       ;; maybe_push_res_to_seq emits no call to a non-const function: the
       ;; new PHI result made for it is released again (the transformation
       ;; of a const built-in call is not ported)
       [(pair? code)
        (define-values (temp st1) (make-ssa-name st (tree-type new0)))
        (values c (ssa-queue-release st1 (ssa-name-version temp)) #f)]
       [else
        (define result (gphi-result ph))
        (define-values (temp st1) (make-ssa-name st (tree-type new0)))
        ;; the operation on the new PHI's result, at the start of the merge block
        (define g (if (eq? code 'ssa_name)
                      (gassign (gphi-loc ph) (hasheq) result 'ssa_name temp #f #f)
                      (gassign (gphi-loc ph) (hasheq) result code temp #f #f)))
        ;; the old definitions go (release_defs: ARG0's, then ARG1's)
        (define st2 (let* ([s (ssa-queue-release st1 (ssa-name-version arg0))])
                      (if d1 (ssa-queue-release s (ssa-name-version arg1)) s)))
        (define (drop-stmt c site)
          (define b (cfg-block c (car site)))
          (set-block c (block-set-stmts b (for/pvector ([x (in-pvector (GBlock-stmts b))] #:unless (eq? x (cdr site))) x))))
        (define c1 (let ([c (drop-stmt c d0)]) (if d1 (drop-stmt c d1) c)))
        ;; stamps: 12.5 links the PHI arguments (e0 then e1) before the
        ;; statement, 15 the statement first
        (define n0 (cfg-next-stamp c1))
        (define-values (s-e0 s-e1 s-g) (if (< major 15) (values n0 (+ n0 1) (+ n0 2)) (values (+ n0 1) (+ n0 2) n0)))
        (define mb (cfg-block c1 merge))
        (define args (for/pvector ([a (in-pvector (gphi-args ph))])
                       (cons (car a) (if (= (car a) src0) new0 new1))))
        (define stamps (for/pvector ([a (in-pvector (gphi-args ph))]) (if (= (car a) src0) s-e0 s-e1)))
        (define nph (stmt-set-flag (gphi (gphi-loc ph) (hasheq) (gphi-var ph) temp args) 'arg-stamps stamps))
        (define phis* (pvector-cons-right (for/pvector ([p (in-pvector (GBlock-phis mb))] #:unless (eq? p ph)) p) nph))
        (define body (pvector->list (GBlock-stmts mb)))
        (define-values (labels rest) (splitf-at body glabel?))
        (define body* (for/pvector ([x (in-list (append labels (list (stmt-set-flag g 'stamp s-g)) rest))]) x))
        (values (set-block c1 (block-set-stmts (block-set-phis mb phis*) body*)) st2 nph)])]))

;; the INTEGER_CST argument case -> the constant in the new type or #f
(define (factor-constant st c major cond-g merge src0 src1 d0 code new0 arg1 conditional?)
  (define t0 (tree-type new0))
  (define b0 (car d0)) (define g0 (cdr d0))
  (define cast? (memq code CAST-CODES))
  (define fit? (and (int-type? st t0) (fits? st (ival arg1) t0)))
  ;; PR71016: the conversion only moves when its operand is in the
  ;; condition or it is alone in its block (after a MIN / MAX feeding it)
  (define (pr71016-ok?)
    (define ss (pvector->list (GBlock-stmts (cfg-block c b0))))
    (define-values (before after) (let ([i (index-of ss g0 eq?)]) (values (reverse (take ss i)) (drop ss (add1 i)))))
    (cond
      [(or (same-arg? new0 (gcond-lhs cond-g)) (same-arg? new0 (gcond-rhs cond-g)) (not (eqv? b0 src0))) #t]
      [else
       (define prev (if (>= major 15) (dropf before glabel?) before))
       (and (or (null? prev)
                (let ([p (car prev)])
                  (and (gassign? p)
                       (or (memq (gassign-code p) '(min_expr max_expr))
                           (and (>= major 15) (let ([lt (tree-type (gassign-lhs p))])
                                                (and (int-type? st lt) (tuns? st lt) (= 1 (tprec st lt))))))
                       (same-arg? (gassign-lhs p) (gassign-rhs1 g0))
                       (null? (cdr prev)))))
            (or (>= major 15) (null? after)))]))
  (define (convert v) (build-int-cst st t0 (if (tuns? st t0) (bitwise-and v (sub1 (arithmetic-shift 1 (tprec st t0))))
                                                (let* ([p (tprec st t0)] [m (bitwise-and v (sub1 (arithmetic-shift 1 p)))])
                                                  (if (>= m (arithmetic-shift 1 (sub1 p))) (- m (arithmetic-shift 1 p)) m)))))
  (cond
    [(< major 15)
     (and (conditional? b0) fit? (pr71016-ok?) (convert (ival arg1)))]
    [else
     (define same-prec? (= (tprec st t0) (tprec st (tree-type arg1))))
     (and (single-non-singleton-phi c merge src0 src1)
          cast?
          (conditional? b0)
          (int-type? st t0)
          (or fit? (and same-prec? (or (not (boolean-type-p st t0)) (= 1 (tprec st t0)))))
          (or same-prec? (pr71016-ok?))
          (convert (ival arg1)))]))

;; is_factor_profitable (15)
(define (factor-profitable? st c merge bb g arg conditional?)
  (cond
    [(not (conditional? bb)) #f]
    [(icst? arg) #t]
    [(not (ssa-name? arg)) #f]
    [else
     (define ss (pvector->list (GBlock-stmts (cfg-block c bb))))
     (define after (drop ss (add1 (index-of ss g eq?))))
     (cond
       [(null? after) #t]
       [(let ([dom (cfg-dom c)])
          (for*/or ([b (in-pvector (cfg-bbs c))] [x (block-stmts* c b)] #:when (memf (lambda (u) (ssa-name=? u arg)) (stmt-uses* x)))
            (dom-dominates? dom (dom-index dom merge) (dom-index dom b))))
        #t]
       ;; param_phiopt_factor_max_stmts_live (5)
       [else
        (let loop ([xs after] [n 5])
          (cond
            [(null? xs) #t]
            [(not (gassign? (car xs))) #f]
            [(= (sub1 n) 0) #f]
            [else (loop (cdr xs) (sub1 n))]))])]))

;; empty_block_p (no PHIs, nothing but labels)
;; empty_block_p (gimple_empty_block_p, 12.5 and 15.2): no PHIs, and after
;; the labels only GIMPLE_NOP / GIMPLE_PREDICT statements
(define (middle-ok? c bb)
  (define b (cfg-block c bb))
  (and (pvector-empty? (GBlock-phis b))
       (for/and ([g (in-pvector (GBlock-stmts b))]) (or (glabel? g) (gpredict? g) (gnop? g)))))
(define (non-label-stmts c bb)
  (for/list ([g (in-pvector (GBlock-stmts (cfg-block c bb)))] #:unless (glabel? g)) g))

;; the cheap statement of a middle block feeding PH: (values ok? stmt)
(define (feeding-stmt st c major bb ph)
  (define b (cfg-block c bb))
  (define ss (non-label-stmts c bb))
  (cond
    [(middle-ok? c bb) (values #t #f)]
    [(not (single-pred-p c bb)) (values #f #f)]
    [(not (pvector-empty? (GBlock-phis b))) (values #f #f)]
    [(not (= 1 (length ss))) (values #f #f)]
    [else
     (define g (car ss))
     (define ok
       (and (register-assign? g)
            (not (assign-could-trap? st g))
            (not (stmt-has-side-effects? st g))
            (not (for/or ([u (in-list (stmt-real-uses g))]) (maybe-undef? u)))
            (eq? (single-imm-use c (gassign-lhs g)) ph)))
     (values (and ok #t) (and ok g))]))

(define (match-simplify-replacement st c major early? cond-bb mid alt merge src0 src1 ph)
  (define arg0 (phi-arg ph src0)) (define arg1 (phi-arg ph src1))
  (define cond-g (bb-last-stmt c cond-bb))
  (define-values (ok-mid move) (feeding-stmt st c major mid ph))
  (define-values (ok-alt move-alt) (if (and alt (not (= alt mid))) (feeding-stmt st c major alt ph) (values #t #f)))
  (cond
    [(same-arg? arg0 arg1) (values c st #f)]
    [(not ok-mid) (values c st #f)]
    [(not ok-alt) (values c st #f)]
    [(and (>= major 15) (or (maybe-undef? arg0) (maybe-undef? arg1))) (values c st #f)]
    [else
     ;; arg_true / arg_false: the true edge leaves COND-BB to MID (then the
     ;; middle block's edge) or straight to the merge block
     (define-values (te fe) (extract-true-false-edges c cond-bb))
     (define true-src (if (= (GEdge-dest te) mid) mid cond-bb))
     (define-values (tv fv) (if (= true-src src0) (values arg0 arg1) (values arg1 arg0)))
     (define type (tree-type (gphi-result ph)))
     (define fndecl (GS-fndecl st))
     ;; GCC 15: the moved statements' ranges are hidden while simplifying
     (define (hide st g) (if (and g (>= major 15)) (reset-range-info st fndecl (gassign-lhs g)) st))
     (define st-h (hide (hide st move) move-alt))
     (define D (def-proc (def-table c)))
     (define-values (result stmts st1*) (gimple-simplify-phiopt st-h major early? D type cond-g tv fv))
     ;; restore the hidden flow-sensitive information (range, pointer
     ;; non-null)
     (define st1 (for/fold ([s st1*]) ([g (list move move-alt)] #:when (and g (>= major 15)))
                   (restore-flow-info st s fndecl (gassign-lhs g))))
     (cond
       [(not result) (values c st1 #f)]
       [else
        ;; the moved statements: 12.5 when the result is it or it gained a
        ;; use in the sequence, GCC 15 always
        (define (moves? g)
          (and g (or (>= major 15)
                     (and (ssa-name? result) (ssa-name=? result (gassign-lhs g)))
                     (for/or ([s (in-list stmts)]) (for/or ([u (in-list (stmt-real-uses s))]) (ssa-name=? u (gassign-lhs g)))))))
        (define moved (filter moves? (list move move-alt)))
        (define c-out (for/fold ([c c]) ([g (in-list moved)])
                        (define bb (if (eq? g move) mid alt))
                        (define b (cfg-block c bb))
                        (set-block c (block-set-stmts b (for/pvector ([x (in-pvector (GBlock-stmts b))] #:unless (eq? x g)) x)))))
        (define st-r (for/fold ([s st1]) ([g (in-list moved)]) (reset-range-info s fndecl (gassign-lhs g))))
        ;; the sequence before the condition (stamped in order), the moved
        ;; statements before the sequence (stamped after it)
        (define n0 (cfg-next-stamp c-out))
        (define stamped (for/list ([g (in-list stmts)] [i (in-naturals)]) (stmt-set-flag g 'stamp (+ n0 i))))
        (define moved* (for/list ([g (in-list moved)] [i (in-naturals)]) (stmt-set-flag g 'stamp (+ n0 (length stmts) i))))
        (define b (cfg-block c-out cond-bb))
        (define body* (let ([l (pvector->list (GBlock-stmts b))])
                        (for/pvector ([g (in-list (append (drop-right l 1) moved* stamped (list (last l))))]) g)))
        (define c1 (set-block c-out (block-set-stmts b body*)))
        (define-values (c2 st2) (replace-phi-edge-with-variable st-r c1 major cond-bb merge src1 ph result))
        ;; GCC 15: simple_dce_from_worklist over the condition's operands,
        ;; the new names and the moved statements
        (define-values (c3 st3)
          (if (>= major 15)
              (simple-dce st2 c2 (append (for/list ([t (list (gcond-lhs cond-g) (gcond-rhs cond-g))]
                                                    #:when (and (ssa-name? t) (not (ssa-default-def? t))))
                                           t)
                                         (map gassign-lhs stmts)
                                         (map gassign-lhs moved)))
              (values c2 st2)))
        (values c3 st3 #t)])]))

;; NAME's entries of the range / pointer non-null tables as in ST-ORIG
(define (restore-flow-info st-orig st fndecl name)
  (define v (ssa-name-version name))
  (for/fold ([st st]) ([key (in-list '(range-info frange-info ptr-nonnull))])
    (define orig (decl-flag st-orig fndecl key (hasheqv)))
    (define cur (decl-flag st fndecl key (hasheqv)))
    (if (hash-has-key? orig v) (set-decl-flag st fndecl key (hash-set cur v (hash-ref orig v))) st)))

;; replace_phi_edge_with_variable.  An SSA name result defined in COND-BB
;; of a merge block with two predecessors takes the PHI result's global
;; range when it has none (duplicate_ssa_name_range_info, both versions),
;; silently
(define (replace-phi-edge-with-variable st00 c0 major cond-bb merge src ph new)
  (define fndecl (GS-fndecl st00))
  (define res (gphi-result ph))
  (define def-bb (and (ssa-name? new) (let ([d (hash-ref (def-table c0) (ssa-name-version new) #f)]) (and d (car d)))))
  (define st
    (if (and (ssa-name? new) (= 2 (pvector-length (cfg-preds c0 merge)))
             (range-type? st00 (tree-type res))
             (not (range-info st00 fndecl new)) (range-info st00 fndecl res)
             (eqv? def-bb cond-bb))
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
             (middle-ok? c keep) (middle-ok? c drop))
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
        ;; the arms in COND-BB's successor order (taken before the redirect)
        (values (remove-cond (delete-basic-block (delete-basic-block c3 (car dests)) (cadr dests))) st1)]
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

;; ------------------------------------------------------------
;; minmax_replacement
;; ------------------------------------------------------------
;; the true / false edges of COND-BB forwarded over MID: the source block
;; of the edge into the merge block for each
(define (forwarded-true-false-srcs c cond-bb mid)
  (define-values (te fe) (extract-true-false-edges c cond-bb))
  (values (if (= (GEdge-dest te) mid) mid cond-bb)
          (if (= (GEdge-dest fe) mid) mid cond-bb)))

(define (minmax-replacement st c major cond-bb mid alt merge src0 src1 ph)
  (define arg0 (phi-arg ph src0)) (define arg1 (phi-arg ph src1))
  (define type (tree-type (gphi-result ph)))
  (define cond-g (bb-last-stmt c cond-bb))
  (define threeway? (and alt #t))
  (define D (def-proc (def-table c)))
  (define (def t) (let ([g (D t)]) (and g (gassign? g) g)))
  (define (fail) (values c st #f))
  (cond
    ;; HONOR_NANS / HONOR_SIGNED_ZEROS (12.5 up front; 15 builds a
    ;; COND_EXPR for empty blocks, not ported)
    [(not (or (int-type? st type) (pointer-type-p st type))) (fail)]
    [else
     (define cmp0 (gcond-code cond-g))
     (define lhs (gcond-lhs cond-g))
     (define rhs0 (gcond-rhs cond-g))
     ;; EQ / NE of extreme values -> order comparisons
     (define-values (cmp rhs)
       (cond
         [(and (memq cmp0 '(ne_expr eq_expr)) (icst? rhs0) (int-type? st (tree-type rhs0)))
          (define t (tree-type rhs0))
          (cond
            [(= (ival rhs0) (tmin st t))
             (values (if (eq? cmp0 'eq_expr) 'lt_expr 'ge_expr) (build-int-cst st t (add1 (tmin st t))))]
            [(= (ival rhs0) (tmax st t))
             (values (if (eq? cmp0 'eq_expr) 'gt_expr 'le_expr) (build-int-cst st t (sub1 (tmax st t))))]
            [else (values cmp0 rhs0)])]
         [else (values cmp0 rhs0)]))
     (define (adj t d)
       (and (icst? t) (int-type? st (tree-type t))
            (let ([v (+ (ival t) d)]) (and (fits? st v (tree-type t)) (build-int-cst st (tree-type t) v)))))
     (define-values (smaller0 larger0 alt-smaller0 alt-larger0)
       (case cmp
         [(lt_expr le_expr) (values lhs rhs #f (adj rhs (if (eq? cmp 'lt_expr) -1 1)))]
         [(gt_expr ge_expr) (values rhs lhs (adj rhs (if (eq? cmp 'gt_expr) 1 -1)) #f)]
         [else (values #f #f #f #f)]))
     (cond
       [(not smaller0) (fail)]
       [else
        ;; (signed_type) x < 0 / >= 0
        (define-values (smaller larger alt-smaller alt-larger)
          (let ([op lhs])
            (define dg (and (memq cmp '(ge_expr lt_expr)) (int-type? st type) (tuns? st type) (integer-zerop rhs)
                            (ssa-name? op) (int-type? st (tree-type op)) (not (tuns? st (tree-type op)))
                            (def op)))
            (define op1 (and dg (memq (gassign-code dg) '(nop_expr convert_expr)) (gassign-rhs1 dg)))
            (cond
              [(and op1 (int-type? st (tree-type op1)) (tuns? st (tree-type op1))
                    (= (tprec st (tree-type op)) (tprec st (tree-type op1)))
                    (types-match? st type (tree-type op1)))
               (define t1 (tree-type op1))
               (define w1 (tmax st (tree-type op)))
               (if (eq? cmp 'lt_expr)
                   (values (build-int-cst st t1 w1) op1 (build-int-cst st t1 (add1 w1)) #f)
                   (values op1 (build-int-cst st t1 w1) #f (build-int-cst st t1 (add1 w1))))]
              [else (values smaller0 larger0 alt-smaller0 alt-larger0)])))
        (define (is-smaller? t) (or (same-arg? t smaller) (and alt-smaller (same-arg? t alt-smaller))))
        (define (is-larger? t) (or (same-arg? t larger) (and alt-larger (same-arg? t alt-larger))))
        ;; arg_true / arg_false
        (define-values (tsrc fsrc) (forwarded-true-false-srcs c cond-bb mid))
        (define-values (arg-true arg-false)
          (if threeway?
              (let-values ([(te fe) (extract-true-false-edges c cond-bb)])
                (if (= (GEdge-dest te) src0) (values arg0 arg1) (values arg1 arg0)))
              (if (= tsrc src0) (values arg0 arg1) (values arg1 arg0))))
        (define loc (stmt-loc cond-g))
        ;; emit MINMAX (A B) before the condition after moving MOVE
        (define (emit minmax a b move)
          (define fndecl (GS-fndecl st))
          (define-values (c1 st1)
            (cond
              [move
               (define b0 (cfg-block c mid))
               (define c* (set-block c (block-set-stmts b0 (for/pvector ([x (in-pvector (GBlock-stmts b0))] #:unless (eq? x move)) x))))
               (define g* (stmt-set-flag move 'stamp (cfg-next-stamp c*)))
               (values (bb-insert-before-last c* cond-bb g*) (reset-range-info st fndecl (gassign-lhs move)))]
              [else (values c st)]))
          (define-values (result stmts st2) (gimple-build st1 D loc type minmax a b))
          (emit-stmts st2 c1 cond-bb merge src1 ph result stmts major))
        (cond
          [(and (middle-ok? c mid) (or (not threeway?) (middle-ok? c alt)))
           (cond
             [(and (is-smaller? arg-true) (or (same-arg? arg-false larger) (and alt-larger (same-arg? arg-true alt-larger))))
              (emit 'min_expr arg0 arg1 #f)]
             [(and (is-smaller? arg-false) (is-larger? arg-true))
              (emit 'max_expr arg0 arg1 #f)]
             [else (fail)])]
          [(and threeway? (>= major 15) (not (= mid alt)))
           (minmax-threeway st c major cond-bb mid alt merge src1 ph arg-true arg-false is-smaller? is-larger? D loc)]
          [(or (not threeway?) (middle-ok? c alt))
           ;; a MIN / MAX in the middle block bounded on the right side
           (define ss (non-label-stmts c mid))
           (define assign (and (= 1 (length ss)) (car ss)))
           (cond
             [(not (single-pred-p c mid)) (fail)]
             [(not (and assign (gassign? assign))) (fail)]
             [(not (pvector-empty? (GBlock-phis (cfg-block c mid)))) (fail)]
             [(not (memq (gassign-code assign) '(min_expr max_expr))) (fail)]
             [else
              (define alhs (gassign-lhs assign))
              (define ass (gassign-code assign))
              (define op0 (gassign-rhs1 assign)) (define op1 (gassign-rhs2 assign))
              (define (bound-from want-smaller?)
                (define (m? t) (if want-smaller? (is-smaller? t) (is-larger? t)))
                (cond [(m? op0) op1] [(m? op1) op0] [else #f]))
              (define r
                (cond
                  [(= tsrc mid)
                   ;; the condition true: SMALLER < LARGER
                   (cond
                     [(not (same-arg? alhs arg-true)) #f]
                     [(is-larger? arg-false)
                      (define bound (and (eq? ass 'max_expr) (bound-from #t)))
                      (and bound (known-le? st bound arg-false) 'min_expr)]
                     [(is-smaller? arg-false)
                      (define bound (and (eq? ass 'min_expr) (bound-from #f)))
                      (and bound (known-ge? st bound arg-false) 'max_expr)]
                     [else #f])]
                  [else
                   (cond
                     [(not (same-arg? alhs arg-false)) #f]
                     [(is-larger? arg-true)
                      (define bound (and (eq? ass 'min_expr) (bound-from #t)))
                      (and bound (known-ge? st bound arg-true) 'max_expr)]
                     [(is-smaller? arg-true)
                      (define bound (and (eq? ass 'max_expr)
                                         (cond [(same-arg? op0 larger) op1] [(same-arg? op1 larger) op0] [else #f])))
                      (and bound (known-le? st bound arg-true) 'min_expr)]
                     [else #f])]))
              (if r (emit r arg0 arg1 assign) (fail))])]
          [else (fail)])])]))

;; the sequence before the condition, then replace_phi_edge_with_variable
(define (emit-stmts st c cond-bb merge src1 ph result stmts major)
  (define n0 (cfg-next-stamp c))
  (define stamped (for/list ([g (in-list stmts)] [i (in-naturals)]) (stmt-set-flag g 'stamp (+ n0 i))))
  (define c1 (for/fold ([c c]) ([g (in-list stamped)]) (bb-insert-before-last c cond-bb g)))
  (define-values (c2 st2) (replace-phi-edge-with-variable st c1 major cond-bb merge src1 ph result))
  (values c2 st2 #t))

(define (bb-insert-before-last c bb g)
  (define b (cfg-block c bb))
  (define l (pvector->list (GBlock-stmts b)))
  (set-block c (block-set-stmts b (for/pvector ([x (in-list (append (drop-right l 1) (list g) (list (last l))))]) x))))

;; GCC 15: a diamond with a MIN / MAX in each arm
(define (minmax-threeway st c major cond-bb mid alt merge src1 ph arg-true arg-false is-smaller? is-larger? D loc)
  (define (fail) (values c st #f))
  (define s1 (non-label-stmts c mid)) (define s2 (non-label-stmts c alt))
  (define (mm? g) (and (gassign? g) (memq (gassign-code g) '(min_expr max_expr))))
  (cond
    [(not (and (= 1 (length s1)) (= 1 (length s2)) (mm? (car s1)) (mm? (car s2)))) (fail)]
    [(not (and (pvector-empty? (GBlock-phis (cfg-block c mid))) (pvector-empty? (GBlock-phis (cfg-block c alt))))) (fail)]
    [else
     (define g1 (car s1)) (define g2 (car s2))
     (define ass (gassign-code g1))
     (cond
       [(not (eq? ass (gassign-code g2))) (fail)]
       [(not (and (same-arg? (gassign-lhs g1) arg-true) (same-arg? (gassign-lhs g2) arg-false))) (fail)]
       [else
        (define op0 (gassign-rhs1 g1)) (define op1 (gassign-rhs2 g1))
        (define aop0 (gassign-rhs1 g2)) (define aop1 (gassign-rhs2 g2))
        (define (strip-bit-not t) (let ([g (D t)]) (and g (gassign? g) (eq? (gassign-code g) 'bit_not_expr) (gassign-rhs1 g))))
        (define pick
          (cond
            [(and (is-smaller? op0) (is-larger? aop0)) 'min_expr]
            [(and (is-larger? op0) (is-smaller? aop0)) 'max_expr]
            [else #f]))
        (cond
          [(not pick) (fail)]
          [(not (same-arg? op1 aop1)) (fail)]
          [else
           (define-values (minmax ass* a b bound invert?)
             (let ([n0 (strip-bit-not op0)] [n1 (strip-bit-not aop0)] [nb (strip-bit-not op1)])
               (if (and n0 n1 nb)
                   (values (if (eq? pick 'min_expr) 'max_expr 'min_expr) (if (eq? ass 'min_expr) 'max_expr 'min_expr) n0 n1 nb #t)
                   (values pick ass op0 aop0 op1 #f))))
           (define type (tree-type (gphi-result ph)))
           (define-values (r1 s1* st1) (gimple-build st D loc type minmax a b))
           (define-values (r2 s2* st2) (gimple-build st1 D loc type ass* r1 bound))
           (define-values (r3 s3* st3) (if invert? (gimple-build-unary st2 loc type 'bit_not_expr r2) (values r2 '() st2)))
           (emit-stmts st3 c cond-bb merge src1 ph r3 (append s1* s2* s3*) major)])])]))

(define (gimple-build-unary st loc type code a)
  (define-values (n st1) (make-ssa-name st type))
  (values n (list (gassign loc (hasheq) n code a #f #f)) st1))

;; ------------------------------------------------------------
;; value_replacement -> (values 0/1/2 c st)
;; ------------------------------------------------------------
(define (neutral-element? st code arg right?)
  (case code
    [(plus_expr bit_ior_expr bit_xor_expr) (integer-zerop arg)]
    [(lrotate_expr rrotate_expr lshift_expr rshift_expr minus_expr pointer_plus_expr) (and right? (integer-zerop arg))]
    [(mult_expr) (integer-onep arg)]
    [(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr) (and right? (integer-onep arg))]
    [(bit_and_expr) (integer-all-onesp st arg)]
    [else #f]))
(define (absorbing-element? st code arg right? rval)
  (case code
    [(bit_ior_expr) (integer-all-onesp st arg)]
    [(mult_expr bit_and_expr) (integer-zerop arg)]
    [(lshift_expr rshift_expr lrotate_expr rrotate_expr) (and (not right?) (integer-zerop arg))]
    [(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr
      trunc_mod_expr ceil_mod_expr floor_mod_expr round_mod_expr)
     (and (not right?) (integer-zerop arg) (tree-expr-nonzero? st rval))]
    [else #f]))

;; estimate_num_insns with eni_time_weights on register assignments
(define (time-cost g)
  (cond
    [(gassign? g)
     (case (gassign-code g)
       [(nop_expr convert_expr view_convert_expr ssa_name integer_cst) 0]
       [(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr
         trunc_mod_expr ceil_mod_expr floor_mod_expr round_mod_expr rdiv_expr)
        (if (icst? (gassign-rhs2 g)) 1 10)]
       [else 1])]
    [(gcond? g) 2]
    [else 1]))

(define (value-replacement st c major cond-bb mid merge src0 src1 ph)
  (define arg0* (phi-arg ph src0)) (define arg1* (phi-arg ph src1))
  (define cond-g (bb-last-stmt c cond-bb))
  (define code0 (gcond-code cond-g))
  (define fndecl (GS-fndecl st))
  (define (none) (values 0 c st))
  (cond
    [(and (scalar-float-type-p st (tree-type arg1*))) (none)]
    [(and (>= major 15) (or (ssa-virtual? (gphi-result ph)) (same-arg? arg0* arg1*)
                            (not (memq code0 '(ne_expr eq_expr)))
                            (maybe-undef? arg0*) (maybe-undef? arg1*)))
     (none)]
    [(not (memq code0 '(ne_expr eq_expr))) (none)]
    [else
     (define D (def-proc (def-table c)))
     (define (def t) (let ([g (D t)]) (and g (gassign? g) g)))
     ;; the middle block: empty or only defining the PHI arguments
     ;; (jump_function_from_stmt not ported: an assignment makes it
     ;; non-empty)
     (define mstmts (non-label-stmts c mid))
     (define empty-or-defined?
       (and (pvector-empty? (GBlock-phis (cfg-block c mid))) (null? mstmts)))
     (define arg0 arg0*) (define arg1 arg1*)
     (define-values (te fe) (extract-true-false-edges c cond-bb))
     (define lhs (gcond-lhs cond-g)) (define rhs (gcond-rhs cond-g))
     ;; operand_equal_for_value_replacement (CODE may become the feeding
     ;; comparison's code)
     (define-values (eqp code)
       (cond
         [(or (and (same-arg? arg0 lhs) (same-arg? arg1 rhs)) (and (same-arg? arg1 lhs) (same-arg? arg0 rhs))) (values #t code0)]
         [(and (eq? code0 'ne_expr) (integer-zerop rhs) (ssa-name? lhs) (def lhs)
               (memq (gassign-code (def lhs)) (if (>= major 15) '(bit_and_expr bit_ior_expr) '(bit_and_expr))))
          (define bit (gassign-code (def lhs)))
          (define want (if (eq? bit 'bit_and_expr) 'eq_expr 'ne_expr))
          (define hit
            (for/or ([t (list (gassign-rhs1 (def lhs)) (gassign-rhs2 (def lhs)))])
              (define d1 (and (ssa-name? t) (def t)))
              (and d1 (eq? (gassign-code d1) want)
                   (let ([o0 (gassign-rhs1 d1)] [o1 (gassign-rhs2 d1)])
                     (or (and (same-arg? arg0 o0) (same-arg? arg1 o1)) (and (same-arg? arg0 o1) (same-arg? arg1 o0))))
                   want)))
          (if hit (values #t hit) (values #f code0))]
         [else (values #f code0)]))
     (define maybe-equal?
       (and (not eqp) empty-or-defined? (icst? rhs)
            (if (same-arg? lhs arg0) (icst? arg1) (and (same-arg? lhs arg1) (icst? arg0)))))
     (cond
       [(or eqp maybe-equal?)
        ;; the PHI argument on the true edge (NE) / false edge (EQ)
        (define e (if (eq? code 'ne_expr) te fe))
        (define arg (if (= (GEdge-dest e) mid) arg0 arg1))
        (cond
          [(and empty-or-defined? (eq? (single-non-singleton-phi c merge src0 src1) ph))
           (define-values (eq2? st1)
             (cond
               [(and maybe-equal? (not (icst? arg)))
                (define use (single-imm-use c (gphi-result ph)))
                (define carg rhs)
                (define oarg (if (= (GEdge-dest e) mid) arg1 arg0))
                (define-values (ccode clhs crhs)
                  (cond
                    [(and use (gassign? use) (eq? (tree-code-class st (gassign-code use)) 'tcc_comparison))
                     (values (gassign-code use) (gassign-rhs1 use) (gassign-rhs2 use))]
                    [(and use (gcond? use)) (values (gcond-code use) (gcond-lhs use) (gcond-rhs use))]
                    [else (values #f #f #f)]))
                (define ok
                  (and ccode (same-arg? clhs (gphi-result ph)) (icst? crhs)
                       (let ([cr (ival crhs)] [ca (ival carg)] [oa (ival oarg)])
                         (case ccode
                           [(eq_expr ne_expr) (and (not (= cr ca)) (not (= cr oa)))]
                           [(gt_expr) (eq? (< cr ca) (< cr oa))]
                           [(ge_expr) (eq? (<= cr ca) (<= cr oa))]
                           [(lt_expr) (eq? (< ca cr) (< oa cr))]
                           [(le_expr) (eq? (<= ca cr) (<= oa cr))]
                           [else #f]))))
                (define res (gphi-result ph))
                (values ok
                        (cond
                          [(not ok) st]
                          [(< major 15) (reset-range-info st fndecl res)]
                          [(range-info st fndecl res)
                           => (lambda (r)
                                (define r2 (ir-union r (ir-set (tinfo st (tree-type res)) (ival carg) (ival carg))))
                                (let-values ([(s _l) (set-range-info (reset-range-info st fndecl res) fndecl res r2)]) s))]
                          [else st]))]
               [else (values eqp st)]))
           (cond
             [eq2?
              (define-values (c2 st2) (replace-phi-edge-with-variable st1 c major cond-bb merge src1 ph arg))
              (values 2 c2 st2)]
             [else (neutral-part st1 c major cond-bb mid merge src0 src1 ph arg0 arg1 code te fe D)])]
          [eqp
           (cond
             [(not (single-pred-p c mid)) (none)]
             [else
              ;; SET_PHI_ARG_DEF on both edges
              (define mb (cfg-block c merge))
              (define phis* (for/pvector ([p (in-pvector (GBlock-phis mb))])
                              (if (eq? p ph)
                                  (let-values ([(p2 _n) (restamp p (gphi (gphi-loc p) (gphi-flags p) (gphi-var p) (gphi-result p)
                                                                         (for/pvector ([a (in-pvector (gphi-args p))])
                                                                           (if (memv (car a) (list src0 src1)) (cons (car a) arg) a)))
                                                                 (cfg-next-stamp c))])
                                    p2)
                                  p)))
              (values 1 (set-block c (block-set-phis mb phis*)) st)])]
          [else (neutral-part st c major cond-bb mid merge src0 src1 ph arg0 arg1 code te fe D)])]
       [else (neutral-part st c major cond-bb mid merge src0 src1 ph arg0 arg1 code te fe D)])]))


;; (x != 0) ? x + y : y -> x + y, with up to two preparation statements
(define (neutral-part st c major cond-bb mid merge src0 src1 ph arg0 arg1 code te fe D)
  (define (none) (values 0 c st))
  (define cond-g (bb-last-stmt c cond-bb))
  (define fndecl (GS-fndecl st))
  (define ss (non-label-stmts c mid))
  (cond
    [(not (single-pred-p c mid)) (none)]
    [(null? ss) (none)]
    [else
     (define last-g (last ss))
     (define a0t (tree-type arg0))
     (cond
       [(not (gassign? last-g)) (none)]
       [(not (or (int-type? st a0t) (pointer-type-p st a0t))) (none)]
       [else
        (define cls (gimple-rhs-class st (gassign-code last-g)))
        (define assign (cond [(eq? cls 'binary) last-g]
                             [(memq (gassign-code last-g) '(nop_expr convert_expr)) #f]
                             [else 'bad]))
        (cond
          [(eq? assign 'bad) (none)]
          [(not (pvector-empty? (GBlock-phis (cfg-block c mid)))) (none)]
          [else
           ;; the preparation statements, nearest first
           (define before (reverse (if assign (drop-right ss 1) ss)))
           (define prep
             (let loop ([xs before] [acc '()] [user assign])
               (cond
                 [(null? xs) (reverse acc)]
                 [(= (length acc) 2) 'bad]
                 [else
                  (define g (car xs))
                  (cond
                    [(not (gassign? g)) 'bad]
                    [else
                     (define l (gassign-lhs g)) (define r1 (gassign-rhs1 g))
                     (define use (and (ssa-name? l) (single-imm-use c l)))
                     (cond
                       [(not (and (ssa-name? l) (ssa-name? r1) (int-type? st (tree-type l)) (int-type? st (tree-type r1)) use)) 'bad]
                       [(and user (not (eq? use user))) 'bad]
                       [(not (case (gassign-code g)
                               [(nop_expr convert_expr) #t]
                               [(plus_expr bit_and_expr bit_ior_expr bit_xor_expr) (icst? (gassign-rhs2 g))]
                               [else #f]))
                        'bad]
                       [else (loop (cdr xs) (cons g acc) g)])])])))
           (cond
             [(eq? prep 'bad) (none)]
             [(not (single-non-singleton-phi c merge src0 src1)) (none)]
             [(unprofitable? st c cond-bb mid cond-g) (none)]
             [else
              ;; propagate the constant through the preparation statements
              (define-values (clhs crhs)
                (let loop ([ps (reverse prep)] [cl (gcond-lhs cond-g)] [cr (gcond-rhs cond-g)])
                  (cond
                    [(null? ps) (values cl cr)]
                    [(not cr) (values #f #f)]
                    [else
                     (define g (car ps))
                     (define r1 (gassign-rhs1 g))
                     (cond
                       [(not (same-arg? cl r1)) (values #f #f)]
                       [else
                        (define t1 (tree-type r1)) (define tl (tree-type (gassign-lhs g)))
                        ;; fold_convert / int_const_binop: TREE_OVERFLOW on
                        ;; a signed result that does not fit
                        (define v1 (and (icst? cr) (const-convert st (ival cr) t1)))
                        (define v2 (and v1 (case (gassign-code g)
                                             [(plus_expr) (const-convert st (+ v1 (ival (gassign-rhs2 g))) t1)]
                                             [(bit_and_expr) (bitwise-and v1 (ival (gassign-rhs2 g)))]
                                             [(bit_ior_expr) (bitwise-ior v1 (ival (gassign-rhs2 g)))]
                                             [(bit_xor_expr) (bitwise-xor v1 (ival (gassign-rhs2 g)))]
                                             [else v1])))
                        (define v3 (and v2 (const-convert st v2 tl)))
                        (loop (cdr ps) (gassign-lhs g) (and v3 (build-int-cst st tl v3)))])])))
              (define-values (lhs rhs1 rhs2 code-def)
                (if assign
                    (values (gassign-lhs assign) (gassign-rhs1 assign) (gassign-rhs2 assign) (gassign-code assign))
                    (values clhs #f #f #f)))
              (define e1-false? (= (GEdge-dest fe) merge))
              (define e1-true? (= (GEdge-dest te) merge))
              (cond
                [(not crhs) (none)]
                [(and (or (and (eq? code 'ne_expr) e1-false?) (and (eq? code 'eq_expr) e1-true?))
                      (same-arg? arg0 lhs)
                      (or (and (not assign) (same-arg? arg1 crhs))
                          (and assign (same-arg? arg1 rhs1) (same-arg? rhs2 clhs) (neutral-element? st code-def crhs #t))
                          (and assign (same-arg? arg1 rhs2) (same-arg? rhs1 clhs) (neutral-element? st code-def crhs #f))
                          (and assign (same-arg? arg1 crhs)
                               (or (and (same-arg? rhs2 clhs) (absorbing-element? st code-def crhs #t rhs2))
                                   (and (same-arg? rhs1 clhs) (absorbing-element? st code-def crhs #f rhs2))))))
                 ;; move the preparation statements and the assignment
                 ;; before the condition (in block order), dropping their
                 ;; ranges
                 (define moved (append (reverse prep) (if assign (list assign) '())))
                 (define st1 (for/fold ([s (reset-range-info st fndecl lhs)]) ([g (in-list (reverse prep))])
                               (reset-range-info s fndecl (gassign-lhs g))))
                 (define b0 (cfg-block c mid))
                 (define c1 (set-block c (block-set-stmts b0 (for/pvector ([x (in-pvector (GBlock-stmts b0))] #:unless (memq x moved)) x))))
                 (define-values (c2 _n)
                   (for/fold ([c c1] [n (cfg-next-stamp c1)]) ([g (in-list moved)])
                     (values (bb-insert-before-last c cond-bb (stmt-set-flag g 'stamp n)) (add1 n))))
                 (define-values (c3 st3) (replace-phi-edge-with-variable st1 c2 major cond-bb merge src1 ph lhs))
                 (values 2 c3 st3)]
                [else (none)])])])])]))

;; a constant in type T: wrapped for an unsigned type, #f (overflow) for a
;; signed one it does not fit
(define (const-convert st v t)
  (cond
    [(tuns? st t) (bitwise-and v (sub1 (arithmetic-shift 1 (tprec st t))))]
    [(fits? st v t) v]
    [else #f]))

;; the profitability test: the guessed profile says the middle block is
;; rarely executed and it costs at least three conditions
(define (unprofitable? st c cond-bb mid cond-g)
  (define pf (GCfg-profile c))
  (and pf
       (let ([p (hash-ref (GProf-probs pf) (cons cond-bb mid) #f)])
         (and p (< p PROB-EVEN)))
       (bb-for-speed? st c cond-bb)
       (>= (for/sum ([g (in-list (non-label-stmts c mid))]) (time-cost g))
           (* 3 (time-cost cond-g)))))

;; optimize_bb_for_speed_p (maybe_hot_bb_p with the guessed counts)
(define (bb-for-speed? st c bb)
  (define count (prof-count c bb))
  (define entry (prof-count c ENTRY))
  (cond
    [(not count) #t]
    [(prof-count-zero? c bb) #f]
    [(and entry (< (* count 1000) entry)) #f]
    [else #t]))
