#lang racket/base

;; ============================================================
;; opt: the ranger (gcc/gimple-range.cc gimple_ranger,
;; gimple-range-cache.cc ranger_cache, gimple-range-gori.cc,
;; gimple-range-fold.cc fold_using_range, gimple-range-edge.cc), GCC 15,
;; over an mfn
;; ============================================================
;;
;;   (make-ranger st fndecl m dom) -> R
;;   (rg-range-of-expr R name sid)     range_of_expr at statement SID
;;   (rg-range-of-stmt R sid [name])   range_of_stmt
;;   (rg-range-on-edge R src dest name)
;;   (rg-path-range-of-cond R path code a b) -> integer or #f
;;       hybrid_jt_simplifier's path_range_query (resolve mode) over
;;       PATH (blocks, entry first): the value of the comparison
;;       A CODE B at the path's exit when its range is a singleton
;;   (rg-path-query R path deps resolve?) -> (values range-of unreachable?)
;;       path_range_query with given exit dependencies; without RESOLVE?
;;       (the backward threader's BT_NONE) names from outside the path
;;       have their global range
;;   (rg-export-global-ranges R st)    -> (values st lines)
;;       export_global_ranges: every name with a cached global range
;;       that is not VARYING goes through set_range_info; LINES are the
;;       "Global Exported" lines of the names whose range info changed
;;
;; Ported: range_of_expr / range_on_entry / range_on_exit /
;; range_on_edge / range_of_stmt with prefill_stmt_dependencies; the
;; cache's global table with the temporal staleness check
;; (current_p against depend1 / depend2), the on-entry cache filled by
;; range_from_dom (fill_block_cache with dominator information always
;; takes that path), resolve_dom, propagate_updated_value /
;; propagate_cache; GORI: exports / imports per block, def chains,
;; may_recompute_p, outgoing edge ranges of conditions and switches,
;; compute_operand_range through range-op's op1_range / op2_range and
;; the logical && / || combination; fold_using_range for range-op
;; statements, PHIs, calls, addresses, the nonnegative fallback for a
;; VARYING integral result.
;;
;; The path query (gimple-range-path.cc) computes the exit dependencies
;; (imports of the exit block and the SSA operands of the comparison)
;; block by block: PHIs from the incoming path edge, other definitions
;; folded with the path's ranges, names exported on each path edge
;; through GORI; names defined outside the path take the ranger's range
;; on entry to the path.  In resolve mode (GCC >= 13) a path_oracle
;; (relation.rkt) on top of the dom_oracle collects the PHI equivalences,
;; the statements' and the outgoing edges' relations at the path's entry
;; (jt_fur_source); the exit condition folds with its relation.  The
;; non-resolve query (ethread) still sees only same-name relations.
;;
;; Inferred ranges: nonzero names after a dereference (GCC >= 13: the
;; infer oracle; GCC 12: non_null_ref, see the section below).
;;
;; Floating point ranges (GCC >= 13, frange.rkt): constants, copies,
;; NEGATE_EXPR, ABS_EXPR, PLUS / MINUS / MULT / RDIV_EXPR, PHIs, the
;; ordered and equality comparisons (fold_range), cfn_copysign of a
;; built-in copysign, a call's nonnegative result; any other float
;; operator is VARYING (a known NaN operand gives NaN).  GORI refines
;; float operands through range-op-float's op1_range / op2_range
;; (frange.rkt fr-op-range: the ordered and equality comparisons,
;; identity, NEGATE, ABS, PLUS / MINUS / MULT / RDIV, the unordered
;; comparisons); conversions give nothing.  The franges stay inside the ranger and go to
;; set_range_info at the export; the passes' queries see #f for them.
;;
;; Relations (GCC >= 13, relation.rkt): the ranger cache's dom_oracle.
;; fur_stmt / fur_depend query it in the statement's block and pass the
;; relation to range-op's fold (relop_early_resolve, the equivalence fold,
;; the MINUS / XOR relation effects; frelop_early_resolve for floats);
;; fur_depend registers lhs_op1_relation / lhs_op2_relation (copies, PLUS,
;; MINUS, RSHIFT), the relations of a folded GIMPLE_COND on its outgoing
;; edges (register_outgoing_edges) and a PHI's single SSA argument;
;; relation_fold_and_or; fill_block_cache refines with equivalences.
;; GCC 12 has no oracle here (its DOM ranges are modelled separately).
;;
;; GORI (GCC >= 13) solves a statement's operands with the relation its
;; LHS implies between them (a comparison's op1_op2_relation, passed down
;; the def chain): create_trio, refine_using_relation through the
;; definition of one operand from the other, and operator_plus /
;; operator_minus op1_range's adjust_op1_for_overflow.
;;
;; Not ported: IFN_ASSUME, the range-op
;; inferences (use_rangeops), SCEV and PHI analysis (not initialized by the
;; passes that use the ranger so far), prange (pointers are unsigned
;; bit-ranges, see range-op.rkt).
;; ============================================================

(require racket/list racket/string
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         (only-in "../ssa.rkt" stmt-vuse stmt-vdef virtual-operand?)
         "ssa-ops.rkt"
         "mfn.rkt"
         (except-in "irange.rkt" tinfo ti-type irange-ti ir-varying ir-undefined ir-undefined? ir-varying?
                    ir-singleton ir-equal? ir-union ir-intersect ir-nonzero ir-nonnegative ir-cast-type)
         (prefix-in i: (only-in "irange.rkt" tinfo ti-type irange-ti ir-varying ir-undefined ir-undefined? ir-varying?
                                ir-singleton ir-equal? ir-union ir-intersect ir-nonzero ir-nonnegative ir-cast-type))
         "frange.rkt"
         (only-in "real-value.rkt" rv rv-compare)
         (only-in "nonnegative.rkt" tree-expr-nonnegative)
         "range-op.rkt"
         (except-in "range-info.rkt" gimple-range-global set-range-info)
         (prefix-in ri: (only-in "range-info.rkt" gimple-range-global set-range-info))
         (only-in "fold.rkt" type-precision* type-unsigned?*)
         (only-in "fnspec.rkt" call-fnspec fnspec-known? fnspec-returns-arg call-builtin-code)
         "addr-nonzero.rkt"
         "relation.rkt"
         (only-in "../gimple-fold.rkt" get-ref-base-and-extent))

(provide ranger-evrp-phis? ranger-loop-info make-ranger
         (rename-out [out:rg-range-of-expr rg-range-of-expr] [out:rg-range-of-expr-global rg-range-of-expr-global]
                     [out:rg-range-of-stmt rg-range-of-stmt] [out:rg-range-on-edge rg-range-on-edge]
                     [out:rg-range-on-entry rg-range-on-entry] [out:rg-path-query rg-path-query])
         rg-export-global-ranges range-ssa? stmt-range-type rg-gori-exports rg-gori-imports
         rg-path-range-of-cond gimple-range-ssa-names rg-nonnull-deref-dom?
         (struct-out R))

(define ENTRY-BB 0)
(define PARAM-RECOMPUTE-DEPTH 5)
(define PARAM-LOGICAL-DEPTH 6)
(define PARAM-SWITCH-LIMIT 50)
(define PARAM-NONNEG-DEPTH 3)

;; per-name dependency record (range_def_chain::rdc)
(struct rdc ([ssa1 #:mutable] [ssa2 #:mutable] [bm #:mutable] [imports #:mutable]))

(struct R (st fndecl m dom
           names                 ; version -> name
           globals               ; version -> irange          (m_globals)
           stamps                ; version -> int             (temporal_cache)
           [time #:mutable]
           on-entry              ; (version . bb) -> irange
           chains                ; version -> rdc
           outgoing incoming     ; bb -> hasheqv version -> #t
           maybe-variant         ; version -> #t
           switch-edges          ; (src . dest) -> irange
           [stack #:mutable]     ; m_stmt_list
           [update #:mutable]    ; LIFO update list of blocks
           infer                 ; version -> hasheqv bb -> #t (inferred nonzero)
           orc))                 ; box: the relation oracle (GCC >= 13) or #f

(define (st-of r) (R-st r))

;; ------------------------------------------------------------
;; vrange dispatch: GCC >= 13 floating point names carry an frange
;; (frange.rkt).  The type info of a float type is an fti; the generic
;; operations below take either kind.  Results handed outside the
;; ranger (rg-range-of-expr and the other entry points) are #f for an
;; frange, so the passes using integer ranges see what they saw before;
;; only export_global_ranges stores franges.
;; ------------------------------------------------------------

(struct fti (type) #:transparent)
(define (float-ti? st ty) (and ty (>= (gcc-major-version st) 13) (frange-type? st ty)))
(define (tinfo st ty) (if (float-ti? st ty) (fti ty) (i:tinfo st ty)))
(define (ti-type t) (if (fti? t) (fti-type t) (i:ti-type t)))
(define (irange-ti x) (if (frange? x) (fti (frange-type x)) (i:irange-ti x)))
(define (ir-varying t) (if (fti? t) (fr-varying (fti-type t)) (i:ir-varying t)))
(define (ir-undefined t) (if (fti? t) (fr-undefined) (i:ir-undefined t)))
(define (ir-undefined? x) (if (frange? x) (fr-undefined? x) (i:ir-undefined? x)))
(define (ir-varying? x) (if (frange? x) (fr-varying? x) (i:ir-varying? x)))
(define (ir-singleton x) (if (frange? x) (fr-singleton x) (i:ir-singleton x)))
(define (ir-equal? a b)
  (cond [(and (frange? a) (frange? b)) (fr-equal? a b)]
        [(or (frange? a) (frange? b)) #f]
        [else (i:ir-equal? a b)]))
(define (ir-union a b) (if (or (frange? a) (frange? b)) (fr-union a b) (i:ir-union a b)))
(define (ir-intersect a b) (if (or (frange? a) (frange? b)) (fr-intersect a b) (i:ir-intersect a b)))
;; frange::set_nonzero is VARYING
(define (ir-nonzero t) (if (fti? t) (fr-varying (fti-type t)) (i:ir-nonzero t)))
(define (ir-nonnegative t) (if (fti? t) (fr-nonnegative (fti-type t)) (i:ir-nonnegative t)))
(define (ir-cast-type x t) (if (frange? x) x (i:ir-cast-type x t)))
;; the stored global range of either kind
(define (gimple-range-global st fndecl name)
  (if (float-ti? st (tree-type name)) (gimple-frange-global st fndecl name) (ri:gimple-range-global st fndecl name)))
(define (set-range-info st fndecl name x)
  (if (frange? x) (set-frange-info st fndecl name x) (ri:set-range-info st fndecl name x)))
;; an outside query's view of a range
(define (outside x) (and x (not (frange? x)) x))

;; ------------------------------------------------------------
;; names, types, statements
;; ------------------------------------------------------------

(define (supported-type? st ty) (and ty (or (integral-type-p st ty) (pointer-type-p st ty) (float-ti? st ty))))
;; gimple_range_ssa_p
(define (range-ssa? st t)
  (and (ssa-name? t) (not (virtual-operand? (ssa-name-var t))) (not (ssa-virtual? t))
       (supported-type? st (tree-type t))))
(define (ver t) (ssa-name-version t))
(define (name-of r v) (hash-ref (R-names r) v))

(define (def-id r name) (mfn-def (R-m r) name))
(define (def-bb r name) (let ([id (def-id r name)]) (and id (mfn-bb (R-m r) id))))
(define (stmt r id) (mfn-stmt (R-m r) id))
(define (bb-of r id) (mfn-bb (R-m r) id))
(define (cfg r) (mfn-cfg (R-m r)))
(define (preds r bb) (pvector->list (cfg-preds (cfg r) bb)))
(define (succs r bb) (for/list ([e (in-pvector (cfg-succs (cfg r) bb))]) (GEdge-dest e)))
(define (single-pred? r bb) (= 1 (pvector-length (cfg-preds (cfg r) bb))))

(define (idom r bb)
  (define d (R-dom r))
  (define i (dom-index d bb))
  (define j (and i (dom-idom d i)))
  (and j (not (= j i)) (dom-node d j)))
(define (dominated-by? r a b)
  (define d (R-dom r))
  (define ia (dom-index d a)) (define ib (dom-index d b))
  (and ia ib (dom-dominates? d ib ia)))

;; gimple_get_lhs as an SSA name or #f
(define (stmt-lhs g)
  (cond [(gassign? g) (gassign-lhs g)]
        [(gcall? g) (gcall-lhs g)]
        [(gphi? g) (gphi-result g)]
        [else #f]))

;; gimple_range_type
(define (stmt-range-type st g)
  (cond
    [(gcond? g) (boolean-type st)]
    [else (let ([l (stmt-lhs g)]) (and l (tree-type l)))]))

;; gimple_range_op_handler: (values code op1 op2) or (values #f #f #f)
;; the range-op table: the integer operators, and for float operands also
;; the float table (RDIV_EXPR, the unordered comparisons) and REAL_CST /
;; PAREN_EXPR
(define float-ro-codes '(rdiv_expr real_cst paren_expr unlt_expr unle_expr ungt_expr unge_expr uneq_expr
                         ltgt_expr ordered_expr unordered_expr))
(define (ro-supported/type? st code ty)
  (or (ro-supported? code) (and (float-ti? st ty) (memq code float-ro-codes) #t)))
(define (handler st g)
  (cond
    [(gcond? g)
     (if (and (ro-supported/type? st (gcond-code g) (tree-type (gcond-lhs g))) (supported-type? st (tree-type (gcond-lhs g))))
         (values (gcond-code g) (gcond-lhs g) (gcond-rhs g))
         (values #f #f #f))]
    [(gassign? g)
     (define code (gassign-code g))
     (define op1 (gassign-rhs1 g))
     (cond
       [(and op1 (ro-supported/type? st code (tree-type op1)) (supported-type? st (tree-type op1)))
        (values code op1 (gassign-rhs2 g))]
       [else (values #f #f #f)])]
    [else (values #f #f #f)]))
(define (handler? st g) (let-values ([(c a b) (handler st g)]) (and c #t)))
;; gimple_range_ssa_names: the range-op operands that are
;; gimple_range_ssa_p names; a COND_EXPR assignment's three operands
(define (gimple-range-ssa-names st g)
  (define-values (c a b) (handler st g))
  (define (keep xs) (filter (lambda (x) (and x (range-ssa? st x))) xs))
  (cond
    [c (keep (list a b))]
    ;; GCC >= 13: a built-in call gimple_range_op_handler knows
    [(and (gcall? g) (>= (gcc-major-version st) 13)) (keep (call-range-op-operands/st st g))]
    [(and (gassign? g) (eq? (gassign-code g) 'cond_expr)) (keep (list (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g)))]
    [else '()]))

;; get_tree_range for a non-SSA operand (or an unsupported SSA name)
(define (tree-range st t)
  (define ty (tree-type t))
  (cond
    [(not (supported-type? st ty)) #f]
    [else
     (define ti (tinfo st ty))
     (case (tree-code t)
       [(integer_cst) (ir-const ti (from-pattern (integer-cst-value t) ti))]
       [(real_cst) (fr-of-cst st t)]
       ;; get_tree_range: &X nonzero when tree_single_nonzero_warnv_p says so
       [(addr_expr) (if (address-nonzero? st t) (ir-nonzero ti) (ir-varying ti))]
       [else (ir-varying ti)])]))

;; ------------------------------------------------------------
;; construction
;; ------------------------------------------------------------

(define (make-ranger st fndecl m dom)
  (define names (make-hasheqv))
  (define c (mfn-cfg m))
  (define (note! t) (when (ssa-name? t) (hash-set! names (ver t) t)))
  (for ([bb (in-pvector (cfg-bbs c))])
    (for ([id (in-sequences (in-list (mfn-phis m bb)) (in-list (mfn-stmts m bb)))])
      (define g (mfn-stmt m id))
      (for-each note! (stmt-def-names g))
      (for-each note! (stmt-use-names g))))
  (define r (R st fndecl m dom names (make-hasheqv) (make-hasheqv) 0 (make-hash) (make-hasheqv)
               (make-hasheqv) (make-hasheqv) (make-hasheqv) (make-hash) '() '() (make-hasheqv) (box #f)))
  ;; ranger_cache: create_relation_oracle (a dom_oracle with transitives)
  (when (>= (gcc-major-version st) 13)
    (set-box! (R-orc r)
              (make-relation-oracle (lambda (bb) (idom r bb))
                                    (lambda (v) (let ([n (hash-ref (R-names r) v #f)])
                                                  (and n (not (ssa-default-def? n)) (def-bb r n))))
                                    (lambda (v) #t)
                                    #:zero-uses? (lambda (v) (let ([n (hash-ref (R-names r) v #f)])
                                                               (or (not n) (null? (mfn-imm-uses m n)))))
                                    #:prec-of (lambda (v) (let ([n (hash-ref (R-names r) v #f)])
                                                            (if n (type-precision* st (tree-type n)) 0))))))
  ;; ranger_cache: the exports of every block, in index order
  (for ([bb (in-range 0 (add1 (for/fold ([mx 1]) ([b (in-pvector (cfg-bbs c))]) (max mx b))))])
    (when (or (= bb ENTRY-BB) (= bb 1) (cfg-block c bb)) (exports r bb)))
  r)

;; ------------------------------------------------------------
;; GORI: def chains, exports, imports
;; ------------------------------------------------------------

(define (chain r name)
  (hash-ref! (R-chains r) (ver name) (lambda () (rdc 0 0 #f #f))))
(define (has-def-chain? r name) (not (= 0 (rdc-ssa1 (chain r name)))))
(define (set-import! r d imp b)
  (unless (and (not imp) (not b))
    (unless (rdc-imports d) (set-rdc-imports! d (make-hasheqv)))
    (if imp
        (hash-set! (rdc-imports d) (ver imp) #t)
        (for ([k (in-hash-keys b)]) (hash-set! (rdc-imports d) k #t)))))

;; gimple_range_ssa_names: the range SSA operands of a range-op statement;
;; GCC >= 13 also of a builtin call gimple_range_op_handler knows
;; (maybe_builtin_call), which makes them GORI dependencies of the call's
;; result (their folding stays with range-of-call)
(define (range-ssa-names r g)
  (define st (st-of r))
  (define-values (code a b) (handler st g))
  (cond
    [code (filter (lambda (x) (range-ssa? st x)) (list a b))]
    [(and (gcall? g) (>= (major r) 13)) (filter (lambda (x) (and x (range-ssa? st x))) (call-range-op-operands r g))]
    [else '()]))

;; the combined function of a call as a BUILT_IN_ code: a built-in's
;; code, and for an internal call of the integer functions the
;; corresponding BUILT_IN_ name (CASE_CFN_POPCOUNT covers CFN_POPCOUNT)
(define (call-range-code st g)
  (cond
    [(gcall-internal? g)
     (define fn (gcall-fn g))
     (define name (and fn (tree-attr fn 'internal-fn #f)))
     (and name (member name '("POPCOUNT" "CLZ" "CTZ" "FFS" "PARITY" "CLRSB" "SQRT"))
          (string-append "BUILT_IN_" name))]
    [else (call-builtin-code st g)]))

;; maybe_builtin_call's operands: (list op1 op2) or '()
(define (call-range-op-operands r g) (call-range-op-operands/st (st-of r) g))
(define (call-range-op-operands/st st g)
  (define code (call-range-code st g))
  (define lhs (gcall-lhs g))
  (define args (gcall-args g))
  (define (arg i) (and (< i (pvector-length args)) (pvector-ref args i)))
  (define (is? rx) (and code (regexp-match? rx code)))
  (define flt "(F|L|F16|F32|F64|F128|F32X|F64X|F128X)?$")
  (define int "(L|LL|IMAX|G)?$")
  (cond
    [(not (and code lhs (supported-type? st (tree-type lhs)))) '()]
    [(is? (pregexp (string-append "^BUILT_IN_COPYSIGN" flt))) (list (arg 0) (arg 1))]
    [(or (member code '("BUILT_IN_CONSTANT_P" "BUILT_IN_ISFINITE" "BUILT_IN_ISNORMAL"))
         (is? #px"^BUILT_IN_(SIGNBIT|ISINF)[FL]?$")
         (is? (pregexp (string-append "^BUILT_IN_(SQRT|SIN|COS)" flt)))
         (is? (pregexp (string-append "^BUILT_IN_(FFS|POPCOUNT|CLZ|CTZ|CLRSB)" int))))
     (list (arg 0))]
    [(member code '("BUILT_IN_TOUPPER" "BUILT_IN_TOLOWER"))
     (if (and (arg 0) (types-compatible-p st (tree-type lhs) (tree-type (arg 0)))) (list (arg 0)) '())]
    [(equal? code "BUILT_IN_STRLEN")
     (if (= 64 (type-precision* st (tree-type lhs))) (list (arg 0)) '())]
    [(is? (pregexp (string-append "^BUILT_IN_PARITY" int))) '()]
    [else (let ([a (pass-through-arg/st st g)]) (if a (list a) '()))]))

(define logical-depth 0)
(define (get-def-chain r name)
  (define d (chain r name))
  (cond
    [(and (has-def-chain? r name) (rdc-bm d)) (rdc-bm d)]
    [(ssa-default-def? name) (set-import! r d name #f) #f]
    [else
     (define id (def-id r name))
     (define ops (if id (range-ssa-names r (stmt r id)) '()))
     (cond
       [(null? ops) (set-import! r d name #f) #f]
       [(= logical-depth PARAM-LOGICAL-DEPTH) #f]
       [else
        (when (> (length ops) 1) (set! logical-depth (add1 logical-depth)))
        (for ([op (in-list ops)]) (register-dependency! r name op (bb-of r id)))
        (when (> (length ops) 1) (set! logical-depth (sub1 logical-depth)))
        (rdc-bm (chain r name))])]))

(define (register-dependency! r name dep [bb #f])
  (when (range-ssa? (st-of r) dep)
    (define d (chain r name))
    (define dv (ver dep))
    (cond
      [(= 0 (rdc-ssa1 d)) (set-rdc-ssa1! d dv)]
      [(and (= 0 (rdc-ssa2 d)) (not (= (rdc-ssa1 d) dv))) (set-rdc-ssa2! d dv)])
    (when bb
      (unless (rdc-bm d) (set-rdc-bm! d (make-hasheqv)))
      (hash-set! (rdc-bm d) dv #t)
      (define did (def-id r dep))
      (cond
        [(and did (= (bb-of r did) bb) (not (mfn-phi? (R-m r) did)))
         (define b (get-def-chain r dep))
         (when b (for ([k (in-hash-keys b)]) (hash-set! (rdc-bm (chain r name)) k #t)))
         (set-import! r (chain r name) #f (or (get-imports r dep) (hasheqv)))]
        [else (set-import! r d dep #f)]))))

(define (get-imports r name)
  (unless (has-def-chain? r name) (get-def-chain r name))
  (rdc-imports (chain r name)))
(define (in-chain? r name def)
  (define c (get-def-chain r def))
  (and c (hash-ref c (ver name) #f)))
(define (chain-import? r name imp)
  (define b (get-imports r name))
  (and b (hash-ref b (ver imp) #f)))
(define (depend1 r name) (let ([v (rdc-ssa1 (chain r name))]) (and (not (= v 0)) (name-of r v))))
(define (depend2 r name) (let ([v (rdc-ssa2 (chain r name))]) (and (not (= v 0)) (name-of r v))))

;; gimple_outgoing_range_stmt_p -> statement id or #f
(define (outgoing-stmt r bb)
  (define id (mfn-last (R-m r) bb))
  (define g (and id (stmt r id)))
  (cond
    [(and g (gcond? g) (handler? (st-of r) g)) id]
    [(and g (gswitch? g)) id]
    [else #f]))

(define (exports r bb)
  (or (hash-ref (R-outgoing r) bb #f)
      (let ([out (make-hasheqv)] [in (make-hasheqv)])
        (hash-set! (R-outgoing r) bb out)
        (hash-set! (R-incoming r) bb in)
        (unless (or (= bb ENTRY-BB) (= bb 1) (= 1 (length (succs r bb))))
          (define gid (outgoing-stmt r bb))
          (define g (and gid (stmt r gid)))
          (define (add! name)
            (when (and name (range-ssa? (st-of r) name))
              (define c (get-def-chain r name))
              (when c (for ([k (in-hash-keys c)]) (hash-set! out k #t)))
              (define imp (get-imports r name))
              (when imp (for ([k (in-hash-keys imp)]) (hash-set! in k #t)))
              (unless (eqv? (def-bb r name) bb) (hash-set! in (ver name) #t))
              (hash-set! out (ver name) #t)))
          (cond
            [(and g (gcond? g)) (add! (gcond-lhs g)) (add! (gcond-rhs g))]
            [(and g (gswitch? g) (<= (length (succs r bb)) PARAM-SWITCH-LIMIT)) (add! (gswitch-index g))])
          (for ([k (in-hash-keys out)]) (hash-set! (R-maybe-variant r) k #t)))
        out)))
(define (rg-gori-exports r bb) (exports r bb))
(define (rg-gori-imports r bb) (exports r bb) (hash-ref (R-incoming r) bb))

(define (export? r name [bb #f])
  (if bb (hash-ref (exports r bb) (ver name) #f) (hash-ref (R-maybe-variant r) (ver name) #f)))
(define (set-range-invariant! r name inv)
  (if inv (hash-remove! (R-maybe-variant r) (ver name)) (hash-set! (R-maybe-variant r) (ver name) #t)))

(define (may-recompute? r name bb [depth -1])
  (define d1 (depend1 r name)) (define d2 (depend2 r name))
  (define id (def-id r name))
  (cond
    [(not d1) #f]
    [(or (not id) (mfn-phi? (R-m r) id) (stmt-has-side-effects? (st-of r) (stmt r id))) #f]
    [(not d2)
     (define dp (if (= depth -1) PARAM-RECOMPUTE-DEPTH depth))
     (define res (export? r d1 bb))
     (if (or res (<= dp 1)) res (may-recompute? r d1 bb (sub1 dp)))]
    [else (or (export? r d1 bb) (export? r d2 bb))]))

(define (has-edge-range? r name [bb #f])
  (or (export? r name bb) (may-recompute? r name bb)))

;; ------------------------------------------------------------
;; outgoing edge ranges (gimple_outgoing_range)
;; ------------------------------------------------------------

;; -> (values stmt-id lhs-range) or (values #f #f)
(define (outgoing-edge-range r src dest)
  (define st (st-of r))
  (cond
    [(= 1 (length (succs r src))) (values #f #f)]
    [else
     (define gid (outgoing-stmt r src))
     (define g (and gid (stmt r gid)))
     (cond
       [(not g) (values #f #f)]
       [(gcond? g)
        (define e (find-edge (cfg r) src dest))
        (define bt (tinfo st (boolean-type st)))
        (values gid (if (edge-flag? e EDGE-TRUE-VALUE) (range-true bt) (range-false bt)))]
       [(> (length (succs r src)) PARAM-SWITCH-LIMIT) (values #f #f)]
       [else
        (unless (hash-has-key? (R-switch-edges r) (cons src dest)) (calc-switch-ranges! r src g))
        (values gid (hash-ref (R-switch-edges r) (cons src dest)))])]))

(define (calc-switch-ranges! r src g)
  (define st (st-of r))
  (define c (cfg r))
  (define idx (gswitch-index g))
  (define t (tinfo st (tree-type idx)))
  (define (label-bb cs) (label-to-block c (tree-operand cs 2)))
  (define default-bb (label-bb (gswitch-default-case g)))
  (define default-range
    (for/fold ([dr (ir-varying t)]) ([cs (in-pvector (gswitch-cases g))])
      (define dest (label-bb cs))
      (cond
        [(= dest default-bb) dr]
        [else
         (define lo (from-pattern (integer-cst-value (tree-operand cs 0)) t))
         (define hi (if (tree-operand cs 1) (from-pattern (integer-cst-value (tree-operand cs 1)) t) lo))
         (define case-range (ir-set t lo hi))
         (define key (cons src dest))
         (hash-set! (R-switch-edges r) key
                    (let ([old (hash-ref (R-switch-edges r) key #f)])
                      (if old (let-values ([(u _c) (ir-union case-range old)]) u) case-range)))
         (if (ir-varying? case-range)
             (ir-undefined t)
             (let-values ([(x _c) (ir-intersect dr (ir-invert case-range))]) x))])))
  (hash-set! (R-switch-edges r) (cons src default-bb) default-range))

;; ------------------------------------------------------------
;; GORI: operand ranges from an outgoing edge
;; ------------------------------------------------------------

;; a range source: get-operand (expr) and get-phi-operand (expr src dest);
;; DEP registers a dependency (fur_depend); GORI? is fur_source::gori ()
;; being set (fur_depend, and the path query's jt_fur_source)
;; REL answers query_relation (OP1, OP2); BB is the statement's block
;; (fur_stmt) or #f; REG? registers relations (fur_depend); ORC is the
;; query's relation oracle (range_of_phi's src.query ()->relation ())
;; PREC: jt_fur_source::register_relation into the path oracle, or #f
(struct src-q (operand phi-operand dep gori? rel bb reg? orc [prec #:auto]) #:auto-value #f)
;; the path query's jt_fur_source (resolve mode)
(struct jt-src src-q (rec))

(define (logical-stmt? st g)
  (and (gassign? g)
       (or (memq (gassign-code g) '(truth_and_expr truth_or_expr))
           (and (memq (gassign-code g) '(bit_and_expr bit_ior_expr))
                (boolean-type-p st (tree-type (gassign-rhs1 g)))))))

(define (op-type x) (tree-type x))

;; REL: a value_relation (list KIND OP1 OP2) from the statement that led
;; here (GCC >= 13: GORI solves with the relation of a comparison's
;; operands), or #f
(define (compute-operand-range r sid lhs name src [rel #f])
  (define st (st-of r))
  (define g (stmt r sid))
  (cond
    [(ir-undefined? lhs) (ir-undefined (tinfo st (tree-type name)))]
    [(gswitch? g)
     (define op1 (gswitch-index g))
     (cond
       [(ssa-name=? op1 name) lhs]
       [(and (range-ssa? st op1) (in-chain? r name op1)) (compute-operand-range r (def-id r op1) lhs name src rel)]
       [else #f])]
    [else
     (define-values (code a b) (handler st g))
     (cond
       [(not code) #f]
       [else
        (define op1 (and (range-ssa? st a) a)) (define op2 (and b (range-ssa? st b) b))
        ;; the relation the LHS implies between the two operands
        (define vrel
          (or (and (>= (major r) 13) op1 op2
                   (let ([k (op1-op2-relation code lhs)]) (and (not (eq? k 'varying)) (list k op1 op2))))
              rel))
        (cond
          [(and op1 (ssa-name=? op1 name)) (compute-operand1-range r g code a b lhs src vrel)]
          [(and op2 (ssa-name=? op2 name)) (compute-operand2-range r g code a b lhs src vrel)]
          [else
           (define in1 (and op1 (in-chain? r name op1)))
           (define in2 (and op2 (in-chain? r name op2)))
           (define-values (c1 c2)
             (cond
               [(and in1 in2)
                (cond [(or (in-chain? r op1 op2) (ssa-name=? op1 op2)) (values #f #t)]
                      [(in-chain? r op2 op1) (values #t #f)]
                      [else (values #t #t)])]
               [else (values in1 in2)]))
           (define (vin? x y) (and (ssa-name? x) (ssa-name? y) (in-chain? r x y)))
           (cond
             [(and (not c1) (not c2)) #f]
             ;; a VARYING LHS: only a relation whose names are in the
             ;; operands' def chains, or relate the statement's LHS to one
             ;; of them, can help
             [(and (ir-varying? lhs)
                   (not (and vrel
                             (let ([v1 (cadr vrel)] [v2 (caddr vrel)] [l (stmt-lhs g)])
                               (or (and c1 (vin? v1 op1) (vin? v2 op1))
                                   (and c2 (or (vin? v1 op2) (vin? v2 op2)))
                                   (and l (ssa-name? l) (ssa-name=? v1 l) (or (and op1 (ssa-name=? v2 op1)) (and op2 (ssa-name=? v2 op2))))
                                   (and l (ssa-name? l) (ssa-name=? v2 l) (or (and op1 (ssa-name=? v1 op1)) (and op2 (ssa-name=? v1 op2)))))))))
              #f]
             [(and (logical-stmt? st g) (ir-varying? lhs)) #f]
             [(logical-stmt? st g)
              (define-values (t1 f1) (logical-operands r g code lhs name src op1 c1))
              (define-values (t2 f2) (logical-operands r g code lhs name src op2 c2))
              (logical-combine r code lhs t1 f1 t2 f2)]
             [(and c1 c2)
              (define vr (compute-operand2-range r g code a b lhs src vrel))
              (define x (and vr (compute-operand-range r (def-id r op2) vr name src vrel)))
              (define vr1 (and x (compute-operand1-range r g code a b lhs src vrel)))
              (define y (and vr1 (compute-operand-range r (def-id r op1) vr1 name src vrel)))
              (and y (let-values ([(z _c) (ir-intersect x y)]) z))]
             [c1
              (define vr (compute-operand1-range r g code a b lhs src vrel))
              (and vr (compute-operand-range r (def-id r op1) vr name src vrel))]
             [else
              (define vr (compute-operand2-range r g code a b lhs src vrel))
              (and vr (compute-operand-range r (def-id r op2) vr name src vrel))])])])]))

;; value_relation::create_trio (LHS OP1 OP2) of VREL -> (values lhs-op1 lhs-op2 op1-op2)
(define (create-trio vrel lhs op1 op2)
  (define k (car vrel)) (define n1 (cadr vrel)) (define n2 (caddr vrel))
  (define (is? x y) (and x y (ssa-name? x) (ssa-name? y) (ssa-name=? x y)))
  (values (cond [(and (is? lhs n1) (is? op1 n2)) k] [(and (is? lhs n2) (is? op1 n1)) (rel-swap k)] [else 'varying])
          (cond [(and (is? lhs n1) (is? op2 n2)) k] [(and (is? lhs n2) (is? op2 n1)) (rel-swap k)] [else 'varying])
          (cond [(and (is? op1 n1) (is? op2 n2)) k] [(and (is? op1 n2) (is? op2 n1)) (rel-swap k)] [(is? op1 op2) 'eq] [else 'varying])))

;; gori_compute::refine_using_relation: with K between OP1 and OP2, one
;; defined from the other by a binary statement, solve the use through the
;; definition (op1_range / op2_range with K as lhs_op1 / lhs_op2) and fold
;; the definition again -> (values op1-range op2-range)
(define (refine-using-relation r op1 r1 op2 r2 src k0)
  (define st (st-of r))
  (define (isect a b) (let-values ([(x _c) (ir-intersect a b)]) x))
  (cond
    [(memq k0 '(varying eq undefined)) (values r1 r2)]
    [(or (frange? r1) (frange? r2)) (values r1 r2)]
    [else
     (define op1-def? (in-chain? r op2 op1))
     (cond
       [(not (or op1-def? (in-chain? r op1 op2))) (values r1 r2)]
       [else
        (define def-op (if op1-def? op1 op2)) (define use-op (if op1-def? op2 op1))
        (define k (if op1-def? k0 (rel-swap k0)))
        (define did (def-id r def-op))
        (define dg (and did (not (mfn-phi? (R-m r) did)) (stmt r did)))
        (define-values (dcode d1 d2) (if dg (handler st dg) (values #f #f #f)))
        (define def-r (if op1-def? r1 r2))
        (cond
          [(not (and dcode d2)) (values r1 r2)]
          [(and (ssa-name? d1) (ssa-name=? d1 use-op))
           (define other ((src-q-operand src) d2))
           (define type (tree-type d1))
           (define new (and other (not (frange? other)) (ro-op1 st dcode type def-r other k)))
           (cond
             [(not new) (values r1 r2)]
             [op1-def?
              (define r2* (isect r2 new))
              (values (isect r1 (ro-fold st dcode type r2* other)) r2*)]
             [else
              (define r1* (isect r1 new))
              (values r1* (isect r2 (ro-fold st dcode type r1* other)))])]
          [(and (ssa-name? d2) (ssa-name=? d2 use-op))
           (define other ((src-q-operand src) d1))
           (define type (tree-type d2))
           (define new (and other (not (frange? other)) (ro-op2 st dcode type def-r other k)))
           (cond
             [(not new) (values r1 r2)]
             [op1-def?
              (define r2* (isect r2 new))
              (values (isect r1 (ro-fold st dcode type other r2*)) r2*)]
             [else
              (define r1* (isect r1 new))
              (values r1* (isect r2 (ro-fold st dcode type other r1*)))])]
          [else (values r1 r2)])])]))

(define (range-is-either-true-or-false? x)
  (and (not (ir-undefined? x)) (or (ir-singleton x) (not (ir-contains? x 0)))))

(define (logical-operands r g code lhs name src op in-chain)
  (define st (st-of r))
  (define src-sid (and op (range-ssa? st op) (def-id r op)))
  (define bt (tinfo st (boolean-type st)))
  (define (query) ((src-q-operand src) name))
  (cond
    [(or (not in-chain) (not src-sid) (chain-import? r (stmt-lhs g) op))
     (define x (query)) (values x x)]
    [(and (memq code '(bit_ior_expr truth_or_expr)) (ir-zero? lhs))
     (define x (or (compute-operand-range r src-sid (range-false bt) name src) (query))) (values x x)]
    [(and (memq code '(bit_and_expr truth_and_expr)) (ir-equal? lhs (range-true bt)))
     (define x (or (compute-operand-range r src-sid (range-true bt) name src) (query))) (values x x)]
    [else
     (values (or (compute-operand-range r src-sid (range-true bt) name src) (query))
             (or (compute-operand-range r src-sid (range-false bt) name src) (query)))]))

(define (logical-combine r code lhs t1 f1 t2 f2)
  (define st (st-of r))
  (define bt (tinfo st (boolean-type st)))
  (define (isect a b) (let-values ([(x _c) (ir-intersect a b)]) x))
  (define (unite a b) (let-values ([(x _c) (ir-union a b)]) x))
  (cond
    [(and (ir-varying? t1) (ir-varying? f1) (ir-varying? t2) (ir-varying? f2)) #f]
    [(not (range-is-either-true-or-false? lhs))
     (define a (logical-combine r code (range-false bt) t1 f1 t2 f2))
     (define b (and a (logical-combine r code (range-true bt) t1 f1 t2 f2)))
     (and b (unite b a))]
    [(memq code '(bit_and_expr truth_and_expr))
     (if (not (ir-zero? lhs))
         (isect t1 t2)
         (unite (unite (isect f1 f2) (isect t1 f2)) (isect f1 t2)))]
    [else
     (if (ir-zero? lhs)
         (isect f1 f2)
         (unite (unite (isect t1 t2) (isect t1 f2)) (isect f1 t2)))]))

(define (compute-operand1-range r g code a b lhs src [vrel #f])
  (define st (st-of r))
  (define-values (lhs-op1 _lo2 op-op) (if vrel (create-trio vrel (stmt-lhs g) a b) (values 'varying 'varying 'varying)))
  (define op1-range0 ((src-q-operand src) a))
  (define op2-range0 (and b ((src-q-operand src) b)))
  ;; refine_using_relation with the operands' relation
  (define-values (op1-range op2-range*)
    (if (and b (not (eq? op-op 'varying)) (ssa-name? a) (ssa-name? b) op1-range0 op2-range0)
        (refine-using-relation r a op1-range0 b op2-range0 src op-op)
        (values op1-range0 op2-range0)))
  (define res
    (cond
      ;; range-op-float's op1_range (calc_op1: an undefined op2 solves as VARYING)
      [(frange? op1-range)
       (cond
         [b (define op2-range ((src-q-operand src) b))
            (cond
              [(not (frange? op2-range)) #f]
              [(fr-undefined? op2-range)
               (and (not (gassign-unary? g)) (fr-op-range st code (op-type a) lhs (fr-varying (op-type b)) (same-names a b)))]
              [else (fr-op-range st code (op-type a) lhs op2-range (same-names a b))])]
         [(fr-undefined? op1-range) #f]
         [else (fr-op-range st code (op-type a) lhs op1-range)])]
      [(and b (float-ti? st (op-type b))) #f]
      [b (define op2-range op2-range*)
         (if (ir-undefined? op2-range)
             (and (not (gassign-unary? g)) (ro-op1 st code (op-type a) lhs (ir-varying (tinfo st (op-type b))) lhs-op1))
             (ro-op1 st code (op-type a) lhs op2-range lhs-op1))]
      [else (if (ir-undefined? op1-range) #f (ro-op1 st code (op-type a) lhs op1-range))]))
  (and res (let-values ([(x _c) (ir-intersect res op1-range)]) x)))

(define (compute-operand2-range r g code a b lhs src [vrel #f])
  (define st (st-of r))
  (define-values (_lo1 lhs-op2 op-op) (if vrel (create-trio vrel (stmt-lhs g) a b) (values 'varying 'varying 'varying)))
  (define-values (op1-range op2-range)
    (let ([x1 ((src-q-operand src) a)] [x2 ((src-q-operand src) b)])
      (if (and (not (eq? op-op 'varying)) (ssa-name? a) (ssa-name? b) x1 x2)
          (refine-using-relation r a x1 b x2 src op-op)
          (values x1 x2))))
  (define res
    (cond
      ;; range-op-float's op2_range (calc_op2)
      [(and (frange? op2-range) (frange? op1-range))
       (fr-op-range st code (op-type b) lhs (if (fr-undefined? op1-range) (fr-varying (op-type a)) op1-range)
                    (same-names a b) #t)]
      [(or (frange? op2-range) (frange? op1-range)) #f]
      [(ir-undefined? op1-range)
        (ro-op2 st code (op-type b) lhs (ir-varying (tinfo st (op-type a))) lhs-op2)]
      [else (ro-op2 st code (op-type b) lhs op1-range lhs-op2)]))
  (and res (let-values ([(x _c) (ir-intersect res op2-range)]) x)))

(define (gassign-unary? g) (and (gassign? g) (not (gassign-rhs2 g))))
;; the relation oracle's answer for two operands: a name equals itself
(define (same-names a b) (if (and (ssa-name? a) (ssa-name? b) (ssa-name=? a b)) 'eq 'varying))

;; ------------------------------------------------------------
;; relations (value-relation.cc through relation.rkt, GCC >= 13)
;; ------------------------------------------------------------

(define (oracle r) (unbox (R-orc r)))
(define (note-name! r x) (hash-set! (R-names r) (ver x) x))
;; relation_oracle::query (stmt in BB, SSA1, SSA2)
(define (rel-at r bb a b)
  (cond
    [(not (and (ssa-name? a) (ssa-name? b))) 'varying]
    [(not (oracle r)) (same-names a b)]
    [else (rel-query (oracle r) bb (ver a) (ver b))]))
;; relation_oracle::query (edge): the destination when it has a single
;; predecessor, else the source
(define (rel-on-edge r s d a b) (rel-at r (if (single-pred? r d) d s) a b))
;; relation_oracle::record (gimple *): an equivalence of a PHI result
;; with an argument defined in the PHI's block is not registered
(define (record-stmt! r bb g k a b)
  (define o (oracle r))
  (when (and o (not (memq k '(varying #f))))
    (note-name! r a) (note-name! r b)
    (unless (and (eq? k 'eq) (gphi? g)
                 (let* ([def (gphi-result g)] [arg (if (ssa-name=? def a) b a)])
                   (eqv? (def-bb r arg) bb)))
      (rel-record! o bb k (ver a) (ver b)))))
;; relation_oracle::record (edge): only into a single-predecessor destination
(define (record-edge! r s d k a b)
  (define o (oracle r))
  (when (and o (not (memq k '(varying #f))) (single-pred? r d))
    (note-name! r a) (note-name! r b)
    (rel-record! o d k (ver a) (ver b))))

;; op1_op2_relation of a comparison whose result is LHS (irange, prange
;; and frange operands alike); VARYING for other codes
(define (op1-op2-relation code lhs)
  (define rels (case code [(eq_expr) '(ne . eq)] [(ne_expr) '(eq . ne)] [(lt_expr) '(ge . lt)] [(le_expr) '(gt . le)]
                 [(gt_expr) '(le . gt)] [(ge_expr) '(lt . ge)] [else #f]))
  (cond
    [(not rels) 'varying]
    [(ir-undefined? lhs) 'undefined]
    [(ir-zero? lhs) (car rels)]
    [(not (ir-contains? lhs 0)) (cdr rels)]
    [else 'varying]))

;; lhs_op1_relation / lhs_op2_relation (WHICH 1 or 2) for the integer and
;; pointer operators: the identity (EQ), PLUS (by the other operand's sign
;; and the overflow), MINUS (unsigned: op1 >= op2 makes lhs <= op1),
;; RSHIFT (nonnegative operands: lhs <= op1); casts and masks by 2^n - 1
;; give partial equivalences; floats none
(define (lhs-op-relation st code which lhs r1 r2 rel)
  (cond
    [(or (frange? lhs) (frange? r1) (and r2 (frange? r2))) 'varying]
    [else
     (case code
       [(ssa_name) (if (and (= which 1) (not (ir-undefined? lhs))) 'eq 'varying)]
       [(plus_expr) (if (= which 1) (plus-lhs-relation lhs r1 r2) (plus-lhs-relation lhs r2 r1))]
       [(minus_expr)
        (if (and (= which 1) (not (ir-undefined? r1)) (ti-uns (irange-ti r1)) (memq rel '(gt ge))) 'le 'varying)]
       [(rshift_expr)
        (if (and (= which 1) (not (ir-undefined? r1)) (not (ir-undefined? r2))
                 (>= (ir-lower r1) 0) (>= (ir-lower r2) 0))
            'le 'varying)]
       ;; operator_cast: a partial equivalence of the smaller precision,
       ;; unless a sign extension of a possibly negative operand
       [(nop_expr convert_expr)
        (cond
          [(or (not (= which 1)) (ir-undefined? lhs) (ir-undefined? r1)) 'varying]
          [else
           (define lt (irange-ti lhs)) (define ot (irange-ti r1))
           (if (and (not (ti-uns ot)) (> (ti-prec lt) (ti-prec ot)) (< (ir-lower r1) 0))
               'varying
               (bits->pe (min (ti-prec lt) (ti-prec ot))))])]
       ;; operator_bitwise_and: X & 0xff / 0xffff / 0xffffffff / 2^64-1
       [(bit_and_expr)
        (cond
          [(or (not (= which 1)) (ir-undefined? lhs) (ir-undefined? r1) (ir-undefined? r2)) 'varying]
          [(not (ir-singleton r2)) 'varying]
          [else
           (define t2 (irange-ti r2))
           (define mask (bitwise-and (ir-singleton r2) (sub1 (arithmetic-shift 1 (ti-prec t2)))))
           (define mask-prec (for/first ([b '(8 16 32 64)] #:when (= mask (sub1 (arithmetic-shift 1 b)))) b))
           (bits->pe (min (ti-prec (irange-ti r1)) (or mask-prec 0)))])]
       [else 'varying])]))
(define (plus-lhs-relation lhs op1 op2)
  (cond
    [(or (ir-undefined? lhs) (ir-undefined? op1) (ir-undefined? op2)) 'varying]
    [(ir-zero? op2) 'eq]
    [else
     (define t (irange-ti lhs))
     (define-values (ovf1 ovf2)
       (if (ti-wraps t)
           (let-values ([(_a o1) (wi-add (ir-lower op1) (ir-lower op2) t)]
                        [(_b o2) (wi-add (ir-upper op1) (ir-upper op2) t)])
             (values o1 o2))
           (values 'none 'none)))
     (define lo (ir-lower op2)) (define hi (ir-upper op2))
     (cond
       [(and (eq? ovf1 'none) (eq? ovf2 'none) (> lo 0)) 'gt]
       [(and (eq? ovf1 'none) (eq? ovf2 'none) (>= lo 0)) 'ge]
       [(and (eq? ovf1 'none) (eq? ovf2 'none) (< hi 0)) 'lt]
       [(and (eq? ovf1 'none) (eq? ovf2 'none) (<= hi 0)) 'le]
       [(and (not (eq? ovf1 'none)) (eq? ovf1 ovf2) (> lo 0)) 'lt]
       [(and (not (eq? ovf1 'none)) (eq? ovf1 ovf2) (>= lo 0)) 'le]
       [(and (not (eq? ovf1 'none)) (eq? ovf1 ovf2) (< hi 0)) 'gt]
       [(and (not (eq? ovf1 'none)) (eq? ovf1 ovf2) (<= hi 0)) 'ge]
       [(not (ir-contains? op2 0)) 'ne]
       [else 'varying])]))

;; fur_source::register_outgoing_edges for the GIMPLE_COND G of BB whose
;; range is LHS: the condition's own relation on each executable edge into
;; a single-predecessor block, then the relations of the boolean GORI
;; exports of BB whose range on the edge is a singleton
(define (register-outgoing-edges! r bb g lhs)
  (define st (st-of r))
  (define bt (tinfo st (boolean-type st)))
  (define ss (succs r bb))
  (define (live d)
    (and (single-pred? r d)
         (let* ([e (find-edge (cfg r) bb d)]
                [er (if (edge-flag? e EDGE-TRUE-VALUE) (range-true bt) (range-false bt))]
                [x (ir-intersect* er lhs)])
           (and (not (ir-undefined? x)) (cons d x)))))
  (define edges (filter values (map live (if (= 2 (length ss)) ss '()))))
  (unless (null? edges)
    (define-values (code a b) (handler st g))
    (when (and code (range-ssa? st a) (range-ssa? st b))
      (for ([e (in-list edges)])
        (record-edge! r bb (car e) (op1-op2-relation code (cdr e)) a b)))
    (for ([v (in-list (sort (hash-keys (exports r bb)) <))])
      (define name (name-of r v))
      (when (eq? (type-code st (tree-type name)) 'boolean_type)
        (define did (def-id r name))
        (define dg (and did (not (mfn-phi? (R-m r) did)) (stmt r did)))
        (define-values (dcode d1 d2) (if dg (handler st dg) (values #f #f #f)))
        (when (and dcode (range-ssa? st d1) d2 (range-ssa? st d2))
          (for ([e (in-list edges)])
            (define x (gori-edge-range r bb (car e) name (ranger-q r)))
            (when (and x (not (ir-undefined? x)) (ir-singleton x))
              (record-edge! r bb (car e) (op1-op2-relation dcode x) d1 d2))))))))

;; fold_using_range::relation_fold_and_or: X = C1 & C2 (or |) of two
;; comparisons of the same two names folds by their relations
(define (relation-fold-and-or r g src x)
  (define st (st-of r))
  (define code (and (gassign? g) (gassign-code g)))
  (define is-and (memq code '(bit_and_expr truth_and_expr)))
  (define (bool? t) (eq? (type-code st (tree-type t)) 'boolean_type))
  (define (deps n)
    (define did (def-id r n))
    (define dg (and did (not (mfn-phi? (R-m r) did)) (stmt r did)))
    (define-values (c a b) (if dg (handler st dg) (values #f #f #f)))
    (and c (range-ssa? st a) b (range-ssa? st b) (list c a b)))
  (cond
    [(not (and (oracle r) (src-q-gori? src))) x]
    [(or (ir-undefined? x) (ir-singleton x)) x]
    [(not (or is-and (memq code '(bit_ior_expr truth_or_expr)))) x]
    [else
     (define lhs (gassign-lhs g)) (define s1 (gassign-rhs1 g)) (define s2 (gassign-rhs2 g))
     (define h1 (and (range-ssa? st s1) s2 (range-ssa? st s2) lhs (bool? lhs) (bool? s1) (bool? s2) (deps s1)))
     (define h2 (and h1 (deps s2)))
     (cond
       [(not (and h1 h2)) x]
       ;; HONOR_NANS
       [(frange-type? st (tree-type (cadr h1))) x]
       [else
        (define reverse
          (cond
            [(and (ssa-name=? (cadr h1) (cadr h2)) (ssa-name=? (caddr h1) (caddr h2))) #f]
            [(and (ssa-name=? (cadr h1) (caddr h2)) (ssa-name=? (caddr h1) (cadr h2))) #t]
            [else 'none]))
        (define bt (tinfo st (boolean-type st)))
        (define rel1 (op1-op2-relation (car h1) (range-true bt)))
        (define rel2* (op1-op2-relation (car h2) (range-true bt)))
        (cond
          [(eq? reverse 'none) x]
          [(or (eq? rel1 'varying) (eq? rel2* 'varying)) x]
          [else
           (define rel2 (if reverse (rel-negate rel2*) rel2*))
           (define t (tinfo st (tree-type lhs)))
           (cond
             [(and is-and (eq? (rel-intersect rel1 rel2) 'undefined)) (ir-set t 0 0)]
             [(and (not is-and) (eq? (rel-union rel1 rel2) 'varying)) (ir-set t 1 1)]
             [else x])])])]))

;; gori_compute::edge_range_p with the range query Q -> irange or #f
(define (gori-edge-range r src dest name q)
  (define-values (gid lhs) (outgoing-edge-range r src dest))
  (cond
    [(not gid) #f]
    [(export? r name src)
     (define x (compute-operand-range r gid lhs name (stmt-src r gid q)))
     (and x (if (or (frange? x) (equal? (ti-type (irange-ti x)) (tree-type name))) x (ro-fold (st-of r) 'nop_expr (tree-type name) x (ir-varying (tinfo (st-of r) (tree-type name))))))]
    [(may-recompute? r name src)
     (fold-stmt r (def-id r name) (edge-src r src dest q) #f)]
    [else #f]))

;; ------------------------------------------------------------
;; range queries: Q = (vector range-of-expr range-on-edge)
;; ------------------------------------------------------------

(define (q-expr q) (vector-ref q 0))
(define (q-edge q) (vector-ref q 1))

;; fur_stmt: operands at statement SID through Q (GORI?: the path
;; query's jt_fur_source)
(define (stmt-src r sid q [gori? #f])
  (define bb (and sid (bb-of r sid)))
  (define kind (q-kind q))
  (src-q (lambda (x) ((q-expr q) x sid))
         (lambda (x s d) ((q-edge q) s d x))
         #f gori?
         (cond
           ;; the ranger and its cache share the dom_oracle
           [(and (eq? kind 'oracle) (oracle r)) (lambda (a b) (rel-at r bb a b))]
           ;; the global query: the default oracle
           [(and (eq? kind 'global) (oracle r)) (lambda (a b) 'varying)]
           [else same-names])
         bb #f
         (and (eq? kind 'oracle) (oracle r))))
;; fur_edge: operands on an edge
(define (edge-src r s d q)
  (src-q (lambda (x) ((q-edge q) s d x))
         (lambda (x s2 d2) ((q-edge q) s2 d2 x))
         #f #f
         ;; fur_edge: fur_source's query_relation, no relation
         (if (oracle r) (lambda (a b) 'varying) same-names)
         #f #f
         (and (eq? (q-kind q) 'oracle) (oracle r))))
;; a query vector's relation oracle: 'oracle (the ranger, its cache),
;; 'global (the global query) or 'none (the path query: its path oracle
;; is not ported)
(define (q-kind q) (if (> (vector-length q) 2) (vector-ref q 2) 'none))
(define (global-q r)
  (vector (lambda (x sid) (global-range-of r x))
          (lambda (s d x) (global-range-of r x))
          'global))
(define (global-range-of r x)
  (define st (st-of r))
  (cond
    [(range-ssa? st x) (gimple-range-global st (R-fndecl r) x)]
    [else (tree-range st x)]))

;; ------------------------------------------------------------
;; fold_using_range
;; ------------------------------------------------------------

;; -> irange (or #f when the statement has no supported range)
(define (fold-stmt r sid src name0)
  (define st (st-of r))
  (define g (stmt r sid))
  (define name (or name0 (let ([l (stmt-lhs g)]) (and l (ssa-name? l) l))))
  (define res
    (cond
      [(and (gassign? g) (eq? (gassign-code g) 'addr_expr)) (range-of-address r g src)]
      [(and (gassign? g) (memq (gassign-code g) '(realpart_expr imagpart_expr))
            (integral-type-p st (tree-type (gassign-lhs g))))
       (range-of-part r g)]
      [(handler? st g) (range-of-range-op r g src)]
      [(gphi? g) (range-of-phi r sid g src)]
      [(and (gassign? g) (eq? (gassign-code g) 'cond_expr)) (range-of-cond-expr r g src)]
      ;; gimple_range_op_handler::maybe_builtin_call (GCC >= 13): a call
      ;; whose fnspec returns its first argument folds to that argument's
      ;; range (cfn_pass_through_arg1)
      [(and (gcall? g) (pass-through-arg r g)) => (lambda (a) ((src-q-operand src) a))]
      [(and (gcall? g) (float-call-range r g src)) => values]
      [(and (gcall? g) (builtin-call-range r g src)) => values]
      [(gcall? g) (range-of-call r g)]
      [else #f]))
  (cond
    [(not res)
     (and name (range-ssa? st name) (gimple-range-global st (R-fndecl r) name))]
    [(frange? res) res]
    [else
     (define t (irange-ti res))
     (define res1
       ;; fold_stmt: a VARYING integral result of a non-negative statement
       ;; (GCC >= 13; GCC 12 has it only for calls, range_of_call)
       (if (and (>= (major r) 13) (ir-varying? res) (integral-type-p st (ti-type t)) (stmt-nonnegative? r g 0))
           (ir-nonnegative t)
           res))
     (cond
       [(ir-undefined? res1) res1]
       [(and name (not (equal? (tree-type name) (ti-type t))))
        (if (supported-type? st (tree-type name))
            (ro-fold st 'nop_expr (tree-type name) res1 (ir-varying (tinfo st (tree-type name))))
            res1)]
       [else res1])]))

;; fold_using_range::range_of_cond_expr: the arms narrowed by
;; condexpr-adjust, then the chosen arm when the condition's range is a
;; singleton, else the union of the arms
(define (range-of-cond-expr r g src)
  (define st (st-of r))
  (define type (tree-type (gassign-lhs g)))
  (cond
    [(not (supported-type? st type)) #f]
    [else
     (define cnd (gassign-rhs1 g))
     (define cr (and (or (ssa-name? cnd) (eq? (tree-code cnd) 'integer_cst)) ((src-q-operand src) cnd)))
     (define r10 ((src-q-operand src) (gassign-rhs2 g)))
     (define r20 ((src-q-operand src) (gassign-rhs3 g)))
     (define-values (r1 r2) (if (and r10 r20) (condexpr-adjust r g src r10 r20) (values r10 r20)))
     (cond
       [(not (and r1 r2)) #f]
       [(and cr (not (frange? cr)) (not (ir-undefined? cr)) (ir-singleton cr))
        => (lambda (v) (if (zero? v) r2 r1))]
       [else (let-values ([(u _c) (ir-union r1 r2)]) u)])]))

;; condexpr_adjust (GCC 12 gori_compute, GCC >= 13 fold_using_range):
;; for COND ? OP1 : OP2 where COND compares one SSA name C with a value
;; (GCC 12: the comparison is COND itself; GCC >= 13: COND's defining
;; statement), solve C on the true and false outcomes (op1_range /
;; op2_range of the comparison, intersected with C's range) and, when an
;; arm is an SSA name in C's def chain, intersect its range with
;; compute_operand_range of C's definition for that outcome.  Only a
;; source with a GORI (fur_depend, the path query) adjusts.  C itself is
;; not in its own chain, so an arm equal to C is not narrowed.
(define (condexpr-adjust r g src r1 r2)
  (define st (st-of r))
  (define op1 (gassign-rhs2 g)) (define op2 (gassign-rhs3 g))
  (define ssa1 (and (range-ssa? st op1) op1))
  (define ssa2 (and (range-ssa? st op2) op2))
  (define cnd (gassign-rhs1 g))
  ;; the comparison: (values code operand0 operand1) or #f
  (define-values (code ca cb)
    (cond
      [(not (src-q-gori? src)) (values #f #f #f)]
      [(not (or ssa1 ssa2)) (values #f #f #f)]
      [(< (major r) 13)
       (if (eq? (tree-code-class st (tree-code cnd)) 'tcc_comparison)
           (values (tree-code cnd) (tree-operand cnd 0) (tree-operand cnd 1))
           (values #f #f #f))]
      [(ssa-name? cnd)
       (define d (def-id r cnd))
       (define dg (and d (not (mfn-phi? (R-m r) d)) (stmt r d)))
       (if (and dg (gassign? dg) (eq? (tree-code-class st (gassign-code dg)) 'tcc_comparison))
           (values (gassign-code dg) (gassign-rhs1 dg) (gassign-rhs2 dg))
           (values #f #f #f))]
      [else (values #f #f #f)]))
  (define type (and code (tree-type ca)))
  (define float? (and type (float-ti? st type)))
  (define c1 (and code (range-ssa? st ca) ca))
  (define c2 (and code (range-ssa? st cb) cb))
  (cond
    [(not code) (values r1 r2)]
    ;; value_range::supports_type_p (GCC 12: range_op_handler for an
    ;; integral or pointer type) and range_compatible_p
    [(not (if (< (major r) 13)
              (or (integral-type-p st type) (pointer-type-p st type))
              (supported-type? st type)))
     (values r1 r2)]
    [(not (and (= (type-precision* st type) (type-precision* st (tree-type cb)))
               (eq? (type-unsigned?* st type) (type-unsigned?* st (tree-type cb)))))
     (values r1 r2)]
    ;; exactly one SSA name in the condition
    [(eq? (and c1 #t) (and c2 #t)) (values r1 r2)]
    [else
     (define cl ((src-q-operand src) ca))
     (define cr ((src-q-operand src) cb))
     (define cond-name (or c1 c2))
     (define def (def-id r cond-name))
     (define bt (tinfo st (boolean-type st)))
     (define (solve lhs)
       (cond
         [(not (and cl cr)) #f]
         [float? (and (frange? cl) (frange? cr) (fr-op-range st code type lhs (if c1 cr cl) 'varying (not c1)))]
         [(or (frange? cl) (frange? cr)) #f]
         [c1 (ro-op1 st code type lhs cr)]
         [else (ro-op2 st code type lhs cl)]))
     (define f0 (solve (range-false bt)))
     (define t0 (and f0 (solve (range-true bt))))
     (cond
       [(not (and f0 t0)) (values r1 r2)]
       [else
        (define own (if c1 cl cr))
        (define cond-false (ir-intersect* f0 own))
        (define cond-true (ir-intersect* t0 own))
        (define (narrow x ssa lhs)
          (define tmp (and ssa def (in-chain? r ssa cond-name) (compute-operand-range r def lhs ssa src)))
          (if tmp (ir-intersect* x tmp) x))
        (define r1* (narrow r1 ssa1 cond-true))
        (define r2* (narrow r2 ssa2 cond-false))
        (values r1* r2*)])]))
(define (ir-intersect* a b) (let-values ([(x _c) (ir-intersect a b)]) x))

(define (range-of-range-op r g src)
  (define st (st-of r))
  (define-values (code a b) (handler st g))
  (define type (stmt-range-type st g))
  (define lhs (stmt-lhs g))
  (define range1 ((src-q-operand src) a))
  (define bb (src-q-bb src))
  ;; fur_depend::register_relation of LHS with an operand
  (define (register-lhs! which x r1 r2 rel)
    (define op (if (= which 1) a b))
    (cond
      [(and lhs (jt-src? src) (range-ssa? st op))
       ((jt-src-rec src) (lhs-op-relation st code which x r1 r2 rel) lhs op)]
      [(and lhs (src-q-reg? src) bb (range-ssa? st op))
       (record-stmt! r bb g (lhs-op-relation st code which x r1 r2 rel) lhs op)]))
  ;; a GIMPLE_COND: register_outgoing_edges
  (define (register-cond! x)
    (when (and (not lhs) (gcond? g) (src-q-reg? src) bb (not (frange? x)))
      (register-outgoing-edges! r bb g x)))
  (cond
    [(frange? range1)
     ;; range-op-float: the unary identity, negate and abs, the ordered
     ;; comparisons; VARYING for the operators not ported
     (define range2 (and b ((src-q-operand src) b)))
     (define rel (if (and b range2) ((src-q-rel src) a b) 'varying))
     (define x
       (or (cond
             [(and b (frange? range2) (eq? (tree-code-class st code) 'tcc_comparison))
              (fr-fold-compare st code type range1 range2 rel)]
             [(and b (frange? range2) (float-ti? st type))
              (fr-fold-binary st code type range1 range2 rel)]
             [b #f]
             [(fr-fold-unary st code type range1) => values]
             ;; range_operator::fold_range's default with a VARYING op2
             [(float-ti? st type) (fr-fold-binary st code type range1 (fr-varying type))]
             [else #f])
           (ir-varying (tinfo st type))))
     (when (and lhs (src-q-dep src))
       (when (range-ssa? st a) ((src-q-dep src) lhs a))
       (when (and b (range-ssa? st b)) ((src-q-dep src) lhs b)))
     (when b (register-cond! x))
     x]
    [(and (not b) (float-ti? st type))
     ;; an integer operand converted to a float type (not ported)
     (when (and lhs (src-q-dep src) (range-ssa? st a)) ((src-q-dep src) lhs a))
     (ir-varying (tinfo st type))]
    [(not b)
     (define x (ro-fold st code type range1 (ir-varying (tinfo st type))))
     (when (and lhs (src-q-dep src) (range-ssa? st a)) ((src-q-dep src) lhs a))
     (register-lhs! 1 x range1 range1 'varying)
     x]
    [else
     (define range2 ((src-q-operand src) b))
     (define rel ((src-q-rel src) a b))
     (define x0 (ro-fold st code type range1 range2 rel))
     (define x (if (frange? x0) x0 (relation-fold-and-or r g src x0)))
     (when (and lhs (src-q-dep src)) ((src-q-dep src) lhs a) ((src-q-dep src) lhs b))
     (register-lhs! 1 x range1 range2 rel)
     (register-lhs! 2 x range1 range2 rel)
     (register-cond! x)
     x]))

;; GCC 12 DOM: evrp_range_analyzer::record_ranges_from_phis.  A PHI with
;; a predecessor not yet visited by the dominator walk (a back edge) is
;; VARYING; otherwise extract_range_from_phi_node unions the arguments'
;; lattice values, their ranges at the definitions (the edge refinements
;; of the ranger do not apply; the conditions the walk has pushed are not
;; modelled)
(define ranger-evrp-phis? (make-parameter #f))

;; range_of_phi's SCEV refinement (scev_initialized_p: the strlen pass):
;; #f, or NAME -> #f or (vector init step dir nit) from the pass's SCEV
;; (get_scev_info: the PHI's evolution in its innermost loop, an affine
;; one that does not wrap, DIR 'grows / 'decreases, NIT the loop's
;; max_loop_iterations or #f)
(define ranger-loop-info (make-parameter #f))

;; induction_variable_may_overflow_p
(define (iv-may-overflow? t step nit)
  (define m (* step nit))
  (or (< m (ti-min t)) (> m (ti-max t))
      (and (not (ti-uns t)) (not (eq? (> m 0) (> step 0))))))
;; the loop range of a PHI (fold_using_range::range_of_ssa_name_with_loop_info):
;; 15.2 range_of_var_in_loop, 12.5 bounds_of_var_in_loop; #f for varying
(define (phi-loop-range st t info opnd v15?)
  (define-values (init step dir nit) (values (vector-ref info 0) (vector-ref info 1) (vector-ref info 2) (vector-ref info 3)))
  (define (wrap v) (if (ti-uns t) (modulo v (add1 (ti-max t))) v))
  (define (fits? v) (and (>= v (ti-min t)) (<= v (ti-max t))))
  (define rinit (opnd init))
  (define rstep (opnd step))
  (cond
    [(not (and rinit rstep (irange? rinit) (irange? rstep))) #f]
    ;; 12.5: an invariant evolution is its value
    [(eq? dir 'const) (and (ir-singleton rinit) rinit)]
    [v15?
     (define i0 (ir-singleton rinit)) (define s0 (ir-singleton rstep))
     (define end
       (cond
         [(and i0 s0 nit (not (iv-may-overflow? t s0 nit)))
          (define v (+ i0 (* nit s0)))
          (cond [(fits? v) (ir-const t v)]
                [(ti-uns t) (ir-const t (wrap v))]
                [else (ir-varying t)])]
         [else (ir-varying t)]))
     ;; range_from_loop_direction
     (cond
       [(or (ir-undefined? rinit) (ir-undefined? end)) #f]
       [(eq? dir 'grows) (if (> (ir-lower rinit) (ir-upper end)) #f (ir-set t (ir-lower rinit) (ir-upper end)))]
       [else (if (> (ir-lower end) (ir-upper rinit)) #f (ir-set t (ir-lower end) (ir-upper rinit)))])]
    [else
     ;; bounds_of_var_in_loop: INIT / STEP replaced by a singleton range,
     ;; a symbolic STEP gives up; the estimated iteration count bounds the
     ;; far end when INIT is a constant or has a single range
     (define s0 (ir-singleton rstep))
     (define init-single? (and (not (ir-undefined? rinit)) (not (ir-varying? rinit)) (= 1 (ir-num-pairs rinit))))
     (cond
       [(not s0) #f]
       [else
        (define-values (tmin tmax)
          (let ()
            (cond
              [(and nit init-single?
                    (let ([w (* s0 nit)]) (and (fits? w) (or (ti-uns t) (eq? (> w 0) (> s0 0))))))
               (define w (* s0 nit))
               (define lo (+ (ir-lower rinit) w)) (define hi (+ (ir-upper rinit) w))
               (cond
                 [(not (and (fits? lo) (fits? hi))) (values (ti-min t) (ti-max t))]
                 [(and (eq? dir 'decreases) (>= lo (ir-lower rinit))) (values #f #f)]
                 [(and (eq? dir 'grows) (<= hi (ir-upper rinit))) (values #f #f)]
                 [else (values lo hi)])]
              [else (values (ti-min t) (ti-max t))])))
        (cond
          [(not tmin) #f]
          [(eq? dir 'decreases) (if (> tmin (ir-upper rinit)) #f (ir-set t tmin (ir-upper rinit)))]
          [else (if (> (ir-lower rinit) tmax) #f (ir-set t (ir-lower rinit) tmax))])])]))
(define (range-of-phi r sid g src)
  (if (ranger-evrp-phis?) (range-of-phi/evrp r sid g) (range-of-phi* r sid g src)))
(define (range-of-phi/evrp r sid g)
  (define st (st-of r))
  (define def (gphi-result g))
  (define type (tree-type def))
  (cond
    [(not (supported-type? st type)) #f]
    [else
     (define t (tinfo st type))
     (define bb (bb-of r sid))
     (cond
       [(for/or ([a (in-pvector (gphi-args g))]) (or (= (car a) bb) (dominated-by? r (car a) bb))) (ir-varying t)]
       [else
        (for/fold ([acc (ir-undefined t)]) ([a (in-pvector (gphi-args g))])
          (define arg (cdr a))
          (define ar (cond
                       [(and (ssa-name? arg) (ssa-name=? arg def)) (ir-undefined t)]
                       [(and (ssa-name? arg) (range-ssa? st arg)) (range-of-stmt-name r arg)]
                       [else (or (tree-range st arg) (ir-varying t))]))
          (if (or (not ar) (ir-undefined? ar)) acc (let-values ([(u _c) (ir-union acc (ir-cast-type ar t))]) u)))])]))
(define (range-of-phi* r sid g src)
  (define st (st-of r))
  (define def (gphi-result g))
  (define type (tree-type def))
  (define base (range-of-phi-args r sid g src))
  ;; SCEV: intersect with the loop range (non-pointer PHIs in a loop)
  (define info (let ([f (ranger-loop-info)]) (and f base (irange? base) (not (pointer-type-p st type)) (f def))))
  (cond
    [(not info) base]
    [else
     (define lr (phi-loop-range st (tinfo st type) info (lambda (x) ((src-q-operand src) x)) (>= (major r) 13)))
     (if lr (let-values ([(y _c) (ir-intersect base lr)]) y) base)]))
(define (range-of-phi-args r sid g src)
  (define st (st-of r))
  (define def (gphi-result g))
  (define type (tree-type def))
  (cond
    [(not (supported-type? st type)) #f]
    [else
     (define t (tinfo st type))
     (define bb (bb-of r sid))
     (define orc (src-q-orc src))
     (let/ec return
       ;; an argument equivalent to the PHI result on its edge adds to
       ;; EQV instead (used when every argument is one)
       (define-values (acc eqv single seen?)
         (for/fold ([acc (ir-undefined t)] [eqv (ir-undefined t)] [single #f] [seen? #f]) ([a (in-pvector (gphi-args g))])
           (define arg (cdr a))
           (cond
             [(and (ssa-name? arg) (ssa-name=? arg def)) (values acc eqv single seen?)]
             [else
              (define ar ((src-q-phi-operand src) arg (car a) bb))
              (define equiv? (and orc (not (ir-undefined? ar)) (eq? (rel-on-edge r (car a) bb arg def) 'eq)))
              (define acc1 (if (or (ir-undefined? ar) equiv?) acc (let-values ([(u _c) (ir-union acc ar)]) u)))
              (define eqv1 (if equiv? (let-values ([(u _c) (ir-union eqv ar)]) u) eqv))
              (when (and (not (ir-undefined? ar)) (src-q-dep src) (range-ssa? st arg)) ((src-q-dep src) def arg))
              (define single1 (cond [(not seen?) arg] [(and single (equal? single arg)) single] [else #f]))
              (when (and (ir-varying? acc1) (not single1)) (return acc1))
              (values acc1 eqv1 single1 #t)])))
       (define acc* (if (and (ir-undefined? acc) (not (ir-undefined? eqv))) eqv acc))
       (cond
         [(and single (range-ssa? st single))
          ;; the PHI result equals SINGLE unless the PHI's block dominates
          ;; an incoming edge of it (PR 108139, 109462)
          (when (and (src-q-reg? src)
                     (not (for/or ([a (in-pvector (gphi-args g))])
                            (and (equal? (cdr a) single) (dominated-by? r (car a) bb)))))
            (record-stmt! r bb g 'eq def single))
          acc*]
         [(and single (not (ssa-name? single)))
          (define ar ((src-q-operand src) single))
          (if (ir-singleton ar) ar acc*)]
         [else acc*]))]))

;; the first argument of a call cfn_pass_through_arg1 applies to, or #f
;; (the lhs and the argument of a supported type; GORI's op1_range through
;; it is not modelled)
(define (pass-through-arg r g) (pass-through-arg/st (st-of r) g))
(define (pass-through-arg/st st g)
  (define lhs (gcall-lhs g))
  (define args (gcall-args g))
  (and (>= (gcc-major-version st) 13) lhs (> (pvector-length args) 0)
       (supported-type? st (tree-type lhs))
       (supported-type? st (tree-type (pvector-ref args 0)))
       (let ([spec (call-fnspec st g)])
         (and (fnspec-known? spec) (eqv? (fnspec-returns-arg spec) 0)))
       (pvector-ref args 0)))

;; GCC >= 13 gimple_range_op_handler of a call with a float result:
;; cfn_copysign (ABS of the first argument, negated or united with its
;; negation by the sign bit of the second); the other float operators
;; (cfn_sqrt, cfn_sincos) are not ported and give VARYING.  #f for a
;; call without a handler
(define (float-call-range r g src)
  (define st (st-of r))
  (define lhs (gcall-lhs g))
  (define ty (and lhs (tree-type lhs)))
  (define ops (if (and ty (float-ti? st ty)) (call-range-op-operands r g) '()))
  (define (dep! x) (when (and (src-q-dep src) (range-ssa? st x)) ((src-q-dep src) lhs x)))
  (cond
    [(null? ops) #f]
    [(and (= 2 (length ops)) (regexp-match? #px"^BUILT_IN_COPYSIGN" (call-range-code st g)))
     (define lh ((src-q-operand src) (car ops)))
     (define rh ((src-q-operand src) (cadr ops)))
     (for-each dep! ops)
     (cond
       [(not (and (frange? lh) (frange? rh))) (fr-varying ty)]
       [else
        (define a (fr-fold-unary st 'abs_expr ty lh))
        (define n (fr-fold-unary st 'negate_expr ty a))
        (case (fr-signbit rh)
          [(neg) n]
          [(pos) a]
          [else (let-values ([(u _c) (fr-union a n)]) u)])])]
    ;; cfn_sqrt with darwin's libm_function_max_error (~0U: no bound on
    ;; the error): a known NaN or a negative argument gives a NaN, else
    ;; VARYING, without NaN for an argument that is not a NaN nor below 0
    ;; (CASE_CFN_SQRT and CASE_CFN_SQRT_FN: the _FloatN forms too)
    [(regexp-match? #px"^BUILT_IN_SQRT(F|L|F16|F32|F64|F128|F32X|F64X|F128X)?$" (or (call-range-code st g) ""))
     (define lh ((src-q-operand src) (car ops)))
     (for-each dep! ops)
     (cond
       [(not (frange? lh)) (fr-varying ty)]
       [(fr-undefined? lh) (fr-varying ty)]
       [(or (fr-known-nan? lh) (rv-compare 'lt_expr (frange-max lh) (rv 'zero #t 0 #f))) (fr-set-nan ty)]
       [(and (not (fr-maybe-nan? lh)) (not (rv-compare 'lt_expr (frange-min lh) (rv 'zero #f 0 #f))))
        (fr-clear-nan (fr-varying ty))]
       [else (fr-varying ty)])]
    [else (for-each dep! ops) (fr-varying ty)]))

;; the ranges of the bit-counting built-ins: GCC 15's gimple-range-op.cc
;; (cfn_ffs, cfn_popcount, cfn_clz, cfn_ctz, cfn_clrsb, cfn_parity; an
;; undefined argument folds to VARYING) and GCC 12's
;; fold_using_range::range_of_builtin_call (no popcount bitmask
;; refinement; an undefined argument still gives a range).  Calls of
;; built-in (not internal) functions only; #f for any other call
(define (builtin-call-range r g src)
  (define st (st-of r))
  (define code (call-range-code st g))
  (define lhs (gcall-lhs g))
  (define args (gcall-args g))
  (define (is? rx) (and code (regexp-match? rx code)))
  (define kind
    (cond
      [(not (and code lhs (> (pvector-length args) 0) (supported-type? st (tree-type lhs)))) #f]
      ;; .CLZ / .CTZ with the value at zero: op_cfn_c[lt]z_internal (not ported)
      [(and (gcall-internal? g) (> (pvector-length args) 1)) #f]
      [(is? #px"^BUILT_IN_FFS(L|LL|IMAX|G)?$") 'ffs]
      [(is? #px"^BUILT_IN_POPCOUNT(L|LL|IMAX|G)?$") 'popcount]
      [(is? #px"^BUILT_IN_CLZ(L|LL|IMAX|G)?$") 'clz]
      [(is? #px"^BUILT_IN_CTZ(L|LL|IMAX|G)?$") 'ctz]
      [(is? #px"^BUILT_IN_CLRSB(L|LL|IMAX|G)?$") 'clrsb]
      [(is? #px"^BUILT_IN_PARITY(L|LL|IMAX|G)?$") 'parity]
      [else #f]))
  (and kind
       (let ()
         (define v15? (>= (major r) 13))
         (define t (tinfo st (tree-type lhs)))
         (define arg (pvector-ref args 0))
         (define at (tinfo st (tree-type arg)))
         (define prec (ti-prec at))
         (define lh ((src-q-operand src) arg))
         (define undef? (ir-undefined? lh))
         (define (set lo hi) (ir-set t lo hi))
         (define (floor-log2 v) (sub1 (integer-length (to-pattern v prec))))   ; -1 for 0
         (define (has-zero?) (ir-contains? lh 0))
         ;; range_cast to the unsigned type: its upper bound
         (define (unsigned-upper)
           (define negs (for/list ([p (in-list (irange-pairs lh))] #:when (< (car p) 0)) (min (cdr p) -1)))
           (if (pair? negs) (+ (apply max negs) (arithmetic-shift 1 prec)) (ir-upper lh)))
         (define (ffs-range)
           (define mini (if (has-zero?) 0 1))
           (define maxi (if undef? prec (add1 (floor-log2 (unsigned-upper)))))
           (set mini maxi))
         (cond
           [(and v15? undef? (not (eq? kind 'parity))) (ir-varying t)]
           [(eq? kind 'parity) (set 0 1)]
           [(eq? kind 'clrsb) (set 0 (sub1 prec))]
           [(eq? kind 'ffs) (ffs-range)]
           [(eq? kind 'popcount)
            (cond
              [(not v15?) (ffs-range)]
              [else
               (define bm (ir-get-bitmask lh))              ; (mask . value)
               (define (popcount x) (let loop ([x x] [n 0]) (if (zero? x) n (loop (arithmetic-shift x -1) (+ n (bitwise-and x 1))))))
               (define high (popcount (bitwise-ior (car bm) (cdr bm))))
               (cond
                 [(ir-singleton lh) (set high high)]
                 [else
                  (define low (popcount (bitwise-and (cdr bm) (bitwise-not (car bm)))))
                  (define-values (x _c) (ir-intersect (ffs-range) (ir-set t low high)))
                  x])])]
           [undef? (set 0 (sub1 prec))]                 ; GCC 12: the initial [0, prec - 1]
           [(eq? kind 'clz)
            (define lo (ir-lower lh))
            (define-values (mini maxi)
              (cond
                [(> lo 0) (values 0 (- prec 1 (floor-log2 lo)))]
                [else (values 0 (sub1 prec))]))
            (define mx (to-pattern (ir-upper lh) prec))
            (set (if (zero? mx) mini (- prec 1 (floor-log2 mx))) maxi)]
           [(eq? kind 'ctz)
            (define mx (to-pattern (ir-upper lh) prec))
            (set 0 (if (zero? mx) (sub1 prec) (floor-log2 mx)))]
           [else #f]))))

(define (range-of-call r g)
  (define st (st-of r))
  (define lhs (gcall-lhs g))
  (define type (and lhs (tree-type lhs)))
  (cond
    [(not (and type (supported-type? st type))) #f]
    [else
     (define t (tinfo st type))
     ;; a float result: gimple_stmt_nonnegative_warnv_p as
     ;; tree_expr_nonnegative_p of the lhs ('unknown counts as no)
     (define nonneg?
       (if (fti? t)
           (eq? #t (tree-expr-nonnegative st lhs (lambda (x) (let ([id (def-id r x)]) (and id (stmt r id))))))
           (stmt-nonnegative? r g 0)))
     (define x (if nonneg? (ir-nonnegative t) (ir-varying t)))
     (if (range-ssa? st lhs)
         (let-values ([(y _c) (ir-intersect x (gimple-range-global st (R-fndecl r) lhs))]) y)
         x)]))

(define (range-of-address r g src)
  (define st (st-of r))
  (define t (tinfo st (tree-type (gassign-lhs g))))
  (define e (gassign-rhs1 g))
  (define base (let loop ([x (tree-operand e 0)]) (if (handled-component-p x) (loop (tree-operand x 0)) x)))
  (cond
    [(and (eq? (tree-code base) 'mem_ref) (ssa-name? (tree-operand base 0)))
     (define p ((src-q-operand src) (tree-operand base 0)))
     ;; get_inner_reference: a constant offset when no variable index or
     ;; size is involved (the extent's max size is its size)
     (define-values (_b bitpos size max-size) (get-ref-base-and-extent st (tree-operand e 0)))
     (define off (and bitpos (eqv? size max-size) (+ (* 8 (integer-cst-value (tree-operand base 1))) bitpos)))
     (cond
       ;; &X->a is X
       [(and off (= off 0)) (ir-cast-type p t)]
       ;; -fdelete-null-pointer-checks, pointers do not wrap: a non-NULL
       ;; pointer stays non-NULL, and so does a non-zero constant offset
       [(or (ir-undefined? p) (not (ir-contains? p 0))) (ir-nonzero t)]
       [off (ir-nonzero t)]
       [else (ir-varying t)])]
    ;; "= &a": tree_single_nonzero_warnv_p
    [(address-nonzero? st e) (ir-nonzero t)]
    [else (ir-varying t)]))

;; REALPART_EXPR / IMAGPART_EXPR: range-op's op_unknown (VARYING), then
;; gimple_range_adjustment: the IMAGPART of an .ADD / SUB / MUL_OVERFLOW
;; (GCC 15 also .UADDC / .USUBC) or .ATOMIC_COMPARE_EXCHANGE result is a
;; boolean VARYING cast to the lhs type (range_cast)
(define (range-of-part r g)
  (define st (st-of r))
  (define t (tinfo st (tree-type (gassign-lhs g))))
  (define x (tree-operand (gassign-rhs1 g) 0))
  (define d (and (ssa-name? x) (let ([id (def-id r x)]) (and id (stmt r id)))))
  (define ifn (and d (gcall? d) (gcall-internal? d) (gcall-fn d) (tree-attr (gcall-fn d) 'internal-fn #f)))
  (cond
    [(and (eq? (gassign-code g) 'imagpart_expr) ifn
          (member ifn (append '("ADD_OVERFLOW" "SUB_OVERFLOW" "MUL_OVERFLOW" "ATOMIC_COMPARE_EXCHANGE")
                              (if (>= (major r) 13) '("UADDC" "USUBC") '()))))
     ;; range_cast of [0, 1] (a 1-bit signed type: [-1, 0])
     (ro-fold st 'nop_expr (ti-type t) (ir-varying (tinfo st (boolean-type st))) (ir-varying t))]
    ;; a COMPLEX_CST definition: the part's value (GCC 15: the IMAGPART only
    ;; of an INTEGER_TYPE element)
    [(and d (gassign? d) (eq? (gassign-code d) 'complex_cst) (eq? (tree-code (gassign-rhs1 d)) 'complex_cst)
          (or (eq? (gassign-code g) 'realpart_expr) (< (major r) 13)
              (eq? (type-code st (type-type st (tree-type (gassign-rhs1 d)))) 'integer_type)))
     (define part (tree-attr (gassign-rhs1 d) (if (eq? (gassign-code g) 'realpart_expr) 'real 'imag)))
     (if (and part (eq? (tree-code part) 'integer_cst))
         (let ([v (integer-cst-value part)]) (ir-set t v v))
         (ir-varying t))]
    [else (ir-varying t)]))

;; gimple_stmt_nonnegative_warnv_p (the syntactic subset)
(define (stmt-nonnegative? r g depth)
  (define st (st-of r))
  (define (nonneg-tree t d)
    (cond
      [(not t) #f]
      [(type-unsigned?* st (tree-type t)) (not (pointer-type-p st (tree-type t)))]
      [(eq? (tree-code t) 'integer_cst) (>= (integer-cst-value t) 0)]
      [(ssa-name? t)
       (define id (def-id r t))
       (and id (< d PARAM-NONNEG-DEPTH) (stmt-nonnegative? r (stmt r id) d))]
      [else #f]))
  (cond
    [(gassign? g)
     (define code (gassign-code g))
     (define type (tree-type (gassign-lhs g)))
     (define a (gassign-rhs1 g)) (define b (gassign-rhs2 g))
     (define (rec t) (nonneg-tree t (add1 depth)))
     (cond
       [(and (type-unsigned?* st type) (not (pointer-type-p st type))) #t]
       [(memq code '(lt_expr le_expr gt_expr ge_expr eq_expr ne_expr truth_and_expr truth_or_expr truth_xor_expr truth_not_expr))
        (or (not (= 1 (type-precision* st type))) (type-unsigned?* st type))]
       [(eq? code 'abs_expr) #t]
       [(memq code '(nop_expr convert_expr))
        (define it (tree-type a))
        (cond
          [(and (integral-type-p st it) (type-unsigned?* st it)) (> (type-precision* st type) (type-precision* st it))]
          [(integral-type-p st it) (rec a)]
          [else #f])]
       [(eq? code 'max_expr) (or (rec a) (rec b))]
       [(memq code '(min_expr bit_ior_expr bit_xor_expr trunc_div_expr floor_div_expr ceil_div_expr round_div_expr exact_div_expr))
        (and (rec a) (rec b))]
       [(eq? code 'bit_and_expr) (or (rec a) (rec b))]
       [(eq? code 'mult_expr) (and (equal? a b) (not (type-unsigned?* st type)))]
       [(eq? (gimple-rhs-class st code) 'single) (nonneg-tree a depth)]
       [else #f])]
    [(gphi? g) (for/and ([a (in-pvector (gphi-args g))]) (nonneg-tree (cdr a) (add1 depth)))]
    [else #f]))

;; ------------------------------------------------------------
;; the cache
;; ------------------------------------------------------------

;; temporal_cache
(define (ts r name) (abs (hash-ref (R-stamps r) (ver name) 0)))
(define (always-current? r name) (< (hash-ref (R-stamps r) (ver name) 0) 0))
(define (current? r name)
  (cond
    [(always-current? r name) #t]
    [else
     (define t (ts r name))
     (define d1 (depend1 r name)) (define d2 (depend2 r name))
     (not (or (and d1 (< t (ts r d1))) (and d2 (< t (ts r d2)))))]))
(define (set-timestamp! r name)
  (set-R-time! r (add1 (R-time r)))
  (hash-set! (R-stamps r) (ver name) (R-time r)))
(define (set-always-current! r name v)
  (define t0 (ts r name))
  (define t (if (= t0 0) (begin (set-R-time! r (add1 (R-time r))) (R-time r)) t0))
  (hash-set! (R-stamps r) (ver name) (if v (- t) t)))

;; get_global_range (2 arguments) -> (values range had?)
(define (cache-global r name)
  (define g (hash-ref (R-globals r) (ver name) #f))
  (if g (values g #t) (values (gimple-range-global (st-of r) (R-fndecl r) name) #f)))
;; get_global_range (3 arguments) -> (values range had? current?)
(define (cache-global/current r name)
  (define-values (x had) (cache-global r name))
  (define cur (and had (or (and (ir-singleton x) #t) (current? r name))))
  (unless had (hash-set! (R-globals r) (ver name) x))   ; after inlining: no fold with the global query
  (unless cur (set-always-current! r name #t))
  (values x had cur))

(define (set-global! r name x changed)
  (set-always-current! r name #f)
  (cond
    [(not changed) (unless (current? r name) (set-timestamp! r name))]
    [else
     (define existed (hash-has-key? (R-globals r) (ver name)))
     (hash-set! (R-globals r) (ver name) x)
     (when existed (propagate-updated-value! r name (or (def-bb r name) ENTRY-BB)))
     (when (or (ir-singleton x) (and (pointer-type-p (st-of r) (tree-type name)) (ir-nonzero? x)))
       (set-range-invariant! r name #t))
     (set-timestamp! r name)]))

(define (on-entry r name bb) (hash-ref (R-on-entry r) (cons (ver name) bb) #f))
(define (set-on-entry! r name bb x) (hash-set! (R-on-entry r) (cons (ver name) bb) x))

(define (major r) (gcc-major-version (st-of r)))

;; ------------------------------------------------------------
;; inferred nonzero ranges: GCC >= 13 the infer oracle
;; (gimple-range-infer.cc infer_range_manager with the immediate-use
;; search of enable_ranger), GCC 12 non_null_ref (gimple-range-cache.cc)
;; ------------------------------------------------------------
;;
;; A statement proves a name nonzero when it dereferences it (a MEM_REF
;; or TARGET_MEM_REF base among its loads and stores,
;; walk_stmt_load_store_ops; not for an asm or a clobber); GCC 12 also
;; when it returns it from a returns_nonnull function; a call proves the
;; pointer arguments its function type declares nonnull (get_nonnull_args,
;; GCC 15 nonnull_if_nonzero with a nonzero constant; the positions come
;; from the plugin's attribute values).
;; IFN_ASSUME is not ported (no internal ASSUME calls are imported).

;; get_base_loadstore, restricted to the bases that infer anything
(define (deref-base t)
  (let loop ([t t])
    (cond
      [(not t) #f]
      [(handled-component-p t) (loop (tree-operand t 0))]
      [(memq (tree-code t) '(mem_ref target_mem_ref)) t]
      [else #f])))

;; the SSA names statement G proves nonzero
(define (stmt-nonzero-names r g)
  (define st (st-of r))
  (define (attrs t) (let ([a (and t (type-attr st t 'attributes #f))]) (if (list? a) a '())))
  (cond
    [(gphi? g) '()]
    [else
     (define nonnull-args (if (and (gcall? g) (not (gcall-internal? g))) (call-nonnull-args st g) '()))
     (define bases
       (cond
         [(and (gassign? g) (tree-clobber-p (gassign-rhs1 g))) '()]
         [(and (gassign? g) (eq? (gimple-rhs-class st (gassign-code g)) 'single))
          (list (deref-base (gassign-lhs g)) (deref-base (gassign-rhs1 g)))]
         [(gcall? g) (cons (deref-base (gcall-lhs g)) (for/list ([a (in-pvector (gcall-args g))]) (deref-base a)))]
         [(greturn? g) (list (deref-base (greturn-retval g)))]
         [else '()]))
     (define derefs (for*/list ([b (in-list bases)] #:when b [op (in-value (tree-operand b 0))] #:when (range-ssa? st op)) op))
     (define returned
       (if (and (< (major r) 13) (greturn? g) (greturn-retval g) (ssa-name? (greturn-retval g))
                (member "returns_nonnull" (attrs (tree-type (R-fndecl r)))))
           (list (greturn-retval g))
           '()))
     (append nonnull-args derefs returned)]))

;; get_nonnull_args (tree.cc) of the call's gimple_call_fntype: the
;; arguments of the "nonnull" attributes (1-based positions, their union;
;; one without arguments covers every argument), plus GCC 15's
;; "nonnull_if_nonzero" (POS, POS2) when argument POS2 is a nonzero
;; constant.  -> the pointer SSA names among those arguments
(define (call-nonnull-args st g)
  (define ft (gcall-fntype g))
  (define names (let ([a (and ft (type-attr st ft 'attributes #f))]) (if (list? a) a '())))
  (define vals (let ([v (and ft (type-attr st ft 'attribute-values #f))]) (and (list? v) v)))
  (define args (pvector->list (gcall-args g)))
  (define (positions i)
    (define v (and vals (< i (length vals)) (list-ref vals i)))
    (and (string? v) (for/list ([p (in-list (regexp-split #rx", *" v))]) (string->number (string-trim p)))))
  (define nonnull-specs (for/list ([n (in-list names)] [i (in-naturals)] #:when (equal? n "nonnull")) (positions i)))
  (define (arg k) (and (< k (length args)) (list-ref args k)))
  (define picked
    (cond
      [(null? nonnull-specs) '()]
      [(memq #f nonnull-specs) args]
      [else (for*/list ([ps (in-list nonnull-specs)] [p (in-list ps)] #:when (and p (arg (sub1 p)))) (arg (sub1 p)))]))
  (define if-nonzero
    (for*/list ([i (in-list (for/list ([n (in-list names)] [i (in-naturals)]
                                       #:when (equal? n "nonnull_if_nonzero"))
                              i))]
                [ps (in-value (positions i))]
                #:when (and ps (>= (length ps) 2) (arg (sub1 (car ps))) (arg (sub1 (cadr ps))))
                [a2 (in-value (arg (sub1 (cadr ps))))]
                #:when (and (eq? (tree-code a2) 'integer_cst) (not (zero? (integer-cst-value a2)))))
      (arg (sub1 (car ps)))))
  (for/list ([a (in-list (append picked if-nonzero))]
             #:when (and (ssa-name? a) (pointer-type-p st (tree-type a)) (range-ssa? st a)))
    a))

;; the blocks with a statement that proves NAME nonzero (register_all_uses /
;; non_null_ref::process_name), computed on the first query
(define (infer-blocks r name)
  (define v (ver name))
  (or (hash-ref (R-infer r) v #f)
      (let ([bbs (for/fold ([h (hasheqv)]) ([id (in-list (mfn-imm-uses (R-m r) name))])
                   (define g (stmt r id))
                   (if (for/or ([n (in-list (stmt-nonzero-names r g))]) (ssa-name=? n name))
                       (hash-set h (bb-of r id) #t)
                       h))])
        (hash-set! (R-infer r) v bbs)
        bbs)))

(define (ptr-name? r name) (pointer-type-p (st-of r) (tree-type name)))
(define (nonzero-range r name) (ir-nonzero (tinfo (st-of r) (tree-type name))))

;; infer_range_manager::has_range_p / non_null_ref::non_null_deref_p
(define (infer-has-range? r bb name)
  (and (or (>= (major r) 13) (ptr-name? r name))
       (hash-ref (infer-blocks r name) bb #f)))
;; non_null_deref_p with SEARCH_DOM: BB or a dominator below the
;; definition's immediate dominator
(define (nonnull-deref-dom? r name bb)
  (define db (def-bb r name))
  (define stop (and db (idom r db)))
  (let loop ([b bb])
    (cond
      [(or (not b) (eqv? b stop)) #f]
      [(infer-has-range? r b name) #t]
      [else (loop (idom r b))])))

;; exported: R NAME BB
(define (rg-nonnull-deref-dom? r name bb) (and (ptr-name? r name) (nonnull-deref-dom? r name bb)))

;; maybe_adjust_range (GCC >= 13) / non_null_ref::adjust_range (GCC 12):
;; (values range changed?)
(define (infer-adjust r x name bb [search-dom #f])
  (cond
    [(>= (major r) 13)
     (if (and x (infer-has-range? r bb name)) (ir-intersect x (nonzero-range r name)) (values x #f))]
    [(or (not x) (not (ptr-name? r name)) (ir-undefined? x) (not (= 0 (ir-lower x))) (= 0 (ir-upper x)))
     (values x #f)]
    [(if search-dom (nonnull-deref-dom? r name bb) (infer-has-range? r bb name))
     (let-values ([(y _c) (ir-intersect x (nonzero-range r name))]) (values y #t))]
    [else (values x #f)]))
(define (infer-adjust* r x name bb) (let-values ([(y _c) (infer-adjust r x name bb)]) y))

;; has_abnormal_call_or_eh_pred_edge_p
(define (abnormal-or-eh-pred? r bb)
  (for/or ([p (in-pvector (cfg-preds (cfg r) bb))])
    (let ([e (find-edge (cfg r) p bb)]) (and e (edge-flag? e EDGE-COMPLEX)))))
;; an edge that is neither EH nor abnormal
(define (normal-edge? r src dest)
  (let ([e (find-edge (cfg r) src dest)]) (not (and e (edge-flag? e EDGE-COMPLEX)))))

;; range_of_def
(define (range-of-def r name)
  (define g (hash-ref (R-globals r) (ver name) #f))
  (cond
    [g g]
    [else
     (define id (def-id r name))
     (define s (and id (stmt r id)))
     (if (and s (stmt-lhs s) (ssa-name? (stmt-lhs s)) (ssa-name=? (stmt-lhs s) name))
         (or (fold-stmt r id (stmt-src r id (global-q r)) name) (gimple-range-global (st-of r) (R-fndecl r) name))
         (gimple-range-global (st-of r) (R-fndecl r) name))]))

(define (entry-range r name bb mode)
  (cond
    [(= bb ENTRY-BB) (gimple-range-global (st-of r) (R-fndecl r) name)]
    [(not (has-edge-range? r name)) (range-of-def r name)]
    [(on-entry r name bb) => values]
    [(range-from-dom r name bb mode) => values]
    [else (range-of-def r name)]))

(define (exit-range r name bb mode)
  (cond
    [(= bb ENTRY-BB) (gimple-range-global (st-of r) (R-fndecl r) name)]
    [(eqv? (def-bb r name) bb) (range-of-def r name)]
    [else (entry-range r name bb mode)]))

(define (cache-q r)
  (vector (lambda (x sid) (cache-range-of-expr r x sid))
          (lambda (s d x) (cache-range-on-edge r s d x))
          'oracle))

(define (edge-range r src dest name mode)
  ;; the inferred ranges on exit from SRC, unless the edge is EH or abnormal
  (define x (let ([x0 (exit-range r name src mode)])
              (if (normal-edge? r src dest) (infer-adjust* r x0 name src) x0)))
  (define er (gori-edge-range r src dest name (cache-q r)))
  (if er (let-values ([(y _c) (ir-intersect x er)]) y) x))

(define (cache-range-of-expr r name sid)
  (define st (st-of r))
  (cond
    [(not (range-ssa? st name)) (tree-range st name)]
    [else
     (define bb (bb-of r sid))
     (if (eqv? (def-bb r name) bb) (range-of-def r name) (entry-range r name bb 'none))]))
(define (cache-range-on-edge r src dest name)
  (define st (st-of r))
  (if (range-ssa? st name) (edge-range r src dest name 'none) (tree-range st name)))

;; block_range -> irange or #f
(define (block-range r bb name calc)
  (cond
    [(not (has-edge-range? r name)) #f]
    [else
     (define ok
       (or (not calc)
           (let ([db (or (def-bb r name) (and (ssa-default-def? name) ENTRY-BB))])
             (and db (not (= db bb))
                  (begin (fill-block-cache! r name bb) #t)))))
     (and ok (on-entry r name bb))]))

(define (fill-block-cache! r name bb)
  (unless (on-entry r name bb)
    (define x (equiv-refine r name bb (range-from-dom r name bb 'fill)))
    (set-on-entry! r name bb x)))

;; fill_block_cache: the full equivalences of NAME at BB whose definition
;; strictly dominates BB and that have edge ranges refine the range
;; (their range_from_dom, read only); not above
;; param_vrp_sparse_threshold (3000) blocks
(define (equiv-refine r name bb x)
  (define o (oracle r))
  (cond
    [(or (not o) (> (last-basic-block (cfg r)) 3000)) x]
    [else
     (define prec (type-precision* (st-of r) (tree-type name)))
     ;; FOR_EACH_PARTIAL_AND_FULL_EQUIV: the full equivalences, then the
     ;; partial ones (a partial equivalence narrower than NAME is skipped;
     ;; its range is cast to NAME's type)
     (for/fold ([acc x]) ([e (in-list (append (for/list ([v (in-list (rel-full-equivs o bb (ver name)))]) (cons v 'eq))
                                              (rel-partial-equivs o (ver name))))])
       (define v (car e)) (define rel (cdr e))
       (define en (hash-ref (R-names r) v #f))
       (define ebb (and en (def-bb r en)))
       (cond
         [(not en) acc]
         [(and (not (eq? rel 'eq)) (> prec (pe->bits rel))) acc]
         [(not (has-edge-range? r en)) acc]
         [(or (eqv? ebb bb) (and ebb (not (dominated-by? r bb ebb)))) acc]
         [else
          (define er0 (range-from-dom r en bb 'read))
          (define er (cond
                       [(not er0) #f]
                       [(eq? rel 'eq) (adjust-equivalence-range er0)]
                       [(frange? er0) #f]
                       [else (ro-fold (st-of r) 'nop_expr (tree-type name) er0 (ir-varying (tinfo (st-of r) (tree-type name))))]))
          (if er (ir-intersect* acc er) acc)]))]))
;; adjust_equivalence_range: a float range with a zero gets both zeros
(define (adjust-equivalence-range x)
  (cond
    [(and (frange? x) (not (fr-undefined? x))
          (or (fr-contains? x (rv 'zero #f 0 #f)) (fr-contains? x (rv 'zero #t 0 #f))))
     (let-values ([(u _c) (fr-union x (fr-set (frange-type x) (rv 'zero #t 0 #f) (rv 'zero #f 0 #f)))]) u)]
    [else x]))

;; range_from_dom -> irange or #f
(define (range-from-dom r name start mode)
  (cond
    [(eq? mode 'none) #f]
    [else
     (define db (or (def-bb r name) ENTRY-BB))
     (define-values (r0 _had) (cache-global r name))
     (define first-bb (if (and (= start 1) (single-pred? r start)) (car (preds r start)) (idom r start)))
     ;; the inferred ranges of the dominators (GCC >= 13: their
     ;; intersection; GCC 12: whether any proves NAME nonnull)
     (define t (irange-ti r0))
     (define infer (ir-varying t))
     (define non-null #f)
     (define-values (rr work)
       (let loop ([bb first-bb] [prev start] [work '()] [cur r0])
         (cond
           [(not bb) (values cur work)]
           [else
            (if (>= (major r) 13)
                (set! infer (infer-adjust* r infer name bb))
                (unless non-null (set! non-null (infer-has-range? r bb name))))
            (define work1
              (cond
                [(has-edge-range? r name bb) (cons prev work)]
                [(and (> (length (preds r prev)) 1)
                      (has-edge-range? r name (car (preds r prev)))
                      (for/and ([p (in-list (preds r prev))]) (or (= p bb) (dominated-by? r p bb))))
                 (cons prev work)]
                [else work]))
            (cond
              [(= db bb) (values cur work1)]
              [(on-entry r name bb) => (lambda (x) (values x work1))]
              [else (loop (idom r bb) bb work1 cur)])])))
     ;; pop the work list (most recent first)
     (define res
       (for/fold ([cur rr]) ([prev (in-list work)])
         (cond
           [(not (single-pred? r prev))
            (if (eq? mode 'fill) (resolve-dom r name prev cur) cur)]
           [else
            (define p (car (preds r prev)))
            (define er (gori-edge-range r p prev name (cache-q r)))
            (cond
              [(not er) cur]
              [else
               (define y (let-values ([(y _c) (ir-intersect cur er)]) y))
               (cond
                 [(not (normal-edge? r p prev)) y]
                 [(>= (major r) 13) (infer-adjust* r y name p)]
                 ;; GCC 12: a VARYING result becomes nonzero
                 [(and (ir-varying? y) (infer-has-range? r p name)) (nonzero-range r name)]
                 [else y])])])))
     ;; apply the inferred ranges
     (cond
       [(abnormal-or-eh-pred? r start) res]
       [(>= (major r) 13) (let-values ([(y _c) (ir-intersect res infer)]) y)]
       [(and non-null (ir-varying? res)) (nonzero-range r name)]
       [else res])]))

(define (resolve-dom r name bb cur)
  (define db (def-bb r name))
  (define dbb (idom r bb))
  (when (and dbb (not (on-entry r name dbb)) (not (eqv? db dbb)))
    (set-on-entry! r name dbb cur))
  (define t (irange-ti cur))
  (define x
    (for/fold ([x (ir-undefined t)]) ([p (in-list (preds r bb))] #:unless (dominated-by? r p bb))
      (define er (edge-range r p bb name 'read-only))
      (let-values ([(u _c) (ir-union x er)]) u)))
  (set-on-entry! r name bb x)
  x)

;; propagate_updated_value / propagate_cache
(define (propagate-updated-value! r name bb)
  (for ([d (in-list (succs r bb))] #:when (on-entry r name d)) (update-add! r d))
  (unless (null? (R-update r)) (propagate-cache! r name)))
(define (update-add! r bb) (unless (memv bb (R-update r)) (set-R-update! r (cons bb (R-update r)))))
(define (propagate-cache! r name)
  (let loop ()
    (unless (null? (R-update r))
      (define bb (car (R-update r)))
      (set-R-update! r (cdr (R-update r)))
      (define cur (on-entry r name bb))
      (define t (irange-ti cur))
      (define new
        (let/ec return
          (for/fold ([x (ir-undefined t)]) ([p (in-list (preds r bb))])
            (define er (edge-range r p bb name 'read-only))
            (define-values (u _c) (ir-union x er))
            (if (ir-varying? u) (return u) u))))
      (unless (ir-equal? new cur)
        (set-on-entry! r name bb new)
        (for ([d (in-list (succs r bb))] #:when (on-entry r name d)) (update-add! r d)))
      (loop))))

;; ------------------------------------------------------------
;; gimple_ranger
;; ------------------------------------------------------------

(define (ranger-q r)
  (vector (lambda (x sid) (rg-range-of-expr r x sid))
          (lambda (s d x) (rg-range-on-edge r s d x))
          'oracle))

;; fur_depend: operands through the ranger, dependencies registered.
;; In the GCC 12 DOM mode the ranger stands for evrp_range_analyzer,
;; whose extract_range_from_cond_expr has no condexpr_adjust
(define (depend-src r sid)
  (define bb (bb-of r sid))
  (src-q (lambda (x) (rg-range-of-expr r x sid))
         (lambda (x s d) (rg-range-on-edge r s d x))
         (lambda (lhs op) (register-dependency! r lhs op))
         (not (ranger-evrp-phis?))
         (if (oracle r) (lambda (a b) (rel-at r bb a b)) same-names)
         bb (and (oracle r) #t) (oracle r)))

(define (fold-internal r sid name) (fold-stmt r sid (depend-src r sid) name))

(define (rg-range-of-expr r name sid)
  (define x (rg-range-of-expr* r name sid))
  ;; GCC 12: DOM's ranges come from evrp_range_analyzer, which records
  ;; infer_nonnull_range of each statement before optimizing it (scoped to
  ;; the dominator walk); the dominating blocks are covered by
  ;; range_on_entry's search_dom, the statements of the same block up to
  ;; SID are added here
  (if (and x (< (major r) 13) (range-ssa? (st-of r) name) (ptr-name? r name)
           (not (ir-undefined? x)) (= 0 (ir-lower x)) (not (= 0 (ir-upper x)))
           (nonnull-earlier-in-block? r name sid))
      (let-values ([(y _c) (ir-intersect x (nonzero-range r name))]) y)
      x))
(define (nonnull-earlier-in-block? r name sid)
  (define bb (bb-of r sid))
  (let loop ([ids (mfn-stmts (R-m r) bb)])
    (cond
      [(null? ids) #f]
      [(for/or ([n (in-list (stmt-nonzero-names r (stmt r (car ids))))]) (ssa-name=? n name)) #t]
      [(= (car ids) sid) #f]
      [else (loop (cdr ids))])))
(define (rg-range-of-expr* r name sid)
  (define st (st-of r))
  (cond
    [(not (range-ssa? st name)) (or (tree-range st name) #f)]
    [else
     (define bb (bb-of r sid))
     (define did (def-id r name))
     (cond
       [(and did (= (bb-of r did) bb))
        (define-values (g had) (cache-global r name))
        (if had
            (or (block-range r bb name #f) g)
            (rg-range-of-stmt r did name))]
       [else (rg-range-on-entry r bb name)])]))

;; gimple_ranger::range_of_expr without a statement (get_range_query
;; (cfun) while the ranger is enabled, e.g. match.pd's expr_not_equal_to
;; during DOM): the global range when one is cached, else range_of_stmt
;; of the definition (a statement or PHI defining NAME); current_bb is
;; NULL outside gimple_ranger::fold_stmt
(define (rg-range-of-expr-global r name)
  (define st (st-of r))
  (cond
    [(not (range-ssa? st name)) (tree-range st name)]
    [else
     (define-values (x had) (cache-global r name))
     (define did (def-id r name))
     (if (or had (not did)) x (rg-range-of-stmt r did name))]))

(define (rg-range-on-entry r bb name)
  (define st (st-of r))
  (cond
    [(not (range-ssa? st name)) (tree-range st name)]
    [else
     (define x (range-of-stmt-name r name))
     (define er (block-range r bb name #t))
     (define y (if er (let-values ([(y _c) (ir-intersect x er)]) y) x))
     ;; GCC 12: non_null_ref::adjust_range from the immediate dominator
     ;; down the dominator tree (search_dom)
     (define d (and (< (major r) 13) (idom r bb)))
     (if d (let-values ([(z _c) (infer-adjust r y name d #t)]) z) y)]))

(define (rg-range-on-exit r bb name)
  (define st (st-of r))
  (cond
    [(not (range-ssa? st name)) (tree-range st name)]
    [else
     (define db (def-bb r name))
     (define sid (if (eqv? db bb) (def-id r name) (mfn-last (R-m r) bb)))
     (if sid (rg-range-of-expr r name sid) (rg-range-on-entry r bb name))]))

(define (rg-range-on-edge r src dest name)
  (define st (st-of r))
  (cond
    [(not (supported-type? st (tree-type name))) #f]
    [(not (range-ssa? st name)) (tree-range st name)]
    [else
     (define x (let ([x0 (rg-range-on-exit r src name)])
                 (if (normal-edge? r src dest) (infer-adjust* r x0 name src) x0)))
     (define er (cache-range-on-edge r src dest name))
     (let-values ([(y _c) (ir-intersect x er)]) y)]))

;; range_of_stmt for an SSA name (its definition; a default definition
;; has a GIMPLE_NOP that folds to the global range)
(define (range-of-stmt-name r name)
  (define did (def-id r name))
  (if did (rg-range-of-stmt r did name) (range-of-default-def r name)))

(define (range-of-default-def r name)
  (define-values (x had cur) (cache-global/current r name))
  (cond
    [(and had cur) x]
    [else
     (define tmp (gimple-range-global (st-of r) (R-fndecl r) name))
     (define-values (y changed) (ir-intersect x tmp))
     (set-global! r name y changed)
     y]))

(define (rg-range-of-stmt r sid [name0 #f])
  (define st (st-of r))
  (define g (stmt r sid))
  (define name (or name0 (let ([l (stmt-lhs g)]) (and l (ssa-name? l) l))))
  (cond
    [(not name)
     (define x (fold-internal r sid #f))
     (when (and x (gcond? g))
       (define bb (bb-of r sid))
       (for ([v (in-list (sort (hash-keys (exports r bb)) <))])
         (propagate-updated-value! r (name-of r v) bb)))
     x]
    [(not (range-ssa? st name)) (tree-range st name)]
    [else
     (define-values (x had cur) (cache-global/current r name))
     (cond
       [(and had cur) x]
       [else
        (unless had (prefill-stmt-dependencies! r name))
        (define tmp (or (fold-internal r sid name) (ir-varying (tinfo st (tree-type name)))))
        (define-values (y changed) (ir-intersect x tmp))
        (set-global! r name y changed)
        y])]))

(define (prefill-name! r name)
  (define st (st-of r))
  (when (range-ssa? st name)
    (define did (def-id r name))
    (define g (and did (stmt r did)))
    (when (and g (or (handler? st g) (gphi? g)))
      (define-values (_x had) (cache-global r name))
      (unless had
        (cache-global/current r name)
        (set-R-stack! r (cons name (R-stack r)))))))

(define (prefill-stmt-dependencies! r ssa)
  (define st (st-of r))
  (define did (def-id r ssa))
  (when (and did (not (ssa-default-def? ssa)))
    (define g0 (stmt r did))
    (when (or (handler? st g0) (gphi? g0))
      (define start (length (R-stack r)))
      (set-R-stack! r (cons ssa (R-stack r)))
      (let loop ()
        (when (> (length (R-stack r)) start)
          (define top (car (R-stack r)))
          (cond
            [(not top)
             (set-R-stack! r (cdr (R-stack r)))
             (define nm (car (R-stack r)))
             (set-R-stack! r (cdr (R-stack r)))
             (when (> (length (R-stack r)) start)
               (define x (or (fold-internal r (def-id r nm) nm) (ir-varying (tinfo st (tree-type nm)))))
               (define-values (tmp _had) (cache-global r nm))
               (define-values (y changed) (ir-intersect tmp x))
               (set-global! r nm y changed))]
            [else
             (set-R-stack! r (cons #f (R-stack r)))
             (define g (stmt r (def-id r top)))
             (cond
               [(gphi? g) (for ([a (in-pvector (gphi-args g))]) (prefill-name! r (cdr a)))]
               [else
                (define-values (code a b) (handler st g))
                (when code
                  (when b (prefill-name! r b))
                  (when a (prefill-name! r a)))])])
          (loop))))))

;; the entry points seen from the passes: an frange answer is #f
(define (out:rg-range-of-expr r name sid) (outside (rg-range-of-expr r name sid)))
(define (out:rg-range-of-expr-global r name) (outside (rg-range-of-expr-global r name)))
(define (out:rg-range-of-stmt r sid [name #f]) (outside (rg-range-of-stmt r sid name)))
(define (out:rg-range-on-edge r src dest name) (outside (rg-range-on-edge r src dest name)))
(define (out:rg-range-on-entry r bb name) (outside (rg-range-on-entry r bb name)))
(define (out:rg-path-query r path deps resolve?)
  (define-values (range-of unreachable?) (rg-path-query r path deps resolve?))
  (values (lambda (x bb) (outside (range-of x bb))) unreachable?))

;; export_global_ranges
(define (rg-export-global-ranges r st0)
  (for/fold ([st st0] [lines '()] #:result (values st (reverse lines)))
            ([v (in-list (sort (hash-keys (R-globals r)) <))])
    (define name (name-of r v))
    (define x (hash-ref (R-globals r) v))
    (cond
      [(and (range-ssa? st name) (not (ir-varying? x)))
       (define-values (st1 line) (set-range-info st (R-fndecl r) name x))
       (values st1 (if line (cons line lines) lines))]
      [else (values st lines)])))

;; ------------------------------------------------------------
;; path_range_query (without the path relation oracle)
;; ------------------------------------------------------------

;; (rg-path-query R path deps resolve?) -> (values range-of unreachable?)
;;   PATH: blocks, entry first; DEPS: the exit dependencies (SSA names;
;;   compute_ranges with a dependency bitmap, ascending versions);
;;   RESOLVE?: names defined outside the path take the ranger's range on
;;   entry to the path, PHIs at the entry its range, PHI arguments on the
;;   incoming edge their range on that edge; otherwise all of these are
;;   the global ranges (back_threader without BT_RESOLVE).
;;   (range-of x bb) is range_of_expr at a statement of BB (BB #f: no
;;   statement); an UNDEFINED answer marks the path unreachable
;;   ((unreachable?) = unreachable_path_p).
(define (rg-path-query r path deps resolve?)
  (define-values (expr undef _po) (rg-path-query* r path deps resolve?))
  (values expr undef))
;; -> (values range-of undefined-path? path-oracle-or-#f)
(define (rg-path-query* r path deps resolve?)
  (define st (st-of r))
  (define m (R-m r))
  (define blocks (list->vector path))
  (define n (vector-length blocks))
  (define on-path (for/hasheqv ([bb (in-list path)]) (values bb #t)))
  (define entry (vector-ref blocks 0))
  ;; the path relation oracle (GCC >= 13, resolve mode): reset_path with
  ;; the ranger's dom_oracle as its root
  (define po (and resolve? (oracle r) (make-path-oracle (oracle r) (lambda (v) #t))))
  (define (po-record! k a b)
    (when (and po (not (memq k '(varying #f))) (ssa-name? a) (ssa-name? b))
      (note-name! r a) (note-name! r b)
      (path-record! po entry k (ver a) (ver b))))
  ;; jt_fur_source: relations queried and registered at the path's entry
  (define (jt-src-at did)
    (jt-src (lambda (x) ((q-expr q) x did))
            (lambda (x s d) ((q-edge q) s d x))
            #f #t
            (lambda (a b) (if (and (ssa-name? a) (ssa-name? b)) (path-query po entry (ver a) (ver b)) 'varying))
            (bb-of r did) #f #f
            po-record!))
  ;; EDGE_DFS_BACK: the destination dominates the source
  (define (back-edge? s d) (dominated-by? r s d))
  (define cache (make-hasheqv))
  (define undefined-path #f)
  (define pos 0)
  (define (at-entry?) (= pos 0))
  (define (meet x y) (if (and x y) (let-values ([(z _c) (ir-intersect x y)]) z) (or x y)))
  (define (get-cache x)
    (if (range-ssa? st x) (hash-ref cache (ver x) #f) (global-range-of r x)))
  (define (outside? x) (let ([db (def-bb r x)]) (or (not db) (not (hash-ref on-path db #f)))))
  (define (range-on-path-entry x) (rg-range-on-entry r entry x))
  ;; range_of_expr: the public entry, also the fold / GORI operand query
  (define (expr x bb)
    (define y (internal x bb))
    (when (and y (ir-undefined? y)) (set! undefined-path #t))
    y)
  (define q (vector (lambda (x sid) (expr x (and sid (bb-of r sid)))) (lambda (s d x) (expr x #f))))
  ;; internal_range_of_expr
  (define (internal x bb)
    (cond
      [(not (supported-type? st (tree-type x))) #f]
      [(get-cache x) => values]
      [(and resolve? (outside? x)) (define y (range-on-path-entry x)) (hash-set! cache (ver x) y) y]
      [(and bb (defined-in-block x bb))
       => (lambda (y)
            (define z (meet y (gimple-range-global st (R-fndecl r) x)))
            (hash-set! cache (ver x) z)
            z)]
      [else (gimple-range-global st (R-fndecl r) x)]))
  ;; range_defined_in_block
  (define (defined-in-block x bb)
    (define did (def-id r x))
    (cond
      [(not (and did (eqv? (bb-of r did) bb))) #f]
      [(hash-ref cache (ver x) #f) => values]
      [else
       (define y (cond
                   [(mfn-phi? m did) (range-in-phi x did)]
                   [else
                    (when po (path-killing-def! po (ver x)))
                    (or (fold-stmt r did (if po (jt-src-at did) (stmt-src r did q #t)) x) (ir-varying (tinfo st (tree-type x))))]))
       ;; the inferred ranges in BB (GCC >= 13 for pointers only)
       (if (or (< (major r) 13) (ptr-name? r x)) (infer-adjust* r y x bb) y)]))
  ;; ssa_range_in_phi
  (define (range-in-phi x did)
    (define g (stmt r did))
    (define ti* (tinfo st (tree-type x)))
    (cond
      [(and (at-entry?) resolve?) (rg-range-of-expr r x did)]
      [(at-entry?)
       ;; fold the PHI with global values only: GCC >= 13 asks the ranger
       ;; without a statement, GCC 12 this query
       (let loop ([args (pvector->list (gphi-args g))] [acc (ir-undefined ti*)])
         (cond
           [(null? args) acc]
           [else
            (define arg (cdr (car args)))
            (define y (if (>= (major r) 13) (ranger-global-range r arg) (expr arg #f)))
            (if y (loop (cdr args) (let-values ([(u _c) (ir-union acc y)]) u)) (ir-varying ti*))]))]
      [else
       (define bb (bb-of r did))
       (define prev (vector-ref blocks (sub1 pos)))
       (define arg (for/first ([pa (in-pvector (gphi-args g))] #:when (= (car pa) prev)) (cdr pa)))
       (define cached (and (not (and (ssa-name? arg) (eqv? (def-bb r arg) bb))) (get-cache arg)))
       (cond
         [cached cached]
         [resolve?
          (meet (if (and (ssa-name? arg) (outside? arg))
                    (range-on-path-entry arg)
                    (ir-varying ti*))
                (rg-range-on-edge r prev bb arg))]
         [else (ir-varying ti*)])]))
  (define dep-names (for/list ([x (in-list deps)] #:when (range-ssa? st x)) x))
  (define (dep? x) (memf (lambda (d) (ssa-name=? d x)) dep-names))
  ;; compute_ranges
  (for ([i (in-range n)])
    (set! pos i)
    (define bb (vector-ref blocks i))
    ;; compute_phi_relations: a PHI result in the dependencies equals its
    ;; argument from the previous block (not across a back edge, not an
    ;; argument defined in BB)
    (when (and po (> i 0))
      (define prev (vector-ref blocks (sub1 i)))
      (for ([pid (in-list (mfn-phis m bb))])
        (define g (stmt r pid))
        (define res (gphi-result g))
        (when (dep? res)
          (define arg (for/first ([pa (in-pvector (gphi-args g))] #:when (= (car pa) prev)) (cdr pa)))
          (when (and arg (range-ssa? st arg) (not (back-edge? prev bb)) (not (eqv? (def-bb r arg) bb)))
            (path-killing-def! po (ver res))
            (po-record! 'eq arg res)))))
    ;; compute_ranges_in_block
    (for ([x (in-list dep-names)] #:when (eqv? (def-bb r x) bb)) (hash-remove! cache (ver x)))
    ;; the PHIs first, simultaneously (an argument defined in BB is not
    ;; looked up in the cache)
    (define phi-ranges
      (for*/list ([pid (in-list (mfn-phis m bb))]
                  [x (in-value (gphi-result (stmt r pid)))]
                  #:when (dep? x)
                  [y (in-value (defined-in-block x bb))]
                  #:when y)
        (cons x y)))
    (for ([p (in-list phi-ranges)]) (hash-set! cache (ver (car p)) (cdr p)))
    (for ([x (in-list dep-names)])
      (define did (def-id r x))
      (unless (and did (mfn-phi? m did))
        (define y (defined-in-block x bb))
        (when y (hash-set! cache (ver x) y))))
    ;; the dependencies exported to the next block
    (unless (= i (sub1 n))
      (define next (vector-ref blocks (add1 i)))
      ;; relations may be invalidated across a back edge: no root
      (when (and po (back-edge? bb next)) (path-reset! po #f))
      (define ex (exports r bb))
      (for ([x (in-list dep-names)] #:when (hash-ref ex (ver x) #f))
        (define y (gori-edge-range r bb next x q))
        (when y (hash-set! cache (ver x) (meet y (get-cache x)))))
      ;; compute_outgoing_relations: register_outgoing_edges for the edge
      ;; to NEXT through jt_fur_source
      (when po
        (define g (let ([id (mfn-last m bb)]) (and id (stmt r id))))
        (when (and g (gcond? g))
          (define bt (tinfo st (boolean-type st)))
          (define e (find-edge (cfg r) bb next))
          (define lhs-r (if (edge-flag? e EDGE-TRUE-VALUE) (range-true bt) (range-false bt)))
          (define-values (code a b) (handler st g))
          (when (and code (range-ssa? st a) (range-ssa? st b))
            (po-record! (op1-op2-relation code lhs-r) a b))
          (for ([v (in-list (sort (hash-keys ex) <))])
            (define name (name-of r v))
            (when (eq? (type-code st (tree-type name)) 'boolean_type)
              (define did (def-id r name))
              (define dg (and did (not (mfn-phi? m did)) (stmt r did)))
              (define-values (dcode d1 d2) (if dg (handler st dg) (values #f #f #f)))
              (when (and dcode (range-ssa? st d1) d2 (range-ssa? st d2))
                (define x (gori-edge-range r bb next name q))
                (when (and x (not (ir-undefined? x)) (ir-singleton x))
                  (po-record! (op1-op2-relation dcode x) d1 d2))))))))
    ;; adjust_for_non_null_uses: the pointer dependencies with an
    ;; inferred range in BB
    (for ([x (in-list dep-names)] #:when (ptr-name? r x))
      (define c (hash-ref cache (ver x) #f))
      (unless (and c (ir-nonzero? c))
        (define-values (y changed) (infer-adjust r (or c (ir-varying (tinfo st (tree-type x)))) x bb))
        (when changed (hash-set! cache (ver x) y)))))
  (values expr (lambda () undefined-path) po))

;; gimple_ranger::range_of_expr without a statement: the cached global
;; range, else the range of the definition
(define (ranger-global-range r x)
  (define st (st-of r))
  (cond
    [(range-ssa? st x) (range-of-stmt-name r x)]
    [(ssa-name? x) #f]
    [else (tree-range st x)]))

;; hybrid_jt_simplifier's query (resolve mode): the exit dependencies are
;; the imports of the exit block and the SSA operands of A CODE B; the
;; value of the comparison at the path's exit when it is a singleton
(define (rg-path-range-of-cond r path code a b)
  (define st (st-of r))
  (define exit-bb (last path))
  (define deps
    (sort (remove-duplicates
           (append (hash-keys (rg-gori-imports r exit-bb))
                   (for/list ([x (list a b)] #:when (and (ssa-name? x) (supported-type? st (tree-type x)))) (ver x))))
          <))
  (define-values (range-of _unreachable? po) (rg-path-query* r path (for/list ([v (in-list deps)]) (name-of r v)) #t))
  (define ra (range-of a #f))
  (define rb (range-of b #f))
  ;; jt_fur_source::query_relation at the path's entry
  (define rel (if (and po (ssa-name? a) (ssa-name? b)) (path-query po (car path) (ver a) (ver b)) 'varying))
  (and ra rb (or (ro-supported? code) (and (frange? ra) (memq code float-ro-codes) #t))
       (let ([res (cond
                    [(and (frange? ra) (frange? rb)) (fr-fold-compare st code (boolean-type st) ra rb rel)]
                    [(or (frange? ra) (frange? rb)) #f]
                    [else (ro-fold st code (boolean-type st) ra rb rel)])])
         (and res (not (ir-undefined? res)) (ir-singleton res)))))
