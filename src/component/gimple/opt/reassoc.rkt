#lang racket/base

;; ============================================================
;; opt: pass_reassoc (gcc/tree-ssa-reassoc.cc), the serial rewrite
;; ============================================================
;;
;; (reassoc-pass early?) -> (st fndecl cfg -> (values cfg st))
;;   EARLY? is the pass parameter (reassoc1: insert_powi_p, no
;;   loop-carried PHI bias; reassoc2: the bias)
;;
;; init_reassoc: default definitions get ranks 3, 4, ... walking the SSA
;; versions downwards, then every block (reverse post order) gets
;; ++rank << 16.  get_rank: a PHI has its block's rank (or the latch
;; rank + PHI_LOOP_BIAS for an accumulator in an innermost loop header
;; when biasing), an assignment 1 + the maximum rank of its SSA uses,
;; other definitions the block rank, constants 0.
;; do_reassoc: break_up_subtract_bb over the dominator tree (it numbers
;; the statements of each block: gimple_uid; a subtraction whose
;; operand is a single-use addition or whose single use is an
;; addition, a multiplication or a subtraction's minuend becomes the
;; addition of a negate, negate_value negating a single-use addition
;; operand-wise; negates are queued in plus_negates), then
;; reassociate_bb over the post-dominator tree (GCC 12 recurses over
;; both trees, GCC 13+ uses a LIFO worklist; the sons come in
;; first_dom_son order), each block backwards: a binary statement of
;; an associative code on a type that may be reassociated is
;; linearized (linearize_expr_tree with the operand swap and
;; linearize_expr), the operands sorted (sort_by_operand_rank),
;; constants merged (optimize_ops_list's first rule and
;; eliminate_using_constants), negate / not pairs cancelled
;; (eliminate_plus_minus_pair, which queues the remaining negates),
;; the three-operand swap
;; (swap_ops_for_binary_stmt; GCC 12 also swaps the only operand that
;; is the statement's accumulator PHI, is_phi_for_stmt, to the front)
;; applied, and the chain rewritten
;; (rewrite_expr_tree: a changed inner statement gets a new SSA name,
;; placed by find_insert_point; in reassoc2 a chain of four or more
;; operands with a reassociation width above 1 goes to
;; rewrite_expr_tree_parallel instead, GCC 12's or GCC 13+'s algorithm,
;; new statements placed by build_and_add_sum); visited statements left without uses
;; are removed and their names released.  repropagate_negates then
;; turns x + -y back into x - y, -x - y into -(x + y) and x - -y into
;; x + y (the last form has no fixture: the earlier folds already
;; rewrite x - -y); the negates themselves stay (dead) for DCE.
;;
;; Range tests (optimize_range_tests on BIT_AND / BIT_IOR operand
;; lists, maybe_optimize_range_tests on chains of conditions): merging of
;; ranges of one name, the xor / diff forms, cmp_bitwise; the bit-test
;; form, var_bound, the replacement of inter-bb operands built from &/|
;; chains and rewrite_to_defined_overflow stop with "not ported".
;; Not ported (none fires on the fixtures): undistribute_ops_list, the bit-ref vector
;; case, transform_add_to_multiply, eliminate_duplicate_pair,
;; eliminate_not_pairs, eliminate_redundant_comparison, powi and
;; copysign, rank_ops_for_fma (no FMA for integral types), the
;; returns_twice split in build_and_add_sum.
;;
;; A single-use negate operand of a multiplication enters the operand
;; list as its operand and -1 (try_special_add_to_ops; after the operand
;; swap and after linearize_expr GCC tests the operand against the old
;; right operand's definition, so only the two operands of a chain
;; bottom and the right operand of a statement whose left one recurses
;; qualify); a trailing -1 is dropped (negate_result): the chain is
;; rewritten as changed, the root statement gets a new name and LHS =
;; -result follows it, after which the walk sees the root again.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         (only-in "../gimplify.rkt" is-gimple-min-invariant)
         "../cfg.rkt"
         (only-in "../print.rkt" print-cond-rhs)
         (only-in "../ssa.rkt" stmt-vdef)
         "ssa-ops.rkt"
         "mfn.rkt"
         "loops.rkt"
         (only-in "fold.rkt" fold-const-binop fold-const-unop type-unsigned?* type-precision*)
         "range-fold.rkt"
         (only-in "generic-fold.rkt" with-gs gs gs! icst icst-val ty-prec ty-uns? ty-max ty-undef? nonstandard-int-type
                  gf-build2 gf-strip-nops operand-equal? invert-cmp swap-cmp)
         (only-in "irange.rkt" ir-undefined? ir-varying? ir-upper ir-lower)
         (only-in "range-info.rkt" gimple-range-global reset-range-info)
         (only-in "simplify.rkt" fold-stmt-no-follow get-nonzero-bits))

(provide reassoc-pass)

(define PHI-LOOP-BIAS (arithmetic-shift 1 15))
(define (icst? t) (and (Tree? t) (eq? (tree-code t) 'integer_cst)))

;; an operand entry
(struct oe (op rank id) #:transparent)

(define ((reassoc-pass early?) st0 fndecl cfg0)
  (define bias? (not early?))
  (define st (gs-set-fndecl st0 fndecl))
  (define cfg (cfg-clear-messages cfg0))
  (define m (gcfg->mfn cfg))
  (define (succs-of bb) (for/pvector ([e (in-pvector (cfg-succs cfg bb))]) (GEdge-dest e)))
  (define all-nodes (pvector-cons-left (pvector-cons-left (cfg-bbs cfg) EXIT) ENTRY))
  (define dom (compute-dom all-nodes ENTRY succs-of))
  (define-values (loops _b) (find-loops cfg dom))
  (define pdom (compute-post-dom all-nodes EXIT (post-dom-succs cfg loops succs-of)))
  (define (loop-containing bb) (or (loop-of loops bb) 'root))
  (define (inside? l bb) (or (eq? l 'root) (loop-inside? l bb)))

  ;; ---- ranks ----------------------------------------------------------
  (define bb-rank (make-hasheqv))
  (define op-rank (make-hasheqv))                ; version -> rank
  (define biased (make-hasheqv))
  (define names (ssa-names-of cfg))
  (define rank0
    (for/fold ([rank 2]) ([n (in-list (sort (filter (lambda (n) (tree-attr n 'default-def #f)) names) > #:key ssa-name-version))])
      (hash-set! op-rank (ssa-name-version n) (add1 rank))
      (add1 rank)))
  (for/fold ([rank rank0]) ([bb (in-pvector (dom-rpo dom))] #:unless (or (= bb ENTRY) (= bb EXIT)))
    (hash-set! bb-rank bb (arithmetic-shift (add1 rank) 16))
    (add1 rank))

  (define (def-bb n) (let ([id (mfn-def m n)]) (and id (mfn-bb m id))))
  (define (phi-rank id)
    (define bb (mfn-bb m id))
    (define base (hash-ref bb-rank bb))
    (define l (loop-of loops bb))
    (cond
      [(not bias?) base]
      [(not (and l (= 1 (length (Loop-latches l))))) base]
      [(or (not (= bb (Loop-header l))) (for/or ([o (in-list loops)]) (eqv? (Loop-parent o) (Loop-num l)))) base]
      [else
       (define ph (mfn-stmt m id))
       (define res (gphi-result ph))
       (define uses (mfn-use-ids m res))
       (cond
         [(ssa-virtual? res) base]
         [(not (and (mfn-single-use? m res) (= 1 (length uses))
                    (eq? (loop-containing (mfn-bb m (car uses))) l)))
          base]
         [(for/or ([a (in-pvector (gphi-args ph))])
            (define arg (cdr a))
            (and (ssa-name? arg) (not (ssa-default-def? arg))
                 (let ([db (def-bb arg)]) (and db (eq? (loop-containing db) l)))))
          (+ (hash-ref bb-rank (car (Loop-latches l))) PHI-LOOP-BIAS)]
         [else base])]))
  (define (propagate-bias? id)
    (define g (mfn-stmt m id))
    (cond
      [(eq? (tree-code-class st (gassign-code g)) 'tcc_reference) #f]
      [else
       (define users
         (for/list ([u (in-list (mfn-use-ids m (gassign-lhs g)))]
                    #:when (let ([s (mfn-stmt m u)]) (and (gassign? s) (ssa-name? (gassign-lhs s)))))
           u))
       (and (= 1 (length (remove-duplicates users)))
            (eq? (loop-containing (mfn-bb m id)) (loop-containing (mfn-bb m (car users)))))]))
  (define (get-rank e)
    (cond
      [(not (ssa-name? e)) 0]
      [(hash-ref op-rank (ssa-name-version e) #f) => values]
      [else
       (define id (mfn-def m e))
       (define g (and id (mfn-stmt m id)))
       (define rank
         (cond
           [(not g) 0]
           [(gphi? g)
            (define r (phi-rank id))
            (unless (= r (hash-ref bb-rank (mfn-bb m id))) (hash-set! biased (ssa-name-version e) #t))
            r]
           [(not (gassign? g)) (hash-ref bb-rank (mfn-bb m id))]
           [else
            (define track (propagate-bias? id))
            (define b? #f)
            (define r
              (for/fold ([r 0]) ([op (in-list (stmt-real-uses g))])
                (define opr (get-rank op))
                (cond
                  [(hash-ref biased (ssa-name-version op) #f) (if track (begin (set! b? #t) (max r opr)) r)]
                  [else (max r opr)])))
            (when b? (hash-set! biased (ssa-name-version e) #t))
            (add1 r)]))
       (hash-set! op-rank (ssa-name-version e) rank)
       rank]))

  ;; ---- statement order (gimple_uid) and visited flags ----------------
  (define uid (make-hasheqv))
  (define visited (make-hasheqv))
  (define plus-negates '())             ; plus_negates, in push order
  (for ([bb (in-pvector (cfg-bbs cfg))])
    (for ([id (in-list (mfn-stmts m bb))] [k (in-naturals 1)]) (hash-set! uid id k)))
  (define (stmt-dominates? a b)        ; reassoc_stmt_dominates_stmt_p over ids (#f = default def)
    (cond
      [(or (not a) (eqv? a b)) #t]
      [(not b) #f]
      [else
       (define ba (mfn-bb m a)) (define bb (mfn-bb m b))
       (cond
         [(= ba bb)
          (cond
            [(mfn-phi? m a) #t]
            [(mfn-phi? m b) #f]
            [(< (hash-ref uid a) (hash-ref uid b)) #t]
            [(> (hash-ref uid a) (hash-ref uid b)) #f]
            [else (let loop ([x (mfn-next m a)])
                    (cond [(not x) #f]
                          [(not (= (hash-ref uid x 0) (hash-ref uid a))) #f]
                          [(= x b) #t]
                          [else (loop (mfn-next m x))]))])]
         [else (dom-dominates? dom (dom-index dom ba) (dom-index dom bb))])]))

  (define (reassociable-type? ty)
    (and (integral-type-p st ty) (type-unsigned?* st ty) (not (pointer-type-p st ty))))
  (define (reassociable-op? id code l)
    (define g (mfn-stmt m id))
    (and (gassign? g) (inside? l (mfn-bb m id)) (eq? (gassign-code g) code)
         (ssa-name? (gassign-lhs g)) (mfn-single-use? m (gassign-lhs g))))

  ;; ---- operand vectors ------------------------------------------------
  (define next-id 0)
  (define (new-oe op) (begin0 (oe op (get-rank op) next-id) (set! next-id (add1 next-id))))
  (define (constant-type t) (if (integral-type-p st (tree-type t)) 1 3))
  (define (oe<? a b)                    ; sort_by_operand_rank: A before B
    (define c
      (cond
        [(not (= (oe-rank a) (oe-rank b))) (if (> (oe-rank b) (oe-rank a)) 1 -1)]
        [(= (oe-rank a) 0)
         (if (not (= (constant-type (oe-op a)) (constant-type (oe-op b))))
             (- (constant-type (oe-op a)) (constant-type (oe-op b)))
             (if (> (oe-id b) (oe-id a)) 1 -1))]
        [(not (ssa-name? (oe-op a))) (if (not (ssa-name? (oe-op b))) (if (> (oe-id b) (oe-id a)) 1 -1) 1)]
        [(not (ssa-name? (oe-op b))) -1]
        [(not (= (ssa-name-version (oe-op a)) (ssa-name-version (oe-op b))))
         (define sa (mfn-def m (oe-op a))) (define sb (mfn-def m (oe-op b)))
         (define ba (and sa (mfn-bb m sa))) (define bb (and sb (mfn-bb m sb)))
         (cond
           [(and (not (eqv? ba bb)) (not ba)) 1]
           [(and (not (eqv? ba bb)) (not bb)) -1]
           [(and (not (eqv? ba bb)) (not (= (hash-ref bb-rank bb) (hash-ref bb-rank ba))))
            (- (arithmetic-shift (hash-ref bb-rank bb) -16) (arithmetic-shift (hash-ref bb-rank ba) -16))]
           [else
            (define da (stmt-dominates? sa sb)) (define db (stmt-dominates? sb sa))
            (cond [(not (eq? da db)) (if da 1 -1)]
                  [else (if (> (ssa-name-version (oe-op b)) (ssa-name-version (oe-op a))) 1 -1)])])]
        [else (if (> (oe-id b) (oe-id a)) 1 -1)]))
    ;; qsort comparator: negative = A first
    (< c 0))

  (define (swap-operands! id)
    (define g (mfn-stmt m id))
    (mfn-replace! m id (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) (gassign-code g)
                                (gassign-rhs2 g) (gassign-rhs1 g) #f)))

  ;; linearize_expr_tree -> list of oe (in push order)
  (define (linearize! id ops)
    (hash-set! visited id #t)
    (define g (mfn-stmt m id))
    (define code (gassign-code g))
    (define l (loop-containing (mfn-bb m id)))
    (define (reassoc-def t) (and (ssa-name? t) (let ([d (mfn-def m t)]) (and d (reassociable-op? d code l) d))))
    (define binlhs (gassign-rhs1 g)) (define binrhs (gassign-rhs2 g))
    (define lhs-r (reassoc-def binlhs)) (define rhs-r (reassoc-def binrhs))
    (define (special t) (try-special-add-to-ops code t))
    (cond
      [(and (not lhs-r) (not rhs-r))
       (define r-ops (special binrhs))
       (define ops1 (append ops (or r-ops (list (new-oe binrhs)))))
       (define ops2 (append ops1 (or (special binlhs) (list (new-oe binlhs)))))
       ;; the right operand expanded: swapped so that the rewrite reaches
       ;; it through the left
       (when r-ops (swap-operands! id))
       ops2]
      [(not lhs-r)
       ;; the RHS is reassociable: swap so that the LHS is (the old LHS is
       ;; then tested against the old RHS's definition: never special)
       (swap-operands! id)
       (linearize-rest! id ops binrhs binlhs #f)]
      [rhs-r
       (linearize-expr! id)
       (define g2 (mfn-stmt m id))
       (linearize-rest! id ops (gassign-rhs1 g2) (gassign-rhs2 g2) #f)]
      [else (linearize-rest! id ops binlhs binrhs #t)]))
  (define (linearize-rest! id ops binlhs binrhs special?)
    (define ops1 (linearize! (mfn-def m binlhs) ops))
    (define code (gassign-code (mfn-stmt m id)))
    (append ops1 (or (and special? (try-special-add-to-ops code binrhs)) (list (new-oe binrhs)))))
  ;; try_special_add_to_ops: a single-use negate operand of a
  ;; multiplication enters as its operand and -1 (the negate is marked
  ;; visited) -> list of oe or #f
  (define (try-special-add-to-ops code t)
    (define d (and (ssa-name? t) (mfn-single-use? m t) (mfn-def m t)))
    (define dg (and d (mfn-stmt m d)))
    (and dg (eq? code 'mult_expr) (gassign? dg) (eq? (gassign-code dg) 'negate_expr)
         (let* ([o1 (new-oe (gassign-rhs1 dg))] [o2 (new-oe (build-int-cst st (tree-type t) -1))])
           (hash-set! visited d #t)
           (list o1 o2))))

  ;; linearize_expr: (a op b) op (c op d) -> ((a op b) op d) op c
  (define (linearize-expr! id)
    (define g (mfn-stmt m id))
    (define code (gassign-code g))
    (define lid (mfn-def m (gassign-rhs1 g))) (define rid (mfn-def m (gassign-rhs2 g)))
    (define lg (mfn-stmt m lid)) (define rg (mfn-stmt m rid))
    (define-values (nn st1) (make-ssa-name st (tree-type (gassign-lhs g))))
    (set! st st1)
    (define newb (gassign (gassign-loc rg) (hasheq) nn code (gassign-lhs lg) (gassign-rhs2 rg) #f))
    (define nid (mfn-insert-before! m id newb))
    (hash-set! uid nid (hash-ref uid id))
    (mfn-replace! m id (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) code nn (gassign-rhs1 rg) #f))
    (release-stmt! rid)
    (hash-set! visited id #t) (hash-set! visited lid #t) (hash-set! visited nid #t)
    (define g2 (mfn-stmt m id))
    (define nb (and (ssa-name? (gassign-rhs2 g2)) (mfn-def m (gassign-rhs2 g2))))
    (when (and nb (reassociable-op? nb code (loop-containing (mfn-bb m id))))
      (linearize-expr! id)))

  (define (release-stmt! id)
    (define g (mfn-stmt m id))
    (for ([d (in-list (stmt-def-names g))])
      (set! st (ssa-queue-release st (ssa-name-version d))))
    (when (stmt-vdef g) (mfn-unlink-vdef! m id))
    (mfn-remove! m id))

  ;; optimize_ops_list (the constant rules)
  (define (optimize-ops code ops)
    (cond
      [(<= (length ops) 1) ops]
      [else
       (define last1 (last ops)) (define last2 (list-ref ops (- (length ops) 2)))
       (define merged
         (and (= 0 (oe-rank last1)) (is-gimple-min-invariant st (oe-op last1))
              (= 0 (oe-rank last2)) (is-gimple-min-invariant st (oe-op last2))
              (icst? (oe-op last1)) (icst? (oe-op last2))
              (fold-const-binop st code (tree-type (oe-op last2)) (oe-op last2) (oe-op last1))))
       (cond
         [(and merged (is-gimple-min-invariant st merged))
          (optimize-ops code (append (drop-right ops 2) (list (new-oe merged))))]
         [else (eliminate-pairs code (eliminate-using-constants code ops))])]))
  ;; the loop of optimize_ops_list over the operands: of the pair
  ;; eliminations only eliminate_plus_minus_pair is ported; an
  ;; elimination re-examines the same index and re-runs the whole list
  (define (eliminate-pairs code ops0)
    (let loop ([ops ops0] [i 0] [iterate? #f])
      (cond
        [(>= i (length ops)) (if iterate? (optimize-ops code ops) ops)]
        [(eliminate-plus-minus-pair code ops i) => (lambda (ops*) (loop ops* i #t))]
        [else (loop ops (add1 i) iterate?)])))

  ;; gimple_nop_conversion_p (integral and pointer types)
  (define (nop-conversion? g)
    (and (gassign? g) (memq (gassign-code g) '(nop_expr convert_expr))
         (let ([o (tree-type (gassign-lhs g))] [i (tree-type (gassign-rhs1 g))])
           (and (or (integral-type-p st o) (pointer-type-p st o)) (or (integral-type-p st i) (pointer-type-p st i))
                (= (type-precision* st o) (type-precision* st i))))))
  ;; get_unary_op: the operand of a CODE definition, through a nop conversion
  (define (unary-op name code)
    (define g0 (mfn-def-stmt m name))
    (define g (if (and g0 (nop-conversion? g0) (ssa-name? (gassign-rhs1 g0))) (mfn-def-stmt m (gassign-rhs1 g0)) g0))
    (and g (gassign? g) (eq? (gassign-code g) code) (gassign-rhs1 g)))
  ;; ops_equal_values_p
  (define (ops-equal-values? op1 op2)
    (define (strip o) (let ([g (and (ssa-name? o) (mfn-def-stmt m o))]) (and g (nop-conversion? g) (gassign-rhs1 g))))
    (define op1* (or (strip op1) op1))
    (define op2* (strip op2))
    (or (same-op? op1 op2) (same-op? op1* op2)
        (and op2* (or (same-op? op1* op2*) (same-op? op1 op2*)))))
  ;; eliminate_plus_minus_pair -> the new operand list or #f; a negate
  ;; left in a PLUS_EXPR chain is queued for repropagate_negates
  (define (eliminate-plus-minus-pair code ops i0)
    (define curr (list-ref ops i0))
    (define c (oe-op curr))
    (define negateop (and (eq? code 'plus_expr) (ssa-name? c) (unary-op c 'negate_expr)))
    (define notop (and (eq? code 'plus_expr) (ssa-name? c) (unary-op c 'bit_not_expr)))
    (cond
      [(not (or negateop notop)) #f]
      [else
       (define hit
         (for/first ([o (in-list (drop ops (add1 i0)))] [i (in-naturals (add1 i0))]
                     #:break (< (oe-rank o) (sub1 (oe-rank curr)))
                     #:when (or (and negateop (ops-equal-values? (oe-op o) negateop))
                                (and notop (ops-equal-values? (oe-op o) notop))))
           (cons i (if (and negateop (ops-equal-values? (oe-op o) negateop))
                       (build-zero-cst st (tree-type (oe-op o)))
                       (build-int-cst st (tree-type (oe-op o)) -1)))))
       (cond
         [hit
          (define without-i (append (take ops (car hit)) (drop ops (add1 (car hit)))))
          (define with-cst (append without-i (list (new-oe (cdr hit)))))
          (append (take with-cst i0) (drop with-cst (add1 i0)))]
         [else
          (when (and negateop (eq? (gassign-code (mfn-def-stmt m c)) 'negate_expr))
            (set! plus-negates (append plus-negates (list c))))
          #f])]))
  (define (eliminate-using-constants code ops)
    (define o (last ops))
    (define t (oe-op o))
    (cond
      [(not (and (= 0 (oe-rank o)) (icst? t))) ops]
      [(= 1 (length ops)) ops]
      [else
       (define all-ones (= (integer-cst-value t) (if (type-unsigned?* st (tree-type t)) (sub1 (expt 2 (type-precision* st (tree-type t)))) -1)))
       (case code
         [(bit_and_expr) (cond [(integer-zerop t) (list o)] [all-ones (drop-right ops 1)] [else ops])]
         [(bit_ior_expr) (cond [all-ones (list o)] [(integer-zerop t) (drop-right ops 1)] [else ops])]
         [(mult_expr) (cond [(integer-zerop t) (list o)] [(integer-onep t) (drop-right ops 1)] [else ops])]
         [(bit_xor_expr plus_expr minus_expr) (if (integer-zerop t) (drop-right ops 1) ops)]
         [else ops])]))

  ;; is_phi_for_stmt: OP is defined by a PHI that has the lhs of statement
  ;; ID among its arguments (the accumulator of a loop)
  (define (phi-for-stmt? id op)
    (and (ssa-name? op)
         (let ([did (mfn-def m op)])
           (and did (mfn-phi? m did)
                (let ([lhs (gassign-lhs (mfn-stmt m id))])
                  (for/or ([a (in-pvector (gphi-args (mfn-stmt m did)))])
                    (and (ssa-name? (cdr a)) (ssa-name=? (cdr a) lhs))))))))
  ;; swap_ops_for_binary_stmt; GCC 12 also moves an operand that is the
  ;; statement's accumulator PHI (and the only one) to the front
  (define (swap-ops ops i [id #f])
    (define v (list->vector ops))
    (define o1 (vector-ref v i)) (define o2 (vector-ref v (+ i 1))) (define o3 (vector-ref v (+ i 2)))
    (define (phi? o) (and id (< (gcc-major-version st0) 13) (phi-for-stmt? id (oe-op o))))
    (cond
      [(or (and (= (oe-rank o1) (oe-rank o2)) (not (= (oe-rank o2) (oe-rank o3))))
           (and (phi? o3) (not (phi? o1)) (not (phi? o2))))
       (vector-set! v i o3) (vector-set! v (+ i 2) o1)]
      [(or (and (= (oe-rank o1) (oe-rank o3)) (not (= (oe-rank o2) (oe-rank o3))))
           (and (phi? o2) (not (phi? o1)) (not (phi? o3))))
       (vector-set! v i o2) (vector-set! v (+ i 1) o1)])
    (vector->list v))

  (define (swap3! v i)
    (define o1 (vector-ref v i)) (define o2 (vector-ref v (+ i 1))) (define o3 (vector-ref v (+ i 2)))
    (cond
      [(and (= (oe-rank o1) (oe-rank o2)) (not (= (oe-rank o2) (oe-rank o3))))
       (vector-set! v i o3) (vector-set! v (+ i 2) o1)]
      [(and (= (oe-rank o1) (oe-rank o3)) (not (= (oe-rank o2) (oe-rank o3))))
       (vector-set! v i o2) (vector-set! v (+ i 1) o1)]))

  (define (same-op? a b) (and a b (or (and (ssa-name? a) (ssa-name? b) (ssa-name=? a b)) (eq? a b) (equal? a b))))

  ;; find_insert_point -> (values id insert-before?)
  (define (find-insert-point id rhs1 rhs2)
    (define-values (p before)
      (if (and (ssa-name? rhs1) (stmt-dominates? id (mfn-def m rhs1))) (values (mfn-def m rhs1) #f) (values id #t)))
    (if (and (ssa-name? rhs2) (stmt-dominates? p (mfn-def m rhs2))) (values (mfn-def m rhs2) #f) (values p before)))
  ;; insert_stmt_after (the insertion point is an assignment or PHI)
  ;; (a statement that ends its block, i.e. one that can throw, does not
  ;; define a reassociated operand in C)
  (define (insert-new! at before? g u)
    (define nid
      (cond
        [before? (let ([nid (mfn-insert-before! m at g)]) (hash-set! uid nid u) nid)]
        [else (insert-stmt-after! g at)]))
    (hash-set! visited nid #t)
    nid)
  ;; insert_stmt_after: after AT, numbered like AT; after a PHI at the
  ;; start of its block (gsi_after_labels), numbered like the statement
  ;; found there (the last one, or 1, when there is none)
  (define (insert-stmt-after! g at)
    (cond
      [(mfn-phi? m at) (insert-after-labels! (mfn-bb m at) g)]
      [else (let ([nid (mfn-insert-after! m at g)]) (hash-set! uid nid (hash-ref uid at)) nid)]))
  (define (insert-after-labels! bb g)
    (define first (for/first ([x (in-list (mfn-stmts m bb))] #:unless (glabel? (mfn-stmt m x))) x))
    (define last (mfn-last m bb))
    (define nid (if first (mfn-insert-before! m first g) (mfn-append! m bb g)))
    (hash-set! uid nid (cond [first (hash-ref uid first)] [last (hash-ref uid last)] [else 1]))
    nid)
  ;; build_and_add_sum: NAME = OP1 CODE OP2 in TYPE after the later of the
  ;; operands' definitions (reassoc_stmt_dominates_stmt_p), or at the start
  ;; of the entry block's successor when neither has a defining statement;
  ;; marked visited -> the new statement
  (define (build-and-add-sum! type op1 op2 code)
    (define-values (nn st1) (make-ssa-name st type))
    (set! st st1)
    (define g (gassign #f (hasheq) nn code op1 op2 #f))
    (define d1 (and (ssa-name? op1) (mfn-def m op1)))
    (define d2 (and (ssa-name? op2) (mfn-def m op2)))
    (define nid
      (cond
        [(and (not d1) (not d2))
         (insert-after-labels! (GEdge-dest (pvector-ref (cfg-succs cfg ENTRY) 0)) g)]
        [else (insert-stmt-after! g (if (or (not d1) (and d2 (stmt-dominates? d1 d2))) d2 d1))]))
    (hash-set! visited nid #t)
    nid)

  (define (remove-visited-chain! var)
    (let loop ([var var])
      (when (and (ssa-name? var) (mfn-zero-uses? m var))
        (define id (mfn-def m var))
        (define g (and id (mfn-stmt m id)))
        (when (and g (gassign? g) (hash-ref visited id #f))
          (define next (gassign-rhs1 g))
          (release-stmt! id)
          (loop next)))))

  ;; rewrite_expr_tree -> the lhs
  (define (rewrite! id code opindex ops changed next-changed)
    (define g (mfn-stmt m id))
    (define rhs1 (gassign-rhs1 g)) (define rhs2 (gassign-rhs2 g)) (define lhs (gassign-lhs g))
    (cond
      [(= (+ opindex 2) (length ops))
       (define o1 (oe-op (list-ref ops opindex))) (define o2 (oe-op (list-ref ops (add1 opindex))))
       (cond
         [(and (same-op? rhs1 o1) (same-op? rhs2 o2)) lhs]
         [else
          (define new-lhs
            (cond
              [(or changed (and (not (and (same-op? rhs1 o2) (same-op? rhs2 o1))) (> opindex 0)))
               (define-values (at before?) (find-insert-point id o1 o2))
               (define-values (nn st1) (make-ssa-name st (tree-type lhs)))
               (set! st st1)
               (insert-new! at before? (gassign (gassign-loc g) (hasheq) nn code o1 o2 #f) (hash-ref uid id))
               nn]
              [else
               (mfn-replace! m id (gassign (gassign-loc g) (gassign-flags g) lhs code o1 o2 #f))
               lhs]))
          (when (and (not (same-op? rhs1 o1)) (not (same-op? rhs1 o2))) (remove-visited-chain! rhs1))
          new-lhs])]
      [else
       (define o (oe-op (list-ref ops opindex)))
       (define new-rhs1 (rewrite! (mfn-def m rhs1) code (add1 opindex) ops
                                  (or changed (not (same-op? o rhs2)) next-changed) #f))
       (cond
         [(or (not (same-op? o rhs2)) (not (same-op? new-rhs1 rhs1)))
          (cond
            [changed
             (define-values (at before?) (find-insert-point id new-rhs1 o))
             (define-values (nn st1) (make-ssa-name st (tree-type lhs)))
             (set! st st1)
             (insert-new! at before? (gassign (gassign-loc g) (hasheq) nn code new-rhs1 o #f) (hash-ref uid id))
             nn]
            [else
             (mfn-replace! m id (gassign (gassign-loc g) (gassign-flags g) lhs code new-rhs1 o #f))
             lhs])]
         [else lhs])]))

;; ---- rewrite_expr_tree_parallel ----------------------------------------
  ;; get_reassociation_width: the target width (aarch64_reassociation_width
  ;; for an integral mode: int_reassoc_width = 2 in both versions' tuning,
  ;; 12.5 cortexa73, 15.2 generic_armv8_a; --param tree-reassoc-width is 0)
  ;; reduced to the least width with the same get_required_cycles.  The
  ;; GCC 13+ FMA terms do not apply: no FMA for integral types (mult_num
  ;; 0) and the loop-carried FMA check only acts on width 1
  (define TARGET-INT-REASSOC-WIDTH 2)
  (define (required-cycles n w)
    (define res (quotient n (* 2 w)))
    (define rest (- n (* res w)))
    (+ res (if (= rest (arithmetic-shift 1 (sub1 (integer-length rest)))) (sub1 (integer-length rest)) (integer-length rest))))
  (define (reassociation-width n)
    (define width0 TARGET-INT-REASSOC-WIDTH)
    (cond
      [(= width0 1) 1]
      [else
       (define best (required-cycles n width0))
       (let loop ([width width0] [wmin 1])
         (cond
           [(<= width wmin) width]
           [else
            (define mid (quotient (+ width wmin) 2))
            (cond
              [(= (required-cycles n mid) best) (loop mid wmin)]
              [(< wmin mid) (loop width mid)]
              [else width])]))]))
  ;; the statements of the linearized chain, bottom first: the last one is
  ;; statement ID, each other the definition of the next one's rhs1
  (define (chain-stmts id n)
    (define v (make-vector n #f))
    (vector-set! v (sub1 n) id)
    (for ([i (in-range (- n 2) -1 -1)])
      (vector-set! v i (mfn-def m (gassign-rhs1 (mfn-stmt m (vector-ref v (add1 i)))))))
    v)
  (define (set-rhs! id a b)
    (define g (mfn-stmt m id))
    (mfn-replace! m id (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) (gassign-code g) a b #f)))

  ;; GCC 12: statements are emitted from the bottom of the chain; the first
  ;; WIDTH take two operands each (swap_ops_for_binary_stmt on the last
  ;; three left first), after that the results of the oldest unused
  ;; statements are combined, with the next operand while one is left;
  ;; the original statement becomes the last one
  (define (rewrite-parallel-12! id code width ops0)
    (define ops (list->vector ops0))
    (define op-num (vector-length ops))
    (define stmt-num (sub1 op-num))
    (define last-rhs1 (gassign-rhs1 (mfn-stmt m id)))
    (define type (tree-type last-rhs1))
    (define stmts (chain-stmts id stmt-num))
    (define (lhs-of k) (gassign-lhs (mfn-stmt m (vector-ref stmts k))))
    (let loop ([i 0] [op-index (sub1 op-num)] [stmt-index 0] [ready 0])
      (when (< i stmt-num)
        (define ready1 (if (and (= ready 0) (or (>= (- i stmt-index) width) (< op-index 1))) i ready))
        (define-values (op1 op2 op-index* stmt-index* ready*)
          (cond
            [(> ready1 0)
             (define o1 (lhs-of stmt-index))
             (define si1 (add1 stmt-index))
             (define-values (o2 oi si2)
               (cond
                 [(> ready1 si1) (values (lhs-of si1) op-index (add1 si1))]
                 [(>= op-index 0) (values (oe-op (vector-ref ops op-index)) (sub1 op-index) si1)]
                 [else (values (lhs-of si1) op-index (add1 si1))]))
             (values o1 o2 oi si2 (if (>= si2 ready1) 0 ready1))]
            [else
             (when (> op-index 1) (swap3! ops (- op-index 2)))
             (values (oe-op (vector-ref ops (sub1 op-index))) (oe-op (vector-ref ops op-index))
                     (- op-index 2) stmt-index ready1)]))
        ;; emitting the last statement ends the loop
        (define i* (if (and (< op-index* 0) (= stmt-index* i)) (sub1 stmt-num) i))
        (if (= i* (sub1 stmt-num))
            (set-rhs! (vector-ref stmts i*) op1 op2)
            (vector-set! stmts i* (build-and-add-sum! type op1 op2 code)))
        (loop (add1 i*) op-index* stmt-index* ready*)))
    (remove-visited-chain! last-rhs1))

  ;; GCC 13+: operands of loop-carried (biased) names are split off while
  ;; more than four others remain; WIDTH chains (at most half the
  ;; operands each) start with two operands, the remaining operands are
  ;; attached round-robin, the chains are summed pairwise and the
  ;; original statement adds the normal and the biased results
  (struct stk (vec [n #:mutable]))
  (define (stk-pop! s) (set-stk-n! s (sub1 (stk-n s))) (vector-ref (stk-vec s) (stk-n s)))
  (define (rewrite-parallel! id code width ops)
    (define op-num (length ops))
    (define stmt-num (sub1 op-num))
    (define last-rhs1 (gassign-rhs1 (mfn-stmt m id)))
    (define type (tree-type last-rhs1))
    (define stmts (chain-stmts id stmt-num))
    (define (lhs-of k) (gassign-lhs (mfn-stmt m (vector-ref stmts k))))
    (define-values (nrm bia normal-num)
      (for/fold ([nrm '()] [bia '()] [nn op-num]) ([o (in-list ops)])
        (if (and (ssa-name? (oe-op o)) (hash-ref biased (ssa-name-version (oe-op o)) #f) (> nn 4))
            (values nrm (cons o bia) (sub1 nn))
            (values (cons o nrm) bia nn))))
    (define has-biased (pair? bia))
    (define ops-normal (stk (list->vector (reverse nrm)) (length nrm)))
    (define ops-biased (stk (list->vector (reverse bia)) (length bia)))
    (define width-normal (min width (quotient normal-num 2)))
    (define width-biased (min width (quotient (- op-num normal-num) 2)))
    (define ops1 ops-normal)
    (define width-count width-normal) (define width-active width-normal)
    (define ops-changed #f) (define last1 0) (define last2 0)
    (for ([i (in-range stmt-num)])
      (when (and (= width-count 0) (eq? ops1 ops-normal))
        (set! ops1 ops-biased) (set! width-count width-biased) (set! width-active width-biased) (set! ops-changed #t))
      (when (> (stk-n ops1) 2) (swap3! (stk-vec ops1) (- (stk-n ops1) 3)))
      (cond
        [(or (< i width-active) (and ops-changed (<= i (+ last1 width-active))))
         (define t0 (oe-op (stk-pop! ops1)))
         (define t1 (oe-op (stk-pop! ops1)))
         (vector-set! stmts i (build-and-add-sum! type t1 t0 code))]
        [(= (stk-n ops1) 0)
         ;; BIASED_END_STMT = 1, NORMAL_END_STMT = 2
         (when (and (= width-count 1) (= last2 0)) (set! last2 (- i 1)))
         (when (and (= width-count 2) (not has-biased)) (set! last1 (- i 1)) (set! last2 (- i 2)))
         (cond
           [(and (not (= last1 0)) (or (not (= last2 0)) (not has-biased)))
            (set-rhs! (vector-ref stmts i) (lhs-of last1) (lhs-of last2))]
           [else
            (vector-set! stmts i (build-and-add-sum! type (lhs-of (- i width-count)) (lhs-of (+ (- i width-count) 1)) code))
            (set! width-count (sub1 width-count))
            (when (= width-count 1)
              (if (> (stk-n ops-biased) 0) (set! last1 i) (set! last2 i))
              (set! width-count (sub1 width-count)))])]
        [else
         (define op1 (oe-op (stk-pop! ops1)))
         ;; SPECIAL_BIASED_END_STMT = 0: a single biased operand
         (if (= width-count 0)
             (set-rhs! (vector-ref stmts i) (lhs-of last1) op1)
             (vector-set! stmts i (build-and-add-sum! type (lhs-of (- i width-active)) op1 code)))]))
    (remove-visited-chain! last-rhs1))

  (define (associative? code) (memq code '(plus_expr mult_expr bit_and_expr bit_ior_expr bit_xor_expr min_expr max_expr)))

  ;; reassociate_bb
  (define (reassociate-bb! bb)
    (maybe-range-tests-at! bb)
    (let loop ([id (mfn-last m bb)])
      (when id
        (define prev0 (mfn-prev m id))
        (define g (mfn-stmt m id))
        (when (gassign? g)
          (define code (gassign-code g))
          (define lhs (gassign-lhs g))
          (cond
            [(hash-ref visited id #f)
             (when (and (ssa-name? lhs) (mfn-zero-uses? m lhs)) (release-stmt! id))]
            [(not (eq? (gimple-rhs-class st code) 'binary)) (void)]
            [(and (not (memq code '(bit_ior_expr bit_and_expr bit_xor_expr min_expr max_expr)))
                  (not (reassociable-type? (tree-type lhs))))
             (void)]
            [(not (associative? code)) (void)]
            [(and (ssa-name? lhs) (mfn-zero-uses? m lhs)) (void)]
            [else
             (hash-set! visited id #t)
             (define ops0 (linearize! id '()))
             (define orig-len (length ops0))
             (define ops1b (optimize-ops code (sort ops0 oe<?)))
             (define ops1a (if (memq code '(bit_ior_expr bit_and_expr)) (range-tests-on-ops code ops1b) ops1b))
             ;; negate_result: a trailing -1 of a multiplication is dropped
             ;; and the result negated
             (define negate? (and (eq? code 'mult_expr) (> (length ops1a) 1) (minus-one? (oe-op (last ops1a)))))
             (define ops1 (if negate? (drop-right ops1a 1) ops1a))
             (define new-lhs
              (cond
               [(= 1 (length ops1))
                (define op (oe-op (car ops1)))
                (mfn-replace! m id (gassign (gassign-loc g) (gassign-flags g) lhs (tree-code op) op #f #f))
                lhs]
               [else
                (define ops2
                  (if (and (> (length ops1) 2) (memq code '(bit_and_expr bit_ior_expr bit_xor_expr)) (icst? (oe-op (last ops1))))
                      (let ([v (list->vector ops1)])
                        (define n (sub1 (vector-length v)))
                        (define t (vector-ref v 0)) (vector-set! v 0 (vector-ref v n)) (vector-set! v n t)
                        (vector->list v))
                      ops1))
                (define width (if (and (not early?) (> (length ops2) 3)) (reassociation-width (length ops2)) 1))
                (cond
                  [(> width 1)
                   (if (< (gcc-major-version st0) 13)
                       (rewrite-parallel-12! id code width ops2)
                       (rewrite-parallel! id code width ops2))
                   lhs]
                  [else
                   (define ops3 (if (>= (length ops2) 3) (swap-ops ops2 (- (length ops2) 3) id) ops2))
                   (rewrite! id code 0 ops3 negate? (not (= (length ops3) orig-len)))])]))
             ;; the statement defining LHS now defines a new name, and
             ;; LHS = -(the chain's result) follows it
             (when negate?
               (define rg (mfn-stmt m id))
               (define-values (tmp st1) (make-ssa-name st (tree-type lhs)))
               (set! st st1)
               (mfn-replace! m id (gassign (gassign-loc rg) (gassign-flags rg) tmp (gassign-code rg) (gassign-rhs1 rg) (gassign-rhs2 rg) (gassign-rhs3 rg)))
               (define nid (mfn-insert-after! m id (gassign #f (hasheq) lhs 'negate_expr (if (same-op? new-lhs lhs) tmp new-lhs) #f #f)))
               (hash-set! uid nid (hash-ref uid id))
               (hash-set! negated id #t))]))
        (cond
          ;; gsi_prev from the inserted negate: the statement again
          [(hash-ref negated id #f) (hash-remove! negated id) (loop id)]
          ;; gsi_prev from the current position (the removed statement's predecessor)
          [else (loop (if (mfn-live? m id) (mfn-prev m id) prev0))]))))
  (define negated (make-hasheqv))
  ;; integer_minus_onep
  (define (minus-one? t)
    (and (icst? t)
         (= (integer-cst-value t) (if (type-unsigned?* st (tree-type t)) (sub1 (expt 2 (type-precision* st (tree-type t)))) -1))))

  ;; ---- break_up_subtract_bb --------------------------------------------
  ;; negate_value: the negation of T, computed before statement AT; a
  ;; single-use PLUS_EXPR definition is negated operand-wise into a new
  ;; addition (the old one is marked visited and dies)
  (define (negate-value! t at)
    (define did (and (ssa-name? t) (mfn-def m t)))
    (define dg (and did (mfn-stmt m did)))
    (cond
      [(and dg (gassign? dg) (ssa-name? (gassign-lhs dg)) (mfn-single-use? m (gassign-lhs dg))
            (eq? (gassign-code dg) 'plus_expr))
       (define r1 (negate-value! (gassign-rhs1 dg) did))
       (define r2 (negate-value! (gassign-rhs2 dg) did))
       (define-values (nn st1) (make-ssa-name st (tree-type (gassign-lhs dg))))
       (set! st st1)
       (hash-set! visited did #t)
       (define nid (mfn-insert-before! m did (gassign #f (hasheq) nn 'plus_expr r1 r2 #f)))
       (hash-set! uid nid (hash-ref uid did))
       nn]
      [(fold-const-unop st 'negate_expr (tree-type t) t) => values]
      [else
       ;; force_gimple_operand_gsi: a new temporary before AT, numbered
       ;; like AT
       (define-values (nn st1) (make-ssa-name st (tree-type t)))
       (set! st st1)
       (define nid (mfn-insert-before! m at (gassign #f (hasheq) nn 'negate_expr t #f #f)))
       (hash-set! uid nid (hash-ref uid at))
       nn]))
  ;; should_break_up_subtract
  (define (should-break-up? id)
    (define g (mfn-stmt m id))
    (define l (loop-containing (mfn-bb m id)))
    (define (plus-def? t) (and (ssa-name? t) (let ([d (mfn-def m t)]) (and d (reassociable-op? d 'plus_expr l)))))
    (define lhs (gassign-lhs g))
    (define user (and (ssa-name? lhs) (mfn-single-use? m lhs) (car (mfn-use-ids m lhs))))
    (define ug (and user (mfn-stmt m user)))
    (or (plus-def? (gassign-rhs1 g)) (plus-def? (gassign-rhs2 g))
        (and ug (gassign? ug)
             (or (memq (gassign-code ug) '(plus_expr mult_expr))
                 (and (eq? (gassign-code ug) 'minus_expr) (same-op? (gassign-rhs1 ug) lhs))))
        #f))
  (define (break-up-subtract-bb! bb)
    (let loop ([id (mfn-first m bb)] [k 1])
      (when id
        (define g (mfn-stmt m id))
        (hash-set! visited id #f)
        (hash-set! uid id k)
        (when (and (gassign? g) (reassociable-type? (tree-type (gassign-lhs g))))
          (case (gassign-code g)
            [(minus_expr)
             (when (should-break-up? id)
               (define n2 (negate-value! (gassign-rhs2 g) id))
               (define g1 (mfn-stmt m id))
               (mfn-replace! m id (gassign (gassign-loc g1) (gassign-flags g1) (gassign-lhs g1) 'plus_expr (gassign-rhs1 g1) n2 #f)))]
            [(negate_expr) (set! plus-negates (append plus-negates (list (gassign-lhs g))))]))
        (loop (mfn-next m id) (add1 k)))))

  ;; ---- repropagate_negates --------------------------------------------
  (define (repropagate-negates!)
    (let loop ([i 0])
      (when (< i (length plus-negates))
        (define negate (list-ref plus-negates i))
        (define user (and (mfn-single-use? m negate) (car (mfn-use-ids m negate))))
        (define ug (and user (mfn-stmt m user)))
        (when (and ug (gassign? ug))
          (define negateop (gassign-rhs1 (mfn-def-stmt m negate)))
          (case (gassign-code ug)
            [(plus_expr)
             ;; the negate goes to the right, then x + -y -> x - y
             (when (same-op? (gassign-rhs1 ug) negate) (swap-operands! user))
             (define ug1 (mfn-stmt m user))
             (when (same-op? (gassign-rhs2 ug1) negate)
               (mfn-replace! m user (gassign (gassign-loc ug1) (gassign-flags ug1) (gassign-lhs ug1) 'minus_expr (gassign-rhs1 ug1) negateop #f)))]
            [(minus_expr)
             (cond
               [(same-op? (gassign-rhs1 ug) negate)
                ;; x = -a; y = x - b -> x' = a + b; y = -x' (queued again)
                (define feed (mfn-def m negate))
                (define-values (x st1) (make-ssa-name st (tree-type (gassign-lhs (mfn-stmt m feed)))))
                (set! st st1)
                (define nid (mfn-insert-before! m user (gassign #f (hasheq) x 'plus_expr negateop (gassign-rhs2 ug) #f)))
                (hash-set! uid nid (hash-ref uid user))
                (mfn-replace! m user (gassign (gassign-loc ug) (gassign-flags ug) (gassign-lhs ug) 'negate_expr x #f #f))
                (release-stmt! feed)
                (set! plus-negates (append plus-negates (list (gassign-lhs ug))))]
               [else
                ;; x = -a; y = b - x -> y = b + a
                (mfn-replace! m user (gassign (gassign-loc ug) (gassign-flags ug) (gassign-lhs ug) 'plus_expr (gassign-rhs1 ug) negateop #f))])]
            [else (void)]))
        (loop (add1 i)))))

  ;; do_reassoc: break_up_subtract_bb over the dominator tree, then
  ;; reassociate_bb over the post-dominator tree.  first_dom_son order
  ;; of a freshly computed tree: et_set_father prepends each block of
  ;; the chain, so the sons come in descending chain order.  GCC 12
  ;; recurses (preorder, first son first); GCC 13+ pushes the sons on a
  ;; worklist and pops the last pushed
  (define chain-pos (for/hasheqv ([bb (in-pvector (cfg-bbs cfg))] [k (in-naturals)]) (values bb k)))
  (define (gcc-sons d n)
    (define i (dom-index d n))
    (if i
        (sort (for/list ([k (in-pvector (dom-children d i))]
                         #:unless (memv (dom-node d k) (list ENTRY EXIT)))
                (dom-node d k))
              > #:key (lambda (b) (hash-ref chain-pos b)))
        '()))
  (define (walk-tree d root visit!)
    (cond
      [(< (gcc-major-version st0) 13)
       (let rec ([n root])
         (unless (memv n (list ENTRY EXIT)) (visit! n))
         (for-each rec (gcc-sons d n)))]
      [else
       (let loop ([work (reverse (gcc-sons d root))])
         (unless (null? work)
           (visit! (car work))
           (loop (append (reverse (gcc-sons d (car work))) (cdr work)))))]))
  ;; ======================================================================
  ;; range tests: optimize_range_tests (within a BIT_AND / BIT_IOR operand
  ;; list) and maybe_optimize_range_tests (across a chain of conditions);
  ;; the fold-const helpers are in range-fold.rkt
  ;; ======================================================================
  (struct rentry (exp in-p low high strict idx) #:mutable)
  (struct rop (op rank id) #:mutable)     ; op: tree, #f (the GIMPLE_COND of block ID) or 'error
  (define cfg-cleanup-needed #f)
  ;; ssa_name_maybe_undef_p (GCC >= 15, mark_ssa_maybe_undefs): an
  ;; undefined default definition (not of a parameter), or a PHI result
  ;; with such an argument, transitively
  (define maybe-undef
    (let ([h (make-hasheqv)])
      (when (>= (gcc-major-version st0) 15)
        (for ([n (in-list names)] #:when (and (ssa-default-def? n) (not (ssa-virtual? n))))
          (define v (ssa-name-var n))
          (unless (and v (memq (tree-code v) '(parm_decl result_decl)))
            (hash-set! h (ssa-name-version n) #t)))
        (let loop ()
          (define changed #f)
          (for* ([bb (in-pvector (cfg-bbs cfg))] [pid (in-list (mfn-phis m bb))])
            (define ph (mfn-stmt m pid))
            (define r (gphi-result ph))
            (when (and (not (ssa-virtual? r)) (not (hash-ref h (ssa-name-version r) #f))
                       (for/or ([a (in-pvector (gphi-args ph))])
                         (and (ssa-name? (cdr a)) (hash-ref h (ssa-name-version (cdr a)) #f))))
              (hash-set! h (ssa-name-version r) #t)
              (set! changed #t)))
          (when changed (loop))))
      h))
  (define (maybe-undef? t) (and (ssa-name? t) (hash-ref maybe-undef (ssa-name-version t) #f)))
  ;; the same tree (pointer equality in GCC; SSA names by version here)
  (define (same-exp? a b) (or (eq? a b) (and a b (ssa-name? a) (ssa-name? b) (= (ssa-name-version a) (ssa-name-version b)))))
  (define (G) (gs))
  (define (bool-type) (boolean-type (G)))
  (define (fresh! type) (let-values ([(n s) (make-ssa-name (G) type)]) (gs! s) n))
  (define (last-stmt-id bb) (mfn-last m bb))
  (define (def-stmt t) (let ([id (and (ssa-name? t) (mfn-def m t))]) (and id (mfn-stmt m id))))
  (define (int-type? t) (integral-type-p (G) t))
  (define (bool-like? t) (or (eq? (type-code (G) t) 'boolean_type) (and (= 1 (ty-prec t)) (ty-uns? t))))

  ;; init_range_entry
  (define (init-range-entry! r exp0 cond-id)
    (set-rentry-exp! r #f) (set-rentry-in-p! r #f) (set-rentry-strict! r #f)
    (set-rentry-low! r #f) (set-rentry-high! r #f)
    (unless (and exp0 (not (and (ssa-name? exp0) (int-type? (tree-type exp0)))))
      (let/ec return
        (define exp exp0)
        (define low (if exp (icst (tree-type exp) 0) (icst (bool-type) 0)))
        (define high low)
        (define in-p #f) (define strict #f)
        (define is-bool
          (cond
            [(not exp) #t]
            [(= 1 (ty-prec (tree-type exp))) (if (ty-uns? (tree-type exp)) #t (return (void)))]
            [(eq? (type-code (G) (tree-type exp)) 'boolean_type) #t]
            [else #f]))
        (let loop ()
          (define-values (code arg0 arg1 exp-type ok)
            (cond
              [exp
               (define g (def-stmt exp))
               (if (and g (gassign? g))
                   (values (gassign-code g) (gassign-rhs1 g) (gassign-rhs2 g) (tree-type exp) #t)
                   (values #f #f #f #f #f))]
              [else
               (define g (mfn-stmt m cond-id))
               (values (gcond-code g) (gcond-lhs g) (gcond-rhs g) (bool-type) #t)]))
          (when (and ok (ssa-name? arg0) (not (maybe-undef? arg0)))
            (define (step!)
              (define-values (nexp l h i s) (make-range-step code arg0 arg1 exp-type low high in-p strict))
              (when nexp
                (set! low l) (set! high h) (set! in-p i) (set! strict s) (set! exp nexp)
                (loop)))
            (case code
              [(bit_not_expr)
               (when (and (eq? (type-code (G) (tree-type exp)) 'boolean_type)
                          (or (and high (integer-zerop high)) (and low (integer-onep low))))
                 (set! in-p (not in-p)) (set! exp arg0) (loop))]
              [(ssa_name) (set! exp arg0) (loop)]
              [(nop_expr convert_expr)
               (cond
                 [is-bool
                  (when (and (or (= 1 (ty-prec exp-type)) (eq? (type-code (G) exp-type) 'boolean_type))
                             (> (ty-prec (tree-type arg0)) 1))
                    (return (void)))]
                 [(= 1 (ty-prec (tree-type arg0))) (if (ty-uns? (tree-type arg0)) (set! is-bool #t) (return (void)))]
                 [(eq? (type-code (G) (tree-type arg0)) 'boolean_type) (set! is-bool #t)])
               (step!)]
              [(eq_expr ne_expr lt_expr le_expr ge_expr gt_expr) (set! is-bool #t) (step!)]
              [else (if is-bool (step!) (return (void)))])))
        (when is-bool
          (set-rentry-exp! r exp) (set-rentry-in-p! r in-p) (set-rentry-low! r low)
          (set-rentry-high! r high) (set-rentry-strict! r strict)))))

  ;; range_entry_cmp as a less-than
  (define (rentry<? p q)
    (define (ssa? r) (and (rentry-exp r) (ssa-name? (rentry-exp r))))
    (define (by-idx) (< (rentry-idx p) (rentry-idx q)))
    (cond
      [(ssa? p)
       (cond
         [(not (ssa? q)) #f]
         [(< (ssa-name-version (rentry-exp p)) (ssa-name-version (rentry-exp q))) #t]
         [(> (ssa-name-version (rentry-exp p)) (ssa-name-version (rentry-exp q))) #f]
         [else
          (define pl (rentry-low p)) (define ql (rentry-low q))
          (define ph (rentry-high p)) (define qh (rentry-high q))
          (cond
            [(and pl (not ql)) #f]
            [(and (not pl) ql) #t]
            [(and pl ql (< (icst-val pl) (icst-val ql))) #t]
            [(and pl ql (> (icst-val pl) (icst-val ql))) #f]
            [(and ph (not qh)) #t]
            [(and (not ph) qh) #f]
            [(and ph qh (< (icst-val ph) (icst-val qh))) #t]
            [(and ph qh (> (icst-val ph) (icst-val qh))) #f]
            [else (by-idx)])])]
      [(ssa? q) #t]
      [else (by-idx)]))

  ;; insert the statements of SEQ (and any made for TEM) before / after AT,
  ;; numbered like AT -> the last inserted id
  (define (insert-seq! at before? gs*)
    (define u (hash-ref uid at 1))
    (for/fold ([pos at]) ([g (in-list gs*)])
      (define nid (if (and before? (eqv? pos at)) (mfn-insert-before! m at g) (mfn-insert-after! m pos g)))
      (hash-set! uid nid u)
      (if before? at nid)))
  ;; force_into_ssa_name (TEM): its statements, then a copy of a constant
  (define (force-into-ssa tem)
    (define-values (v stmts) (force-gimple-operand tem))
    (cond
      [(ssa-name? v) (values v stmts)]
      [else (define n (fresh! (tree-type v))) (values n (append stmts (list (gassign #f (hasheq) n (tree-code v) v #f #f))))]))

  (define (bb-of-op o) (rop-id o))
  (define (ior-op? opcode o) (or (eq? opcode 'bit_ior_expr) (and (eq? opcode 'error) (eq? (rop-rank o) 'bit_ior_expr))))

  ;; arith_code_with_undefined_signed_overflow
  (define (undefined-overflow-code? c) (memq c '(abs_expr absu_expr mult_expr minus_expr negate_expr plus_expr pointer_plus_expr)))

  ;; update_range_test
  (define (update-range-test! range others opcode ops exp seq in-p low high strict)
    (define idx (rentry-idx range))
    (define swap-with #f)
    (define rewrite-first #f) (define rewrite-last #f)
    (when (eq? opcode 'error)
      (define orig-bb (rop-id (vector-ref ops idx)))
      (define range-bb orig-bb)
      (for ([o (in-list others)])
        (define this-bb (rop-id (vector-ref ops (rentry-idx o))))
        (when (and (not (= range-bb this-bb)) (dom-dominates? dom (dom-index dom this-bb) (dom-index dom range-bb)))
          (set! swap-with o) (set! range-bb this-bb) (set! idx (rentry-idx o))))
      (when (and (pair? seq) swap-with)
        (set! rewrite-first range-bb) (set! rewrite-last orig-bb)
        (set! idx (rentry-idx range)) (set! swap-with #f)))
    (define o (vector-ref ops idx))
    (define op (rop-op o))
    (define stmt-id (if op (mfn-def m op) (last-stmt-id (rop-id o))))
    (define optype (if op (tree-type op) (bool-type)))
    (define tem0 (build-range-check optype exp in-p low high))
    (cond
      [(not tem0) #f]
      [(and op (ssa-default-def? op))
       ;; no place for the new comparison: only OP itself can be the test
       #f]
      [else
       (when swap-with
         (define t (rentry-idx range)) (set-rentry-idx! range (rentry-idx swap-with)) (set-rentry-idx! swap-with t))
       ;; rewrite_to_defined_overflow of the blocks in between
       (when rewrite-last
         (let loop ([bb rewrite-last])
           (unless (= bb rewrite-first)
             (for ([id (in-list (mfn-stmts m bb))])
               (define g (mfn-stmt m id))
               (when (and (gassign? g) (ssa-name? (gassign-lhs g)))
                 (define t (tree-type (gassign-lhs g)))
                 (when (and (or (int-type? t) (pointer-type-p (G) t)) (ty-undef? t)
                            (undefined-overflow-code? (gassign-code g)))
                   (error 'reassoc "range test: rewrite_to_defined_overflow is not ported"))))
             (loop (pvector-first (cfg-preds cfg bb))))))
       (define tem1 (if (ior-op? opcode o) (invert-truthvalue tem0) tem0))
       (define tem2 (fold-convert-range optype tem1))
       (define stmt (mfn-stmt m stmt-id))
       (define-values (tem stmts) (force-into-ssa tem2))
       (cond
         [(not (same-exp? op (rentry-exp range)))
          (insert-seq! stmt-id #t (append seq stmts))]
         [(not (gphi? stmt))
          (insert-seq! stmt-id #f (append seq stmts))]
         [else (error 'reassoc "range test: insertion after a PHI is not ported")])
       (for ([g (in-list (append seq stmts))])
         (void))
       (set-rop-op! o tem)
       (set-rentry-exp! range exp) (set-rentry-low! range low) (set-rentry-high! range high)
       (set-rentry-in-p! range in-p) (set-rentry-strict! range #f)
       (for ([r (in-list others)])
         (define oo (vector-ref ops (rentry-idx r)))
         (cond
           [(eq? opcode 'error)
            (set-rop-op! oo (if (rop-op oo)
                                (icst (tree-type (rop-op oo)) (if (eq? (rop-rank oo) 'bit_ior_expr) 0 1))
                                (icst (bool-type) (if (eq? (rop-rank oo) 'bit_ior_expr) 0 1))))]
           [else (set-rop-op! oo 'error)])
         (set-rentry-exp! r #f) (set-rentry-low! r #f) (set-rentry-high! r #f))
       #t]))

  ;; the precision of TYPE's mode
  (define (mode-prec t)
    (case (type-attr (G) t 'mode #f)
      [("QI") 8] [("HI") 16] [("SI") 32] [("DI") 64] [("TI") 128] [else (ty-prec t)]))
  (define (standard-int? t)
    (and (= (ty-prec t) (mode-prec t))))

  ;; optimize_range_tests_xor
  (define (rt-xor! opcode type lowi lowj highi highj ops ri rj)
    (define lowxor (const-op 'bit_xor_expr type lowi lowj))
    (cond
      [(not (and lowxor (integer-pow2? lowxor))) #f]
      [(not (cst-equal? lowxor (const-op 'bit_xor_expr type highi highj))) #f]
      [else
       (define-values (t exp lx li hi)
         (if (standard-int? type)
             (values type (rentry-exp ri) lowxor lowi highi)
             (let ([t2 (nonstandard-int-type (mode-prec type) (ty-uns? type))])
               (values t2 (fold-convert-range t2 (rentry-exp ri)) (fold-convert-range t2 lowxor)
                       (fold-convert-range t2 lowi) (fold-convert-range t2 highi)))))
       (define tem (icst t (bitwise-not (icst-val lx))))
       (define exp2 (gf-build2 'bit_and_expr t exp tem))
       (update-range-test! ri (list rj) opcode ops exp2 '() (rentry-in-p ri)
                           (const-op 'bit_and_expr t li tem) (const-op 'bit_and_expr t hi tem)
                           (or (rentry-strict ri) (rentry-strict rj)))]))
  ;; optimize_range_tests_diff
  (define (rt-diff! opcode type lowi lowj highi highj ops ri rj)
    (define tem1 (const-op 'minus_expr type highi lowi))
    (define tem2 (const-op 'minus_expr type highj lowj))
    (define d (const-op 'minus_expr type lowj lowi))
    (cond
      [(not (and tem1 (cst-equal? tem1 tem2))) #f]
      [(not (and d (integer-pow2? d))) #f]
      [else
       (define t (if (standard-int? type) (unsigned-type-for! type) (nonstandard-int-type (mode-prec type) #t)))
       (define mask (icst t (bitwise-not (icst-val (fold-convert-range t d)))))
       (define e1 (gf-build2 'minus_expr t (fold-convert-range t (rentry-exp ri)) (fold-convert-range t lowi)))
       (define e2 (gf-build2 'bit_and_expr t e1 mask))
       (update-range-test! ri (list rj) opcode ops e2 '() (rentry-in-p ri) (icst t 0) (fold-convert-range t tem2)
                           (or (rentry-strict ri) (rentry-strict rj)))]))
  ;; optimize_range_tests_1
  (define (rt-1! opcode first ranges ops xor?)
    (define n (vector-length ranges))
    (for/fold ([any #f]) ([i (in-range first n)])
      (define ri (vector-ref ranges i))
      (define type (and (rentry-exp ri) (tree-type (rentry-exp ri))))
      (cond
        [(or (not (rentry-exp ri)) (rentry-in-p ri) (not (int-type? type)) (not (rentry-high ri))) any]
        [else
         (define lowi (or (rentry-low ri) (rf-type-min type)))
         (define highi (rentry-high ri))
         (or (for/or ([j (in-range (add1 i) (min n (+ i 64)))])
               (define rj (vector-ref ranges j))
               (and (same-exp? (rentry-exp ri) (rentry-exp rj)) (not (rentry-in-p rj)) (rentry-low rj)
                    (let ([lowj (rentry-low rj)] [highj (or (rentry-high rj) (rf-type-max type))])
                      (and (> (icst-val lowj) (icst-val highi))
                           ((if xor? rt-xor! rt-diff!) opcode type lowi lowj highi highj ops ri rj)))))
             any)])))

  ;; optimize_range_tests_to_bit_test: the candidates are found; the
  ;; rewrite (the shift and mask test, branch_fixup) is not ported
  (define (rt-bit-test! opcode first ranges ops)
    (define n (vector-length ranges))
    (define prec 64)
    (for ([i (in-range first (sub1 n))])
      (define ri (vector-ref ranges i))
      (define type (and (rentry-exp ri) (tree-type (rentry-exp ri))))
      (when (and (rentry-exp ri) (not (rentry-in-p ri)) (int-type? type) (rentry-high ri))
        (define lowi (or (rentry-low ri) (rf-type-min type)))
        (define-values (exp _mask lowi2) (extract-bit-test-mask (rentry-exp ri) prec lowi lowi (rentry-high ri) #t))
        (when exp
          (define candidates
            (for/list ([j (in-range (add1 i) (min n (+ i 64)))]
                       #:when (let ([rj (vector-ref ranges j)])
                                (and (rentry-exp rj) (not (rentry-in-p rj))
                                     (let ([e (rentry-exp rj)])
                                       (or (same-exp? e exp)
                                           (and (eq? (tree-code e) 'bit_and_expr)
                                                (let ([e2 (tree-operand e 0)])
                                                  (or (same-exp? e2 exp)
                                                      (and (eq? (tree-code e2) 'plus_expr)
                                                           (same-exp? (gf-strip-nops (tree-operand e2 0)) exp)))))))
                                     (rentry-low rj)
                                     (let-values ([(e2 _m _l) (extract-bit-test-mask (rentry-exp rj) prec lowi2 (rentry-low rj)
                                                                                      (or (rentry-high rj) (rf-type-max (tree-type (rentry-low rj)))) #f)])
                                       (same-exp? e2 exp)))))
              j))
          (define entry-test-needed
            (not (and (ssa-name? exp)
                      (let ([r (gimple-range-global (G) fndecl exp)])
                        (and r (not (ir-undefined? r)) (not (ir-varying? r))
                             (<= (- (ir-upper r) (ir-lower r)) (sub1 prec)))))))
          (when (>= (length candidates) (if entry-test-needed 2 1))
            (error 'reassoc "range test: optimize_range_tests_to_bit_test is not ported"))))))
  ;; extract_bit_test_mask -> (values exp mask totallow) (the mask is not
  ;; needed for the candidate search)
  (define (extract-bit-test-mask exp prec totallow low high first?)
    (define tem (const-op 'minus_expr (tree-type high) high (fold-convert-range (tree-type high) low)))
    (cond
      [(or (not tem) (tree-overflow? tem) (< (icst-val tem) 0) (>= (icst-val tem) prec)) (values #f #f #f)]
      [else
       (define mx (add1 (icst-val tem)))
       (define-values (exp1 handled? tl)
         (cond
           [(and (eq? (tree-code exp) 'bit_and_expr) (icst? (tree-operand exp 1)))
            (define pr (ty-prec (tree-type exp)))
            (define msk (bitwise-and (bitwise-not (icst-val (tree-operand exp 1))) (sub1 (arithmetic-shift 1 pr))))
            (cond
              [(and (= 1 (bitcount msk)) (< msk (- prec mx)))
               (define e0 (tree-operand exp 0))
               (cond
                 [(and (integer-zerop low) (eq? (tree-code e0) 'plus_expr) (icst? (tree-operand e0 1)))
                  (define ret (gf-strip-nops (tree-operand e0 0)))
                  (define bias (- (icst-val (tree-operand e0 1))))
                  (cond
                    [first? (values ret #t (icst (tree-type ret) bias))]
                    [(not (< (icst-val totallow) bias)) (values #f #t #f)]
                    [(< (- bias (icst-val totallow)) (- prec mx (+ msk 0))) (values ret #t totallow)]
                    [else (values e0 #f totallow)])]
                 [else (values e0 #f totallow)])]
              [else (values exp #f totallow)])]
           [else (values exp #f totallow)]))
       (cond
         [handled? (values exp1 #t tl)]
         [first? (values exp1 #t low)]
         [(not (< (icst-val totallow) (icst-val low))) (values exp1 #t totallow)]
         [else
          (define t2 (- (icst-val low) (icst-val totallow)))
          (if (> t2 (- prec mx)) (values #f #f #f) (values exp1 #t totallow))])]))
  (define (bitcount n) (let loop ([n n] [c 0]) (if (zero? n) c (loop (arithmetic-shift n -1) (+ c (bitwise-and n 1))))))

  ;; optimize_range_tests_var_bound
  (define (rt-var-bound! opcode first ranges ops first-bb)
    (define n (vector-length ranges))
    (define mp (make-hasheqv))
    (for ([i (in-range first n)])
      (define r (vector-ref ranges i))
      (when (and (rentry-exp r) (ssa-name? (rentry-exp r)) (rentry-in-p r))
        (define t (tree-type (rentry-exp r)))
        (when (and (int-type? t) (not (ty-uns? t)) (rentry-low r) (integer-zerop (rentry-low r)) (not (rentry-high r)))
          (hash-set! mp (ssa-name-version (rentry-exp r)) i))))
    (cond
      [(zero? (hash-count mp)) #f]
      [else
       (for/fold ([any #f]) ([i (in-range 0 n)])
         (define r (vector-ref ranges i))
         (define in-p0 (rentry-in-p r))
         (cond
           [(not (and (rentry-low r) (rentry-high r))) any]
           [else
            (define in-p
              (cond
                [(and (integer-zerop (rentry-low r)) (integer-zerop (rentry-high r))) in-p0]
                [(and (rentry-exp r) (= 1 (ty-prec (tree-type (rentry-exp r)))) (ty-uns? (tree-type (rentry-exp r)))
                      (integer-onep (rentry-low r)) (integer-onep (rentry-high r)))
                 (not in-p0)]
                [else 'skip]))
            (define-values (sid ccode rhs1 rhs2)
              (cond
                [(eq? in-p 'skip) (values #f #f #f #f)]
                [(rentry-exp r)
                 (define g (and (ssa-name? (rentry-exp r)) (def-stmt (rentry-exp r))))
                 (if (and g (gassign? g))
                     (values (mfn-def m (rentry-exp r)) (gassign-code g) (gassign-rhs1 g) (gassign-rhs2 g))
                     (values #f #f #f #f))]
                [else
                 (define o (vector-ref ops (rentry-idx r)))
                 (define lid (last-stmt-id (rop-id o)))
                 (define g (mfn-stmt m lid))
                 (if (gcond? g) (values lid (gcond-code g) (gcond-lhs g) (gcond-rhs g)) (values #f #f #f #f))]))
            (cond
              [(not (and sid (ssa-name? rhs1) rhs2 (ssa-name? rhs2) (memq ccode '(gt_expr ge_expr lt_expr le_expr)))) any]
              [else
               (define c1 (if in-p (invert-cmp ccode) ccode))
               (define-values (a b c2) (if (memq c1 '(gt_expr ge_expr)) (values rhs2 rhs1 (swap-cmp c1)) (values rhs1 rhs2 c1)))
               (define k (hash-ref mp (ssa-name-version a) #f))
               (cond
                 [(not k) any]
                 [else
                  (define b2
                    (let loop ([b b])
                      (cond
                        [(not (eq? opcode 'error)) b]
                        [else
                         (define gid (mfn-def m b))
                         (define g (and gid (mfn-stmt m gid)))
                         (define bb2 (and gid (mfn-bb m gid)))
                         (cond
                           [(and bb2 (not (= bb2 first-bb)) (dom-dominates? dom (dom-index dom first-bb) (dom-index dom bb2)))
                            (cond
                              [(and (gassign? g) (memq (gassign-code g) '(nop_expr convert_expr)) (int-type? (tree-type (gassign-rhs1 g))))
                               (define op0 (gassign-rhs1 g))
                               (cond
                                 [(and (ty-uns? (tree-type op0)) (> (ty-prec (tree-type b)) (ty-prec (tree-type op0)))) b]
                                 [(and (= (ty-prec (tree-type b)) (ty-prec (tree-type op0))) (ssa-name? op0)) (loop op0)]
                                 [else #f])]
                              [(and (gassign? g) (eq? (gassign-code g) 'bit_and_expr) (icst? (gassign-rhs2 g))
                                    (>= (icst-val (gassign-rhs2 g)) 0))
                               b]
                              [else #f])]
                           [else b])])))
                  (cond
                    [(not b2) any]
                    [(let ([nz (get-nonzero-bits (G) b2)]) (bitwise-bit-set? nz (sub1 (ty-prec (tree-type b2))))) any]
                    [else (error 'reassoc "range test: optimize_range_tests_var_bound is not ported")])])])]))]))

  ;; optimize_range_tests_cmp_bitwise
  (define (rt-cmp-bitwise! opcode first ranges ops)
    (define n (vector-length ranges))
    (define v15? (>= (gcc-major-version st0) 15))
    (define buckets (make-hasheqv))
    (define chains (make-vector n 0))
    (define (rg k) (vector-ref ranges (sub1 k)))           ; 1-based
    (define (psi) (nonstandard-int-type 64 #t))           ; pointer_sized_int_node
    (define (ptr-like? t) (pointer-type-p (G) t))
    (define (useless? a b) (useless-type-conversion-p (G) a b))
    (for ([i (in-range first n)])
      (define r (vector-ref ranges i))
      (define e (rentry-exp r))
      (when (and e (ssa-name? e) (> (ty-prec (tree-type e)) 1) (not (eq? (type-code (G) (tree-type e)) 'boolean_type)))
        (define idx
          (cond
            [(and (rentry-low r) (rentry-high r) (rentry-in-p r) (cst-equal? (rentry-low r) (rentry-high r)))
             (define ix (if (integer-zerop (rentry-low r)) 0 1))
             (if (and (= ix 1) (not (= (icst-val (rentry-low r)) (if (ty-uns? (tree-type e)) (ty-max (tree-type e)) -1)))) #f ix)]
            [(and (rentry-high r) (icst? (rentry-high r)) (rentry-in-p r))
             (define prec (ty-prec (tree-type e)))
             (define w (bitwise-and (icst-val (rentry-high r)) (sub1 (arithmetic-shift 1 prec))))
             (define l (- prec (integer-length w)))
             (cond
               [(or (<= l 0) (>= l prec) (not (= w (sub1 (arithmetic-shift 1 (- prec l)))))) #f]
               [(not (or (and (ty-uns? (tree-type e)) (not (rentry-low r))) (and (rentry-low r) (integer-zerop (rentry-low r))))) #f]
               [else 2])]
            [(and (not (rentry-high r)) (rentry-low r) (not early?) (not (ty-uns? (tree-type e))) (integer-zerop (rentry-low r))) 3]
            [else #f]))
        (when idx
          (define b (+ (* 4 (ty-prec (tree-type e))) idx))
          (vector-set! chains i (hash-ref buckets b 0))
          (hash-set! buckets b (add1 i)))))
    (define any #f)
    (define (chain-from j) (let loop ([j j] [acc '()]) (if (= j 0) (reverse acc) (loop (vector-ref chains (sub1 j)) (cons j acc)))))
    (for ([b (in-list (sort (hash-keys buckets) <))])
      (let bucket ()
        (define i (hash-ref buckets b 0))
        (when (and (> i 0) (> (vector-ref chains (sub1 i)) 0))
          (define redo? #f)
          (define skip? #f)
          (when (= (remainder b 4) 2)
            (define this-prev i) (define other-prev 0)
            (for ([j (in-list (chain-from (vector-ref chains (sub1 i))))])
              (cond
                [(cst-equal? (rentry-high (rg i)) (rentry-high (rg j))) (vector-set! chains (sub1 this-prev) j) (set! this-prev j)]
                [(= other-prev 0) (hash-set! buckets b j) (set! other-prev j)]
                [else (vector-set! chains (sub1 other-prev) j) (set! other-prev j)]))
            (vector-set! chains (sub1 this-prev) 0)
            (unless (= other-prev 0) (vector-set! chains (sub1 other-prev) 0))
            (when (= 0 (vector-ref chains (sub1 i)))
              (set! skip? #t)
              (when (> other-prev 0) (set! redo? #t))))
          (unless skip?
            (define k
              (for/fold ([k i]) ([j (in-list (chain-from (vector-ref chains (sub1 i))))])
                (if (stmt-dominates? (mfn-def m (rentry-exp (rg k))) (mfn-def m (rentry-exp (rg j)))) j k)))
            (define type1 (let ([t (tree-type (rentry-exp (rg k)))]) (if (and v15? (ptr-like? t)) (psi) t)))
            (define type2 #f)
            (define strict #f)
            (define cands '())
            (define (push! j) (set! cands (append cands (list (rg j)))))
            (define (norm t) (if (and v15? (ptr-like? t)) (psi) t))
            (for ([j (in-list (chain-from i))])
              (define type (norm (tree-type (rentry-exp (rg j)))))
              (set! strict (or strict (rentry-strict (rg j))))
              (cond
                [(= (remainder b 4) 3)
                 (when (useless? type1 type)
                   (unless (eq? (rentry-in-p (rg j)) (rentry-in-p (rg k))) (push! j))
                   (set! type2 type1))]
                [(or (= j k) (useless? type1 type)) (void)]
                [(or (not type2) (useless? type2 type)) (unless type2 (set! type2 type)) (push! j)]
                [else (void)]))
            (define l (length cands))
            (for ([j (in-list (chain-from i))] #:unless (= j k))
              (define type (norm (tree-type (rentry-exp (rg j)))))
              (cond
                [(= (remainder b 4) 3)
                 (when (and (useless? type1 type) (eq? (rentry-in-p (rg j)) (rentry-in-p (rg k)))) (push! j))]
                [(useless? type1 type) (push! j)]
                [(or (not type2) (useless? type2 type)) (void)]
                [else (push! j)]))
            (push! k)
            (define seq '())
            (define (emit! type code a [b #f])
              (define nm (fresh! type))
              (set! seq (append seq (list (gassign #f (hasheq) nm code a b #f))))
              nm)
            (define op #f)
            (for ([r (in-list cands)] [id (in-naturals)])
              (cond
                [(= id 0) (set! op (rentry-exp r))]
                [else
                 (when (or (= id l) (and v15? (ptr-like? (tree-type op))))
                   (define code (if (= (remainder b 4) 3) 'bit_not_expr 'nop_expr))
                   (define type3 (if (>= id l) type1 (psi)))
                   (set! op (emit! type3 code op)))
                 (define type (tree-type (rentry-exp r)))
                 (define exp
                   (if (or (and v15? (ptr-like? type)) (and (>= id l) (not (useless? type1 type))))
                       (emit! (if (>= id l) type1 (psi)) 'nop_expr (rentry-exp r))
                       (rentry-exp r)))
                 (define code (if (= (remainder b 4) 3)
                                  (if (rentry-in-p r) 'bit_ior_expr 'bit_and_expr)
                                  (if (= (remainder b 4) 1) 'bit_and_expr 'bit_ior_expr)))
                 (set! op (emit! (if (>= id l) type1 type2) code op exp))]))
            (when (and v15? (ptr-like? (tree-type (rentry-exp (rg k)))))
              (set! op (emit! (tree-type (rentry-exp (rg k))) 'nop_expr op)))
            (define others (drop-right cands 1))
            (define rk (rg k))
            (cond
              [(update-range-test! rk others opcode ops op seq (rentry-in-p rk) (rentry-low rk) (rentry-high rk) strict)
               (set! any #t)]
              [else
               ;; gimple_seq_discard
               (for ([g (in-list seq)]) (gs! (ssa-queue-release (G) (ssa-name-version (gassign-lhs g)))))])
            (when (and (= (remainder b 4) 2) (not (= (hash-ref buckets b 0) i))) (set! redo? #t)))
          (when redo? (bucket)))))
    any)

  ;; optimize_range_tests -> any changes?
  (define (optimize-range-tests! opcode ops first-bb)
    (define length (vector-length ops))
    (cond
      [(= length 1) #f]
      [else
       (define ranges
         (for/vector ([o (in-vector ops)] [i (in-naturals)])
           (define r (rentry #f #f #f #f #f i))
           (init-range-entry! r (rop-op o) (and (not (rop-op o)) (last-stmt-id (rop-id o))))
           (when (ior-op? opcode o) (set-rentry-in-p! r (not (rentry-in-p r))))
           r))
       (define sorted (list->vector (sort (vector->list ranges) rentry<?)))
       (define first (or (for/first ([r (in-vector sorted)] [i (in-naturals)] #:when (and (rentry-exp r) (ssa-name? (rentry-exp r)))) i) length))
       (define any #f)
       ;; merge ranges of the same expression
       (let loop ([i first])
         (when (< i length)
           (define ri (vector-ref sorted i))
           (define-values (j in-p low high strict)
             (let jl ([j (add1 i)] [in-p (rentry-in-p ri)] [low (rentry-low ri)] [high (rentry-high ri)] [strict (rentry-strict ri)])
               (cond
                 [(>= j length) (values j in-p low high strict)]
                 [else
                  (define rj (vector-ref sorted j))
                  (cond
                    [(not (same-exp? (rentry-exp ri) (rentry-exp rj))) (values j in-p low high strict)]
                    [else
                     (define-values (ok n-in n-lo n-hi) (merge-ranges in-p low high (rentry-in-p rj) (rentry-low rj) (rentry-high rj)))
                     (if ok
                         (jl (add1 j) n-in n-lo n-hi (or strict (rentry-strict rj)))
                         (values j in-p low high strict))])])))
           (cond
             [(= j (add1 i)) (loop (add1 i))]
             [(update-range-test! ri (for/list ([k (in-range (add1 i) j)]) (vector-ref sorted k)) opcode ops (rentry-exp ri) '()
                                  in-p low high strict)
              (set! any #t) (loop j)]
             [else (loop (add1 i))])))
       (set! any (or (rt-1! opcode first sorted ops #t) any))
       (set! any (or (rt-1! opcode first sorted ops #f) any))
       (rt-bit-test! opcode first sorted ops)
       (set! any (or (rt-var-bound! opcode first sorted ops first-bb) any))
       (set! any (or (rt-cmp-bitwise! opcode first sorted ops) any))
       any]))

  ;; the intra-block entry: OPS (oe list) of a BIT_AND / BIT_IOR chain
  ;; -> the new oe list
  (define (range-tests-on-ops code ops)
    (define v (for/vector ([o (in-list ops)]) (rop (oe-op o) (oe-rank o) (oe-id o))))
    (define-values (any st2)
      (with-gs st (lambda () (optimize-range-tests! code v #f))))
    (set! st st2)
    (if any
        (for/list ([r (in-vector v)] #:unless (eq? (rop-op r) 'error)) (oe (rop-op r) (rop-rank r) (rop-id r)))
        ops))

  ;; ---- inter-bb range tests ------------------------------------------
  (define (succ-edges bb) (if (= bb EXIT) '() (pvector->list (cfg-succs cfg bb))))
  (define (preds-of bb) (pvector->list (cfg-preds cfg bb)))
  (define (single-pred bb) (let ([p (preds-of bb)]) (and (= 1 (length p)) (car p))))
  (define (single-succ bb) (let ([s (succ-edges bb)]) (and (= 1 (length s)) (GEdge-dest (car s)))))
  (define (edge-to src dest) (for/first ([e (in-list (succ-edges src))] #:when (= (GEdge-dest e) dest)) e))
  (define (tf-edge? e) (or (edge-flag? e EDGE-TRUE-VALUE) (edge-flag? e EDGE-FALSE-VALUE)))
  (define (last-stmt bb) (let ([id (mfn-last m bb)]) (and id (mfn-stmt m id))))
  (define (phi-arg ph src) (for/first ([a (in-pvector (gphi-args ph))] #:when (= (car a) src)) (cdr a)))
  (define (cast-assign? g) (and (gassign? g) (memq (gassign-code g) '(nop_expr convert_expr)) #t))
  (define (cmp-assign? g) (and (gassign? g) (eq? (tree-code-class (G) (gassign-code g)) 'tcc_comparison)))
  (define (single-use-stmt t) (let ([u (mfn-use-ids m t)]) (and (mfn-single-use? m t) (= 1 (length u)) (car u))))
  ;; final_range_test_p
  (define (final-range-test? id)
    (define g (mfn-stmt m id))
    (define bb (mfn-bb m id))
    (cond
      [(not (or (cast-assign? g) (cmp-assign? g))) #f]
      [(not (single-succ bb)) #f]
      [(edge-flag? (car (succ-edges bb)) EDGE-COMPLEX) #f]
      [else
       (define lhs (gassign-lhs g)) (define rhs (gassign-rhs1 g))
       (define dest (single-succ bb))
       (cond
         [(and (cast-assign? g) (not (and (int-type? (tree-type lhs)) (ssa-name? rhs) (eq? (type-code (G) (tree-type rhs)) 'boolean_type)))) #f]
         [(and (not (cast-assign? g)) (not (eq? (type-code (G) (tree-type lhs)) 'boolean_type))) #f]
         [else
          (define u (single-use-stmt lhs))
          (cond
            [(not (and u (mfn-phi? m u) (= (mfn-bb m u) dest))) #f]
            [else
             (define t (if (cast-assign? g) rhs lhs))
             (define tb (and (ssa-name? t) (let ([d (mfn-def m t)]) (and d (mfn-bb m d)))))
             (and tb (inside? (loop-containing bb) tb) #t)])])]))
  ;; empty_block_p
  (define (empty-block? bb) (and (null? (mfn-phis m bb)) (for/and ([id (in-list (mfn-stmts m bb))]) (glabel? (mfn-stmt m id)))))
  ;; suitable_cond_bb -> (values ok other-bb swapped?)
  (define (suitable-cond-bb bb test-bb other-bb backward?)
    (let/ec return
      (define (fail) (return #f other-bb #f))
      (when (= test-bb bb) (fail))
      (define lid (mfn-last m bb))
      (define g (and lid (mfn-stmt m lid)))
      (when (or (not g) (and (not (gcond? g)) (or backward? (not (final-range-test? lid))))
                (hash-ref visited lid #f) (eqv? other-bb bb))
        (fail))
      (define is-cond (gcond? g))
      (define other other-bb)
      (cond
        [is-cond
         (unless (= 2 (length (succ-edges bb))) (fail))
         (define other-seen #f)
         (for ([e (in-list (succ-edges bb))])
           (unless (tf-edge? e) (fail))
           (cond
             [(= (GEdge-dest e) test-bb) (unless backward? (fail))]
             [else
              (when (= (GEdge-dest e) bb) (fail))
              (unless other
                (for ([e2 (in-list (succ-edges test-bb))])
                  (cond [(not (tf-edge? e2)) (fail)]
                        [(= (GEdge-dest e) (GEdge-dest e2)) (set! other (GEdge-dest e))]))
                (unless other (fail)))
              (cond [(= (GEdge-dest e) other) (set! other-seen #t)]
                    [backward? (fail)])]))
         (unless (and other other-seen) (fail))]
        [(not (eqv? (single-succ bb) other)) (fail)])
      ;; the PHIs of OTHER
      (define e-src bb) (define e2-src test-bb) (define swapped #f)
      (let retry ()
        (for ([pid (in-list (mfn-phis m other))])
          (define ph (mfn-stmt m pid))
          (define a1 (phi-arg ph e-src)) (define a2 (phi-arg ph e2-src))
          (unless (operand-equal? a1 a2)
            (cond
              [(not is-cond)
               (unless (and (same-exp? a1 (gassign-lhs g)) (or (integer-zerop a2) (integer-onep a2))) (fail))]
              [else
               (define tl (last-stmt test-bb))
               (cond
                 [(gcond? tl)
                  (unless (if backward? (= e2-src test-bb) (= e-src bb)) (fail))
                  (define from (if backward? test-bb bb))
                  (define cur (if backward? e2-src e-src))
                  (define e3 (for/first ([e (in-list (succ-edges from))] #:unless (= (GEdge-dest e) other)) e))
                  (define d (and e3 (GEdge-dest e3)))
                  (cond
                    [(and d (empty-block? d) (eqv? (single-succ d) other) (single-pred d)
                          (= (GEdge-flags (car (succ-edges d))) EDGE-FALLTHRU))
                     (if backward? (set! e2-src d) (set! e-src d))
                     (set! swapped #t)
                     (retry)
                     (return #t other swapped)]
                    [else (fail)])]
                 [(and (same-exp? a2 (gassign-lhs tl)) (or (integer-zerop a1) (integer-onep a1))) (void)]
                 [else (fail)])]))))
      (values #t other swapped)))
  ;; no_side_effect_bb
  (define (no-side-effect-bb? bb)
    (and (null? (mfn-phis m bb))
         (let ([last (mfn-last m bb)])
           (let loop ([ids (mfn-stmts m bb)])
             (cond
               [(null? ids) #f]
               [else
                (define id (car ids)) (define g (mfn-stmt m id))
                (cond
                  [(stmt-has-side-effects? (G) g) #f]
                  [(= id last) #t]
                  [(not (gassign? g)) #f]
                  [(not (ssa-name? (gassign-lhs g))) #f]
                  [(rhs-could-trap? g) #f]
                  [(for/or ([u (in-list (mfn-use-ids m (gassign-lhs g)))]) (not (= (mfn-bb m u) bb))) #f]
                  [else (loop (cdr ids))])])))))
  ;; gimple_assign_rhs_could_trap_p
  (define (rhs-could-trap? g)
    (define code (gassign-code g))
    (define (ref-trap? t)
      (cond
        [(or (not t) (ssa-name? t) (is-gimple-min-invariant (G) t)) #f]
        [else
         (case (tree-code t)
           [(mem_ref target_mem_ref)
            (define b (tree-operand t 0))
            (not (and (eq? (tree-code b) 'addr_expr) (eq? (tree-code t) 'mem_ref)))]
           [(array_ref array_range_ref) #t]
           [(component_ref realpart_expr imagpart_expr bit_field_ref view_convert_expr) (ref-trap? (tree-operand t 0))]
           [else #f])]))
    (or (ref-trap? (gassign-rhs1 g)) (ref-trap? (gassign-rhs2 g))
        (and (memq code '(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr
                          trunc_mod_expr ceil_mod_expr floor_mod_expr round_mod_expr))
             (let ([d (gassign-rhs2 g)]) (not (and (icst? d) (not (zero? (icst-val d)))))))
        (let ([t (if (eq? (tree-code-class (G) code) 'tcc_comparison) (tree-type (gassign-rhs1 g)) (tree-type (gassign-lhs g)))])
          (and (scalar-float-type-p (G) t) (not (memq code '(ssa_name nop_expr convert_expr))) #t))))
  ;; get_ops
  (define (get-ops! var code ops l)
    (define id (mfn-def m var))
    (cond
      [(not (and id (reassociable-op? id code l))) #f]
      [else
       (define g (mfn-stmt m id))
       (hash-set! visited id #t)
       (for ([r (list (gassign-rhs1 g) (gassign-rhs2 g))])
         (when (and (ssa-name? r) (not (get-ops! r code ops l)) (mfn-single-use? m r))
           (set-box! ops (append (unbox ops) (list (rop r code 0))))))
       #t]))
  ;; update_ops -> the new var or #f
  (define (update-ops! var code ops pidx l)
    (define id (mfn-def m var))
    (cond
      [(not (and id (reassociable-op? id code l))) #f]
      [else
       (define g (mfn-stmt m id))
       (define r0 (gassign-rhs1 g)) (define r1 (gassign-rhs2 g))
       (define (upd r)
         (cond
           [(not (ssa-name? r)) r]
           [(update-ops! r code ops pidx l) => values]
           [(mfn-single-use? m r) (begin0 (rop-op (vector-ref ops (unbox pidx))) (set-box! pidx (add1 (unbox pidx))))]
           [else r]))
       (define r2 (upd r0)) (define r3 (upd r1))
       (cond
         [(and (not (and (same-exp? r2 r0) (same-exp? r3 r1))) (not (and (same-exp? r2 r1) (same-exp? r3 r0))))
          (define nv (fresh! (tree-type var)))
          (define nid (mfn-insert-before! m id (gassign (gassign-loc g) (hasheq) nv (gassign-code g) r2 r3 #f)))
          (hash-set! uid nid (hash-ref uid id 1))
          (hash-set! visited nid #t)
          (define folded (fold-stmt-no-follow (G) (mfn-stmt m nid)))
          (unless (equal? folded (mfn-stmt m nid)) (mfn-replace! m nid folded))
          nv]
         [else var])]))

  ;; maybe_optimize_range_tests -> cfg cleanup needed?
  (define (maybe-optimize-range-tests! stmt-id)
    (let/ec return
      (define (done) (return #f))
      (define g0 (mfn-stmt m stmt-id))
      (define first-bb (mfn-bb m stmt-id))
      (define last-bb first-bb)
      (define other-bb #f)
      (cond
        [(gcond? g0) (unless (= 2 (length (succ-edges first-bb))) (done))]
        [(and (gassign? g0) (final-range-test? stmt-id)) (set! other-bb (single-succ first-bb))]
        [else (done)])
      (let loop ()
        (define p (single-pred first-bb))
        (when p
          (define-values (ok o _sw) (suitable-cond-bb p first-bb other-bb #t))
          (set! other-bb o)
          (when (and ok (no-side-effect-bb? first-bb))
            (set! first-bb p)
            (loop))))
      (when (= first-bb last-bb)
        (set! other-bb #f)
        (unless (gcond? g0) (done))
        (let/ec break
          (for ([e (in-list (succ-edges first-bb))])
            (when (or (not (tf-edge? e)) (= (GEdge-dest e) first-bb)) (done))
            (define d (GEdge-dest e))
            (when (single-pred d)
              (define lid (mfn-last m d))
              (define g (and lid (mfn-stmt m lid)))
              (cond
                [(and g (gcond? g) (= 2 (length (succ-edges d))))
                 (define-values (ok o _sw) (suitable-cond-bb first-bb d #f #t))
                 (if ok (begin (set! other-bb o) (break (void))) (set! other-bb #f))]
                [(and g (gassign? g) (final-range-test? lid) (edge-to first-bb (single-succ d)))
                 (set! other-bb (single-succ d))
                 (when (= other-bb first-bb) (set! other-bb #f))]))))
        (unless other-bb (done)))
      ;; the forward search
      (let loop ()
        (when (= 2 (length (succ-edges last-bb)))
          (define e (for/first ([e (in-list (succ-edges last-bb))] #:unless (eqv? (GEdge-dest e) other-bb)) e))
          (when (and e (single-pred (GEdge-dest e)))
            (define-values (ok o _sw) (suitable-cond-bb (GEdge-dest e) last-bb other-bb #f))
            (set! other-bb o)
            (when (and ok (no-side-effect-bb? (GEdge-dest e)))
              (set! last-bb (GEdge-dest e))
              (loop)))))
      (when (= first-bb last-bb) (done))
      ;; collect the operands, last block first
      (define ops (box '()))
      (define bbinfo '())                       ; (vector op first last), last block first
      (let loop ([bb last-bb])
        (define e0 (edge-to bb other-bb))
        (define lid (mfn-last m bb))
        (define g (mfn-stmt m lid))
        (hash-set! visited lid #t)
        (define first-idx (length (unbox ops)))
        (cond
          [(not (gcond? g))
           (define lhs (gassign-lhs g)) (define rhs (gassign-rhs1 g))
           (define phi (mfn-stmt m (single-use-stmt lhs)))
           (define d-arg (phi-arg phi first-bb))
           (define code (if (integer-zerop d-arg) 'bit_and_expr 'bit_ior_expr))
           (define l (loop-containing bb))
           (define ent
             (cond
               [(and (ssa-name? rhs) (not (cmp-assign? g)) (not (get-ops! rhs code ops l)) (mfn-single-use? m rhs))
                (set-box! ops (append (unbox ops) (list (rop rhs code 0))))
                (vector rhs first-idx (add1 first-idx))]
               [(and (cmp-assign? g) (not (get-ops! lhs code ops l)) (mfn-single-use? m lhs))
                (set-box! ops (append (unbox ops) (list (rop lhs code 0))))
                (vector lhs first-idx (add1 first-idx))]
               [else (vector rhs first-idx (length (unbox ops)))]))
           (set! bbinfo (append bbinfo (list ent)))
           (for ([o (in-list (list-tail (unbox ops) first-idx))]) (set-rop-id! o bb))
           (loop (single-pred bb))]
          [else
           (define e
             (cond
               [(= bb last-bb)
                (define-values (ok _o swapped) (suitable-cond-bb (single-pred last-bb) last-bb other-bb #t))
                (if swapped (for/first ([x (in-list (succ-edges bb))] #:unless (eq? x e0)) x) e0)]
               [else e0]))
           (define code (gcond-code g)) (define lhs (gcond-lhs g)) (define rhs (gcond-rhs g))
           (define l (loop-containing bb))
           (define ent
             (cond
               [(and (ssa-name? lhs) (int-type? (tree-type lhs))
                     (or (not (memq code '(eq_expr ne_expr)))
                         (not (and (integer-zerop rhs) (eq? (type-code (G) (tree-type rhs)) 'boolean_type)))
                         (not (get-ops! lhs (if (not (eq? (not (edge-flag? e EDGE-TRUE-VALUE)) (eq? code 'eq_expr))) 'bit_and_expr 'bit_ior_expr)
                                        ops l))))
                (set-box! ops (append (unbox ops) (list (rop #f (if (edge-flag? e EDGE-TRUE-VALUE) 'bit_ior_expr 'bit_and_expr) bb))))
                (vector #f first-idx (add1 first-idx))]
               [(> (length (unbox ops)) first-idx) (vector lhs first-idx (length (unbox ops)))]
               [else (vector #f first-idx first-idx)]))
           (set! bbinfo (append bbinfo (list ent)))
           (for ([o (in-list (list-tail (unbox ops) first-idx))]) (set-rop-id! o bb))
           (unless (= bb first-bb) (loop (single-pred bb)))]))
      (define opsv (list->vector (unbox ops)))
      (define any (and (> (vector-length opsv) 1) (optimize-range-tests! 'error opsv first-bb)))
      (define cleanup #f)
      (when any
        (define max-idx 0)
        (let loop ([bb last-bb] [idx 0])
          (define ent (list-ref bbinfo idx))
          (when (and (< (vector-ref ent 1) (vector-ref ent 2)) (vector-ref ent 0))
            (set! max-idx idx)
            (define lid (mfn-last m bb))
            (define pidx (box (vector-ref ent 1)))
            (define new-op
              (or (update-ops! (vector-ref ent 0) (rop-rank (vector-ref opsv (vector-ref ent 1))) opsv pidx (loop-containing bb))
                  (begin0 (rop-op (vector-ref opsv (unbox pidx))) (set-box! pidx (add1 (unbox pidx))))))
            (vector-set! ent 1 (unbox pidx))
            (unless (same-exp? new-op (vector-ref ent 0))
              (error 'reassoc "range test: replacing an inter-bb range test operand is not ported")))
          (unless (= bb first-bb) (loop (single-pred bb) (add1 idx))))
        (let loop ([bb last-bb] [idx 0])
          (define ent (list-ref bbinfo idx))
          (when (and (< (vector-ref ent 1) (vector-ref ent 2)) (not (vector-ref ent 0))
                     (rop-op (vector-ref opsv (vector-ref ent 1))))
            (when (> idx max-idx) (set! max-idx idx))
            (define lid (mfn-last m bb))
            (define c (mfn-stmt m lid))
            (define nop (rop-op (vector-ref opsv (vector-ref ent 1))))
            (define bfalse (icst (bool-type) 0))
            (cond
              [(integer-zerop nop)
               (mfn-replace! m lid (gcond (gcond-loc c) (gcond-flags c) 'ne_expr bfalse bfalse (gcond-true-label c) (gcond-false-label c)))
               (set! cleanup #t)]
              [(integer-onep nop)
               (mfn-replace! m lid (gcond (gcond-loc c) (gcond-flags c) 'ne_expr (icst (bool-type) 1) bfalse (gcond-true-label c) (gcond-false-label c)))
               (set! cleanup #t)]
              [else
               (mfn-replace! m lid (gcond (gcond-loc c) (gcond-flags c) 'ne_expr nop bfalse (gcond-true-label c) (gcond-false-label c)))]))
          (unless (= bb first-bb) (loop (single-pred bb) (add1 idx))))
        ;; reset_flow_sensitive_info_in_bb
        (let loop ([bb last-bb] [idx 0])
          (when (< idx max-idx)
            (for ([id (in-list (mfn-stmts m bb))])
              (define d (stmt-ssa-lhs (mfn-stmt m id)))
              (when d (gs! (reset-range-info (G) fndecl d))))
            (loop (single-pred bb) (add1 idx)))))
      cleanup))
  (define (maybe-range-tests-at! bb)
    (define lid (mfn-last m bb))
    (when (and lid (not (hash-ref visited lid #f)))
      (define-values (c st2) (with-gs st (lambda () (maybe-optimize-range-tests! lid))))
      (set! st st2)
      (when c (set! cfg-cleanup-needed #t))))

  (walk-tree dom ENTRY break-up-subtract-bb!)
  (walk-tree pdom EXIT reassociate-bb!)
  (repropagate-negates!)
  ;; a range test folded a condition: TODO_cleanup_cfg
  (if cfg-cleanup-needed
      (cleanup-tree-cfg st (mfn->gcfg m) print-cond-rhs)
      (values (mfn->gcfg m) st)))


;; calculate_dominance_info (CDI_POST_DOMINATORS), dom_info::calc_dfs_tree
;; (12.5 and 15.2 alike): a block with no path to EXIT gets a fake edge to
;; EXIT.  First every block without successors, last block to first; then,
;; for each block still not reaching EXIT (an infinite loop), last to first,
;; the block dfs_find_deadend reaches from it.  -> SUCCS with those edges
(define (post-dom-succs cfg loops succs)
  (define chain (reverse (pvector->list (cfg-bbs cfg))))
  (define reached (make-hasheqv))
  (define (mark! b)                     ; calc_dfs_tree_nonrec on the reversed graph
    (let loop ([stack (list b)])
      (unless (null? stack)
        (define x (car stack))
        (cond
          [(hash-ref reached x #f) (loop (cdr stack))]
          [else
           (hash-set! reached x #t)
           (loop (append (if (= x ENTRY) '() (pvector->list (cfg-preds cfg x))) (cdr stack)))]))))
  (define fake (make-hasheqv))
  (mark! EXIT)
  (for ([b (in-list chain)] #:when (pvector-empty? (succs b)))
    (hash-set! fake b #t)
    (mark! b))
  ;; dfs_find_deadend: follow the first successor (inside a loop, the
  ;; first edge leaving the block's loop) until a block without
  ;; successors, or the block before the first revisited one
  (define (deadend b0)
    (let loop ([bb b0] [next b0] [visited (hasheqv)])
      (cond
        [(pvector-empty? (succs next)) next]
        [(hash-ref visited next #f) bb]
        [else
         (define l (loop-of loops next))
         (define ss (pvector->list (succs next)))
         (define nx (or (and l (for/first ([d (in-list ss)] #:unless (loop-inside? l d)) d)) (car ss)))
         (loop next nx (hash-set visited next #t))])))
  (for ([b (in-list chain)] #:unless (hash-ref reached b #f))
    (define b2 (deadend b))
    (hash-set! fake b2 #t)
    (mark! b2))
  (lambda (b)
    (define s (succs b))
    (if (hash-ref fake b #f) (pvector-cons-right s EXIT) s)))

;; every SSA name of the function (definitions and uses)
(define (ssa-names-of cfg)
  (define h (make-hasheqv))
  (for* ([bb (in-pvector (cfg-bbs cfg))]
         [g (in-sequences (in-pvector (GBlock-phis (cfg-block cfg bb))) (in-pvector (GBlock-stmts (cfg-block cfg bb))))])
    (for ([n (in-list (append (stmt-def-names g) (stmt-use-names g)))]) (hash-set! h (ssa-name-version n) n)))
  (hash-values h))
