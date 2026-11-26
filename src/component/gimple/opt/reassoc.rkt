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
;; Not ported (none fires on the fixtures): maybe_optimize_range_tests
;; / optimize_range_tests, undistribute_ops_list, the bit-ref vector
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
         (only-in "fold.rkt" fold-const-binop fold-const-unop type-unsigned?* type-precision*))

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
             (define ops1a (optimize-ops code (sort ops0 oe<?)))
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
  (walk-tree dom ENTRY break-up-subtract-bb!)
  (walk-tree pdom EXIT reassociate-bb!)
  (repropagate-negates!)
  (values (mfn->gcfg m) st))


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
