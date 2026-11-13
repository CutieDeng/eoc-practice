#lang racket/base

;; ============================================================
;; opt: pass_lim (gcc/tree-ssa-loop-im.cc), the invariant motion of
;; statements, GCC 12 and GCC >= 13
;; ============================================================
;;
;;   ((lim-pass in-loop-pipeline?) st fndecl cfg) -> (values cfg st)
;;
;; Outside the loop pipeline (lim2) loop_optimizer_init (LOOPS_NORMAL)
;; first (loops.rkt normalize-loops/dom: "Created preheader block ...");
;; CDI_DOMINATORS is available on entry (taken as computed afresh), and
;; its split_edge calls update the dominator sons in place, which the
;; walk of fill_always_executed_in_1 follows (first_dom_son order).  A
;; function without loops is left alone.  loop_invariant_motion_in_fun:
;;   - mark_ssa_maybe_undefs: undefined default definitions, propagated
;;     to PHI results unless a non-PHI use dominates the incoming block;
;;   - fill_always_executed_in: per loop the blocks whose execution
;;     follows from the header's (stopping at a nonpure call, an exit,
;;     leaving a possibly infinite inner loop); GCC 15 walks the inner
;;     loops first and takes a block of an inner loop only when that
;;     loop is always executed in this one, before 15 the outer loop
;;     first and a header already set is skipped;
;;   - the coldest outermost loop and the nearest hotter loop of each
;;     loop from the preheader counts (get_coldest_out_loop);
;;   - compute_invariantness over the blocks in reverse post order:
;;     movement_possibility (side effects, VDEFs, calls and trapping
;;     statements preserve execution, a maybe-undefined use too; GCC >= 14
;;     a shift by a non-constant or in-range count), determine_max_movement
;;     (the outermost loop in which the operands are invariant, the PHI
;;     case with a controlling condition in the immediate dominator),
;;     stmt_cost (LIM_EXPENSIVE = 20 for calls, memory references,
;;     multiplications, divisions, shifts; GCC >= 14 also comparisons and
;;     COND_EXPRs), set_profitable_level for a cost >= LIM_EXPENSIVE
;;     (the statements it depends on go with it); the bittest rewrite
;;     (A >> B) & 1 -> A & (1 << B) for an invariant B;
;;   - move_computations_worker in reverse post order: a statement goes
;;     to the preheader edge of its target loop (its VUSE from the header's
;;     virtual PHI), a moved PHI becomes a copy or a COND_EXPR on the
;;     dominating condition (GCC 15 reuses a `bool != 0` operand, else a
;;     new boolean), range information is reset when the statement is not
;;     always executed in the target loop and signed arithmetic is then
;;     rewritten to unsigned (rewrite_to_defined_overflow);
;;     gsi_commit_edge_inserts puts the moved statements at the end of
;;     the preheaders.  A moved PHI asks for TODO_cleanup_cfg.
;;
;; Not ported: store motion (do_store_motion) and the memory reference
;; analysis -- a load is invariant only through its VUSE (MEM_ANALYZABLE
;; false: the loop must not store at all), where GCC also proves loads
;; independent of the loop's stores; rewrite_reciprocal (needs
;; -funsafe-math-optimizations); transactional memory; vector compares.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         (only-in "../ssa.rkt" stmt-vuse stmt-vdef)
         (only-in "../gimplify.rkt" is-gimple-min-invariant unsigned-type-for)
         (only-in "../print.rkt" print-cond-rhs)
         "ssa-ops.rkt"
         "mfn.rkt"
         (only-in "fold.rkt" type-precision* type-unsigned?*)
         (only-in "loops.rkt" normalize-loops/dom loop-preheader-edge loop-exits)
         (only-in "loop-bounds.rkt" loop-bound lbnd-upper)
         (only-in "niter-bounds.rkt" estimate-one-loop)
         (only-in "range-info.rkt" reset-range-info))

(provide lim-pass)

(define LIM-EXPENSIVE 20)              ; param_lim_expensive

(define ((lim-pass in-loop-pipeline?) st fndecl cfg0)
  (define st0 (gs-set-fndecl st fndecl))
  ;; lim2: the dominator sons as loop_optimizer_init's split_edge calls
  ;; leave them (CDI_DOMINATORS is available on entry)
  (define-values (cfg1 split-sons)
    (if in-loop-pipeline? (values cfg0 #f) (normalize-loops/dom st0 (cfg-clear-messages cfg0))))
  (define cfg (if in-loop-pipeline? (cfg-clear-messages cfg1) cfg1))
  (define-values (loops _b) (find-loops cfg (cfg-dom cfg)))
  (cond
    [(null? loops) (values cfg st)]
    [else
     (define-values (cfg2 st2 cleanup?) (loop-invariant-motion st0 fndecl cfg loops split-sons))
     (if cleanup? (cleanup-tree-cfg st2 cfg2 print-cond-rhs) (values cfg2 st2))]))

;; ------------------------------------------------------------
;; loop_invariant_motion_in_fun -> (values cfg st cleanup?)
;; ------------------------------------------------------------

(struct ld ([max-loop #:mutable] [tgt-loop #:mutable] [always #:mutable] [cost #:mutable] [depends #:mutable]))

(define (loop-invariant-motion st0 fndecl cfg loops split-sons)
  (define st st0)
  (define major (gcc-major-version st0))
  (define dom (cfg-dom cfg))
  (define m (gcfg->mfn cfg))

  ;; ---- loops ------------------------------------------------------------
  (define by-num (for/hasheqv ([l (in-list loops)]) (values (Loop-num l) l)))
  (define (loop-father bb) (or (loop-of loops bb) 'root))
  (define (depth l) (if (eq? l 'root) 0 (Loop-depth l)))
  (define (outer l) (cond [(eq? l 'root) #f] [(Loop-parent l) (hash-ref by-num (Loop-parent l))] [else 'root]))
  (define (nested? o l) (let loop ([p (outer l)]) (cond [(not p) #f] [(eq? p o) #t] [else (loop (outer p))])))
  (define (superloop-at-depth l d) (let loop ([x l]) (if (<= (depth x) d) x (loop (outer x)))))
  (define (common-loop a b)
    (let loop ([a a] [b b])
      (cond [(eq? a b) a]
            [(> (depth a) (depth b)) (loop (outer a) b)]
            [(< (depth a) (depth b)) (loop a (outer b))]
            [else (loop (outer a) (outer b))])))
  (define (inside? l bb) (or (eq? l 'root) (loop-inside? l bb)))
  (define (latch-of l) (and (Loop? l) (= 1 (length (Loop-latches l))) (car (Loop-latches l))))
  (define (sons l) (sort (for/list ([x (in-list loops)] #:when (eq? (outer x) l)) x) > #:key Loop-num))
  (define (preheader l) (car (loop-preheader-edge cfg l)))

  ;; ---- dominators ---------------------------------------------------------
  (define (dominated-by? a b) (dom-dominates? dom (dom-index dom b) (dom-index dom a)))
  (define (idom bb) (dom-node dom (dom-idom dom (dom-index dom bb))))
  (define (dom-sons bb)
    (if split-sons
        (hash-ref split-sons bb '())
        (for/list ([k (in-pvector (dom-children dom (dom-index dom bb)))]) (dom-node dom k))))
  (define rpo (for/list ([b (in-pvector (dom-rpo dom))] #:unless (or (= b ENTRY) (= b EXIT))) b))

  ;; ---- statements -----------------------------------------------------------
  (define (stmt id) (mfn-stmt m id))
  (define (bb-of id) (mfn-bb m id))
  (define (def-id name) (and (ssa-name? name) (mfn-def m name)))
  (define (stmt-lhs g)
    (cond [(gassign? g) (gassign-lhs g)] [(gcall? g) (gcall-lhs g)] [(gphi? g) (gphi-result g)] [else #f]))
  (define (uses-of g)
    (if (gphi? g)
        (for/list ([a (in-pvector (gphi-args g))] #:when (ssa-name? (cdr a))) (cdr a))
        (stmt-real-uses g)))

  ;; ---- mark_ssa_maybe_undefs -------------------------------------------------
  (define maybe-undef (make-hasheqv))
  (let ()
    (define (defined-default? n)
      (define v (ssa-name-var n))
      (and v (memq (tree-code v) '(parm_decl result_decl)) #t))
    (define names
      (for*/fold ([acc (hasheqv)]) ([bb (in-pvector (cfg-bbs cfg))] [id (in-sequences (in-list (mfn-phis m bb)) (in-list (mfn-stmts m bb)))])
        (for/fold ([acc acc]) ([u (in-list (append (uses-of (stmt id)) (stmt-def-names (stmt id))))] #:when (and (ssa-name? u) (not (ssa-virtual? u))))
          (hash-set acc (ssa-name-version u) u))))
    (define queue
      (for/list ([v (in-list (sort (hash-keys names) <))]
                 #:when (let ([n (hash-ref names v)]) (and (ssa-default-def? n) (not (defined-default? n)))))
        (hash-set! maybe-undef v #t)
        (hash-ref names v)))
    (let loop ([q (reverse queue)])
      (unless (null? q)
        (define var (car q))
        (define more
          (for*/list ([uid (in-list (mfn-use-ids m var))]
                      #:when (mfn-phi? m uid)
                      [g (in-value (stmt uid))]
                      #:unless (hash-ref maybe-undef (ssa-name-version (gphi-result g)) #f)
                      [a (in-pvector (gphi-args g))]
                      #:when (and (ssa-name? (cdr a)) (ssa-name=? (cdr a) var))
                      #:unless (hash-ref maybe-undef (ssa-name-version (gphi-result g)) #f)
                      #:unless (for/or ([u2 (in-list (mfn-use-ids m var))])
                                 (and (not (mfn-phi? m u2)) (dominated-by? (car a) (bb-of u2)))))
            (hash-set! maybe-undef (ssa-name-version (gphi-result g)) #t)
            (gphi-result g)))
        (loop (append (reverse more) (cdr q))))))
  (define (maybe-undef? n) (and (ssa-name? n) (hash-ref maybe-undef (ssa-name-version n) #f)))

  ;; ---- finite_loop_p ----------------------------------------------------------
  ;; GCC 15: loop->finite_p (the 'finite-loops flag, kept across passes)
  ;; with a normal exit first, dumped; the const / pure function and the
  ;; upper bound cases set it.  GCC 12: const / pure, the upper bound
  ;; (max_loop_iterations estimates the loop), finite_p last (never set
  ;; for C at -O1).
  (define messages '())                   ; newest first
  (define (finite-loop? l)
    (define num (Loop-num l))
    (define flags (decl-ecf-flags st fndecl))
    (define const-pure? (and (not (zero? (bitwise-and flags (bitwise-ior ECF-CONST ECF-PURE)))) (zero? (bitwise-and flags ECF-LOOPING))))
    (define (finite-p?) (and (memv num (decl-flag st fndecl 'finite-loops '())) #t))
    (define (set-finite!) (unless (finite-p?) (set! st (set-decl-flag st fndecl 'finite-loops (cons num (decl-flag st fndecl 'finite-loops '()))))))
    (define (upper-known?) (and (lbnd-upper (loop-bound st fndecl num)) #t))
    (define (estimated-upper?)
      (or (upper-known?)
          (let-values ([(st1 _r) (estimate-one-loop st fndecl cfg (Loop-header l))])
            (set! st st1)
            (upper-known?))))
    (cond
      [(>= major 15)
       (cond
         [(and (finite-p?) (pair? (loop-exits cfg l)))
          (set! messages (cons (format "Assume loop ~a to be finite: it has an exit and -ffinite-loops is on or loop was previously finite." num) messages))
          #t]
         [const-pure? (set-finite!) #t]
         [(or (upper-known?) (and (not (finite-p?)) (estimated-upper?))) (set-finite!) #t]
         [else #f])]
      [else (or const-pure? (estimated-upper?))]))

  ;; ---- fill_always_executed_in ----------------------------------------------------
  (define always (make-hasheqv))            ; bb -> loop
  (define (nonpure-call? g) (and (gcall? g) (stmt-has-side-effects? st g)))
  (define contains-call
    (for/hasheqv ([bb (in-pvector (cfg-bbs cfg))]
                  #:when (for/or ([id (in-list (mfn-stmts m bb))]) (nonpure-call? (stmt id))))
      (values bb #t)))
  (define (fill-1! l)
    (define latch (latch-of l))
    (define (walk)
      (let loop ([wl (list (Loop-header l))] [inn l] [last #f])
        (cond
          [(null? wl) last]
          [else
           (define bb (car wl))
           (define wl1 (cdr wl))
           (define-values (inn1 stop?)
             (if (inside? inn bb) (values inn #f)
                 (if (finite-loop? inn) (values (loop-father bb) #f) (values inn #t))))
           (cond
             [stop? last]
             [else
              (define last1 (if (and latch (dominated-by? latch bb)) bb last))
              (cond
                [(hash-ref contains-call bb #f) last1]
                [(for/or ([e (in-pvector (cfg-succs cfg bb))]) (not (inside? l (GEdge-dest e)))) last1]
                [else
                 (define inn2 (if (and (Loop? (loop-father bb)) (= (Loop-header (loop-father bb)) bb)) (loop-father bb) inn1))
                 ;; the dominator sons inside L; the one dominating the latch goes first in the pop order
                 (define kids (for/list ([s (in-list (dom-sons bb))] #:when (inside? l s)) s))
                 (define post (and latch (for/last ([s (in-list kids)] [i (in-naturals)] #:when (dominated-by? latch s)) i)))
                 (define kids1 (if (and post (> post 0))
                                   (let ([v (list->vector kids)]) (define t (vector-ref v 0)) (vector-set! v 0 (vector-ref v post)) (vector-set! v post t) (vector->list v))
                                   kids))
                 ;; worklist.pop takes the last pushed first
                 (loop (append (reverse kids1) wl1) inn2 last1)])])])))
    (define last (walk))
    (let up ([b last])
      (when b
        (when (or (< major 15)
                  (eq? (loop-father b) l)
                  (let ([a (hash-ref always b #f)]) (and a (eq? (outer a) l))))
          (hash-set! always b l))
        (unless (= b (Loop-header l)) (up (idom b))))))
  (define (fill-always! l)
    (cond
      [(>= major 15)
       (for ([s (in-list (sons l))]) (fill-always! s))
       (fill-1! l)]
      [else
       (unless (hash-ref always (Loop-header l) #f) (fill-1! l))
       (for ([s (in-list (sons l))]) (fill-always! s))]))
  (for ([l (in-list (sons 'root))]) (fill-always! l))
  (define (always-in bb) (hash-ref always bb #f))

  ;; ---- coldest / hotter loops --------------------------------------------------
  (define (count bb) (prof-count cfg bb))
  ;; profile_count operator<
  (define (count< a b) (and a b (cond [(= a 0) (not (= b 0))] [(= b 0) #f] [else (< a b)])))
  (define (colder-than-preheader? bb l) (count< (count bb) (count (preheader l))))
  (define coldest (make-hasheq))
  (define hotter (make-hasheq))
  (define (fill-coldest! cl hl l)
    (define cl1 (if (colder-than-preheader? (preheader l) cl) l cl))
    (hash-set! coldest l cl1)
    (hash-set! hotter l #f)
    (when (and hl (colder-than-preheader? (preheader l) hl)) (hash-set! hotter l hl))
    (define o (outer l))
    (when (and (Loop? o) (colder-than-preheader? (preheader l) o)) (hash-set! hotter l o))
    (for ([s (in-list (sons l))]) (fill-coldest! cl1 (hash-ref hotter l) s)))
  (for ([l (in-list (sons 'root))]) (fill-coldest! l #f l))
  (define (coldest-out-loop outermost l bb)
    (cond
      [(and bb (colder-than-preheader? bb l)) #f]
      [else
       (define cl (hash-ref coldest l))
       (cond
         [(< (depth cl) (depth outermost))
          (define hl (hash-ref hotter l))
          (if (or (not hl) (< (depth hl) (depth outermost)))
              outermost
              (or (for/first ([a (in-list (sons hl))] #:when (or (eq? a l) (nested? a l))) a) cl))]
         [else cl])]))

  ;; ---- lim data -------------------------------------------------------------
  (define data (make-hasheqv))              ; stmt id -> ld
  (define (get-ld id) (hash-ref data id #f))
  (define (init-ld! id) (or (get-ld id) (let ([d (ld #f #f #f 0 '())]) (hash-set! data id d) d)))

  ;; outermost_invariant_loop
  (define (outermost-invariant-loop def l)
    (cond
      [(or (not def) (not (ssa-name? def))) (superloop-at-depth l 1)]
      [else
       (define did (def-id def))
       (cond
         [(not did) (superloop-at-depth l 1)]
         [else
          (define ml0 (common-loop l (loop-father (bb-of did))))
          (define d (get-ld did))
          (define ml (if (and d (ld-max-loop d)) (common-loop ml0 (outer (ld-max-loop d))) ml0))
          (if (eq? ml l) #f (superloop-at-depth l (add1 (depth ml))))])]))
  ;; add_dependency
  (define (add-dependency! def d l add-cost?)
    (define did (def-id def))
    (cond
      [(not did) #t]
      [else
       (define ml (outermost-invariant-loop def l))
       (cond
         [(not ml) #f]
         [else
          (when (nested? (ld-max-loop d) ml) (set-ld-max-loop! d ml))
          (define dd (get-ld did))
          (when dd
            (when (and add-cost? (eq? (loop-father (bb-of did)) l))
              (set-ld-cost! d (+ (ld-cost d) (ld-cost dd))))
            (set-ld-depends! d (append (ld-depends d) (list did))))
          #t])]))

  ;; gimple_could_trap_p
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
  (define (could-trap? g)
    (or (for/or ([t (in-list (stmt-operand-trees g))]) (tree-could-trap? t))
        (cond
          [(gassign? g)
           (define code (gassign-code g))
           (cond
             [(eq? code 'cond_expr) (tree-could-trap? (gassign-rhs1 g))]
             [else
              (define t (if (comparison-code? code) (tree-type (gassign-rhs1 g)) (tree-type (gassign-lhs g))))
              (operation-could-trap? code (scalar-float-type-p st t) (gassign-rhs2 g))])]
          [(gcall? g) (not (gcall-fndecl g))]
          [else #f])))
  (define (comparison-code? code) (eq? (tree-code-class st code) 'tcc_comparison))

  ;; movement_possibility -> 'impossible / 'preserve / 'possible
  (define (movement-possibility id)
    (define g (stmt id))
    (define pos
      (cond
        [(gphi? g)
         (if (and (<= (pvector-length (gphi-args g)) 2) (not (ssa-virtual? (gphi-result g)))) 'possible 'impossible)]
        [(not (stmt-lhs g)) 'impossible]
        [(stmt-vdef g) 'impossible]
        [(or (stmt-ends-bb? g) (stmt-has-volatile-ops? g) (stmt-has-side-effects? st g)) 'impossible]
        [(not (or (gcall? g) (gassign? g))) 'impossible]
        [else
         (define lhs (stmt-lhs g))
         (define p0 (if (gcall? g) 'preserve 'possible))
         (cond
           [(or (not (ssa-name? lhs)) (could-trap? g)) 'preserve]
           [(and (>= major 14) (gassign? g) (memq (gassign-code g) '(lshift_expr rshift_expr lrotate_expr rrotate_expr))
                 (let ([c (gassign-rhs2 g)] [ty (tree-type (gassign-rhs1 g))])
                   (or (not (eq? (tree-code c) 'integer_cst))
                       (< (bitwise-and (integer-cst-value c) (sub1 (arithmetic-shift 1 64))) (type-precision* st ty)))))
            'preserve]
           [else p0])]))
    (if (and (eq? pos 'possible) (for/or ([u (in-list (uses-of g))]) (maybe-undef? u))) 'preserve pos))

  ;; stmt_cost
  (define (stmt-cost g)
    (cond
      [(or (gcond? g) (gphi? g)) LIM-EXPENSIVE]
      [(gcall? g)
       (define d (gcall-fndecl g))
       (if (and d (equal? (tree-attr d 'name #f) "__builtin_constant_p")) 0 LIM-EXPENSIVE)]
      [(stmt-vuse g) LIM-EXPENSIVE]
      [(not (gassign? g)) 1]
      [else
       (case (gassign-code g)
         [(mult_expr widen_mult_expr widen_mult_plus_expr widen_mult_minus_expr dot_prod_expr
           trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr
           ceil_mod_expr floor_mod_expr round_mod_expr trunc_mod_expr rdiv_expr
           lshift_expr rshift_expr widen_lshift_expr lrotate_expr rrotate_expr)
          LIM-EXPENSIVE]
         [(cond_expr vec_cond_expr) (if (>= major 14) LIM-EXPENSIVE 1)]
         [(constructor) (pvector-length (constructor-elts (gassign-rhs1 g)))]
         [(ssa_name paren_expr) 0]
         [else (if (and (>= major 14) (comparison-code? (gassign-code g))) LIM-EXPENSIVE 1)])]))

  ;; extract_true_false_args_from_phi (extract_true_false_controlled_edges
  ;; on the first two incoming edges) -> (values true-arg false-arg) or #f
  (define (controlled-args dom-bb phi-bb g)
    (define g0 (let ([id (mfn-last m dom-bb)]) (and id (stmt id))))
    (define preds (pvector->list (cfg-preds cfg phi-bb)))
    (cond
      [(or (not (gcond? g0)) (< (length preds) 2)) (values #f #f)]
      [else
       (define-values (te fe) (extract-true-false-edges cfg dom-bb))
       (define td (GEdge-dest te)) (define fd (GEdge-dest fe))
       (define (controlled? src d)
         (or (and (= src dom-bb) (= d phi-bb))
             (and (single-pred-p cfg d) (or (= src d) (dominated-by? src d)))))
       (define-values (e0 e1)
         (for/fold ([e0 #f] [e1 #f]) ([src (in-list (take preds 2))])
           (cond
             [(eq? e0 'fail) (values 'fail #f)]
             [(controlled? src td) (values src e1)]
             [(controlled? src fd) (values e0 src)]
             [else (values 'fail #f)])))
       (if (and e0 e1 (not (eq? e0 'fail)))
           (values (phi-arg-for-pred g e0) (phi-arg-for-pred g e1))
           (values #f #f))]))

  ;; determine_max_movement
  (define (determine-max-movement! id must-preserve?)
    (define g (stmt id))
    (define bb (bb-of id))
    (define l (loop-father bb))
    (define d (get-ld id))
    (define level (if must-preserve? (always-in bb) (superloop-at-depth l 1)))
    (set-ld-max-loop! d (and level (coldest-out-loop level l bb)))
    (cond
      [(not (ld-max-loop d)) #f]
      [(gphi? g)
       (let/ec k
         (define-values (min-cost total)
           (for/fold ([mn #f] [tot 0]) ([a (in-pvector (gphi-args g))])
             (define val (cdr a))
             (cond
               [(not (ssa-name? val)) (values (if mn (min mn 1) 1) (+ tot 1))]
               [else
                (unless (add-dependency! val d l #f) (k #f))
                (define did (def-id val))
                (define dd (and did (eq? (loop-father (bb-of did)) l) (get-ld did)))
                (if dd (values (if mn (min mn (ld-cost dd)) (ld-cost dd)) (+ tot (ld-cost dd))) (values mn tot))])))
         (define min-cost1 (min (or min-cost total) total))
         (set-ld-cost! d (+ (ld-cost d) min-cost1))
         (when (> (pvector-length (gphi-args g)) 1)
           (define dom-bb (idom bb))
           (define cond-id (mfn-last m dom-bb))
           (define c (and cond-id (stmt cond-id)))
           (unless (gcond? c) (k #f))
           (define-values (ta fa) (controlled-args dom-bb bb g))
           (unless ta (k #f))
           (for ([v (in-list (stmt-real-uses c))])
             (unless (add-dependency! v d l #f) (k #f))
             (define dd (let ([did (def-id v)]) (and did (get-ld did))))
             (when dd (set-ld-cost! d (+ (ld-cost d) (ld-cost dd)))))
           (when (and (>= (- total min-cost1) (* 2 LIM-EXPENSIVE))
                      (not (and (not (= min-cost1 0)) (<= (quotient total min-cost1) 2))))
             (k #f))
           (set-ld-cost! d (+ (ld-cost d) (stmt-cost g))))
         #t)]
      [(and (>= major 13) (gcall? g) (not (zero? (bitwise-and (call-ecf st g) ECF-RETURNS-TWICE)))) #f]
      [(not (for/and ([v (in-list (stmt-real-uses g))]) (add-dependency! v d l #t))) #f]
      [(and (stmt-vuse g) (not (add-dependency! (stmt-vuse g) d l #f))) #f]
      [else (set-ld-cost! d (+ (ld-cost d) (stmt-cost g))) #t]))

  ;; set_level / set_profitable_level
  (define (set-level! id orig-loop level)
    (define d (get-ld id))
    (define sl0 (common-loop orig-loop (loop-father (bb-of id))))
    (define sl (if (and d (ld-tgt-loop d)) (common-loop sl0 (outer (ld-tgt-loop d))) sl0))
    (unless (nested? sl level)
      (set-ld-tgt-loop! d level)
      (for ([dep (in-list (ld-depends d))]) (set-level! dep orig-loop level))))
  (define (set-profitable-level! id)
    (set-level! id (loop-father (bb-of id)) (ld-max-loop (get-ld id))))

  ;; rewrite_bittest: (A >> B) & 1 compared with 0 -> A & (1 << B); -> the id to process
  (define (rewrite-bittest! id)
    (define g (stmt id))
    (define lhs (gassign-lhs g))
    (define uses (mfn-use-ids m lhs))
    (define ug (and (= 1 (mfn-num-uses m lhs)) (stmt (car uses))))
    (cond
      [(not (and ug (gcond? ug) (ssa-name? (gcond-lhs ug)) (ssa-name=? (gcond-lhs ug) lhs)
                 (memq (gcond-code ug) '(ne_expr eq_expr)) (integer-zerop (gcond-rhs ug))))
       id]
      [else
       (define d1 (def-id (gassign-rhs1 g)))
       (define g1a (and d1 (stmt d1)))
       (define-values (sid g1)
         (cond
           [(not (gassign? g1a)) (values #f #f)]
           [(memq (gassign-code g1a) '(nop_expr convert_expr))
            (define t (gassign-rhs1 g1a))
            (define d2 (and (ssa-name? t) (= 1 (mfn-num-uses m t)) (def-id t)))
            (if (and d2 (gassign? (stmt d2))) (values d2 (stmt d2)) (values #f #f))]
           [else (values d1 g1a)]))
       (cond
         [(not (and g1 (eq? (gassign-code g1) 'rshift_expr) (eq? (loop-father (bb-of sid)) (loop-father (bb-of id))))) id]
         [else
          (define a (gassign-rhs1 g1)) (define b (gassign-rhs2 g1))
          (define l1 (loop-father (bb-of sid)))
          (cond
            [(and (outermost-invariant-loop b l1) (not (outermost-invariant-loop a l1)))
             (define ty (tree-type a))
             (define-values (n1 st1) (make-ssa-name st ty #:name "shifttmp"))
             (define-values (n2 st2) (make-ssa-name st1 ty #:name "shifttmp"))
             (set! st st2)
             ;; fold_build2 (LSHIFT_EXPR, 1, B): a constant for a constant B
             (define s1 (if (eq? (tree-code b) 'integer_cst)
                            (let ([c (build-int-cst st ty (arithmetic-shift 1 (integer-cst-value b)))])
                              (gassign #f (hasheq) n1 'integer_cst c #f #f))
                            (gassign #f (hasheq) n1 'lshift_expr (build-int-cst st ty 1) b #f)))
             (define s2 (gassign #f (hasheq) n2 'bit_and_expr a n1 #f))
             (define id1 (mfn-insert-before! m id s1))
             (define id2 (mfn-insert-before! m id s2))
             (mfn-replace! m (car uses) (gcond (gcond-loc ug) (gcond-flags ug) (gcond-code ug) n2 (build-int-cst st ty 0)
                                               (gcond-true-label ug) (gcond-false-label ug)))
             (mfn-remove! m id)
             (list id1 id2)]
            [else id])])]))

  ;; compute_invariantness
  (define (compute-invariantness! bb)
    (define l (loop-father bb))
    (unless (eq? l 'root)
      (define outermost0 (always-in bb))
      (define phis (mfn-phis m bb))
      (when (and (pair? phis) (<= (length phis) 2))
        (for ([pid (in-list phis)])
          (define pos (movement-possibility pid))
          (unless (eq? pos 'impossible)
            (define d (init-ld! pid))
            (set-ld-always! d outermost0)
            (cond
              [(not (determine-max-movement! pid #f)) (set-ld-max-loop! d #f)]
              [(>= (ld-cost d) LIM-EXPENSIVE) (set-profitable-level! pid)]))))
      (let loop ([ids (mfn-stmts m bb)] [maybe-never (not outermost0)] [outermost outermost0])
        (unless (null? ids)
          (define id0 (car ids))
          (define pos (movement-possibility id0))
          (cond
            [(eq? pos 'impossible)
             (if (nonpure-call? (stmt id0))
                 (loop (cdr ids) #t #f)
                 (loop (cdr ids) maybe-never outermost))]
            [else
             (define g0 (stmt id0))
             (define rw
               (if (and (eq? pos 'possible) (gassign? g0) (eq? (gassign-code g0) 'bit_and_expr)
                        (integer-onep (gassign-rhs2 g0)) (ssa-name? (gassign-rhs1 g0))
                        (= 1 (mfn-num-uses m (gassign-rhs1 g0))))
                   (rewrite-bittest! id0)
                   id0))
             ;; after the rewrite the walk continues at the second new statement
             (define id (if (pair? rw) (car rw) rw))
             (define rest (if (pair? rw) (cons (cadr rw) (cdr ids)) (cdr ids)))
             (define d (init-ld! id))
             (set-ld-always! d outermost)
             (cond
               [(and maybe-never (eq? pos 'preserve)) (void)]
               [(not (determine-max-movement! id (eq? pos 'preserve))) (set-ld-max-loop! d #f)]
               [(>= (ld-cost d) LIM-EXPENSIVE) (set-profitable-level! id)])
             (loop rest maybe-never outermost)])))))
  (for ([bb (in-list rpo)]) (compute-invariantness! bb))

  ;; ---- move_computations_worker ------------------------------------------------
  (define pending (make-hasheqv))           ; preheader bb -> (cons 'new g) / (cons 'move id), newest first
  (define cleanup? #f)
  (define (insert-on-preheader! level g) (hash-update! pending (preheader level) (lambda (l) (cons (cons 'new g) l)) '()))
  (define (move-to-preheader! level id) (hash-update! pending (preheader level) (lambda (l) (cons (cons 'move id) l)) '()))
  (define (not-always-in-level? bb level)
    (define a (always-in bb))
    (or (not a) (not (or (eq? a level) (nested? a level)))))
  (define (reset-flow! name) (set! st (reset-range-info st fndecl name)))
  (define (signed-overflow-code? code) (memq code (if (>= major 13) '(abs_expr plus_expr minus_expr mult_expr negate_expr pointer_plus_expr)
                                                       '(plus_expr minus_expr mult_expr negate_expr pointer_plus_expr))))
  ;; rewrite_to_defined_overflow: the operands converted to the unsigned type
  (define (rewrite-to-defined-overflow g)
    (define lhs (gassign-lhs g))
    (define-values (uty st0*) (unsigned-type-for st (tree-type lhs)))
    (set! st st0*)
    (define-values (ops convs)
      (for/fold ([ops '()] [convs '()] #:result (values (reverse ops) (reverse convs)))
                ([op (in-list (list (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g)))])
        (cond
          [(not op) (values (cons #f ops) convs)]
          [(eq? (tree-code op) 'integer_cst) (values (cons (fold-convert st uty op) ops) convs)]
          [else
           (define-values (n st1) (make-ssa-name st uty))
           (set! st st1)
           (values (cons n ops) (cons (gassign #f (hasheq) n 'nop_expr op #f #f) convs))])))
    (define-values (nl st1) (make-ssa-name st uty))
    (set! st st1)
    (define code (case (gassign-code g) [(pointer_plus_expr) 'plus_expr] [(abs_expr) 'absu_expr] [else (gassign-code g)]))
    (append convs
            (list (gassign (gassign-loc g) (gassign-flags g) nl code (car ops) (cadr ops) (caddr ops))
                  (gassign #f (hasheq) lhs 'nop_expr nl #f #f))))
  (for ([bb (in-list rpo)] #:unless (eq? (loop-father bb) 'root))
    (for ([pid (in-list (mfn-phis m bb))])
      (define d (get-ld pid))
      (define level (and d (ld-tgt-loop d)))
      (hash-remove! data pid)
      (when level
        (define g (stmt pid))
        (define res (gphi-result g))
        (define new
          (cond
            [(= 1 (pvector-length (gphi-args g)))
             (define arg (cdr (pvector-first (gphi-args g))))
             (gassign #f (hasheq) res (tree-code arg) arg #f #f)]
            [else
             (define dom-bb (idom bb))
             (define c (stmt (mfn-last m dom-bb)))
             (define-values (ta fa) (controlled-args dom-bb bb g))
             (define t
               (cond
                 ;; GCC 12: the comparison inside the COND_EXPR (a GENERIC
                 ;; condition operand; 13+ need a gimple value)
                 [(< major 13) (build2 st (gcond-code c) (boolean-type st) (gcond-lhs c) (gcond-rhs c))]
                 [(and (>= major 15) (eq? (gcond-code c) 'ne_expr) (integer-zerop (gcond-rhs c))
                       (boolean-type-p st (tree-type (gcond-lhs c))))
                  (gcond-lhs c)]
                 [else
                  (define-values (n st1) (make-ssa-name st (boolean-type st)))
                  (set! st st1)
                  (insert-on-preheader! level (gassign #f (hasheq) n (gcond-code c) (gcond-lhs c) (gcond-rhs c) #f))
                  n]))
             (set! cleanup? #t)
             (gassign #f (hasheq) res 'cond_expr t ta fa)]))
        (when (not-always-in-level? bb level) (reset-flow! res))
        (insert-on-preheader! level new)
        (mfn-remove! m pid)))
    (for ([id (in-list (mfn-stmts m bb))])
      (define d (get-ld id))
      (define level (and d (ld-tgt-loop d)))
      (hash-remove! data id)
      (when (and level (not (gcond? (stmt id))))
        (define g0 (stmt id))
        ;; the VUSE from the virtual PHI of the preheader edge's destination
        (define g
          (cond
            [(stmt-vuse g0)
             (define h (Loop-header level))
             (define vphi (for/first ([pid (in-list (mfn-phis m h))] #:when (ssa-virtual? (gphi-result (stmt pid)))) (stmt pid)))
             (if vphi (stmt-set-flag g0 'vuse (phi-arg-for-pred vphi (preheader level))) g0)]
            [else g0]))
        (define lhs (stmt-lhs g))
        (when (and lhs (ssa-name? lhs) (not-always-in-level? bb level)) (reset-flow! lhs))
        (cond
          [(and (gassign? g) (integral-type-p st (tree-type (gassign-lhs g)))
                (not (type-unsigned?* st (tree-type (gassign-lhs g))))
                (signed-overflow-code? (gassign-code g))
                (not-always-in-level? bb level))
           (mfn-remove! m id)
           (for ([x (in-list (rewrite-to-defined-overflow g))]) (insert-on-preheader! level x))]
          [else
           (unless (eq? g g0) (mfn-replace! m id g))
           (move-to-preheader! level id)]))))
  ;; gsi_commit_edge_inserts: the preheader edges in block order
  (for ([bb (in-pvector (cfg-bbs cfg))] #:when (hash-ref pending bb #f))
    (for ([p (in-list (reverse (hash-ref pending bb)))])
      (cond
        [(eq? (car p) 'move) (mfn-move-to-end! m (cdr p) bb)]
        [else
         (define last (mfn-last m bb))
         (if (and last (stmt-ends-bb? (stmt last)))
             (mfn-insert-before! m last (cdr p))
             (mfn-append! m bb (cdr p)))])))
  (values (for/fold ([c (mfn->gcfg m)]) ([l (in-list (reverse messages))]) (cfg-add-message c l)) st cleanup?))

;; the operand trees of a statement (gimple_op 0 .. n-1)
(define (stmt-operand-trees g)
  (cond
    [(gassign? g) (filter values (list (gassign-lhs g) (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g)))]
    [(gcall? g) (filter values (append (list (gcall-lhs g)) (pvector->list (gcall-args g))))]
    [(gcond? g) (list (gcond-lhs g) (gcond-rhs g))]
    [else '()]))

