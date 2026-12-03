#lang racket/base

;; ============================================================
;; opt: the IPA stage at -O1 between release_ssa and all_optimizations,
;; reduced to what the local pipeline observes
;; ============================================================
;;
;; * ipa-fnsummary: per function the size entries of
;;   analyze_function_body (estimate_num_insns with eni_size_weights,
;;   eliminated_by_inlining_prob splitting a statement between the
;;   "not inlined" and the unconditional entry, the uninlined overhead
;;   param_uninlined_function_insns), per call edge the call statement
;;   size; predicates on parameters are not tracked (every entry counts
;;   as if its condition held).
;; * ipa-inline: only "inline into all callers" (flag_inline_functions_
;;   called_once at -O1: want_inline_function_to_all_callers_p with
;;   growth_positive_p, check_callers, can_remove_node_now_p); the small
;;   function path is off for functions not declared inline at -O1.
;;   The decision is a plan (caller -> callees); the body copy is done
;;   per function by opt/inline.rkt when the late pipeline starts.
;; * remove_unreachable_nodes: a static function inlined into all its
;;   callers leaves the unit.
;; * ipa_discover_variable_flags (pass_ipa_reference): a static
;;   variable never written nor address-taken becomes TREE_READONLY
;;   (the 'readonly declaration flag), which lets the late ccp fold
;;   its loads.
;;
;; * pure_const_generate_summary: analyze_function in IPA mode for each
;;   function (finite_function_p leaves iteration bounds, GCC >= 15
;;   finite_p, on the loops); propagate_pure_const after the inliner sets
;;   the const / pure / looping flags of the functions with an offline
;;   copy (opt/pure-const.rkt ipa-pure-const-propagate).
;;
;; * The plan given to the inline transform is closed over nested
;;   decisions: a caller also expands the calls its inlined callees had
;;   planned (the copied call edges are inline edges).
;; * pass_ipa_cdtor_merge runs before this stage (opt/cdtor.rkt); the
;;   functions it builds are DECL_UNINLINABLE, and a static constructor
;;   or destructor is never removed.
;;
;; Not ported: inlining of functions declared inline, IPA propagation
;; of modref and nothrow / malloc / can_free, profile propagation, ICF,
;; devirtualization, IPA-CP / SRA (-O1 off), symbol visibility changes.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../gimplify.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "ssa-ops.rkt"
         "mfn.rkt"
         "loops.rkt"
         "pure-const.rkt"
         (only-in "modref.rkt" modref-merge-after-inlining ipa-arg-class)
         (only-in "cdtor.rkt" static-cdtor-p))

(provide ipa-stage estimate-num-insns summarize fsum-min-size fsum-inlined-size fsum-calls)

(define size-scale 2)
(define param-uninlined-function-insns 2)
(define param-inline-functions-called-once-insns 4000)
(define param-inline-functions-called-once-loop-depth 6)
(define param-large-stack-frame 256)
(define param-stack-frame-growth 1000)

;; estimated_stack_frame_size (cfgexpand.cc, 12.5 and 15.2): the local
;; declarations expand_one_var would put on the stack, summed at their
;; DECL_SIZE_UNIT (at -O1 a top-level variable is allocated at once, a
;; large DECL_IGNORED_P one deferred: the sum is the same): an automatic
;; VAR_DECL that is addressable, of BLKmode or volatile
;; (use_register_for_decl fails)
(define (estimated-self-stack-size st locals)
  (for/sum ([d (in-pvector locals)])
    (cond
      [(not (eq? (tree-code d) 'var_decl)) 0]
      [(or (tree-attr d 'static #f) (tree-attr d 'external #f) (tree-attr d 'register #f)) 0]
      [(or (decl-flag st d 'addressable #f) (tree-attr d 'volatile #f)
           (equal? (type-attr st (tree-type d) 'mode #f) "BLK"))
       (define z (type-attr st (tree-type d) 'size-unit #f))
       (if (and z (eq? (tree-code z) 'integer_cst)) (integer-cst-value z) 0)]
      [else 0])))

;; ------------------------------------------------------------
;; estimate_num_insns (eni_size_weights)
;; ------------------------------------------------------------

(define MOVE-MAX-PIECES 16)
(define (type-size-bytes st ty)
  (define su (type-attr st ty 'size-unit #f))
  (cond
    [(and su (Tree? su) (eq? (tree-code su) 'integer_cst)) (integer-cst-value su)]
    [(type-attr st ty 'precision #f) => (lambda (p) (quotient (+ p 7) 8))]
    [else 8]))
(define (estimate-move-cost st ty)
  (define size (type-size-bytes st ty))
  (if (or (< size 0) (> size (* MOVE-MAX-PIECES 2))) 4 (quotient (+ size MOVE-MAX-PIECES -1) MOVE-MAX-PIECES)))
(define (operator-cost code op2)
  (case code
    [(nop_expr convert_expr complex_expr paren_expr view_convert_expr) 0]
    [(trunc_div_expr ceil_div_expr floor_div_expr round_div_expr exact_div_expr
      trunc_mod_expr ceil_mod_expr floor_mod_expr round_mod_expr rdiv_expr)
     (if (and op2 (eq? (tree-code op2) 'integer_cst)) 1 1)]
    [(bit_insert_expr) 3]
    [(cond_expr vec_cond_expr plus_expr pointer_plus_expr pointer_diff_expr minus_expr mult_expr mult_highpart_expr
      fix_trunc_expr negate_expr float_expr min_expr max_expr abs_expr absu_expr lshift_expr rshift_expr lrotate_expr rrotate_expr
      bit_ior_expr bit_xor_expr bit_and_expr bit_not_expr truth_andif_expr truth_orif_expr truth_and_expr truth_or_expr truth_xor_expr
      truth_not_expr lt_expr le_expr gt_expr ge_expr eq_expr ne_expr ordered_expr unordered_expr unlt_expr unle_expr ungt_expr unge_expr
      uneq_expr ltgt_expr conj_expr) 1]
    [else 0]))
;; is_simple_builtin / is_inexpensive_builtin (builtins.cc; GCC 15 adds
;; ISEQSIG and UNREACHABLE_TRAP)
(define simple-builtins
  (map (lambda (n) (string-append "BUILT_IN_" n))
       '("CONSTANT_P" "EXPECT" "OBJECT_SIZE" "UNREACHABLE" "ASSUME_ALIGNED" "RETURN_ADDRESS" "EXTRACT_RETURN_ADDR"
         "FROB_RETURN_ADDR" "RETURN" "AGGREGATE_INCOMING_ADDRESS" "FRAME_ADDRESS" "VA_END" "STACK_SAVE" "STACK_RESTORE"
         "DWARF_CFA" "EH_FILTER" "EH_POINTER" "EH_COPY_VALUES")))
(define inexpensive-builtins
  (map (lambda (n) (string-append "BUILT_IN_" n))
       '("ABS" "ALLOCA" "ALLOCA_WITH_ALIGN" "ALLOCA_WITH_ALIGN_AND_MAX" "BSWAP16" "BSWAP32" "BSWAP64" "BSWAP128"
         "CLZ" "CLZIMAX" "CLZL" "CLZLL" "CTZ" "CTZIMAX" "CTZL" "CTZLL" "FFS" "FFSIMAX" "FFSL" "FFSLL" "IMAXABS"
         "FINITE" "FINITEF" "FINITEL" "FINITED32" "FINITED64" "FINITED128" "FPCLASSIFY" "ISFINITE" "ISINF_SIGN"
         "ISINF" "ISINFF" "ISINFL" "ISINFD32" "ISINFD64" "ISINFD128" "ISNAN" "ISNANF" "ISNANL" "ISNAND32" "ISNAND64"
         "ISNAND128" "ISNORMAL" "ISGREATER" "ISGREATEREQUAL" "ISLESS" "ISLESSEQUAL" "ISLESSGREATER" "ISUNORDERED"
         "ISEQSIG" "VA_ARG_PACK" "VA_ARG_PACK_LEN" "VA_COPY" "TRAP" "UNREACHABLE_TRAP" "SAVEREGS"
         "POPCOUNTL" "POPCOUNTLL" "POPCOUNTIMAX" "POPCOUNT" "PARITYL" "PARITYLL" "PARITYIMAX" "PARITY"
         "LABS" "LLABS" "PREFETCH" "ACC_ON_DEVICE")))
(define (estimate-num-insns st g)
  (cond
    [(gassign? g)
     (cond
       [(tree-clobber-p (gassign-rhs1 g)) 0]
       [else
        (define lhs (gassign-lhs g)) (define rhs (gassign-rhs1 g))
        (define store? (not (is-gimple-reg st lhs)))
        (define load? (and (gassign-single-p st g)
                           (let ([r (if (handled-component-p rhs) (tree-operand rhs 0) rhs)])
                             (or (handled-component-p r) (decl-p st r) (memq (tree-code r) '(mem_ref target_mem_ref))))))
        (+ (if store? (estimate-move-cost st (tree-type lhs)) 0)
           (if load? (estimate-move-cost st (tree-type rhs)) 0)
           (operator-cost (gassign-code g) (gassign-rhs2 g)))])]
    [(gcond? g) (+ 1 (operator-cost (gcond-code g) (gcond-rhs g)))]
    [(gswitch? g) (* 2 (add1 (pvector-length (gswitch-cases g))))]
    [(gcall? g)
     (define d0 (gcall-fndecl g))
     (define bcode (and d0 (let ([b (tree-attr d0 'built-in #f)]) (and (string? b) b))))
     (cond
       [(gcall-internal? g) 0]
       ;; a built-in without a body in the unit: is_simple_builtin costs
       ;; nothing, is_inexpensive_builtin target_builtin_call_cost (1)
       [(and bcode (not (decl-flag st d0 'defined #f)) (member bcode simple-builtins)) 0]
       [(and bcode (not (decl-flag st d0 'defined #f)) (member bcode inexpensive-builtins)) 1]
       [else
        (define d (gcall-fndecl g))
        (+ (if d 1 3)
           (if (gcall-lhs g) (estimate-move-cost st (tree-type (gcall-lhs g))) 0)
           (for/sum ([a (in-pvector (gcall-args g))]) (estimate-move-cost st (tree-type a))))])]
    [(greturn? g) 1]
    [else 0]))

;; ------------------------------------------------------------
;; function summaries
;; ------------------------------------------------------------

;; sizes in size_scale units
;; calls: list of (vector callee-decl call-size bb args); sra: parameter
;; index -> (cons unconditional not-inlined) sizes of the loads / stores
;; through that pointer parameter, accounted under "op not sra candidate"
;; (GCC >= 14, load_or_store_of_ptr_parameter)
;; conds: list of (cons PARAMS size), the entries whose nonconst
;; predicate is "one of the parameters PARAMS changed"
(struct fsum (decl uncond not-inlined calls sra conds) #:transparent)
(define (calls-size s) (* size-scale (for/sum ([c (in-list (fsum-calls s))]) (vector-ref c 1))))
(define (fsum-self-size s)
  (quotient (+ (fsum-uncond s) (fsum-not-inlined s) (calls-size s)
               (for/sum ([(i v) (in-hash (fsum-sra s))]) (+ (car v) (cdr v)))
               (for/sum ([c (in-list (fsum-conds s))]) (cdr c)) 1)
            size-scale))
;; min_size: the entries with a true predicate
(define (fsum-min-size s) (quotient (+ (fsum-uncond s) (calls-size s) 1) size-scale))
;; the size estimated for inlining at a call with ARGS: "op not sra
;; candidate" is known false for an argument pointing to an automatic
;; variable of the caller (points_to_possible_sra_candidate_p); "op
;; changed" is known false for an is_gimple_min_invariant argument
;; (evaluate_properties_for_edge: the call's argument, or a constant jump
;; function), so an entry counts when one of its parameters gets another
;; argument
(define (fsum-inlined-size s [args #f])
  (define (known? i) (and args (< i (length args)) (is-gimple-min-invariant (fsum-st s) (list-ref args i))))
  (quotient (+ (fsum-uncond s) (calls-size s)
               (for/sum ([(i v) (in-hash (fsum-sra s))])
                 (if (and args (< i (length args)) (points-to-possible-sra-candidate? (list-ref args i))) 0 (car v)))
               (for/sum ([c (in-list (fsum-conds s))]) (if (for/and ([i (in-list (car c))]) (known? i)) 0 (cdr c)))
               1)
            size-scale))
(define fsum-st-box (make-weak-hasheq))
(define (fsum-st s) (hash-ref fsum-st-box s))
(define (points-to-possible-sra-candidate? t)
  (and (Tree? t) (eq? (tree-code t) 'addr_expr)
       (let ([b (get-base-address* (tree-operand t 0))])
         (and (Tree? b) (memq (tree-code b) '(var_decl parm_decl result_decl))
              (not (tree-attr b 'static #f)) (not (tree-attr b 'external #f))))))
;; load_or_store_of_ptr_parameter: the index of the pointer parameter a
;; load / store goes through (its default definition), or #f
(define (load-or-store-of-ptr-parameter st fndecl g)
  (define mem
    (and (gassign? g)
         (let ([lhs (gassign-lhs g)] [rhs (gassign-rhs1 g)])
           (cond
             [(and (not (ssa-name? lhs)) (not (is-gimple-reg st lhs))) lhs]
             [(and (eq? (gimple-rhs-class st (gassign-code g)) 'single) rhs (not (ssa-name? rhs))
                   (not (is-gimple-min-invariant st rhs)) (not (is-gimple-reg st rhs))
                   (or (handled-component-p rhs) (memq (tree-code rhs) '(mem_ref target_mem_ref var_decl parm_decl result_decl))))
              rhs]
             [else #f]))))
  (define b (and mem (get-base-address* mem)))
  (and b (Tree? b) (eq? (tree-code b) 'mem_ref)
       (let ([p (tree-operand b 0)])
         (and (ssa-name? p) (ssa-default-def? p) (ssa-name-var p) (eq? (tree-code (ssa-name-var p)) 'parm_decl)
              (for/first ([a (in-pvector (decl-arguments fndecl))] [i (in-naturals)] #:when (decl-eq? a (ssa-name-var p))) i)))))

(define (eliminated-by-inlining-prob st fndecl g)
  (define params (pvector->list (decl-arguments fndecl)))
  (define (parm? d) (and d (decl-p st d) (eq? (tree-code d) 'parm_decl)))
  (define (unmodified-parm? t)
    (or (parm? t) (and (ssa-name? t) (ssa-default-def? t) (parm? (ssa-name-var t)))))
  (define (base t) (get-base-address* t))
  (cond
    [(greturn? g) 2]
    [(and (gassign? g) (not (gassign-rhs2 g)))
     (define code (gassign-code g))
     (define rhs (gassign-rhs1 g)) (define lhs (gassign-lhs g))
     (cond
       [(or (memq code '(nop_expr convert_expr view_convert_expr addr_expr)) (eq? (gimple-rhs-class st code) 'single))
        (define inner-rhs (or (base rhs) rhs))
        (define inner-lhs (or (base lhs) lhs))
        (define rhs-free
          (or (unmodified-parm? inner-rhs)
              (and (eq? (tree-code inner-rhs) 'addr_expr)
                   (let ([op (base (tree-operand inner-rhs 0))])
                     (or (parm? op)
                         (and (eq? (tree-code op) 'mem_ref) (unmodified-parm? (tree-operand op 0))))))))
        (cond
          [(and rhs-free (is-gimple-reg st lhs)) 2]
          [else
           (define rhs-free2 (or rhs-free (and (eq? (tree-code inner-rhs) 'mem_ref) (unmodified-parm? (tree-operand inner-rhs 0)))))
           (define lhs-free1 (and rhs-free2 (is-gimple-reg st lhs)))
           (define lhs-free
             (or lhs-free1
                 (eq? (tree-code inner-lhs) 'parm_decl) (eq? (tree-code inner-lhs) 'result_decl)
                 (and (eq? (tree-code inner-lhs) 'mem_ref)
                      (or (unmodified-parm? (tree-operand inner-lhs 0))
                          (and (ssa-name? (tree-operand inner-lhs 0)) (ssa-name-var (tree-operand inner-lhs 0))
                               (eq? (tree-code (ssa-name-var (tree-operand inner-lhs 0))) 'result_decl))))))
           (define rhs-free3 (or rhs-free2 (and lhs-free (or (is-gimple-reg st rhs) (is-gimple-min-invariant st rhs)))))
           (if (and lhs-free rhs-free3) 1 0)])]
       [else 0])]
    [else 0]))

(define (summarize st fndecl cfg)
  (define st0 (gs-set-fndecl st fndecl))
  (define uncond 0) (define not-inlined (* size-scale param-uninlined-function-insns))
  (define calls '())
  (define sra (hasheqv))
  (define conds (hash))                         ; sorted parameter list -> size
  (define nc (nonconstant-names st0 fndecl cfg))
  (for* ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))])
    (define sz (estimate-num-insns st0 g))
    (cond
      [(gcall? g)
       (when (positive? sz)
         (set! calls (append calls (list (vector (gcall-fndecl g) sz bb (pvector->list (gcall-args g)))))))]
      [(positive? sz)
       (define prob (eliminated-by-inlining-prob st0 fndecl g))
       (define parm (and (>= (gcc-major-version st0) 14) (load-or-store-of-ptr-parameter st0 fndecl g)))
       (define p (hash-ref nc g 'true))
       (cond
         ;; account_size_time drops an entry whose nonconst predicate is false
         [(null? p) (void)]
         [parm
          (define old (hash-ref sra parm (cons 0 0)))
          (set! sra (hash-set sra parm (cons (+ (car old) (* sz (- 2 prob))) (+ (cdr old) (* sz prob)))))]
         [(pair? p)
          (set! not-inlined (+ not-inlined (* sz prob)))
          (set! conds (hash-update conds p (lambda (x) (+ x (* sz (- 2 prob)))) 0))]
         [else
          (set! not-inlined (+ not-inlined (* sz prob)))
          (set! uncond (+ uncond (* sz (- 2 prob))))])])
    ;; address calculations
    (for ([t (in-list (append (stmt-use-trees* g) (let ([l (stmt-get-lhs g)]) (if l (list l) '()))))])
      (let loop ([t t])
        (when (and t (Tree? t) (handled-component-p t))
          (when (and (memq (tree-code t) '(array_ref array_range_ref)) (ssa-name? (tree-operand t 1)))
            (set! uncond (+ uncond size-scale)))
          (loop (tree-operand t 0))))))
  (define r (fsum fndecl uncond not-inlined calls sra (for/list ([(k v) (in-hash conds)] #:when (positive? v)) (cons k v))))
  (hash-set! fsum-st-box r st0)
  r)

;; will_be_nonconstant_predicate (ipa-fnsummary.cc, 12.5 and 15.2 alike)
;; for every statement, in the order of analyze_function_body
;; (pre_and_rev_post_order_compute: reverse postorder from the entry, the
;; successors in edge order), with nonconstant_names (default true) and
;; the PHI results of phi_result_unknown_predicate / predicate_for_phi_result.
;; A predicate is 'true or a sorted list of parameter indices ("one of
;; them changed"; the empty list is false).  Not ported: the aggregate and
;; by-value-parameter conditions of loads (decompose_param_expr): a load
;; is taken as true.  -> hasheq statement -> predicate
(define (nonconstant-names st fndecl cfg)
  (define params (pvector->list (decl-arguments fndecl)))
  (define (param-index v) (for/first ([a (in-list params)] [i (in-naturals)] #:when (decl-eq? a v)) i))
  (define defs (make-hasheqv))
  (for* ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))])
    (define l (stmt-get-lhs g))
    (when (and l (ssa-name? l)) (hash-set! defs (ssa-name-version l) g)))
  ;; unmodified_parm: a default definition of a parameter, through
  ;; single-rhs copies
  (define (parm-of u)
    (cond
      [(not (ssa-name? u)) #f]
      [(ssa-default-def? u) (let ([v (ssa-name-var u)]) (and v (eq? (tree-code v) 'parm_decl) (param-index v)))]
      [else (define d (hash-ref defs (ssa-name-version u) #f))
            (and d (gassign? d) (gassign-single-p st d) (parm-of (gassign-rhs1 d)))]))
  (define names (make-hasheqv))                  ; ssa version -> predicate
  (define (name-p u) (hash-ref names (ssa-name-version u) 'true))
  (define (p-or a b) (if (or (eq? a 'true) (eq? b 'true)) 'true (sort (remove-duplicates (append a b)) <)))
  (define (store? g) (let ([l (stmt-get-lhs g)]) (and l (not (ssa-name? l)) (not (is-gimple-reg st l)))))
  (define (load? g)
    (and (gassign? g) (gassign-single-p st g)
         (let ([b (get-base-address* (gassign-rhs1 g))])
           (and (Tree? b) (or (decl-p st b) (memq (tree-code b) '(mem_ref target_mem_ref)))))))
  (define out (make-hasheq))
  (define (stmt-p! g)
    (define p
      (cond
        [(not (or (gassign? g) (gcond? g) (gswitch? g)
                  (and (gcall? g) (not (zero? (bitwise-and (call-ecf st g) ECF-CONST))))))
         'true]
        [(store? g) 'true]
        [(load? g) 'true]
        [else
         (define uses (stmt-real-uses g))
         (cond
           [(for/or ([u (in-list uses)]) (and (not (parm-of u)) (eq? (name-p u) 'true))) 'true]
           [else
            (define r (for/fold ([acc '()]) ([u (in-list uses)])
                        (p-or acc (let ([i (parm-of u)]) (if i (list i) (name-p u))))))
            (define l (and (or (gassign? g) (gcall? g)) (stmt-get-lhs g)))
            (when (and l (ssa-name? l)) (hash-set! names (ssa-name-version l) r))
            r])]))
    (hash-set! out g p))
  ;; will_be_nonconstant_expr_predicate on a condition's SSA lhs
  (define (expr-p t)
    (cond
      [(is-gimple-min-invariant st t) '()]
      [(parm-of t) => list]
      [(ssa-name? t) (name-p t)]
      [else 'true]))
  (define (phi-unknown bb)
    (define preds (pvector->list (cfg-preds cfg bb)))
    (define (single-pred b) (let ([ps (cfg-preds cfg b)]) (and (= (pvector-length ps) 1) (pvector-ref ps 0))))
    (cond
      [(= (length preds) 1) '()]
      [else
       (define first
         (let loop ([es preds] [first #f])
           (cond
             [(null? es) first]
             [else
              (define src (car es))
              (define p1 (and (= (pvector-length (cfg-succs cfg src)) 1) (single-pred src)))
              (cond
                [(= (pvector-length (cfg-succs cfg src)) 1)
                 (cond [(not p1) 'fail]
                       [(and first (not (eqv? first p1))) 'fail]
                       [else (loop (cdr es) p1)])]
                [(and first (not (eqv? first src))) 'fail]
                [else (loop (cdr es) src)])])))
       (define last (and first (not (eq? first 'fail)) (bb-last-stmt cfg first)))
       (cond
         [(not (and last (gcond? last) (is-gimple-min-invariant st (gcond-rhs last)))) 'fail]
         [else (define p (expr-p (gcond-lhs last))) (if (eq? p 'true) 'fail p)])]))
  ;; reverse postorder from the entry
  (define seen (make-hasheqv))
  (define post '())
  (let visit ([b ENTRY])
    (hash-set! seen b #t)
    (for ([e (in-pvector (cfg-succs cfg b))])
      (define d (GEdge-dest e))
      (unless (or (eqv? d EXIT) (hash-ref seen d #f)) (visit d)))
    (unless (eqv? b ENTRY) (set! post (cons b post))))
  (for ([bb (in-list post)])
    (define phis (pvector->list (GBlock-phis (cfg-block cfg bb))))
    (define p0 (if (null? phis) 'fail (phi-unknown bb)))
    (unless (eq? p0 'fail)
      (for/fold ([p p0]) ([ph (in-list phis)])
        (define p* (for/fold ([p p]) ([a (in-pvector (gphi-args ph))])
                     (define v (cdr a))
                     (if (or (eq? p 'true) (is-gimple-min-invariant st v)) p (p-or p (name-p v)))))
        (unless (eq? p* 'true) (hash-set! names (ssa-name-version (gphi-result ph)) p*))
        p*))
    (for ([g (in-pvector (GBlock-stmts (cfg-block cfg bb)))]) (stmt-p! g)))
  out)
(define (stmt-use-trees* g)
  (cond
    [(gassign? g) (filter values (list (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g)))]
    [(gcall? g) (pvector->list (gcall-args g))]
    [(gcond? g) (list (gcond-lhs g) (gcond-rhs g))]
    [(greturn? g) (filter values (list (greturn-retval g)))]
    [else '()]))

;; ------------------------------------------------------------
;; the stage
;; ------------------------------------------------------------

;; fns: list of (vector decl cfg locals ssa-version); returns
;; (values st remaining-fns plan) with plan : hash caller-uid -> hash callee-uid -> fn record
(define (ipa-stage st-in fns-all)
  ;; remove_unreachable_nodes before the IPA passes: a static function
  ;; that no needed function reaches through calls or address references
  ;; (one whose calls were all early inlined) leaves the unit
  (define fns0 (reachable-fns st-in fns-all))
  ;; ipa_fn_summary_generate -> inline_analyze_function ->
  ;; compute_fn_summary (node, false) for every defined function:
  ;; analyze_function_body runs loop_optimizer_init (LOOPS_NORMAL |
  ;; LOOPS_HAVE_RECORDED_EXITS), creating preheaders and simple latches;
  ;; loop_optimizer_finalize keeps the blocks (PROP_loops).  IPA passes
  ;; have no dump file under -fdump-tree-all: the messages are dropped
  (define-values (fns st-loops)
    (for/fold ([acc '()] [st st-in] #:result (values (reverse acc) st)) ([f (in-list fns0)])
      (define-values (c st*)
        (normalize-loops/st (gs-set-ssa-version (gs-set-fndecl st (vector-ref f 0)) (vector-ref f 3)) (vector-ref f 1)))
      (values (cons (vector (vector-ref f 0) (cfg-clear-messages c) (vector-ref f 2) (GS-ssa-version st*)) acc) st*)))
  ;; pure_const_generate_summary (its loop bounds and finite_p)
  (define pc-sums (make-hasheqv))
  (define st (for/fold ([st st-loops]) ([f (in-list fns)])
               (define-values (st* sum) (ipa-pure-const-summary (gs-set-ssa-version st (vector-ref f 3)) (vector-ref f 0) (vector-ref f 1)))
               (hash-set! pc-sums (decl-uid (vector-ref f 0)) sum)
               st*))
  (define by-uid (for/hasheqv ([f (in-list fns)]) (values (decl-uid (vector-ref f 0)) f)))
  (define sums (for/hasheqv ([f (in-list fns)]) (values (decl-uid (vector-ref f 0)) (summarize st (vector-ref f 0) (vector-ref f 1)))))
  ;; estimated_self_stack_size, and estimated_stack_size as inlining grows
  ;; it (an inlined callee's frame sits after the caller's own: the
  ;; caller's estimate is the larger of its own and self + the callee's)
  (define self-stack (for/hasheqv ([f (in-list fns)]) (values (decl-uid (vector-ref f 0)) (estimated-self-stack-size st (vector-ref f 2)))))
  (define est-stack (make-hasheqv))
  (for ([(u v) (in-hash self-stack)]) (hash-set! est-stack u v))
  ;; a function inlined into its only caller (cgraph inlined_to): the
  ;; chain from a caller up to the function it ended up in
  (define inlined-into (make-hasheqv))
  (define (chain uid)
    (let loop ([u uid] [acc '()])
      (define next (hash-ref inlined-into u #f))
      (if (and next (not (memv next acc)) (not (= next uid))) (loop next (cons u acc)) (reverse (cons u acc)))))
  ;; ipa_merge_fn_summary_after_inlining: the callee's frame sits at
  ;; ipa_get_stack_frame_offset (the self frames from the caller up to the
  ;; root); the root's estimate is the larger of its own and that peak
  (define (record-stack! caller-uid callee-uid)
    (define ch (chain caller-uid))
    (define root (last ch))
    (define offset (for/sum ([u (in-list ch)]) (hash-ref self-stack u 0)))
    (hash-set! est-stack root (max (hash-ref est-stack root 0) (+ offset (hash-ref est-stack callee-uid 0)))))
  ;; caller_growth_limits' stack frame check: the limit is the largest self
  ;; frame on the way from the caller to the function it is inlined into,
  ;; the new frame (ipa_get_stack_frame_offset of that root is 0) is the
  ;; caller's own plus the callee's estimate, compared with the root's
  ;; estimate: #t when it passes
  (define (stack-ok? caller-uid callee-uid)
    (define what (hash-ref est-stack callee-uid 0))
    (cond
      [(zero? what) #t]
      [else
       (define ch (chain caller-uid))
       (define self-max (for/fold ([m 0]) ([u (in-list ch)]) (max m (hash-ref self-stack u 0))))
       (define limit (+ self-max (quotient (* self-max param-stack-frame-growth) 100)))
       (define inlined (+ (hash-ref self-stack caller-uid 0) what))
       (not (and (> inlined limit) (> inlined (hash-ref est-stack (last ch) 0)) (> inlined param-large-stack-frame)))]))
  ;; callers: callee uid -> list of (vector caller-uid call-size bb)
  (define callers (make-hasheqv))
  (define address-taken (make-hasheqv))
  (for ([f (in-list fns)])
    (define caller (decl-uid (vector-ref f 0)))
    (for ([c (in-list (fsum-calls (hash-ref sums caller)))])
      (when (vector-ref c 0)
        (hash-update! callers (decl-uid (vector-ref c 0)) (lambda (l) (append l (list (vector caller (vector-ref c 1) (vector-ref c 2) (vector-ref c 3))))) '())))
    ;; functions whose address is taken (ADDR_EXPR outside a call position)
    (define (scan t)
      (when (and t (Tree? t))
        (when (and (eq? (tree-code t) 'addr_expr) (eq? (tree-code (tree-operand t 0)) 'function_decl))
          (hash-set! address-taken (decl-uid (tree-operand t 0)) #t))
        (for ([o (in-pvector (tree-ops t))]) (scan o))))
    (for* ([bb (in-pvector (cfg-bbs (vector-ref f 1)))] [g (in-pvector (GBlock-stmts (cfg-block (vector-ref f 1) bb)))])
      (cond
        [(gcall? g) (for ([a (in-pvector (gcall-args g))]) (scan a)) (unless (gcall-fndecl g) (scan (gcall-fn g)))]
        [else (for ([t (in-list (stmt-use-trees* g))]) (scan t)) (let ([l (stmt-get-lhs g)]) (when l (scan l)))])))
  ;; a static constructor / destructor stays (symtab_node::needed_p)
  (define (removable? d) (and (not (tree-attr d 'public #f)) (not (hash-ref address-taken (decl-uid d) #f))
                              (not (static-cdtor-p st d))))
  ;; maybe_hot_p: a call block executed at least 1/1000 of the entry
  (define (hot-edge? caller-rec bb)
    (define cfg (vector-ref caller-rec 1))
    (define c (prof-count cfg bb)) (define e (prof-count cfg ENTRY))
    (or (not c) (not e) (zero? e) (> (* c 1000) e)))
  (define (loop-depth caller-rec bb)
    (define cfg (vector-ref caller-rec 1))
    (define dom (compute-dom (pvector-cons-left (pvector-cons-left (cfg-bbs cfg) EXIT) ENTRY) ENTRY
                             (lambda (i) (for/pvector ([e (in-pvector (cfg-succs cfg i))]) (GEdge-dest e)))))
    (define-values (loops _b) (find-loops cfg dom))
    (define l (loop-of loops bb))
    (if l (Loop-depth l) 0))
  ;; want_inline_function_to_all_callers_p
  (define (want-all-callers? d cold?)
    (define uid (decl-uid d))
    (define s (hash-ref sums uid))
    (define cs (hash-ref callers uid '()))
    (cond
      [(null? cs) #f]
      [(for/or ([c (in-list cs)]) (= (vector-ref c 0) uid)) #f]          ; recursive
      ;; check_callers -> can_inline_edge_p: the callee's summary is not
      ;; inlinable (tree_inlinable_function_p) when DECL_UNINLINABLE is set;
      ;; in C that comes from __attribute__((noinline)) and target_clones
      ;; (c-attribs.cc), visible here as attribute names.  Not modelled:
      ;; DECL_UNINLINABLE from a variably sized parameter type (c-decl.cc)
      ;; and inline_forbidden_p (alloca, setjmp, va_start, ...).
      [(let ([a (tree-attr d 'attributes #f)])
         (and (list? a) (or (member "noinline" a) (member "target_clones" a))))
       #f]
      ;; a function built by the cdtor merge (DECL_UNINLINABLE)
      [(decl-flag st d 'uninlinable #f) #f]
      [else
       ;; growth_positive_p (node, NULL, INT_MIN)
       (define offline (if (removable? d) (fsum-self-size s) 0))
       (define min-size (fsum-min-size s))
       (define (edge-size c) (fsum-inlined-size s (vector-ref c 3)))
       (define min-growth (for/sum ([c (in-list cs)]) (- min-size (vector-ref c 1))))
       (define growth (for/sum ([c (in-list cs)]) (- (edge-size c) (vector-ref c 1))))
       (cond
         [(> min-growth offline) #f]
         [(> growth offline) #f]
         [else
          ;; check_callers
          (define has-hot #f)
          (define ok
            (for/and ([c (in-list cs)])
              (define caller (hash-ref by-uid (vector-ref c 0) #f))
              (and caller
                   ;; can_inline_edge_by_limits_p: the stack frame growth
                   (stack-ok? (vector-ref c 0) uid)
                   (<= (loop-depth caller (vector-ref c 2)) param-inline-functions-called-once-loop-depth)
                   (<= (+ (fsum-self-size (hash-ref sums (vector-ref c 0))) (- (edge-size c) (vector-ref c 1))) param-inline-functions-called-once-insns)
                   (begin (when (hot-edge? caller (vector-ref c 2)) (set! has-hot #t)) #t))))
          (and ok (or cold? has-hot))])]))
  (define plan (make-hasheqv))                ; caller uid -> hash callee uid -> rec
  (define inlined (make-hasheqv))             ; callee uid -> #t (all callers took it)
  (define decisions '())                      ; (caller-uid . callee decl), newest first
  ;; ---- inline_small_functions at -O1: callees declared inline
  ;; (flag_inline_small_functions is off).  want_inline_small_function_p
  ;; with param_max_inline_insns_single 70 and param_max_inline_insns_size
  ;; 0: min growth > 70 or growth >= 70 refuses, growth <= 0 takes, a
  ;; cold call that grows the body refuses (growth_positive_p is taken as
  ;; growth > 0).  The edge heap's badness order is approximated by
  ;; visiting callees before their callers, so a callee's growth counts
  ;; what was inlined into it (the "which now has size" of the dump); the
  ;; unit / large-function growth limits do not bind on these units and
  ;; are not ported (the stack frame growth limit is), nor are hints and big_speedup_p (they only
  ;; matter at growth >= 70) or recursive inlining
  (define extra (make-hasheqv))               ; uid -> size the decisions added
  (define (declared-inline? d) (or (tree-attr d 'declared-inline #f) (tree-attr d 'disregard-inline-limits #f)))
  (define (inlinable? d)
    (define a (let ([a (tree-attr d 'attributes #f)]) (if (list? a) a '())))
    (not (or (member "noinline" a) (member "target_clones" a) (tree-attr d 'uninlinable #f) (decl-flag st d 'uninlinable #f))))
  (define callee-first
    (let ([seen (make-hasheqv)] [out '()])
      (define (dfs! u)
        (unless (hash-ref seen u #f)
          (hash-set! seen u #t)
          (define f (hash-ref by-uid u #f))
          (when f
            (for ([c (in-list (fsum-calls (hash-ref sums u)))])
              (when (vector-ref c 0) (dfs! (decl-uid (vector-ref c 0)))))
            (set! out (cons f out)))))
      (for ([f (in-list fns)]) (dfs! (decl-uid (vector-ref f 0))))
      (reverse out)))
  (for ([f (in-list callee-first)])
    (define d (vector-ref f 0))
    (define uid (decl-uid d))
    (define cs (hash-ref callers uid '()))
    (when (and (pair? cs) (declared-inline? d) (inlinable? d))
      (define s (hash-ref sums uid))
      (define taken
        (for/list ([c (in-list cs)]
                   #:when
                   (let* ([caller (hash-ref by-uid (vector-ref c 0) #f)]
                          [call-size (vector-ref c 1)]
                          [add (hash-ref extra uid 0)]
                          [min-growth (- (+ (fsum-min-size s) add) call-size)]
                          [growth (- (+ (fsum-inlined-size s (vector-ref c 3)) add) call-size)])
                     (and caller (not (= (vector-ref c 0) uid))
                          (cond
                            [(tree-attr d 'disregard-inline-limits #f) #t]
                            [(not (stack-ok? (vector-ref c 0) uid)) #f]
                            [(> min-growth 70) #f]
                            [(<= growth 0) #t]
                            [(>= growth 70) #f]
                            [(not (hot-edge? caller (vector-ref c 2))) #f]
                            [else #t])
                          (begin
                            (hash-update! extra (vector-ref c 0) (lambda (x) (+ x growth)) 0)
                            #t))))
          c))
      (for ([c (in-list taken)])
        (record-stack! (vector-ref c 0) uid)
        (set! decisions (cons (cons (vector-ref c 0) d) decisions))
        (hash-update! plan (vector-ref c 0) (lambda (h) (hash-set h uid f)) (hasheqv)))
      (when (= (length taken) (length cs))
        (hash-set! inlined uid #t)
        (when (= 1 (length cs)) (hash-set! inlined-into uid (vector-ref (car cs) 0))))))
  (for* ([cold (in-list '(#f #t))] [f (in-list (reverse fns))])
    (define d (vector-ref f 0))
    (when (and (not (hash-ref inlined (decl-uid d) #f)) (want-all-callers? d cold))
      (hash-set! inlined (decl-uid d) #t)
      (let ([cs (hash-ref callers (decl-uid d) '())])
        (when (= 1 (length cs)) (hash-set! inlined-into (decl-uid d) (vector-ref (car cs) 0))))
      (for ([c (in-list (hash-ref callers (decl-uid d) '()))])
        (record-stack! (vector-ref c 0) (decl-uid d))
        (set! decisions (cons (cons (vector-ref c 0) d) decisions))
        (hash-update! plan (vector-ref c 0) (lambda (h) (hash-set h (decl-uid d) f)) (hasheqv)))))
  ;; inline_call's modref summary hook, in decision order
  ;; a decision whose caller is itself inlined into all its callers acts on
  ;; the inline clones: the summary merged is the one of the function the
  ;; clone ended up in (edge->caller->inlined_to)
  ;; the paths (target ... uid) from the functions UID ended up in
  (define (inlined-paths uid [seen '()])
    (cond
      [(or (memv uid seen) (not (hash-ref inlined uid #f))) (list (list uid))]
      [else (remove-duplicates
             (append* (for/list ([c (in-list (hash-ref callers uid '()))])
                        (for/list ([p (in-list (inlined-paths (vector-ref c 0) (cons uid seen)))]) (append p (list uid))))))]))
  ;; compute_parm_map on an edge inside inlined bodies: the jump functions
  ;; were composed when the bodies were inlined, so an argument that is a
  ;; parameter of the inlined function passes through to the argument of
  ;; the call one level up.  PATH: target ... direct caller
  (define (first-call-args from-uid to-decl)
    (define f (hash-ref by-uid from-uid #f))
    (and f
         (let ([cfg (vector-ref f 1)])
           (for*/first ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))]
                        #:when (and (gcall? g) (gcall-fndecl g) (= (decl-uid (gcall-fndecl g)) (decl-uid to-decl))))
             (pvector->list (gcall-args g))))))
  (define (composed-arg-map path callee)
    (define rpath (reverse path))                 ; direct caller ... target
    (define args (first-call-args (car rpath) callee))
    (and args
         (for/list ([a (in-list args)])
           (let up ([cls (ipa-arg-class a (pvector->list (decl-arguments (vector-ref (hash-ref by-uid (car rpath)) 0))))]
                    [rp rpath])
             (cond
               [(or (not (exact-integer? cls)) (null? (cdr rp))) cls]
               [else
                (define fn (vector-ref (hash-ref by-uid (car rp)) 0))
                (define outer (first-call-args (cadr rp) fn))
                (define oa (and outer (< cls (length outer)) (list-ref outer cls)))
                (if oa
                    (up (ipa-arg-class oa (pvector->list (decl-arguments (vector-ref (hash-ref by-uid (cadr rp)) 0)))) (cdr rp))
                    'unknown)])))))
  (define st-m
    (for*/fold ([st st]) ([dc (in-list (reverse decisions))] [path (in-list (inlined-paths (car dc)))])
      (define caller (hash-ref by-uid (car path) #f))
      (cond
        [(not caller) st]
        [(null? (cdr path)) (modref-merge-after-inlining st (vector-ref caller 0) (cdr dc))]
        [else (modref-merge-after-inlining st (vector-ref caller 0) (cdr dc) #:arg-map (composed-arg-map path (cdr dc)))])))
  ;; remove_unreachable_nodes: inlined static functions leave the unit
  (define remaining (for/list ([f (in-list fns)] #:unless (and (hash-ref inlined (decl-uid (vector-ref f 0)) #f) (removable? (vector-ref f 0)))) f))
  ;; ipa_discover_variable_flags over every body (the inlined ones included)
  (define written (make-hasheqv)) (define addr (make-hasheqv)) (define statics (make-hasheqv))
  (define (note-static! d) (when (and (var-p d) (tree-static d) (not (tree-attr d 'public #f)) (not (decl-external d))) (hash-set! statics (decl-uid d) d)))
  (define (scan-addr t)
    (when (and t (Tree? t))
      (when (and (eq? (tree-code t) 'addr_expr) (var-p (get-base-address* (tree-operand t 0))))
        (define b (get-base-address* (tree-operand t 0)))
        (note-static! b) (hash-set! addr (decl-uid b) #t))
      (for ([o (in-pvector (tree-ops t))]) (scan-addr o))))
  (for ([f (in-list fns)])
    (define cfg (vector-ref f 1))
    (for* ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))])
      (walk-stmt-loads-stores st g
                              (lambda (b t) (when (var-p b) (note-static! b)))
                              (lambda (b t) (when (var-p b) (note-static! b) (hash-set! written (decl-uid b) #t))))
      (for ([t (in-list (stmt-use-trees* g))]) (scan-addr t))
      (let ([l (stmt-get-lhs g)]) (when l (scan-addr l)))))
  (define st0
    (for/fold ([st st-m]) ([(uid d) (in-hash statics)])
      (if (and (not (hash-ref written uid #f)) (not (hash-ref addr uid #f)) (not (decl-flag st d 'readonly #f)))
          (set-decl-flag st d 'readonly #t)
          st)))
  ;; pass_ipa_pure_const (after the inliner; the variable flags were
  ;; discovered earlier, by pass_ipa_whole_program_visibility): an inline
  ;; clone, a function left with no offline copy, keeps its declaration
  (define offline (for/hasheqv ([f (in-list remaining)]) (values (decl-uid (vector-ref f 0)) #t)))
  (define st1*
    (ipa-pure-const-propagate st0 fns pc-sums (lambda (d) (hash-ref offline (decl-uid d) #f))))
  ;; the flags pass_ipa_modref (next after pass_ipa_pure_const) sees:
  ;; ignore_nondeterminism_p and remove_useless_summaries take them, not
  ;; the ones a late local-pure-const sets
  (define st1 (for/fold ([st st1*]) ([f (in-list fns)])
                (define d (vector-ref f 0))
                (set-decl-flag st d 'ipa-ecf (decl-ecf-flags st d))))
  ;; the inline transform expands the copied calls too (the copied blocks
  ;; follow the call and their edges are the callee's inline edges): a
  ;; caller's plan includes, transitively, the plans of the functions it
  ;; inlines
  (define closed (make-hasheqv))
  (for ([(caller h) (in-hash plan)])
    (hash-set! closed caller
               (let loop ([acc h] [todo (hash-keys h)] [seen (hasheqv caller #t)])
                 (cond
                   [(null? todo) acc]
                   [(hash-ref seen (car todo) #f) (loop acc (cdr todo) seen)]
                   [else
                    (define sub (hash-ref plan (car todo) (hasheqv)))
                    (loop (for/fold ([a acc]) ([(k v) (in-hash sub)]) (hash-set a k v))
                          (append (cdr todo) (hash-keys sub))
                          (hash-set seen (car todo) #t))]))))
  (values st1 remaining closed))

;; the functions of FNS reachable from the needed ones (symtab_node::needed_p:
;; public, `used', a static constructor / destructor) through direct calls
;; and function addresses in their bodies
(define (reachable-fns st fns)
  (define by-uid (for/hasheqv ([f (in-list fns)]) (values (decl-uid (vector-ref f 0)) f)))
  (define (refs f)
    (define acc '())
    (define (scan t)
      (when (and t (Tree? t))
        (when (and (eq? (tree-code t) 'addr_expr) (Tree? (tree-operand t 0)) (eq? (tree-code (tree-operand t 0)) 'function_decl))
          (set! acc (cons (decl-uid (tree-operand t 0)) acc)))
        (for ([o (in-pvector (tree-ops t))]) (scan o))))
    (define cfg (vector-ref f 1))
    (for* ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))])
      (cond
        [(gcall? g) (scan (gcall-fn g)) (for ([a (in-pvector (gcall-args g))]) (scan a))]
        [else (for ([t (in-list (stmt-use-trees* g))]) (scan t)) (let ([l (stmt-get-lhs g)]) (when l (scan l)))]))
    acc)
  (define (needed? d)
    (define a (let ([a (tree-attr d 'attributes #f)]) (if (list? a) a '())))
    (or (tree-attr d 'public #f) (member "used" a) (static-cdtor-p st d)))
  (define seen (make-hasheqv))
  (let loop ([todo (for/list ([f (in-list fns)] #:when (needed? (vector-ref f 0))) (decl-uid (vector-ref f 0)))])
    (unless (null? todo)
      (define u (car todo))
      (cond
        [(or (hash-ref seen u #f) (not (hash-ref by-uid u #f))) (loop (cdr todo))]
        [else (hash-set! seen u #t) (loop (append (refs (hash-ref by-uid u)) (cdr todo)))])))
  (for/list ([f (in-list fns)] #:when (hash-ref seen (decl-uid (vector-ref f 0)) #f)) f))
