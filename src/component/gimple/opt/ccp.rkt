#lang racket/base

;; ============================================================
;; opt: pass_ccp (gcc/tree-ssa-ccp.cc), first instance "ccp1", pure
;; ============================================================
;;
;; Conditional constant propagation with the bit-level lattice of
;; -ftree-bit-ccp (on at -O1): every SSA name is UNINITIALIZED,
;; UNDEFINED, CONSTANT (value + mask of unknown bits; a VARYING SSA
;; operand enters as a CONSTANT copy of itself with mask -1) or
;; VARYING.  The propagation runs on opt/propagate.rkt; ccp_finalize
;; exports the nonzero bits, then runs substitute_and_fold over the
;; dominator tree on a working copy (opt/mfn.rkt: live use lists, new
;; statements) followed by simple_dce_from_worklist; when anything
;; changed the pass asks for TODO_cleanup_cfg, i.e. cleanup_tree_cfg
;; runs.  A statement with a substitution is folded as fold_stmt (&i,
;; follow_single_use_edges): constants, then gimple_simplify looking
;; through definitions of single-use names only (statements queued for
;; removal still count) and building nested results as statements; a
;; condition goes through gimple_simplify the same way (simplify-cond-at);
;; an assignment then gets fold_stmt_1's main computation (the boolean
;; X ==/!= 0/1 forms, fold_gimple_assign).
;;
;; (ccp st fndecl cfg #:cond->string f) -> (values cfg st)
;;
;; The range info of earlier passes (CCP's own nonzero bits, the ranges
;; DOM exports) enters through get_nonzero_bits in get_default_value and
;; at the end of evaluate_stmt.
;;
;; Follows the GCC source function by function (likely_value,
;; surely_varying_stmt_p, get_default_value, ccp_lattice_meet,
;; set_lattice_value, get_value_for_expr, bit_value_unop/binop,
;; evaluate_stmt, visit_phi/visit_assignment/visit_cond_stmt,
;; ccp_folder::fold_stmt, substitute_and_fold_dom_walker::
;; before_dom_children, simple_dce_from_worklist).  Not ported: the
;; built-in function cases of evaluate_stmt beyond the allocation
;; functions and ERF_RETURNS_ARG (assume_aligned, bswap; see
;; bit-value-call), ipa-cp parameter bits, SSA_NAME_PTR_INFO
;; alignment, the pointer alignment of anything but &DECL
;; (the dump carries no DECL_ALIGN: TYPE_ALIGN of the object is used),
;; EH and abnormal edges, gimple_fold_call after a substitution.
;; ============================================================

(require racket/list
         (only-in "real-value.rkt" [real-cst-identical? rv:real-cst-identical?])
         (only-in "../builtin-fold.rkt" fold-snprintf-chk fold-object-size-call fold-memory-chk)
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../gimplify.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "../print.rkt"
         "ssa-ops.rkt"
         "propagate.rkt"
         "fold.rkt"
         "bit-value.rkt"
         (only-in "fnspec.rkt" builtin-code call-fnspec)
         "irange.rkt"
         "range-info.rkt"
         "mfn.rkt"
         (only-in "../gimple-fold.rkt" fold-const-aggregate-ref/valueized)
         (only-in "nonnegative.rkt" nonneg-compare-fold)
         (only-in "simplify.rkt" simplify-builtin-call simplify-builtin-call-at gimple-fold-stmt-to-constant follow-ssa-edges? use-count-oracle simplify-assign-rhs-at simplify-cond-at fold-assign-main canonicalize-stmt-refs simplify-state-box def-operand-valueize ssa-def-stmt-oracle))

(provide ccp dce-from-worklist)


;; ------------------------------------------------------------
;; Lattice
;; ------------------------------------------------------------

(struct lv (lat value mask) #:transparent)      ; lat: 'uninitialized 'undefined 'constant 'varying
(define UNINIT (lv 'uninitialized #f 0))
(define (varying) (lv 'varying #f -1))
(define (undefined) (lv 'undefined #f 0))
(define (lat? v l) (eq? (lv-lat v) l))
(define (icst? t) (and t (eq? (tree-code t) 'integer_cst)))

;; pass context: the state, the input CFG, its dominators, the lattice
;; (vector indexed by SSA version) and the engine once it exists
(struct C ([st #:mutable] cfg dom vals [eng #:mutable] [messages #:mutable] [stamp #:mutable]))   ; messages: dump_file lines, reversed; stamp: next use-list stamp

(define (type-prec c ty) (type-precision* (C-st c) ty))
(define (type-uns? c ty) (type-unsigned?* (C-st c) ty))
(define (int-or-ptr? c ty) (or (integral-type-p (C-st c) ty) (pointer-type-p (C-st c) ty)))
(define (ssa-ver t) (ssa-name-version t))

;; prop_simulate_again_p (SSA_NAME_DEF_STMT (name)); a default def has no statement
(define (sim-again-def? c name)
  (define u (eng-def-uid (C-eng c) name))
  (and u (eng-simulate-again? (C-eng c) u)))

;; get_default_value
;; get_nonzero_bits: the range info's value | mask in the type's
;; precision, all ones without range info (pointers: SSA_NAME_PTR_INFO is
;; not modelled)
(define (get-nonzero-bits c name)
  (define st (C-st c))
  (define ty (tree-type name))
  (define prec (type-prec c ty))
  (define all (sub1 (arithmetic-shift 1 prec)))
  (define r (and (integral-type-p st ty) (not (pointer-type-p st ty)) (range-info st (GS-fndecl st) name)))
  (if (and r (not (ir-undefined? r))) (bitwise-and (ir-nonzero-bits r) all) all))
(define (nonzero-bits-known? c name nz) (not (= nz (sub1 (arithmetic-shift 1 (type-prec c (tree-type name)))))))
;; extend_mask (NONZERO_BITS, TYPE_SIGN): widest_int::from
(define (extend-mask c ty nz)
  (define prec (type-prec c ty))
  (if (and (not (type-uns? c ty)) (bitwise-bit-set? nz (sub1 prec))) (- nz (arithmetic-shift 1 prec)) nz))

(define (get-default-value c name)
  (define st (C-st c))
  (define g (eng-def-stmt (C-eng c) name))
  (cond
    [(not g)
     (define v (ssa-name-var name))
     (cond
       [(and (not (ssa-virtual? name)) v (var-p v)) (undefined)]
       ;; flag_tree_bit_ccp: the nonzero bits of the range info (no IPA-CP
       ;; parameter bits at -O1)
       [(and (not (ssa-virtual? name)) (int-or-ptr? c (tree-type name))
             (let ([nz (get-nonzero-bits c name)]) (and (nonzero-bits-known? c name nz) nz)))
        => (lambda (nz) (lv 'constant (build-int-cst st (tree-type name) 0) (extend-mask c (tree-type name) nz)))]
       [else (varying)])]
    [(gassign? g)
     (define rhs1 (gassign-rhs1 g))
     (define cst (and (gassign-single-p st g) (decl-p st rhs1) (get-symbol-constant-value st rhs1)))
     (if cst (lv 'constant cst 0) (undefined))]
    [(or (and (gcall? g) (gcall-lhs g)) (gphi? g)) (undefined)]
    [else (varying)]))

;; get_value: #f for a name outside the table
(define (get-value c name)
  (define vals (C-vals c))
  (define i (ssa-ver name))
  (cond
    [(>= i (vector-length vals)) #f]
    [else
     (when (lat? (vector-ref vals i) 'uninitialized) (vector-set! vals i (get-default-value c name)))
     (vector-ref vals i)]))

;; get_constant_value
(define (get-constant-value c t)
  (cond
    [(not (ssa-name? t)) (and (is-gimple-min-invariant (C-st c) t) t)]
    [else
     (define v (get-value c t))
     (and v (lat? v 'constant) (or (not (icst? (lv-value v))) (zero? (lv-mask v))) (lv-value v))]))

(define (set-value-varying! c name) (vector-set! (C-vals c) (ssa-ver name) (varying)))

;; get_value_from_alignment: &DECL by TYPE_ALIGN of the object
(define (get-value-from-alignment c expr)
  (define st (C-st c))
  (define type (tree-type expr))
  (define prec (type-prec c type))
  (define obj (tree-operand expr 0))
  (define (cv t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst) (integer-cst-value t)))
  (define (pow2-factor n) (if (and n (positive? n)) (bitwise-and n (- n)) 1))
  ;; the base object's alignment: a STRING_CST has TYPE_ALIGN raised by
  ;; targetm.constant_alignment (aarch64_constant_alignment: at least
  ;; BITS_PER_WORD, 64, unless optimize_size); a declaration DECL_ALIGN
  ;; (pass_adjust_alignment's 'align flag, else TYPE_ALIGN)
  (define (base-align b)
    (cond
      ;; get_object_alignment_2: a FUNCTION_DECL is 2-byte aligned only
      ;; under ptrmemfunc_vbit_in_pfn (aarch64: in delta, so BITS_PER_UNIT);
      ;; a LABEL_DECL is BITS_PER_UNIT
      [(memq (tree-code b) '(function_decl label_decl)) 8]
      [(eq? (tree-code b) 'string_cst) (max (or (type-attr st (tree-type b) 'align #f) 8) 64)]
      [(and (decl-p st b) (tree-type b)) (or (decl-flag st b 'align #f) (type-attr st (tree-type b) 'align #f) 8)]
      [else 8]))
  ;; get_object_alignment_2 through get_inner_reference: constant field
  ;; and element offsets add to BITPOS, a variable index limits the
  ;; alignment to its element size's power-of-two factor; a MEM_REF base
  ;; other than &DECL (pointer alignment info) is not ported
  (define-values (align-bits bitpos)
    (let loop ([e obj] [bitpos 0] [factor #f])
      (define (finish align)
        (define a (if factor (min align (* 8 factor)) align))
        (values a (modulo bitpos a)))
      (case (and e (tree-code e))
        [(component_ref)
         (define f (tree-operand e 1))
         (define off (cv (tree-attr f 'offset #f))) (define boff (cv (tree-attr f 'bit-offset #f)))
         (if (and off boff)
             (loop (tree-operand e 0) (+ bitpos (* 8 off) boff) factor)
             (values 8 0))]
        [(array_ref)
         (define idx (cv (tree-operand e 1)))
         (define esz (cv (type-attr st (tree-type e) 'size-unit #f)))
         (define dom (type-attr st (tree-type (tree-operand e 0)) 'domain #f))
         (define low (or (and dom (cv (type-attr st dom 'min #f))) 0))
         (cond
           [(not esz) (values 8 0)]
           [idx (loop (tree-operand e 0) (+ bitpos (* 8 esz (- idx low))) factor)]
           [else (loop (tree-operand e 0) bitpos (let ([p (pow2-factor esz)]) (if factor (min factor p) p)))])]
        [(mem_ref)
         (define p (tree-operand e 0))
         (define off (cv (tree-operand e 1)))
         (if (and off (eq? (tree-code p) 'addr_expr))
             (loop (tree-operand p 0) (+ bitpos (* 8 off)) factor)
             (values 8 0))]
        [(string_cst) (finish (base-align e))]
        [else (if (and e (decl-p st e)) (finish (base-align e)) (values 8 0))])))
  (define mask (bit-and-not (if (or (pointer-type-p st type) (type-uns? c type)) (mask-low prec) -1)
                            (sub1 (quotient align-bits 8))))
  (if (= (sext mask prec) -1)
      (varying)
      (lv 'constant (build-int-cst st type (quotient bitpos 8)) mask)))

;; get_value_for_expr
(define (get-value-for-expr c expr for-bits?)
  (define st (C-st c))
  (define val
    (cond
      [(ssa-name? expr)
       (define v0 (or (get-value c expr) (varying)))
       (define v1
         (cond
           [(and for-bits? (lat? v0 'constant))
            (cond
              [(eq? (tree-code (lv-value v0)) 'addr_expr) (get-value-from-alignment c (lv-value v0))]
              [(not (icst? (lv-value v0))) (varying)]
              [else v0])]
           [else v0]))
       (if (and (not for-bits?) (lat? v1 'varying)) (lv 'constant expr -1) v1)]
      [(and (is-gimple-min-invariant st expr) (or (not for-bits?) (icst? expr))) (lv 'constant expr 0)]
      [(eq? (tree-code expr) 'addr_expr) (get-value-from-alignment c expr)]
      [else (varying)]))
  (define ty (tree-type expr))
  (if (and (lat? val 'varying) (integral-type-p st ty) (type-uns? c ty))
      (lv 'varying (lv-value val) (zext (lv-mask val) (type-prec c ty)))
      val))

;; operand_equal_p (A, B, 0) on lattice values: constants by value and
;; type precision / sign, declarations by uid, SSA names by version, other
;; trees by code and operands; locations and flags are not compared (two
;; &a from different statements are equal)
(define (lattice-value-equal? st a b)
  (define (same-type? x y)
    (and (eqv? (type-prec* st (tree-type x)) (type-prec* st (tree-type y)))
         (eq? (type-uns* st (tree-type x)) (type-uns* st (tree-type y)))))
  (cond
    [(eq? a b) #t]
    [(or (not (Tree? a)) (not (Tree? b))) (equal? a b)]
    [(not (eq? (tree-code a) (tree-code b))) #f]
    [else
     (case (tree-code a)
       [(integer_cst) (and (= (integer-cst-value a) (integer-cst-value b)) (same-type? a b))]
       ;; real_identical: the value from either representation ('hex / 'real)
       [(real_cst) (and (rv:real-cst-identical? a b) (same-type? a b))]
       [(string_cst) (equal? (string-cst-bytes a) (string-cst-bytes b))]
       [(ssa_name) (= (ssa-name-version a) (ssa-name-version b))]
       [(var_decl parm_decl result_decl function_decl label_decl const_decl field_decl) (eqv? (decl-uid a) (decl-uid b))]
       [else
        (and (= (tree-operand-length a) (tree-operand-length b))
             (for/and ([i (in-range (tree-operand-length a))])
               (lattice-value-equal? st (tree-operand a i) (tree-operand b i))))])]))
(define (type-prec* st ty) (and ty (type-attr st ty 'precision #f)))
(define (type-uns* st ty) (and ty (or (pointer-type-p st ty) (and (type-attr st ty 'unsigned #f) #t))))

;; ccp_lattice_meet: the meet of V1 and V2 (V1 is the accumulator)
(define (ccp-lattice-meet c v1 v2)
  (define (copy? v) (and (lat? v 'constant) (ssa-name? (lv-value v))))
  (cond
    [(and (lat? v1 'undefined) (not (copy? v2))) v2]
    [(and (lat? v2 'undefined) (not (copy? v1))) v1]
    [(or (lat? v1 'varying) (lat? v2 'varying)) (varying)]
    [(and (lat? v1 'constant) (lat? v2 'constant) (icst? (lv-value v1)) (icst? (lv-value v2)))
     (define mask (bitwise-ior (lv-mask v1) (lv-mask v2)
                               (bitwise-xor (integer-cst-value (lv-value v1)) (integer-cst-value (lv-value v2)))))
     (if (= (sext mask (type-prec c (tree-type (lv-value v1)))) -1)
         (varying)
         (lv 'constant (lv-value v1) mask))]
    [(and (lat? v1 'constant) (lat? v2 'constant) (lattice-value-equal? (C-st c) (lv-value v1) (lv-value v2))) v1]
    [(and (lat? v1 'constant) (lat? v2 'constant)
          (or (eq? (tree-code (lv-value v1)) 'addr_expr) (eq? (tree-code (lv-value v2)) 'addr_expr)))
     (define a (if (eq? (tree-code (lv-value v1)) 'addr_expr) (get-value-for-expr c (lv-value v1) #t) v1))
     (define b (if (eq? (tree-code (lv-value v2)) 'addr_expr) (get-value-for-expr c (lv-value v2) #t) v2))
     (ccp-lattice-meet c a b)]
    [else (varying)]))

;; set_lattice_value: #t when the value changed
(define (set-lattice-value! c name new0)
  (define vals (C-vals c))
  (define i (ssa-ver name))
  (define old (vector-ref vals i))
  ;; GCC >= 13 (r13-3875 "Restore CCP copy propagation"): no meet for a
  ;; constant -> copy transition
  (define new
    (if (and (not (lat? old 'uninitialized))
             (not (and (>= (gcc-major-version (C-st c)) 13)
                       (lat? old 'constant) (constant-class-p (C-st c) (lv-value old))
                       (lat? new0 'constant) (ssa-name? (lv-value new0)))))
        (ccp-lattice-meet c new0 old)
        new0))
  (define changed?
    (or (not (eq? (lv-lat old) (lv-lat new)))
        (and (lat? new 'constant)
             (or (not (eq? (tree-code (lv-value new)) (tree-code (lv-value old))))
                 (and (icst? (lv-value new))
                      (or (not (= (lv-mask new) (lv-mask old)))
                          (not (= (bit-and-not (integer-cst-value (lv-value old)) (lv-mask new))
                                  (bit-and-not (integer-cst-value (lv-value new)) (lv-mask new))))))
                 (and (not (icst? (lv-value new))) (not (lattice-value-equal? (C-st c) (lv-value new) (lv-value old))))))))
  (when changed? (vector-set! vals i new))
  changed?)


;; ------------------------------------------------------------
;; likely_value, surely_varying_stmt_p, ccp_initialize
;; ------------------------------------------------------------

;; the non-SSA operands likely_value scans (gimple_op from the first rhs)
(define (non-ssa-operands g)
  (define ops
    (cond
      [(gassign? g) (list (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g))]
      [(gcall? g) (pvector->list (gcall-args g))]
      [(gcond? g) (list (gcond-lhs g) (gcond-rhs g))]
      [(gswitch? g) (list (gswitch-index g))]
      [else '()]))
  (for/list ([o (in-list ops)] #:when (and o (not (ssa-name? o)))) o))

(define (likely-value c g)
  (define st (C-st c))
  (cond
    [(stmt-has-volatile-ops? g) 'varying]
    [else
     (define has-constant #f) (define has-undefined #f) (define all-undefined #t) (define has-nsa #f)
     (for ([u (in-list (stmt-real-uses g))])
       (define v (get-value c u))
       (if (and v (lat? v 'undefined)) (set! has-undefined #t) (set! all-undefined #f))
       (when (and v (lat? v 'constant)) (set! has-constant #t))
       (when (or (ssa-default-def? u) (not (sim-again-def? c u))) (set! has-nsa #t)))
     (for ([op (in-list (non-ssa-operands g))])
       (cond
         [(is-gimple-min-invariant st op) (set! has-constant #t)]
         [(eq? (tree-code op) 'constructor)
          (when (for/or ([e (in-pvector (constructor-elts op))])
                  (define v (cond [(pair? e) (cdr e)] [(Tree? e) (tree-attr e 'value #f)] [else #f]))
                  (and (Tree? v) (constant-class-p st v)))
            (set! has-constant #t))]))
     (when has-constant (set! all-undefined #f))
     (cond
       [(and has-undefined all-undefined) 'undefined]
       [(and (gassign? g) has-undefined
             (memq (gassign-code g) '(plus_expr minus_expr pointer_plus_expr bit_xor_expr addr_expr)))
        'undefined]
       [has-undefined 'constant]
       [(or has-constant has-nsa (stmt-vuse g)) 'constant]
       [else 'varying])]))

(define (surely-varying-stmt-p c g)
  (cond
    [(stmt-has-volatile-ops? g) #t]
    [(gcall? g)
     (define d (call-fndecl g))
     (or (not (gcall-lhs g)) (and d (not (call-fndecl-builtin? d))))]
    [(stmt-vdef g) #t]
    [else (not (or (gassign? g) (gcond? g) (gswitch? g)))]))

(define (ccp-initialize! c e)
  (define cfg (C-cfg c))
  (for* ([b (in-pvector (cfg-bbs cfg))] [uid (in-list (cdr (eng-uids-of-block e b)))])
    (define g (eng-stmt e uid))
    (define is-varying (if (stmt-ends-bb? g) #f (surely-varying-stmt-p c g)))
    (when is-varying (for ([d (in-list (stmt-all-defs g))]) (set-value-varying! c d)))
    (eng-set-simulate-again! e uid (not is-varying)))
  (for* ([b (in-pvector (cfg-bbs cfg))] [uid (in-list (car (eng-uids-of-block e b)))])
    (eng-set-simulate-again! e uid (not (ssa-virtual? (gphi-result (eng-stmt e uid)))))))

;; ------------------------------------------------------------
;; ccp_fold
;; ------------------------------------------------------------

;; has_single_use during propagation: the uses of each SSA name in the
;; unchanged IL (statements and PHI arguments, each operand once), per CFG
(define use-count-cache (make-weak-hasheq))
(define (use-counts-of cfg)
  (define h
    (hash-ref! use-count-cache cfg
               (lambda ()
                 (define h (make-hasheqv))
                 (for ([bb (in-pvector (cfg-bbs cfg))])
                   (define blk (cfg-block cfg bb))
                   (for ([g (in-sequences (in-pvector (GBlock-phis blk)) (in-pvector (GBlock-stmts blk)))])
                     (for ([u (in-list (stmt-use-names g))])
                       (hash-update! h (ssa-name-version u) add1 0))))
                 h)))
  (lambda (t) (hash-ref h (ssa-name-version t) 0)))

(define (valueize-op c t) (or (and (ssa-name? t) (get-constant-value c t)) t))

(define (fold-stmt-to-constant-1 c g)
  (define st (C-st c))
  (define (valueize t) (valueize-op c t))
  ;; valueize_op_1: a definition is looked through only when its statement
  ;; will not be simulated again
  ;; GCC 12's ccp_fold folds a GIMPLE_COND with fold_binary_loc on the
  ;; valueized operands (GENERIC: no SSA definition is looked through);
  ;; GCC >= 13 through gimple_fold_stmt_to_constant_1
  (define generic-cond? (and (gcond? g) (< (gcc-major-version st) 13)))
  (define (def-of t)
    (and (not generic-cond?) (not (sim-again-def? c t)) (not (get-constant-value c t)) (eng-def-stmt (C-eng c) t)))
  ;; valueize_op_1: no value for a name whose definition is simulated again
  (define (valueize-1 t)
    (if (and (ssa-name? t) (not (ssa-default-def? t)) (sim-again-def? c t)) t (valueize t)))
  (or (let ([r (parameterize ([follow-ssa-edges? (not generic-cond?)] [use-count-oracle (use-counts-of (C-cfg c))]
                              [def-operand-valueize valueize-1]
                              [ssa-def-stmt-oracle (lambda (t) (eng-def-stmt (C-eng c) t))])
                 (gimple-fold-stmt-to-constant st def-of g valueize))])
        (and r (or (ssa-name? r) (is-gimple-min-invariant st r)) r))
      ;; GCC 12 fold_binary: X < 0 / X >= 0 for a non-negative X (the
      ;; operand's definitions are looked through, tree_expr_nonnegative_p)
      (and generic-cond?
           (let ([v (nonneg-compare-fold st (gcond-code g) (valueize (gcond-lhs g)) (valueize (gcond-rhs g))
                                         (lambda (n) (and (not (ssa-default-def? n)) (eng-def-stmt (C-eng c) n))))])
             (and v (build-int-cst st (boolean-type st) v))))
      (gimple-simplify-const st g valueize)
      (cond
        [(gassign? g)
         (case (gimple-rhs-class st (gassign-code g))
           [(single)
            (define rhs (gassign-rhs1 g))
            (cond
              [(ssa-name? rhs) (valueize rhs)]
              [(eq? (tree-code rhs) 'constructor) #f]
              [(eq? (tree-code-class st (tree-code rhs)) 'tcc_reference) (fold-const-aggregate-ref/valueized st rhs valueize)]
              [(decl-p st rhs) (get-symbol-constant-value st rhs)]
              [else rhs])]
           [(binary)
            (define code (gassign-code g))
            (cond
              [(memq code '(eq_expr ne_expr))
               (define lhs (gassign-lhs g)) (define op0 (gassign-rhs1 g))
               (and (useless-type-conversion-p st (tree-type lhs) (tree-type op0))
                    (let* ([op1 (valueize (gassign-rhs2 g))]
                           [op0* (valueize op0)])
                      (define-values (a b) (if (icst? op0*) (values op1 op0*) (values op0* op1)))
                      (and (icst? b)
                           (or (and (eq? code 'ne_expr) (integer-zerop b)) (and (eq? code 'eq_expr) (integer-onep b)))
                           a)))]
              [else #f])]
           [(ternary)
            (define op0 (valueize (gassign-rhs1 g)))
            (and (eq? (gassign-code g) 'cond_expr) (icst? op0)
                 (valueize (if (integer-zerop op0) (gassign-rhs3 g) (gassign-rhs2 g))))]
           [else #f])]
        [else #f])))

(define (ccp-fold c g)
  (if (gswitch? g) (valueize-op c (gswitch-index g)) (fold-stmt-to-constant-1 c g)))


(define (value-to-wide-int v) (if (icst? (lv-value v)) (integer-cst-value (lv-value v)) 0))

(define (bit-value-unop c code type rhs)
  (define rval (get-value-for-expr c rhs #t))
  (cond
    [(lat? rval 'undefined) rval]
    [else
     (define rtype (tree-type rhs))
     (define prec (type-prec c type))
     (define-values (value mask)
       (bv-unop code (type-uns? c type) prec (value-to-wide-int rval) (lv-mask rval) (type-uns? c rtype) (type-prec c rtype)))
     (if (not (= (sext mask prec) -1))
         (lv 'constant (build-int-cst (C-st c) type value) mask)
         (varying))]))

(define (bit-value-binop c code type rhs1 rhs2)
  (define r1 (get-value-for-expr c rhs1 #t))
  (define r2 (get-value-for-expr c rhs2 #t))
  (cond
    [(or (lat? r1 'undefined) (lat? r2 'undefined)) (varying)]
    [else
     (define t1 (tree-type rhs1)) (define t2 (tree-type rhs2))
     (define prec (type-prec c type))
     (define-values (value0 mask0)
       (bv-binop code (type-uns? c type) prec
                 (value-to-wide-int r1) (lv-mask r1) (type-uns? c t1) (type-prec c t1)
                 (value-to-wide-int r2) (lv-mask r2) (type-uns? c t2) (type-prec c t2)
                 #:major (gcc-major-version (C-st c))))
     ;; x * x is never 2 mod 4
     (define-values (value mask)
       (if (and (eq? code 'mult_expr) (equal? rhs1 rhs2) (> prec 1))
           (values (if (not (= (sext mask0 prec) -1)) (bit-and-not value0 2) 0) (bit-and-not mask0 2))
           (values value0 mask0)))
     (if (not (= (sext mask prec) -1))
         (lv 'constant (build-int-cst (C-st c) type value) mask)
         (varying))]))

;; ------------------------------------------------------------
;; evaluate_stmt
;; ------------------------------------------------------------

(define (evaluate-stmt c g)
  (define st (C-st c))
  (define likely (likely-value c g))
  (define simplified #f)
  (define is-constant #f)
  (define val (varying))
  (define result #f)
  (case likely
    [(constant)
     (set! simplified (ccp-fold c g))
     (when (and simplified (ssa-name? simplified))
       (cond
         [(or (ssa-default-def? simplified) (not (sim-again-def? c simplified)))
          (define v (get-value c simplified))
          (when (and v (not (lat? v 'varying))) (set! result v))]
         [else (set! simplified #f)]))
     (unless result
       (set! is-constant (and simplified (is-gimple-min-invariant st simplified) #t))
       (when is-constant (set! result (lv 'constant simplified 0))))]
    [(varying)
     (cond
       [(gassign? g) (when (gassign-single-p st g) (set! simplified (gassign-rhs1 g)))]
       [(gswitch? g) (set! simplified (gswitch-index g))])
     (set! is-constant (and simplified (is-gimple-min-invariant st simplified) #t))
     (when is-constant (set! val (lv 'constant simplified 0)))]
    [else (set! result (undefined))])
  (cond
    [result result]
    [else
     ;; bitwise tracking (flag_tree_bit_ccp)
     (when (and (not is-constant)
                (or (eq? likely 'constant) (gcall? g)
                    (and (gassign-single-p st g) (eq? (gassign-code g) 'addr_expr))))
       (set! val (varying))
       (cond
         [(gassign? g)
          (define lhs-ty (tree-type (gassign-lhs g)))
          (define rhs1 (gassign-rhs1 g))
          (when (and (int-or-ptr? c lhs-ty) (int-or-ptr? c (tree-type rhs1)))
            (case (gimple-rhs-class st (gassign-code g))
              [(single) (set! val (get-value-for-expr c rhs1 #t))]
              [(unary) (set! val (bit-value-unop c (gassign-code g) lhs-ty rhs1))]
              [(binary) (set! val (bit-value-binop c (gassign-code g) lhs-ty rhs1 (gassign-rhs2 g)))]
              [else (void)]))]
         [(gcond? g)
          (define ty (tree-type (gcond-lhs g)))
          (when (int-or-ptr? c ty)
            (set! val (bit-value-binop c (gcond-code g) ty (gcond-lhs g) (gcond-rhs g))))]
         [(and (gcall? g) (gcall-lhs g)) (set! val (bit-value-call c g val))]
         [else (void)])
       (set! is-constant (lat? val 'constant)))
     ;; flag_tree_bit_ccp: the nonzero bits of the lhs's range info
     (define lhs (cond [(gassign? g) (gassign-lhs g)] [(gcall? g) (gcall-lhs g)] [else #f]))
     (when (and lhs (ssa-name? lhs) (or (not is-constant) (icst? (lv-value val))))
       (define ty (tree-type lhs))
       (define nz (get-nonzero-bits c lhs))
       (when (nonzero-bits-known? c lhs nz)
         (cond
           [(not is-constant)
            (set! val (lv 'constant (build-int-cst st ty 0) (extend-mask c ty nz)))
            (set! is-constant #t)]
           [else
            (define prec (type-prec c ty))
            (define v (bitwise-and (integer-cst-value (lv-value val)) (sub1 (arithmetic-shift 1 prec))))
            (define value (if (zero? (bitwise-and v (bitwise-not nz))) (lv-value val) (build-int-cst st ty (bitwise-and nz v))))
            (set! val (lv 'constant value (if (zero? nz) 0 (bitwise-and (lv-mask val) (extend-mask c ty nz)))))])))
     (cond
       [is-constant val]
       [(and simplified (ssa-name? simplified)) (lv 'constant simplified -1)]
       [else (varying)])]))

;; evaluate_stmt's calls (12.5 and 15.2 the same; 15.2 adds
;; BUILT_IN_GOMP_REALLOC): the allocation functions return
;; MALLOC_ABI_ALIGNMENT (16 bytes on aarch64) aligned pointers, alloca
;; BIGGEST_ALIGNMENT (16 bytes) or its align argument, aligned_alloc its
;; constant power-of-two alignment; then a call that returns one of its
;; arguments (gimple_call_return_flags: ERF_RETURNS_ARG from the fnspec,
;; not for ECF_MALLOC) has that argument's value.  Not ported:
;; __builtin_assume_aligned, the assume_aligned / alloc_align type
;; attributes, bswap.
(define (bit-value-call c g val0)
  (define st (C-st c))
  (define lhs-ty (tree-type (gcall-lhs g)))
  (define code (builtin-code (call-fndecl g)))
  (define (aligned bytes) (lv 'constant (build-int-cst st lhs-ty 0) (- bytes)))
  (define args (gcall-args g))
  (define val
    (cond
      [(not code) val0]
      [(or (member code '("BUILT_IN_MALLOC" "BUILT_IN_REALLOC" "BUILT_IN_CALLOC" "BUILT_IN_STRDUP" "BUILT_IN_STRNDUP"))
           (and (>= (gcc-major-version st) 15) (equal? code "BUILT_IN_GOMP_REALLOC")))
       (aligned 16)]
      [(equal? code "BUILT_IN_ALLOCA") (aligned 16)]
      [(member code '("BUILT_IN_ALLOCA_WITH_ALIGN" "BUILT_IN_ALLOCA_WITH_ALIGN_AND_MAX"))
       (define a (and (> (pvector-length args) 1) (pvector-ref args 1)))
       (if (icst? a) (aligned (quotient (integer-cst-value a) 8)) val0)]
      [(member code '("BUILT_IN_ALIGNED_ALLOC" "BUILT_IN_GOMP_ALLOC"))
       (define a (and (> (pvector-length args) 0) (get-constant-value c (pvector-ref args 0))))
       (define n (and a (icst? a) (integer-cst-value a)))
       (if (and n (> n 1) (zero? (bitwise-and n (sub1 n))))
           (lv 'constant (build-int-cst st (ptr-type st) 0) (- n))
           val0)]
      [else val0]))
  (define fs (call-fnspec st g))
  (define ret-arg
    (and (zero? (bitwise-and (call-ecf st g) 16))          ; ECF_MALLOC
         (> (string-length fs) 0) (char<=? #\1 (string-ref fs 0) #\4)
         (- (char->integer (string-ref fs 0)) (char->integer #\1))))
  (if (and ret-arg (< ret-arg (pvector-length args)))
      (get-value-for-expr c (pvector-ref args ret-arg) #t)
      val))

;; ------------------------------------------------------------
;; visitors
;; ------------------------------------------------------------

(define (visit-assignment c g)
  (define lhs (stmt-get-lhs g))
  (cond
    [(ssa-name? lhs)
     (define val (evaluate-stmt c g))
     (cond
       [(set-lattice-value! c lhs val) (values (if (lat? val 'varying) 'varying 'interesting) #f lhs)]
       [else (values 'not-interesting #f #f)])]
    [else (values 'not-interesting #f #f)]))

(define (visit-cond-stmt c bb g)
  (define val (evaluate-stmt c g))
  (cond
    [(or (not (lat? val 'constant)) (not (zero? (lv-mask val)))) (values 'varying #f #f)]
    [else
     (define e (find-taken-edge (C-st c) (C-cfg c) bb (lv-value val)))
     (if e (values 'interesting (GEdge-dest e) #f) (values 'varying #f #f))]))

(define (visit-stmt c bb g)
  (cond
    [(gassign? g) (visit-assignment c g)]
    [(and (gcall? g) (gcall-lhs g)) (visit-assignment c g)]
    [(or (gcond? g) (gswitch? g)) (visit-cond-stmt c bb g)]
    [else
     (for ([d (in-list (stmt-all-defs g))]) (set-value-varying! c d))
     (values 'varying #f #f)]))

(define (visit-phi c bb ph)
  (define e (C-eng c))
  (define dom (C-dom c))
  (define-values (new-val non-exec)
    (let loop ([args (pvector->list (gphi-args ph))] [new-val (undefined)] [non-exec #f] [first #t])
      (cond
        [(or (null? args) (lat? new-val 'varying)) (values new-val non-exec)]
        [(eng-edge-executable? e (car (car args)) bb)
         (define arg-val (get-value-for-expr c (cdr (car args)) #f))
         (loop (cdr args) (if first arg-val (ccp-lattice-meet c new-val arg-val)) non-exec #f)]
        [else (loop (cdr args) new-val #t first)])))
  (define new-val*
    (if (and non-exec (lat? new-val 'constant) (ssa-name? (lv-value new-val))
             (not (ssa-default-def? (lv-value new-val)))
             (let ([du (eng-def-uid e (lv-value new-val))])
               (and du (not (dom-dominates? dom (dom-index dom (eng-uid-bb e du)) (dom-index dom bb))))))
        (varying)
        new-val))
  (cond
    [(set-lattice-value! c (gphi-result ph) new-val*) (values (if (lat? new-val* 'varying) 'varying 'interesting) (gphi-result ph))]
    [else (values 'not-interesting #f)]))

;; ------------------------------------------------------------
;; ccp_finalize: substitute_and_fold + simple_dce_from_worklist
;; ------------------------------------------------------------

;; may_propagate_copy (no abnormal edges here)
(define (may-propagate-copy c dest orig)
  (and (useless-type-conversion-p (C-st c) (tree-type dest) (tree-type orig))
       (not (and (ssa-name? dest) (ssa-virtual? dest)))))

(define (gimple-cond-make c g true?)
  (define st (C-st c))
  (gcond (gcond-loc g) (gcond-flags g) 'ne_expr
         (build-int-cst st (boolean-type st) (if true? 1 0)) (build-int-cst st (boolean-type st) 0)
         (gcond-true-label g) (gcond-false-label g)))

;; commutative_tree_code / swap_tree_comparison
(define commutative-codes
  '(plus_expr mult_expr mult_highpart_expr min_expr max_expr bit_ior_expr bit_xor_expr bit_and_expr
    ne_expr eq_expr unordered_expr ordered_expr uneq_expr ltgt_expr truth_and_expr truth_xor_expr truth_or_expr
    widen_mult_expr))
(define (swap-tree-comparison code)
  (case code
    [(lt_expr) 'gt_expr] [(gt_expr) 'lt_expr] [(le_expr) 'ge_expr] [(ge_expr) 'le_expr]
    [(unlt_expr) 'ungt_expr] [(ungt_expr) 'unlt_expr] [(unle_expr) 'unge_expr] [(unge_expr) 'unle_expr]
    [else code]))

;; fold_stmt (&i, follow_single_use_edges) on statement ID of the working
;; copy M (gimple-fold.cc fold_stmt_1, not in place): constant folding,
;; then gimple_simplify of an assignment's right-hand side -- definitions
;; looked through only for single-use names (the live use lists of M), a
;; nested result built as a statement before ID -- and the operand-order
;; canonicalization of gimple_resimplify2; then the main computation of
;; an assignment (fold-assign-main: the boolean X ==/!= 0/1 forms,
;; fold_gimple_assign).  -> changed?
(define (fold-stmt-generic c m id)
  ;; step 1: the [TARGET_]MEM_REF addresses after propagation
  (define-values (g0 ch0) (canonicalize-stmt-refs (C-st c) (mfn-stmt m id)))
  (when ch0 (mfn-replace! m id g0))
  (define changed (or (fold-stmt-simplify c m id) ch0))
  (define g (mfn-stmt m id))
  (define g* (and (gassign? g) (fold-assign-main (C-st c) g)))
  (when g* (mfn-replace! m id g*))
  (or changed (and g* #t)))

(define (fold-stmt-simplify c m id)
  (define st (C-st c))
  (define g (mfn-stmt m id))
  (define r (gimple-simplify-const st g values))
  (define (swap? code a b)
    (and (or (comparison-class-p st (make-tree code)) (memq code commutative-codes))
         (tree-swap-operands-p st a b)))
  (define (replace! g*) (mfn-replace! m id g*) #t)
  (cond
    [r
     (cond
       [(gcond? g) (replace! (gimple-cond-make c g (not (integer-zerop r))))]
       [(gassign? g) (replace! (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) (tree-code r) r #f #f))]
       [else #f])]
    ;; gimple_fold_call: .ADD / SUB / MUL_OVERFLOW with a known result
    [(and (gcall? g)
          (let-values ([(a st1) (fold-arith-overflow-call (let ([bx (simplify-state-box)]) (if bx (unbox bx) st)) g)])
            (and a (begin (when (simplify-state-box) (set-box! (simplify-state-box) st1)) a))))
     => replace!]
    ;; gimple_simplify of a built-in call (fold_stmt with
    ;; follow_single_use_edges)
    [(and (gcall? g) (parameterize ([follow-ssa-edges? 'single-use]) (simplify-builtin-call-at st m id values g))) => replace!]
    ;; gimple_fold_call -> gimple_fold_builtin (the object size and
    ;; snprintf_chk cases)
    [(fold-object-size-call st g) => replace!]
    ;; gimple_fold_builtin_memory_chk (a replacement of one statement)
    [(and (gcall? g) (simplify-state-box)
          (let-values ([(r1 st1) (fold-memory-chk (unbox (simplify-state-box)) g #:late? #t)])
            (and r1 (= (length r1) 1) (begin (set-box! (simplify-state-box) st1) (car r1)))))
     => replace!]
    [(and (gcall? g) (simplify-state-box)
          (let-values ([(r1 st1) (fold-snprintf-chk (unbox (simplify-state-box)) g)])
            (and r1 (begin (when (simplify-state-box) (set-box! (simplify-state-box) st1)) r1))))
     => replace!]
    [(and (gassign? g) (not (eq? (gimple-rhs-class st (gassign-code g)) 'single))
          (let ([lhs (gassign-lhs g)])
            (parameterize ([follow-ssa-edges? 'single-use])
              (define r (simplify-assign-rhs-at st m id values (tree-type lhs) (gassign-code g)
                                                (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g)))
              (and r (useless-type-conversion-p st (tree-type lhs)
                                                (if (eq? (gimple-rhs-class st (car r)) 'single) (tree-type (cadr r)) (tree-type lhs)))
                   r))))
     => (lambda (r) (replace! (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) (car r) (cadr r) (caddr r) (cadddr r))))]
    [(and (gcond? g)
          (parameterize ([follow-ssa-edges? 'single-use])
            (simplify-cond-at st m id values (gcond-code g) (gcond-lhs g) (gcond-rhs g))))
     => (lambda (r)
          (define g1 (mfn-stmt m id))
          (replace! (if (eq? (car r) 'const)
                        (gimple-cond-make c g1 (cadr r))
                        (gcond (gcond-loc g1) (gcond-flags g1) (cadr r) (caddr r) (cadddr r) (gcond-true-label g1) (gcond-false-label g1)))))]
    [(and (gcond? g) (swap? (gcond-code g) (gcond-lhs g) (gcond-rhs g)))
     (replace! (gcond (gcond-loc g) (gcond-flags g) (swap-tree-comparison (gcond-code g)) (gcond-rhs g) (gcond-lhs g)
                      (gcond-true-label g) (gcond-false-label g)))]
    [(and (gassign? g) (eq? (gimple-rhs-class st (gassign-code g)) 'binary)
          (swap? (gassign-code g) (gassign-rhs1 g) (gassign-rhs2 g)))
     (replace! (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) (swap-tree-comparison (gassign-code g))
                        (gassign-rhs2 g) (gassign-rhs1 g) #f))]
    [else #f]))

;; ccp_folder::fold_stmt: (values g changed?)
(define (ccp-folder-fold-stmt c g)
  ;; during substitute_and_fold the current state is the box's (folding
  ;; can add types and declarations)
  (define st (if (simplify-state-box) (unbox (simplify-state-box)) (C-st c)))
  (cond
    [(gcond? g)
     (define val (evaluate-stmt c g))
     (cond
       [(and (lat? val 'constant) (zero? (lv-mask val)))
        (set-C-messages! c (cons (format "Folding predicate ~a to ~a" (print-cond-rhs st g) (print-expr st (lv-value val)))
                                 (C-messages c)))
        (values (gimple-cond-make c g (not (integer-zerop (lv-value val)))) #t)]
       [else (values g #f)])]
    [(gcall? g)
     (define lhs (gcall-lhs g))
     (define val (and (ssa-name? lhs) (get-constant-value c lhs)))
     (define ecf (call-ecf (C-st c) g))
     (cond
       [(and val (not (zero? (bitwise-and ecf (bitwise-ior ECF-CONST ECF-PURE)))) (zero? (bitwise-and ecf ECF-LOOPING)))
        ;; gimplify_and_update_call_from_tree with a gimple value: lhs = val
        (define rhs (if (useless-type-conversion-p st (tree-type lhs) (tree-type val)) val (fold-convert st (tree-type lhs) val)))
        (values (gassign (gcall-loc g) (gcall-flags g) lhs (tree-code rhs) rhs #f #f) #t)]
       [(gcall-internal? g) (values g #f)]
       [else
        ;; constant arguments whose declared parameter type matches
        ;; TYPE_ARG_TYPES: a TREE_LIST chain of type uids
        (define argt-list
          (let loop ([p (let ([ft (gcall-fntype g)]) (and ft (type-attr st ft 'arg-types #f)))] [acc '()])
            (if (and p (Tree? p)) (loop (tree-chain p) (cons (tree-value p) acc)) (reverse acc))))
        (define changed #f)
        (define args*
          (for/pvector ([a (in-pvector (gcall-args g))] [k (in-naturals)])
            (define argt-uid (and (< k (length argt-list)) (list-ref argt-list k)))
            (define v (and (ssa-name? a) (get-constant-value c a)))
            (cond
              [(and v (exact-integer? argt-uid)
                    (useless-type-conversion-p st (type-main-variant st argt-uid) (type-main-variant st (tree-type v))))
               (set! changed #t) v]
              [else a])))
        (values (if changed (gcall (gcall-loc g) (gcall-flags g) lhs (gcall-fn g) args* (gcall-fntype g) (gcall-internal? g) ecf) g)
                changed)])]
    [(gassign? g)
     (define lhs (gassign-lhs g))
     (define val (and (gassign-single-p st g) (ssa-name? lhs) (get-constant-value c lhs)))
     (cond
       [val
        (define rhs (if (useless-type-conversion-p st (tree-type lhs) (tree-type val)) val (build1 st 'view_convert_expr (tree-type lhs) val)))
        (values (gassign (gassign-loc g) (gassign-flags g) lhs (tree-code rhs) rhs #f #f) #t)]
       [else (values g #f)])]
    [else (values g #f)]))

;; replace_uses_in: (values g replaced?)
(define (replace-uses-in c g)
  (define replaced #f)
  (define g*
    (stmt-map-uses (C-st c) g
                   (lambda (u)
                     (define val (get-constant-value c u))
                     (cond
                       [(and val (not (equal? val u)) (may-propagate-copy c u val)) (set! replaced #t) val]
                       [else u]))))
  (values g* replaced))

;; substitute_and_fold_dom_walker::before_dom_children on block BB of the
;; working copy M (its use lists are live: substituted and folded
;; statements count as they are now, the ones queued for removal still
;; count, the blocks not yet visited as they were): (values changed? dce)
(define (fold-block c m bb dce0)
  (define st (C-st c))
  (define e (C-eng c))
  (define cfg (C-cfg c))
  (define changed #f)
  (define dce dce0)
  ;; PHIs
  (for ([pid (in-list (mfn-phis m bb))])
    (define ph (mfn-stmt m pid))
    (define res (gphi-result ph))
    (unless (ssa-virtual? res)
      (define sprime (get-constant-value c res))
      (cond
        [(and sprime (not (equal? sprime res)) (may-propagate-copy c res sprime))
         (set! dce (intbits-set dce (ssa-ver res)))]
        [else
         (define args* (for/pvector ([arg (in-pvector (gphi-args ph))])
                         (define a (cdr arg))
                         (define val (and (ssa-name? a) (get-constant-value c a)))
                         (cond
                           [(and val (not (equal? val a)) (may-propagate-copy c a val)) (set! changed #t) (cons (car arg) val)]
                           [else arg])))
         (unless (equal? args* (gphi-args ph)) (mfn-replace! m pid (phi-set-args ph args*)))])))
  ;; statements (a statement built by folding goes before the folded one)
  (define succs (cfg-succs cfg bb))
  (let loop ([id (mfn-first m bb)])
    (when id
      (define next (mfn-next m id))
      (define g (mfn-stmt m id))
      (define lhs (stmt-ssa-lhs g))
      (define sprime (and lhs (get-constant-value c lhs)))
      (cond
        [(and sprime (not (equal? sprime lhs)) (may-propagate-copy c lhs sprime) (not (stmt-has-side-effects? (C-st c) g)))
         (set! dce (intbits-set dce (ssa-ver lhs)))]
        [else
         (define-values (g1 replaced?) (replace-uses-in c g))
         (when replaced? (mfn-replace! m id g1))
         (define folded1? (and replaced? (fold-stmt-generic c m id)))
         (define-values (g3 folded2?) (ccp-folder-fold-stmt c (mfn-stmt m id)))
         (when folded2? (mfn-replace! m id g3))
         (define fixed?
           (cond
             [(and (gcond? g3) (= 2 (pvector-length succs)))
              (define e0 (pvector-ref succs 0)) (define e1 (pvector-ref succs 1))
              (define x0 (eng-edge-executable? e bb (GEdge-dest e0)))
              (define x1 (eng-edge-executable? e bb (GEdge-dest e1)))
              (cond
                [(not (eq? x0 x1))
                 (mfn-replace! m id (gimple-cond-make c g3 (eq? (not (zero? (bitwise-and (GEdge-flags e0) EDGE-TRUE-VALUE))) x0)))
                 #t]
                [else #f])]
             [else #f]))
         (when (or replaced? folded1? folded2? fixed?) (set! changed #t))])
      (loop next)))
  ;; propagate_into_phi_args
  (for ([ed (in-pvector succs)])
    (define d (GEdge-dest ed))
    (for ([pid (in-list (mfn-phis m d))])
      (define ph (mfn-stmt m pid))
      (define args* (for/pvector ([arg (in-pvector (gphi-args ph))])
                      (define a (cdr arg))
                      (cond
                        [(and (= (car arg) bb) (ssa-name? a) (not (ssa-virtual? a)))
                         (define val (get-constant-value c a))
                         (cond
                           [(and val (is-gimple-min-invariant st val) (may-propagate-copy c a val))
                            (set! changed #t) (cons (car arg) val)]
                           [else arg])]
                        [else arg])))
      (unless (equal? args* (gphi-args ph)) (mfn-replace! m pid (phi-set-args ph args*)))))
  (values changed dce))

;; simple_dce_from_worklist over the folded CFG
(define (simple-dce c cfg worklist0)
  ;; per-block mutable copies; removed entries become #f
  (define phis (make-hasheqv)) (define stmts (make-hasheqv))
  (for ([i (in-pvector (cfg-bbs cfg))])
    (define b (cfg-block cfg i))
    (hash-set! phis i (list->vector (pvector->list (GBlock-phis b))))
    (hash-set! stmts i (list->vector (pvector->list (GBlock-stmts b)))))
  ;; defs: version -> (vector bb phi? index); use counts; PHI self-use counts
  (define defs (make-hasheqv)) (define uses (make-hasheqv)) (define self (make-hasheqv))
  (define (bump! h k) (hash-update! h k add1 0))
  (for ([i (in-pvector (cfg-bbs cfg))])
    (for ([ph (in-vector (hash-ref phis i))] [k (in-naturals)])
      (define res (gphi-result ph))
      (hash-set! defs (ssa-ver res) (vector i #t k))
      (for ([a (in-list (phi-ssa-args ph))])
        (bump! uses (ssa-ver (cdr a)))
        (when (ssa-name=? (cdr a) res) (bump! self (ssa-ver res)))))
    (for ([g (in-vector (hash-ref stmts i))] [k (in-naturals)])
      (for ([d (in-list (stmt-all-defs g))]) (hash-set! defs (ssa-ver d) (vector i #f k)))
      (for ([u (in-list (stmt-real-uses g))]) (bump! uses (ssa-ver u)))))
  (define released (make-hasheqv))
  (let loop ([wl worklist0])
    (unless (intbits-empty? wl)
      (define i (intbits-first wl))
      (define wl1 (intbits-clear wl i))
      (define d (and (not (hash-ref released i #f)) (hash-ref defs i #f)))
      (cond
        [(not d) (loop wl1)]
        [else
         (define bb (vector-ref d 0)) (define phi? (vector-ref d 1)) (define k (vector-ref d 2))
         (define t (vector-ref (hash-ref (if phi? phis stmts) bb) k))
         (define n-uses (hash-ref uses i 0))
         (cond
           [(and (> n-uses 0) (or (not phi?) (not (= n-uses (hash-ref self i 0))))) (loop wl1)]
           ;; gimple_has_side_effects: kept as it is (12.5 .. 15.2 alike:
           ;; the call keeps its unused LHS until DCE)
           [(and (not phi?) (stmt-has-side-effects? (C-st c) t)) (loop wl1)]
           [else
            (define used (if phi? (map cdr (phi-ssa-args t)) (stmt-real-uses t)))
            (define wl2
              (for/fold ([wl wl1]) ([u (in-list used)])
                (hash-update! uses (ssa-ver u) sub1 0)
                (if (ssa-default-def? u) wl (intbits-set wl (ssa-ver u)))))
            (vector-set! (hash-ref (if phi? phis stmts) bb) k #f)
            (hash-set! released i #t)
            ;; remove_phi_node / release_defs (the VDEF, then the LHS), in
            ;; worklist order: the lowest version first, then what it frees
            (for ([d (in-list (if phi? (list (gphi-result t)) (stmt-defs-for-release t)))]) (log-ssa-release! (ssa-ver d)))
            (loop wl2)])])))
  (for/fold ([cfg cfg]) ([i (in-pvector (cfg-bbs cfg))])
    (define b (cfg-block cfg i))
    (set-block cfg (block-set-stmts (block-set-phis b (for/pvector ([ph (in-vector (hash-ref phis i))] #:when ph) ph))
                                    (for/pvector ([g (in-vector (hash-ref stmts i))] #:when g) g)))))

;; GCC <= 13: the queued statements are removed as they are (stmts_to_remove),
;; no use counts, no transitive removal.  They were pushed in the
;; dominator walk (sons in RPO, PHIs before statements) and are popped:
;; the names are released in the reverse of that order.
(define (remove-queued c cfg queued)
  (define dom (compute-dom (pvector-cons-left (pvector-cons-left (cfg-bbs cfg) EXIT) ENTRY) ENTRY
                           (lambda (i) (for/pvector ([e (in-pvector (cfg-succs cfg i))]) (GEdge-dest e)))))
  (define pushed
    (let walk ([idx 0] [acc '()])
      (define bb (dom-node dom idx))
      (define acc1
        (cond
          [(or (= bb ENTRY) (= bb EXIT)) acc]
          [else
           (define b (cfg-block cfg bb))
           (define acc-phis (for/fold ([acc acc]) ([ph (in-pvector (GBlock-phis b))] #:when (intbits-ref queued (ssa-ver (gphi-result ph))))
                              (cons (list (gphi-result ph)) acc)))
           (for/fold ([acc acc-phis]) ([g (in-pvector (GBlock-stmts b))]
                                       #:when (let ([l (stmt-ssa-lhs g)]) (and l (intbits-ref queued (ssa-ver l)))))
             (cons (stmt-defs-for-release g) acc))]))
      (for/fold ([acc acc1]) ([k (in-pvector (dom-children dom idx))]) (walk k acc))))
  ;; PUSHED is newest first: the pop order
  (for* ([defs (in-list pushed)] [d (in-list defs)]) (log-ssa-release! (ssa-ver d)))
  (for/fold ([cfg cfg]) ([i (in-pvector (cfg-bbs cfg))])
    (define b (cfg-block cfg i))
    (define (keep-phi? ph) (not (intbits-ref queued (ssa-ver (gphi-result ph)))))
    (define (keep-stmt? g) (let ([l (stmt-ssa-lhs g)]) (not (and l (intbits-ref queued (ssa-ver l))))))
    (set-block cfg (block-set-stmts (block-set-phis b (pvector-filter (GBlock-phis b) keep-phi?))
                                    (pvector-filter (GBlock-stmts b) keep-stmt?)))))

;; substitute_and_fold's dead code removal for another propagator
;; (simple_dce_from_worklist from GCC 14 on, the queued statements before)
(define (dce-from-worklist st cfg wl)
  (define c (C st cfg #f #f #f '() 0))
  (if (>= (gcc-major-version st) 14) (simple-dce c cfg wl) (remove-queued c cfg wl)))

;; substitute_and_fold over a working copy of the CFG (new statements and
;; SSA names come from folding): (values cfg changed?), C-st updated
(define (ccp-finalize c)
  (define dom (C-dom c))
  (define m (gcfg->mfn (C-cfg c)))
  (define sbox (box (C-st c)))
  (define-values (changed dce)
    (parameterize ([simplify-state-box sbox])
      (let walk ([idx 0] [changed #f] [dce intbits-empty])
        (define bb (dom-node dom idx))
        (define-values (ch1 dce1)
          (if (or (= bb ENTRY) (= bb EXIT)) (values #f dce) (fold-block c m bb dce)))
        (for/fold ([changed (or changed ch1)] [dce dce1]) ([ch (in-pvector (dom-children dom idx))])
          (walk ch changed dce)))))
  (set-C-st! c (unbox sbox))
  (define cfg (mfn->gcfg m))
  ;; GCC >= 14 (r14-402): simple_dce_from_worklist
  (values (if (>= (gcc-major-version (C-st c)) 14) (simple-dce c cfg dce) (remove-queued c cfg dce)) changed))

;; ------------------------------------------------------------
;; do_ssa_ccp
;; ------------------------------------------------------------

;; ccp_finalize (nonzero_p): the partially constant integral names get
;; their known bits as range info (set_bitmask: VARYING with the bitmask,
;; irange::update_bitmask, set_range_info).  GCC >= 15 dumps each change as
;; "Global Exported: NAME = [irange] TYPE RANGES MASK 0x.. VALUE 0x..".
;; GCC 12 (set_nonzero_bits) keeps only the possibly-nonzero bits
;; MASK | VALUE next to the range [TYPE_MIN, TYPE_MAX]: the bounds are not
;; narrowed from the bits and no bit is known to be one.
;; -> st
(define (export-nonzero-bits c cfg st0 fndecl)
  (for/fold ([st st0]) ([name (in-pvector (ssa-names-in-version-order cfg))])
    (define ty (tree-type name))
    (define v (let ([ver (ssa-ver name)]) (and (< ver (vector-length (C-vals c))) (vector-ref (C-vals c) ver))))
    (cond
      [(and v (lat? v 'constant) (lv-value v) (eq? (tree-code (lv-value v)) 'integer_cst) (not (zero? (lv-mask v)))
            (not (pointer-type-p st ty)) (integral-type-p st ty))
       (define t (tinfo st ty))
       (define prec (ti-prec t))
       (define mask (to-pattern (lv-mask v) prec))
       (define value (bitwise-and (to-pattern (integer-cst-value (lv-value v)) prec) (to-pattern (bitwise-not mask) prec)))
       (define nz (to-pattern (bitwise-ior mask value) prec))
       ;; set_bitmask builds the range in an int_range<2> (15.2): the
       ;; final intersect of set_range_from_bitmask keeps two pairs, the
       ;; second extended to the last upper bound
       (define (cap2 r)
         (define ps (irange-pairs r))
         (if (and (eq? (irange-kind r) 'range) (> (length ps) 2))
             (irange (irange-ti r) 'range (list (first ps) (cons (car (second ps)) (cdr (last ps)))) (irange-bm r))
             r))
       (define r (if (>= (gcc-major-version st) 13)
                     (cap2 (ir-update-bitmask (ir-varying t) (cons mask value)))
                     (irange t 'range (list (cons (ti-min t) (ti-max t))) (cons nz 0))))
       (define-values (st1 line)
         (if (or (>= (gcc-major-version st) 13) (not (= nz (to-pattern -1 prec))))
             (set-range-info st fndecl name r)
             (values st #f)))
       (when (and line (>= (gcc-major-version st) 15))
         (set-C-messages! c (cons line (C-messages c))))
       st1]
      [else st])))

(define (ccp st fndecl cfg #:nonzero? [nonzero? #f])
  (define st0 (gs-set-fndecl st fndecl))
  (define dom (compute-dom (pvector-cons-left (pvector-cons-left (cfg-bbs cfg) EXIT) ENTRY) ENTRY
                           (lambda (i) (for/pvector ([e (in-pvector (cfg-succs cfg i))]) (GEdge-dest e)))))
  (define c (C st0 (cfg-clear-messages cfg) dom (make-vector (add1 (GS-ssa-version st0)) UNINIT) #f '() (cfg-next-stamp cfg)))
  (ssa-propagate cfg dom
                 #:backedge-worklists? (<= (gcc-major-version st0) 12)
                 #:init (lambda (e) (set-C-eng! c e) (ccp-initialize! c e))
                 #:visit-stmt (lambda (e uid g) (visit-stmt c (eng-uid-bb e uid) g))
                 #:visit-phi (lambda (e uid ph) (visit-phi c (eng-uid-bb e uid) ph)))
  ;; ccp_finalize: the nonzero bits are exported before substitute_and_fold
  (define st1 (if nonzero? (export-nonzero-bits c cfg st0 fndecl) st0))
  (set-C-st! c st1)
  (define-values (cfg1 changed?) (ccp-finalize c))
  (define st2 (C-st c))
  (define cfg2 (for/fold ([cfg cfg1]) ([m (in-list (reverse (C-messages c)))]) (cfg-add-message cfg m)))
  (if changed? (cleanup-tree-cfg st2 cfg2 print-cond-rhs) (values cfg2 st2)))
