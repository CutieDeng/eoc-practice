#lang racket/base

;; ============================================================
;; opt: pass_forwprop (gcc/tree-ssa-forwprop.cc), first instance
;; "forwprop1", pure at the boundary (GCfg in, GCfg out)
;; ============================================================
;;
;; pass_forwprop::execute over an mfn working copy, in RPO:
;;   - (>= 13) blocks without an executable (or not yet decided back
;;     edge) predecessor edge are skipped; the taken edge of a constant
;;     condition is the only executable successor;
;;   - PHIs whose arguments are all the same value enter the copy
;;     lattice and are queued for removal;
;;   - first statement walk: &DECL / p+ CST definitions are propagated
;;     into their dereferences (forward_propagate_addr_expr, the
;;     MEM_REF lhs/rhs and p+ cases) and removed when every use went;
;;   - second walk: lattice values substituted into the uses
;;     (may_propagate_copy), then fold_stmt (opt/simplify.rkt) and the
;;     per-code combiners repeated while something changes:
;;     comparisons / conditions with their defining statements
;;     (forward_propagate_into_comparison; for a condition the dump line
;;     "  Replaced 'COND' with 'NEW'", and a _Bool == 0 / _Bool != 1
;;     condition becomes _Bool != 0 with its edges' TRUE / FALSE flags
;;     exchanged), switch index casts; the
;;     lattice is filled from single-rhs assignments, copies queued for
;;     removal;
;;   - successor PHI arguments substituted;
;;   - (>= 14) simple_dce_from_worklist on the names whose uses were
;;     substituted away, then the queued removals; (<= 13) only the
;;     queued statements, in reverse order;
;;   - cleanup_tree_cfg when a condition became constant.
;;
;; Not ported: complex/vector/CONSTRUCTOR/VEC_PERM rewrites, aggregate
;; copy/zero propagation and DSE, builtin call simplification, rotate /
;; count-zeroes / long-multiply recognition, __builtin_unreachable
;; handling, abnormal and EH edges.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         (only-in "../builtin-fold.rkt" strlen-tree-fails?)
         "../gimple.rkt"
         "../gimplify.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "../print.rkt"
         "ssa-ops.rkt"
         "fold.rkt"
         "mfn.rkt"
         (only-in "nonnegative.rkt" tree-expr-nonnegative)
         "simplify.rkt"
         (only-in "fnspec.rkt" builtin-code)
         (only-in "irange.rkt" tinfo ti-prec ir-set)
         (only-in "range-info.rkt" set-range-info))

(provide forwprop simple-dce!)

(define (icst? t) (and t (eq? (tree-code t) 'integer_cst)))

;; pass context
(struct F (st m lattice dce to-remove-defs [cfg-changed #:mutable]
           [messages #:mutable]          ; dump lines, newest first
           swapped))                     ; bb -> #t: TRUE/FALSE flags of its successor edges exchanged
;; lattice: hasheqv version -> tree; dce: box intbits

(define (fwprop-ssa-val f name)
  (if (ssa-name? name) (hash-ref (F-lattice f) (ssa-name-version name) name) name))
(define (fwprop-set-lattice-val! f name val) (when (ssa-name? name) (hash-set! (F-lattice f) (ssa-name-version name) val)))
(define (fwprop-invalidate-lattice! f name) (when (and name (ssa-name? name)) (hash-remove! (F-lattice f) (ssa-name-version name))))
(define (dce-add! f name) (when (and (ssa-name? name) (not (ssa-default-def? name)))
                            (set-box! (F-dce f) (intbits-set (unbox (F-dce f)) (ssa-name-version name)))))

;; ------------------------------------------------------------
;; propagation sources
;; ------------------------------------------------------------

;; get_prop_source_stmt: (values def-id single-use?) or (values #f #f)
(define (get-prop-source-stmt f name single-use-only?)
  (define m (F-m f))
  (let loop ([name name] [single-use #t])
    (define su (and (mfn-single-use? m name) single-use))
    (cond
      [(and (not su) single-use-only?) (values #f #f)]
      [else
       (define id (mfn-def m name))
       (define g (and id (mfn-stmt m id)))
       (cond
         [(not (and g (gassign? g))) (values #f #f)]
         [(eq? (gassign-code g) 'ssa_name) (loop (gassign-rhs1 g) su)]
         [else (values id su)])])))

;; can_propagate_from
(define (can-propagate-from f g)
  (define st (F-st f))
  (define code (gassign-code g))
  (cond
    [(stmt-has-volatile-ops? g) #f]
    [(memq (tree-code-class st code) '(tcc_reference tcc_declaration)) #f]
    [(and (gassign-single-p st g) (is-gimple-min-invariant st (gassign-rhs1 g))) #t]
    [(and (memq code '(nop_expr convert_expr))
          (let ([t (tree-type (gassign-rhs1 g))])
            (and (pointer-type-p st t) (func-or-method-type-p st (type-type st t)))))
     #f]
    [else #t]))

;; release_defs at the removal (12.5 and 15.2): the definitions go to the
;; free-name queue in the order the statements are removed during the walk
(define (release-defs! g)
  (define bx (simplify-state-box))
  (when bx
    (set-box! bx (for/fold ([st (unbox bx)]) ([d (in-list (stmt-def-names g))])
                   (ssa-queue-release st (ssa-name-version d))))))

;; remove_prop_source_from_use
(define (remove-prop-source-from-use! f name)
  (define m (F-m f))
  (let loop ([name name])
    (when (and name (ssa-name? name) (not (mfn-released? m name)) (not (ssa-default-def? name)) (mfn-zero-uses? m name))
      (define id (mfn-def m name))
      (define g (and id (mfn-stmt m id)))
      (when (and g (not (gphi? g)) (not (stmt-has-side-effects? (F-st f) g)))
        (fwprop-invalidate-lattice! f (stmt-get-lhs g))
        (mfn-remove! m id)
        (release-defs! g)
        (loop (and (gassign? g) (gassign-rhs1 g)))))))

;; rhs_to_tree: the defining rhs as a GENERIC tree of TYPE
(define (rhs-to-tree st type g)
  (define code (gassign-code g))
  (case (gimple-rhs-class st code)
    [(ternary) (fold-build3 st code type (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g))]
    [(binary) (fold-build2 st code type (gassign-rhs1 g) (gassign-rhs2 g))]
    [(unary) (build1 st code type (gassign-rhs1 g))]
    [else (gassign-rhs1 g)]))

;; ------------------------------------------------------------
;; forward_propagate_into_comparison
;; ------------------------------------------------------------

;; combine_cond_expr_cond: fold_binary (code type op0 op1) restricted to the
;; forms the port knows, canonicalized; #f otherwise
(define (combine-cond-expr-cond f code type op0 op1 invariant-only?)
  (define st (F-st f))
  (define t
    (cond
      [(fold-const-compare st code type op0 op1) => values]
      ;; (a cmp b) != 0 etc. with a comparison tree operand
      ;; (fold_binary; inverting needs operands without NaNs: integral or pointer)
      [(and (memq code '(eq_expr ne_expr)) (icst? op1) (or (integer-zerop op1) (integer-onep op1))
            (comparison-class-p st op0))
       (define keep? (eq? (eq? code 'ne_expr) (integer-zerop op1)))
       (define opty (tree-type (tree-operand op0 0)))
       (cond
         [keep? (build2 st (tree-code op0) type (tree-operand op0 0) (tree-operand op0 1))]
         [(and (or (integral-type-p st opty) (pointer-type-p st opty)) (invert-tree-comparison (tree-code op0)))
          => (lambda (ic) (build2 st ic type (tree-operand op0 0) (tree-operand op0 1)))]
         [else #f])]
      ;; ((T) b) cmp CST where b is boolean: compare b itself
      [(and (memq code '(eq_expr ne_expr)) (icst? op1) (memq (tree-code op0) '(nop_expr convert_expr))
            (boolean-type-p st (tree-type (tree-operand op0 0))))
       (define b (tree-operand op0 0))
       (define v (integer-cst-value op1))
       (cond
         ;; (T) b != 0 folds to b itself
         [(and (eq? code 'ne_expr) (= v 0)) b]
         [(or (= v 0) (= v 1)) (build2 st code type b (build-int-cst st (tree-type b) v))]
         [else (build-int-cst st type (if (eq? code 'ne_expr) 1 0))])]
      ;; fold_binary (fold-const.cc, 12.5 and 15.2 alike): ABS_EXPR<x> >= 0
      ;; to true (a real zero only without NaNs), ABS_EXPR<x> < 0 to false,
      ;; for any non-negative X (omit_one_operand: X has no side effects)
      [(and (memq code '(lt_expr ge_expr))
            (or (integer-zerop op1)
                (and (Tree? op1) (eq? (tree-code op1) 'real_cst)
                     (let ([v (real-cst-zero? op1)]) v)
                     (or (eq? code 'lt_expr) (not (scalar-float-type-p st (tree-type op0))))))
            (eq? #t (tree-expr-nonnegative st op0 (lambda (n) (if (ssa-default-def? n) #f (mfn-def-stmt (F-m f) n))))))
       (build-int-cst st type (if (eq? code 'ge_expr) 1 0))]
      [else #f]))
  (and t (or (not invariant-only?) (is-gimple-min-invariant st t)) t))

;; real_zerop of a REAL_CST: +0.0 or -0.0
(define (real-cst-zero? t)
  (define v (real-cst-value t))
  (define h (real-cst-hex t))
  (cond [(flonum? v) (zero? v)]
        [(string? h) (and (regexp-match? #px"^-?0x0\\.0*p[-+]?[0-9]+$" h) #t)]
        [else #f]))

;; forward_propagate_into_comparison_1: a replacement condition tree or #f
(define (forward-propagate-into-comparison-1 f code type op0 op1)
  (define st (F-st f)) (define m (F-m f))
  (define (source op)
    (cond
      [(ssa-name? op)
       (define-values (id su) (get-prop-source-stmt f op #f))
       (define g (and id (mfn-stmt m id)))
       (if (and g (can-propagate-from f g)) (values g su) (values #f #f))]
      [else (values #f #f)]))
  (define-values (def0 su0) (source op0))
  (define-values (def1 su1) (source op1))
  (define rhs0 (and def0 (rhs-to-tree st (tree-type op1) def0)))
  (define rhs1 (and def1 (rhs-to-tree st (tree-type op0) def1)))
  (or (and rhs0
           (let* ([def-code (gassign-code def0)]
                  [invariant-only (and (not su0)
                                       (not (and (icst? op1)
                                                 (or (and (memq def-code '(nop_expr convert_expr))
                                                          (boolean-type-p st (tree-type (tree-operand rhs0 0))))
                                                     (comparison-code? st def-code)))))])
             (combine-cond-expr-cond f code type rhs0 op1 invariant-only)))
      (and rhs1 (combine-cond-expr-cond f code type op0 rhs1 (not su1)))
      (and rhs0 rhs1 (combine-cond-expr-cond f code type rhs0 rhs1 (not (and su0 su1))))))

(define (comparison-code? st code) (eq? (tree-code-class st code) 'tcc_comparison))

;; the comparison assignment at ID: changed?
(define (forward-propagate-into-comparison! f id)
  (define st (F-st f)) (define m (F-m f))
  (define g (mfn-stmt m id))
  (define type (tree-type (gassign-lhs g)))
  (define rhs1 (gassign-rhs1 g)) (define rhs2 (gassign-rhs2 g))
  (define tmp (forward-propagate-into-comparison-1 f (gassign-code g) type rhs1 rhs2))
  (cond
    [(and tmp (useless-type-conversion-p st type (tree-type tmp)))
     (define-values (code a b c) (extract-ops-from-tree st tmp))
     (mfn-replace! m id (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) code a b c))
     (fold-stmt st m id values)
     (when (ssa-name? rhs1) (remove-prop-source-from-use! f rhs1))
     (when (ssa-name? rhs2) (remove-prop-source-from-use! f rhs2))
     #t]
    [else #f]))

;; forward_propagate_into_gimple_cond: 0 / 1 / 2 (2 = became constant)
(define (forward-propagate-into-gimple-cond! f id)
  (define st (F-st f)) (define m (F-m f))
  (define g (mfn-stmt m id))
  (define rhs1 (gcond-lhs g)) (define rhs2 (gcond-rhs g))
  (define code0 (gcond-code g))
  (define tmp (forward-propagate-into-comparison-1 f (gcond-code g) (boolean-type st) rhs1 rhs2))
  (define (bool-like? t) (or (boolean-type-p st t) (and (integral-type-p st t) (eqv? (type-precision* st t) 1))))
  (cond
    [(and tmp (is-gimple-condexpr-for-cond st tmp))
     (set-F-messages! f (cons (format "  Replaced '~a' with '~a'" (print-cond-rhs st g) (print-expr st tmp)) (F-messages f)))
     (define-values (code a b) (gimple-cond-get-ops-from-tree st tmp))
     (mfn-replace! m id (gcond (gcond-loc g) (gcond-flags g) code a b (gcond-true-label g) (gcond-false-label g)))
     (when (ssa-name? rhs1) (remove-prop-source-from-use! f rhs1))
     (when (ssa-name? rhs2) (remove-prop-source-from-use! f rhs2))
     (if (is-gimple-min-invariant st tmp) 2 1)]
    ;; canonicalize _Bool == 0 and _Bool != 1 to _Bool != 0 by swapping edges
    [(and (bool-like? (tree-type rhs1))
          (or (and (eq? code0 'eq_expr) (integer-zerop rhs2)) (and (eq? code0 'ne_expr) (integer-onep rhs2))))
     (define bb (mfn-bb m id))
     (mfn-replace! m id (gcond (gcond-loc g) (gcond-flags g) 'ne_expr rhs1 (build-int-cst st (tree-type rhs1) 0)
                               (gcond-true-label g) (gcond-false-label g)))
     (if (hash-ref (F-swapped f) bb #f) (hash-remove! (F-swapped f) bb) (hash-set! (F-swapped f) bb #t))
     1]
    [else 0]))

;; ------------------------------------------------------------
;; forward_propagate_addr_expr
;; ------------------------------------------------------------

;; rewrite a MEM_REF [NAME, off] found at the base of REF through DEF-RHS (= &obj):
;; (values new-ref ok?) where ok? means the base was rewritten.
;; forward_propagate_addr_expr_1 (12.5 and 15.2 alike): an address with a
;; constant offset (get_addr_base_and_unit_offset) folds into
;; MEM[&base, off]; otherwise ("a plain dereference ... preserving the
;; original alias-type") a zero-offset MEM_REF whose type fits takes a copy
;; of the address's operand (&a[i] -> a[i]) whose innermost base becomes
;; MEM[(alias type) &base] (a MEM_REF base keeps its pointer and takes its
;; offset in the alias type).  The fit: when the MEM_REF is the whole
;; operand, OTHER-TYPE (the other side's type) to the operand's type is a
;; useless conversion, else the MEM_REF's type is compatible with it; a
;; clobber is rewritten only into a MEM_REF operand.  STRIP-ADDR? (the
;; rhs) looks through an outer ADDR_EXPR first.
(define (rewrite-mem-ref-base f ref name def-rhs #:other-type [other-type #f] #:clobber? [clobber? #f] #:strip-addr? [strip-addr? #f])
  (define st (F-st f))
  (define-values (base rebuild)
    (let loop ([x ref] [k (lambda (y) y)] [top #t])
      (cond
        [(and top strip-addr? (eq? (tree-code x) 'addr_expr))
         (loop (tree-operand x 0) (lambda (y) (k (tree-set-operand x 0 y))) #f)]
        [(handled-component-p x)
         (loop (tree-operand x 0) (lambda (y) (k (tree-set-operand x 0 y))) #f)]
        [else (values x k)])))
  (cond
    [(and (eq? (tree-code base) 'mem_ref) (ssa-name=? (tree-operand base 0) name))
     (define def-op (tree-operand def-rhs 0))
     (define-values (def-base def-off) (get-addr-base-and-unit-offset st def-op))
     (cond
       [def-base
        (define off0 (+ (mem-ref-offset base) def-off))
        (define-values (new-ptr off)
          (if (eq? (tree-code def-base) 'mem_ref)
              (values (tree-operand def-base 0) (+ off0 (mem-ref-offset def-base)))
              (values (build-fold-addr-expr st def-base) off0)))
        (values (rebuild (tree-set-operand (tree-set-operand base 0 new-ptr) 1
                                           (build-int-cst st (tree-type (tree-operand base 1)) off)))
                #t)]
       [(and (integer-zerop (tree-operand base 1))
             (if (eq? base ref)
                 (and other-type (useless-type-conversion-p st (tree-type def-op) other-type))
                 (types-compatible-p st (tree-type base) (tree-type def-op)))
             (or (not clobber?) (eq? (tree-code def-op) 'mem_ref)))
        ;; the innermost base of the address's operand becomes a MEM_REF
        (define-values (dbase drebuild)
          (let loop ([x def-op] [k (lambda (y) y)])
            (if (handled-component-p x)
                (loop (tree-operand x 0) (lambda (y) (k (tree-set-operand x 0 y))))
                (values x k))))
        (define-values (new-base new-off)
          (if (eq? (tree-code dbase) 'mem_ref)
              (values (tree-operand dbase 0) (fold-convert st (tree-type (tree-operand base 1)) (tree-operand dbase 1)))
              (values (fold-addr-into-box! st dbase) (tree-operand base 1))))
        (define mref (make-tree 'mem_ref #:type (tree-type dbase) #:ops (list new-base new-off)))
        (values (rebuild (drebuild mref)) #t)]
       [else (values ref #f)])]
    [else (values ref #f)]))

;; build_fold_addr_expr whose pointer type (possibly new) is kept in the
;; pass's state box
(define (fold-addr-into-box! st t)
  (define bx (simplify-state-box))
  (cond
    [(not bx) (build-fold-addr-expr st t)]
    [else
     (define-values (pt st1) (pointer-to (unbox bx) (tree-type t)))
     (set-box! bx st1)
     (make-tree 'addr_expr #:type pt #:ops (list t) #:attrs (list (cons 'constant #f)))]))

;; forward_propagate_addr_expr_1 on the use statement USE-ID: ok?
(define (forward-propagate-addr-expr-1! f name def-rhs use-id single-use?)
  (define st (F-st f)) (define m (F-m f))
  (define g (mfn-stmt m use-id))
  (define lhs (gassign-lhs g))
  (define code (gassign-code g))
  (define rhs (gassign-rhs1 g))
  (cond
    ;; a copy: propagate into its uses
    [(and (ssa-name? lhs) (eq? code 'ssa_name)) (forward-propagate-addr-expr! f lhs def-rhs single-use?)]
    [(and (ssa-name? lhs) (memq code '(nop_expr convert_expr)))
     (cond
       [(and single-use? (useless-type-conversion-p st (tree-type lhs) (tree-type def-rhs)))
        (mfn-replace! m use-id (gassign (gassign-loc g) (gassign-flags g) lhs 'addr_expr def-rhs #f #f))
        #t]
       [(and (or (integral-type-p st (tree-type lhs)) (pointer-type-p st (tree-type lhs)))
             (>= (type-precision* st (tree-type lhs)) (type-precision* st (tree-type def-rhs))))
        (forward-propagate-addr-expr! f lhs def-rhs single-use?)]
       [else #f])]
    [(not (types-compatible-p st (tree-type name) (tree-type def-rhs))) #f]
    ;; lhs = name p+ CST  ->  lhs = &MEM[obj + CST]
    [(and (ssa-name? lhs) (eq? code 'pointer_plus_expr) (ssa-name=? rhs name) (icst? (gassign-rhs2 g)))
     (define inner (make-tree 'mem_ref #:type (type-type st (tree-type rhs))
                              #:ops (list def-rhs (fold-convert st (ptr-type st) (gassign-rhs2 g)))))
     (define-values (new-def-rhs _ch)
       (canonicalize-mem-ref-addr st (make-tree 'addr_expr #:type (tree-type rhs) #:ops (list inner))))
     (cond
       [(forward-propagate-addr-expr! f lhs new-def-rhs single-use?) #t]
       [(useless-type-conversion-p st (tree-type lhs) (tree-type new-def-rhs))
        (mfn-replace! m use-id (gassign (gassign-loc g) (gassign-flags g) lhs 'addr_expr new-def-rhs #f #f))
        #t]
       [else #f])]
    [else
     ;; a dereference of NAME on the lhs and/or the rhs
     (define clobber? (tree-clobber-p rhs))
     (define-values (lhs1 lhs-ok?)
       (if (ssa-name? lhs)
           (values lhs #f)
           (rewrite-mem-ref-base f lhs name def-rhs #:other-type (tree-type rhs) #:clobber? clobber?)))
     (define res (if (and (not (ssa-name? lhs)) (not lhs-ok?) (mem-ref-of? lhs name)) #f #t))
     (define-values (rhs1 rhs-ok?)
       (if (and lhs-ok? single-use?)
           (values rhs #f)
           (rewrite-mem-ref-base f rhs name def-rhs #:other-type (tree-type lhs1) #:strip-addr? #t)))
     (cond
       [(or lhs-ok? rhs-ok?)
        (mfn-replace! m use-id (gassign (gassign-loc g) (gassign-flags g) lhs1 (if (ssa-name? lhs1) (tree-code rhs1) code) rhs1
                                        (gassign-rhs2 g) (gassign-rhs3 g)))
        (when rhs-ok? (fold-stmt (let ([bx (simplify-state-box)]) (if bx (unbox bx) st)) m use-id values))
        (if rhs-ok? res (and single-use? res))]
       [else #f])]))

(define (mem-ref-of? t name)
  (let loop ([x t])
    (cond
      [(handled-component-p x) (loop (tree-operand x 0))]
      [else (and (eq? (tree-code x) 'mem_ref) (ssa-name=? (tree-operand x 0) name))])))

;; forward_propagate_addr_expr: all uses rewritten and NAME dead?
(define (forward-propagate-addr-expr! f name rhs parent-single-use?)
  (define m (F-m f))
  (define single-use? (and parent-single-use? (mfn-single-use? m name)))
  (define all
    (for/fold ([all #t]) ([use-id (in-list (mfn-use-ids m name))])
      (define g (mfn-stmt m use-id))
      (cond
        [(not (gassign? g)) #f]
        [else
         (define result (forward-propagate-addr-expr-1! f name rhs use-id single-use?))
         (define g* (mfn-stmt m use-id))
         ;; a copy whose lhs became dead goes
         (when (and result (ssa-name? (gassign-lhs g*)) (ssa-name? (gassign-rhs1 g*)) (mfn-zero-uses? m (gassign-lhs g*)))
           (fwprop-invalidate-lattice! f (gassign-lhs g*))
           (mfn-remove! m use-id))
         (and all result)])))
  (and all (mfn-zero-uses? m name)))

;; ------------------------------------------------------------
;; simplify_gimple_switch: a cast index
;; ------------------------------------------------------------

(define (simplify-gimple-switch! f id)
  (define st (F-st f)) (define m (F-m f))
  (define g (mfn-stmt m id))
  (define idx (gswitch-index g))
  (define dg (and (ssa-name? idx) (mfn-def-stmt m idx)))
  (cond
    [(and dg (gassign? dg) (memq (gassign-code dg) '(nop_expr convert_expr)) (ssa-name? (gassign-rhs1 dg)))
     (define def (gassign-rhs1 dg))
     (define ti (tree-type def))
     (define cases (gswitch-cases g))
     (define (fits? v) (let ([p (type-precision* st ti)] [n (integer-cst-value v)])
                         (if (type-unsigned?* st ti) (<= 0 n (sub1 (arithmetic-shift 1 p)))
                             (<= (- (arithmetic-shift 1 (sub1 p))) n (sub1 (arithmetic-shift 1 (sub1 p)))))))
     (define mn (and (not (pvector-empty? cases)) (case-low (pvector-first cases))))
     (define mx (and (not (pvector-empty? cases)) (let ([l (pvector-last cases)]) (or (case-high l) (case-low l)))))
     (cond
       [(and (integral-type-p st ti) (<= (type-precision* st ti) (type-precision* st (tree-type idx)))
             (or (not mn) (fits? mn)) (or (not mx) (fits? mx)))
        ;; the old index is not queued for simple DCE (pass_forwprop
        ;; queues the uses of a statement only when fold_stmt changed it)
        ;; the case labels keep their values (preprocess_case_label_vec_for_gimple drops none here)
        (mfn-replace! m id (gswitch (gswitch-loc g) (gswitch-flags g) def (gswitch-default-case g) cases))
        #t]
       [else #f])]
    [else #f]))

;; ------------------------------------------------------------
;; gimple_fold_builtin_strlen (12.5 and 15.2): when get_range_strlen finds
;; no string length for the argument, the lhs gets the range
;; [0, max_object_size () - 2] (set_strlen_range / set_range_info;
;; "Global Exported" from GCC 13 on).  get_range_strlen fails for a
;; default definition, a call result, an assignment other than a copy /
;; nop conversion / COND_EXPR, a PHI whose arguments all fail, and (in
;; get_range_strlen_tree, c_strlen finding no string) a pointer loaded
;; through a MEM_REF that is not an integer array of a declaration, a
;; COMPONENT_REF whose field is not an array, an ARRAY_REF whose element
;; is not integral, or a non-array PARM_DECL / VAR_DECL.  Not ported:
;; lengths of constant strings and arrays (the call folded to a constant,
;; the bounded range), COND_EXPR and the other non-SSA operands.
;; ------------------------------------------------------------

(define (strlen-range! st fndecl m id emit!)
  (define g (mfn-stmt m id))
  (define lhs (and (gcall? g) (gcall-lhs g)))
  (when (and lhs (ssa-name? lhs) (integral-type-p st (tree-type lhs))
             (equal? (builtin-code (call-fndecl g)) "BUILT_IN_STRLEN")
             (= (pvector-length (gcall-args g)) 1)
             (strlen-unknown? st m (pvector-ref (gcall-args g) 0)))
    (define t (tinfo st (tree-type lhs)))
    (define r (ir-set t 0 (- (sub1 (expt 2 63)) 2)))
    (define bx (simplify-state-box))
    (define-values (st1 line) (set-range-info (unbox bx) fndecl lhs r))
    (set-box! bx st1)
    (when (and line (>= (gcc-major-version st) 13)) (emit! line))))

(define (strlen-unknown? st m arg)
  (let walk ([t arg] [seen '()])
    (cond
      [(not (ssa-name? t)) (strlen-tree-fails? st t)]
      [(memv (ssa-name-version t) seen) #t]
      [else
       (define d (mfn-def-stmt m t))
       (define seen1 (cons (ssa-name-version t) seen))
       (cond
         [(not d) #t]
         [(gcall? d) #t]
         [(gphi? d) (for/and ([a (in-pvector (gphi-args d))]) (walk (cdr a) seen1))]
         [(gassign? d)
          (define code (gassign-code d))
          (cond
            [(gassign-single-p st d) (walk (gassign-rhs1 d) seen1)]
            [(and (memq code '(nop_expr convert_expr))
                  (let ([a (tree-type (gassign-lhs d))] [b (tree-type (gassign-rhs1 d))])
                    (and (or (integral-type-p st a) (pointer-type-p st a)) (or (integral-type-p st b) (pointer-type-p st b))
                         (= (ti-prec (tinfo st a)) (ti-prec (tinfo st b))))))
             (walk (gassign-rhs1 d) seen1)]
            [(eq? code 'cond_expr) #f]
            [else #t])]
         [else #f])])))

;; ------------------------------------------------------------
;; the pass
;; ------------------------------------------------------------

(define (forwprop st fndecl cfg0)
  ;; fold_stmt may build new statements (gimple_build): their SSA names
  ;; come from the state in this box
  (parameterize ([simplify-state-box (box (gs-set-fndecl st fndecl))])
    (forwprop* st fndecl cfg0)))

(define (forwprop* st fndecl cfg0)
  (define st0 (gs-set-fndecl st fndecl))
  (define major (gcc-major-version st0))
  (define cfg (cfg-clear-messages cfg0))
  (define m (gcfg->mfn cfg))
  (define dom (compute-dom (pvector-cons-left (pvector-cons-left (cfg-bbs cfg) EXIT) ENTRY) ENTRY
                           (lambda (i) (for/pvector ([e (in-pvector (cfg-succs cfg i))]) (GEdge-dest e)))))
  (define rpo (for/list ([b (in-pvector (dom-rpo dom))] #:unless (or (= b ENTRY) (= b EXIT))) b))
  (define bb->rpo (for/hasheqv ([b (in-list rpo)] [i (in-naturals)]) (values b i)))
  (define exec (make-hash))
  (define (exec? src dest) (hash-ref exec (cons src dest) #f))
  (hash-set! exec (cons ENTRY (GEdge-dest (pvector-first (cfg-succs cfg ENTRY)))) #t)
  (define f (F st0 m (make-hasheqv) (box intbits-empty) '() #f '() (make-hasheqv)))
  (define to-remove-defs '())           ; versions, in queue order
  (define (queue-def! name) (set! to-remove-defs (cons (ssa-name-version name) to-remove-defs)))
  (define to-remove '())                ; GIMPLE_NOPs (to_remove)
  (define exec-walk? (>= major 13))
  (define dce-walk? (>= major 14))

  (for ([bb (in-list rpo)] [i (in-naturals)])
    (define reachable?
      (or (not exec-walk?)
          (for/or ([src (in-pvector (cfg-preds cfg bb))])
            (or (exec? src bb)
                (and (> (hash-ref bb->rpo src -1) i)
                     (not (dom-dominates? dom (dom-index dom bb) (dom-index dom src))))))))
    (when reachable?
      ;; PHIs with all-same arguments
      (for ([pid (in-list (mfn-phis m bb))])
        (define ph (mfn-stmt m pid))
        (define res (gphi-result ph))
        (unless (ssa-virtual? res)
          (define-values (first all-same)
            (let loop ([args (pvector->list (gphi-args ph))] [first #f] [all-same #t])
              (cond
                [(or (null? args) (not all-same)) (values first all-same)]
                [else
                 (define src (car (car args))) (define use (cdr (car args)))
                 (cond
                   [(and exec-walk? (not (exec? src bb)) (< (hash-ref bb->rpo src -1) i)) (loop (cdr args) first all-same)]
                   [else
                    (define same0 (if (and exec-walk? (not (exec? src bb))) #f all-same))
                    (cond
                      [(and (ssa-name? use) (ssa-name=? use res)) (loop (cdr args) first same0)]
                      [(not first) (loop (cdr args) use same0)]
                      [(equal? first use) (loop (cdr args) first same0)]
                      [else (loop (cdr args) first #f)])])])))
          (when (and all-same first)
            (when (may-propagate-copy st0 res first) (queue-def! res))
            (fwprop-set-lattice-val! f res first))))
      ;; first walk: addresses
      (let loop ([id (mfn-first m bb)])
        (when id
          (define next (mfn-next m id))
          (define g (mfn-stmt m id))
          (define again #f)
          (when (gassign? g)
            (define lhs (gassign-lhs g)) (define rhs (gassign-rhs1 g)) (define code (gassign-code g))
            (when (and (ssa-name? lhs) (not (mfn-zero-uses? m lhs)))
              (cond
                [(or (eq? code 'addr_expr)
                     (and (memq code '(nop_expr convert_expr)) (eq? (tree-code rhs) 'addr_expr) (pointer-type-p st0 (tree-type lhs))))
                 (define base (let loop ([x (tree-operand rhs 0)]) (if (handled-component-p x) (loop (tree-operand x 0)) x)))
                 (define base-decl (if (eq? (tree-code base) 'mem_ref) #f base))
                 (when (and (or (not base-decl) (not (decl-p st0 base-decl)) (decl-address-invariant-p st0 base-decl))
                            (forward-propagate-addr-expr! f lhs rhs #t))
                   (fwprop-invalidate-lattice! f lhs)
                   (mfn-remove! m id)
                   (release-defs! g))]
                [(eq? code 'pointer_plus_expr)
                 (define off (gassign-rhs2 g))
                 (define inner (and (icst? off) (can-propagate-from f g) (not (simple-iv-increment? m g))
                                    (make-tree 'mem_ref #:type (type-type st0 (tree-type rhs))
                                               #:ops (list rhs (fold-convert st0 (ptr-type st0) off)))))
                 (cond
                   [(and inner (forward-propagate-addr-expr! f lhs (make-tree 'addr_expr #:type (tree-type rhs) #:ops (list inner)) #t))
                    (fwprop-invalidate-lattice! f lhs)
                    (mfn-remove! m id)
                    (release-defs! g)]
                   ;; invariant + off: fold_stmt_inplace and an unconditional
                   ;; update_stmt (relinks the uses); a result that is no
                   ;; longer a POINTER_PLUS_EXPR is visited again
                   [(is-gimple-min-invariant st0 rhs)
                    (define g1 (fold-stmt-no-follow st0 g))
                    (when (and (gassign? g1) (equal? (gassign-lhs g1) lhs)
                               (<= (length (stmt-real-uses g1)) (length (stmt-real-uses g))))
                      (mfn-replace! m id g1))
                    (mfn-update-stmt! m id)
                    (unless (eq? (gassign-code (mfn-stmt m id)) 'pointer_plus_expr) (set! again #t))]
                   [else (void)])]
                [else (void)])))
          (if again (loop id) (loop next))))
      ;; second walk: substitution, folding, combining
      (let loop ([id (mfn-first m bb)])
        (when id
          (define g (mfn-stmt m id))
          ;; lattice values into the uses
          (define substituted #f)
          (define g1
            (stmt-map-uses st0 g (lambda (u)
                                   (define val (fwprop-ssa-val f u))
                                   (cond
                                     [(not (equal? val u))
                                      (dce-add! f u)
                                      (cond [(may-propagate-copy st0 u val) (set! substituted #t) val] [else u])]
                                     [else u]))))
          (when substituted (mfn-replace! m id g1))
          ;; fold and combine until nothing changes
          (let fold-loop ()
            (define g2 (mfn-stmt m id))
            (define uses (stmt-real-uses g2))
            (define prev0 (mfn-prev m id))
            (define changed
              (cond
                [(fold-stmt st0 m id (lambda (t) (fwprop-ssa-val f t)))
                 (define g3 (mfn-stmt m id))
                 (when (and (gcond? g3) (gimple-cond-constant? g3)) (set-F-cfg-changed! f #t))
                 (for ([u (in-list uses)]) (dce-add! f u))
                 ;; GCC >= 15 (3ae8794665e, mark_lhs_in_seq_for_dce): the
                 ;; lhs of each statement fold_stmt inserted
                 (when (>= major 15)
                   (let loop ([p (mfn-prev m id)])
                     (when (and p (not (eqv? p prev0)))
                       (dce-add! f (stmt-get-lhs (mfn-stmt m p)))
                       (loop (mfn-prev m p)))))
                 #t]
                [else #f]))
            (define g4 (mfn-stmt m id))
            ;; the combiners' result replaces fold_stmt's for comparisons,
            ;; VEC_PERM / vector CONSTRUCTOR / ARRAY_REF assignments,
            ;; switches, conditions and built-in calls (the do / while
            ;; (changed) loop); a rotate only sets it
            (define changed*
              (cond
                [(gassign? g4)
                 (define code (gassign-code g4))
                 (cond
                   [(and (comparison-code? st0 code) (ssa-name? (gassign-lhs g4)))
                    (and (forward-propagate-into-comparison! f id) #t)]
                   ;; simplify_permutation / simplify_vector_constructor /
                   ;; simplify_count_trailing_zeroes: not ported
                   [(eq? code 'vec_perm_expr) #f]
                   [(and (eq? code 'constructor) (vector-type-p st0 (tree-type (gassign-rhs1 g4)))) #f]
                   [(eq? code 'array_ref) #f]
                   [else changed])]
                [(gswitch? g4) (and (simplify-gimple-switch! f id) #t)]
                [(gcond? g4)
                 (define r (forward-propagate-into-gimple-cond! f id))
                 (when (= r 2) (set-F-cfg-changed! f #t))
                 (not (zero? r))]
                ;; simplify_builtin_call: not ported
                [(and (gcall? g4) (call-fndecl-builtin? (call-fndecl g4))) #f]
                [else changed]))
            (when changed* (fold-loop)))
          ;; fold_stmt's gimple_fold_builtin_strlen on a call that stays
          (strlen-range! st0 fndecl m id (lambda (l) (set-F-messages! f (cons l (F-messages f)))))
          ;; fill the lattice
          (define g5 (mfn-stmt m id))
          (when (and (gassign? g5) (gassign-single-p st0 g5) (ssa-name? (gassign-lhs g5)))
            (define lhs (gassign-lhs g5)) (define rhs (gassign-rhs1 g5))
            (define val (cond [(ssa-name? rhs) (fwprop-ssa-val f rhs)] [(is-gimple-min-invariant st0 rhs) rhs] [else lhs]))
            (when (and (not (equal? val lhs)) (may-propagate-copy st0 lhs val)) (queue-def! lhs))
            (fwprop-set-lattice-val! f lhs val))
          (when (gnop? g5) (set! to-remove (cons id to-remove)))
          (loop (mfn-next m id))))
      ;; successor PHI arguments
      (for* ([e (in-pvector (cfg-succs cfg bb))] [pid (in-list (mfn-phis m (GEdge-dest e)))])
        (define ph (mfn-stmt m pid))
        (define args*
          (for/pvector ([arg (in-pvector (gphi-args ph))])
            (define a (cdr arg))
            (cond
              [(and (= (car arg) bb) (ssa-name? a) (not (ssa-virtual? a)))
               (define val (fwprop-ssa-val f a))
               (if (and (not (equal? val a)) (may-propagate-copy st0 a val)) (cons (car arg) val) arg)]
              [else arg])))
        (unless (equal? args* (gphi-args ph)) (mfn-replace! m pid (phi-set-args ph args*))))
      ;; executable successors
      (when exec-walk?
        (define last (mfn-last m bb))
        (define taken
          (and last (let ([g (mfn-stmt m last)])
                      (cond
                        [(gcond? g) (and (gimple-cond-constant? g)
                                         (find-taken-edge st0 (block-view m (apply-swaps cfg (F-swapped f)) bb) bb (cond-value st0 g)))]
                        [(gswitch? g) (and (icst? (gswitch-index g)) (find-taken-edge st0 (block-view m cfg bb) bb (gswitch-index g)))]
                        [else (and (= 1 (pvector-length (cfg-succs cfg bb))) (pvector-first (cfg-succs cfg bb)))]))))
        (cond
          [taken
           (hash-set! exec (cons bb (GEdge-dest taken)) #t)
           (when (> (pvector-length (cfg-succs cfg bb)) 1) (set-F-cfg-changed! f #t))]
          [else (for ([e (in-pvector (cfg-succs cfg bb))]) (hash-set! exec (cons bb (GEdge-dest e)) #t))]))))

  ;; removals
  ;; the released names go to the free list in release order
  (define dce-released (if dce-walk? (simple-dce! (F-st f) m (unbox (F-dce f))) '()))
  (define removed-released
    (for/fold ([acc '()] #:result (reverse acc)) ([v (in-list to-remove-defs)])          ; LIFO = GCC's pop order
      (define id (mfn-def-of-version m v))
      (cond
        [id (define defs (stmt-def-names (mfn-stmt m id)))
            (mfn-remove! m id)
            (append (reverse (map ssa-name-version defs)) acc)]
        [else acc])))
  ;; "Wipe other queued stmts that do not have SSA defs"
  (for ([id (in-list to-remove)]) (mfn-remove! m id))
  (set-box! (simplify-state-box)
            (for/fold ([st (unbox (simplify-state-box))]) ([v (in-list (append dce-released removed-released))])
              (ssa-queue-release st v)))
  (define cfg1 (for/fold ([c (apply-swaps (mfn->gcfg m) (F-swapped f))]) ([l (in-list (reverse (F-messages f)))]) (cfg-add-message c l)))
  (define st-out (unbox (simplify-state-box)))
  (if (F-cfg-changed f) (cleanup-tree-cfg st-out cfg1 print-cond-rhs) (values cfg1 st-out)))

;; the CFG with the successor edges' TRUE / FALSE flags exchanged in the blocks of SWAPPED
(define (apply-swaps cfg swapped)
  (for/fold ([c cfg]) ([bb (in-list (sort (hash-keys swapped) <))])
    (set-succs c bb (for/pvector ([e (in-pvector (cfg-succs c bb))])
                      (GEdge (GEdge-dest e) (bitwise-xor (GEdge-flags e) (bitwise-ior EDGE-TRUE-VALUE EDGE-FALSE-VALUE)) (GEdge-goto-locus e))))))

;; the CFG with block BB's statements as they are in the working copy
(define (block-view m cfg bb)
  (set-block cfg (block-set-stmts (cfg-block cfg bb) (for/pvector ([id (in-list (mfn-stmts m bb))]) (mfn-stmt m id)))))

;; gimple_cond_true_p || gimple_cond_false_p
(define (gimple-cond-constant? g)
  (and (icst? (gcond-lhs g)) (icst? (gcond-rhs g))))
(define (cond-value st g)
  (fold-const-compare st (gcond-code g) (boolean-type st) (gcond-lhs g) (gcond-rhs g)))

;; simple_iv_increment_p: lhs feeds a PHI that defines rhs1 (an induction variable step)
(define (simple-iv-increment? m g)
  (define lhs (gassign-lhs g)) (define rhs (gassign-rhs1 g))
  (and (ssa-name? rhs)
       (let ([d (mfn-def-stmt m rhs)])
         (and d (gphi? d)
              (for/or ([a (in-pvector (gphi-args d))]) (and (ssa-name? (cdr a)) (ssa-name=? (cdr a) lhs)))))))

;; simple_dce_from_worklist over the working copy -> the released
;; versions in release order
(define (simple-dce! st m worklist0)
  (define released '())
  (let loop ([wl worklist0])
    (unless (intbits-empty? wl)
      (define v (intbits-first wl))
      (define wl1 (intbits-clear wl v))
      (define id (mfn-def-of-version m v))
      (cond
        [(not id) (loop wl1)]
        [else
         (define g (mfn-stmt m id))
         (define def (car (stmt-def-names g)))
         (define n (mfn-num-uses m def))
         (define self-only?
           (and (gphi? g) (for/and ([u (in-list (mfn-use-ids m def))]) (eqv? u id))))
         (cond
           [(and (> n 0) (not self-only?)) (loop wl1)]
           [(and (not (gphi? g)) (stmt-has-side-effects? st g))
            (when (gcall? g)
              (mfn-replace! m id (gcall (gcall-loc g) (gcall-flags g) #f (gcall-fn g) (gcall-args g) (gcall-fntype g) (gcall-internal? g) (gcall-ecf g)))
              (mfn-release-name! m def)
              (set! released (cons (ssa-name-version def) released)))
            (loop wl1)]
           [else
            ;; FOR_EACH_PHI_OR_STMT_USE (SSA_OP_USE): a virtual PHI has none
            (define used (cond
                           [(and (gphi? g) (ssa-virtual? def)) '()]
                           [(gphi? g) (map cdr (phi-ssa-args g))]
                           [else (stmt-real-uses g)]))
            (set! released (cons (ssa-name-version def) released))
            (mfn-remove! m id)
            (loop (for/fold ([wl wl1]) ([u (in-list used)])
                    (if (ssa-default-def? u) wl (intbits-set wl (ssa-name-version u)))))])])))
  (reverse released))
