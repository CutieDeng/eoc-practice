#lang racket/base

;; ============================================================
;; opt: pass_uncprop (gcc/tree-ssa-uncprop.cc), dump "uncprop1"; the
;; same in GCC 12.5 and 15.2 (C++ syntax only), gate flag_tree_dom
;; ============================================================
;;
;;   (uncprop st fndecl cfg) -> (values cfg st)
;;
;; associate_equivalences_with_edges, block order, from the last
;; statement of each block:
;;   - GIMPLE_COND `op0 ==/!= op1`, op0 an SSA name:
;;     * op0 with a boolean range (ssa_name_has_boolean_range: an
;;       unsigned 1-bit integral type, GCC 12 also any BOOLEAN_TYPE; or a
;;       wider integral type whose global range is [0, 1] / whose nonzero
;;       bits are 1) and op1 the constant 0 or 1: both edges record op0
;;       = its value there (constant_boolean_node);
;;     * else op1 an invariant or an SSA name: the edge where they are
;;       equal records op0 = op1; nothing for the block when op0's mode
;;       honors signed zeros and op1 is not a nonzero REAL_CST;
;;   - GIMPLE_SWITCH on an SSA name: a block reached by exactly one case
;;     label, that label a single value, records index = value on the
;;     edge to it; only blocks with an index below n_basic_blocks (ENTRY
;;     and EXIT counted) are looked at, as GCC's loop does.
;; Then a dominator walk from ENTRY: a block whose single predecessor
;; edge ignoring loop back edges (single_pred_edge_ignoring_loop_edges
;; (bb, false)) comes from its immediate dominator and carries an
;; equivalence pushes it for its dominator subtree; for each successor
;; edge whose destination has PHIs, that edge's own equivalence is pushed
;; for the moment, and a PHI argument that is an invariant, or a name
;; that cannot coalesce with the result, is replaced by the most recently
;; pushed name equivalent to it that can (gimple_can_coalesce_p).
;; Equivalences are keyed by value as operand_equal_p / hash_operand do:
;; INTEGER_CSTs by value alone (tree_int_cst_equal, before any type test),
;; SSA names by identity, REAL_CSTs by bits and precision.
;;
;; gimple_can_coalesce_p at -O1 (flag_tree_coalesce_vars on, so the
;; underlying DECLs need not agree): the same type, or the same alignment
;; (MINIMUM_ALIGNMENT is the alignment on aarch64; DECL_ALIGN of a named
;; variable not DECL_IGNORED_P, else TYPE_ALIGN) and compatible types;
;; check_modes is taken to hold: use_register_for_decl is true for every
;; register-typed SSA name at -O1 (no BLKmode SSA names are built here),
;; and promote_ssa_mode gives both names the same mode and signedness
;; (nullret.c u7: a short PARM_DECL name coalesces with an anonymous
;; short name on aarch64-apple-darwin, 12.5 and 15.2).
;;
;; Not modelled: SSA_NAME_OCCURS_IN_ABNORMAL_PHI (no abnormal edges are
;; built for C here); BLKmode / volatile / addressable underlying
;; variables in use_register_for_decl; a user-aligned DECL.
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
         "ssa-ops.rkt"
         "mfn.rkt"
         (only-in "fold.rkt" type-precision* type-unsigned?*)
         "irange.rkt"
         "range-info.rkt"
         (only-in "sccopy.rkt" same-tree?))

(provide uncprop)

(define (icst? t) (and (Tree? t) (eq? (tree-code t) 'integer_cst)))
(define (rcst? t) (and (Tree? t) (eq? (tree-code t) 'real_cst)))
;; a REAL_CST's value as (negative? . exact magnitude), or #f (NaN, Inf,
;; unknown): from 'real (a flonum built here) or 'hex (the plugin's
;; real_to_hexadecimal text, "[-]0x0.HHHp[+-]E")
(define (real-cst-key t)
  (define x (real-cst-value t))
  (cond
    [(and (flonum? x) (not (nan? x)) (< (abs x) +inf.0))
     (cons (or (< x 0.0) (eqv? x -0.0)) (abs (inexact->exact x)))]
    [(real-cst-hex t)
     => (lambda (h)
          (define m (regexp-match #px"^(-?)0x([0-9a-fA-F]*)\\.([0-9a-fA-F]*)p([-+]?[0-9]+)$" h))
          (and m
               (let* ([int (cadr (cdr m))] [frac (caddr (cdr m))]
                      [digits (string-append int frac)]
                      [mant (if (string=? digits "") 0 (string->number digits 16))]
                      [e (string->number (cadddr (cdr m)))])
                 (cons (string=? (cadr m) "-")
                       (* mant (expt 2 (- e (* 4 (string-length frac)))))))))]
    [else #f]))
(define (nan? x) (not (= x x)))

(define (uncprop st0 fndecl cfg0)
  (define major (gcc-major-version st0))
  (define st (gs-set-fndecl st0 fndecl))
  (define cfg (cfg-clear-messages cfg0))
  (define dom (cfg-dom cfg))
  (define m (gcfg->mfn cfg))
  (define (dominated-by? a b)
    (define ia (dom-index dom a)) (define ib (dom-index dom b))
    (and ia ib (dom-dominates? dom ib ia)))
  (define (idom bb)
    (define i (dom-index dom bb)) (define j (and i (dom-idom dom i)))
    (and j (not (= j i)) (dom-node dom j)))
  (define (dom-kids bb)
    (define i (dom-index dom bb))
    (if i (for/list ([k (in-list (sort (pvector->list (dom-children dom i)) <))]) (dom-node dom k)) '()))
  (define (succs bb) (for/list ([e (in-pvector (cfg-succs cfg bb))]) (GEdge-dest e)))
  (define (invariant? t) (is-gimple-min-invariant st t))

  ;; ssa_name_has_boolean_range
  (define (has-boolean-range? op)
    (define ty (tree-type op))
    (or (and (< major 13) (boolean-type-p st ty))
        (and (integral-type-p st ty)
             (or (and (type-unsigned?* st ty) (= 1 (type-precision* st ty)))
                 (and (> (type-precision* st ty) 1)
                      (let ([ri (range-info st fndecl op)])
                        (and ri (not (ir-undefined? ri)) (= 1 (ir-nonzero-bits ri)))))))))
  ;; HONOR_SIGNED_ZEROS (op0): a floating mode (scalar, complex or vector elements)
  (define (honor-signed-zeros? ty)
    (or (scalar-float-type-p st ty)
        (and (or (complex-type-p st ty) (vector-type-p st ty))
             (scalar-float-type-p st (type-type st ty)))))

  ;; ---- associate_equivalences_with_edges ----------------------------
  (define aux (make-hash))                      ; (src . dest) -> (lhs . rhs)
  (define nbb (+ 2 (pvector-length (cfg-bbs cfg))))
  (for ([bb (in-pvector (cfg-bbs cfg))])
    (define last-id (mfn-last m bb))
    (define g (and last-id (mfn-stmt m last-id)))
    (cond
      [(and g (gcond? g) (memq (gcond-code g) '(eq_expr ne_expr)))
       (define code (gcond-code g))
       (define op0 (gcond-lhs g)) (define op1 (gcond-rhs g))
       (define-values (te fe)
         (let-values ([(t f) (extract-true-false-edges cfg bb)]) (values (GEdge-dest t) (GEdge-dest f))))
       (cond
         [(and (ssa-name? op0) (has-boolean-range? op0) (invariant? op1)
               (or (integer-zerop op1) (integer-onep op1)))
          (define tv (build-int-cst st (tree-type op0) 1))
          (define fv (build-int-cst st (tree-type op0) 0))
          (define op1-zero? (integer-zerop op1))
          (define-values (on-true on-false)
            (if (eq? code 'eq_expr)
                (if op1-zero? (values fv tv) (values tv fv))
                (if op1-zero? (values tv fv) (values fv tv))))
          (hash-set! aux (cons bb te) (cons op0 on-true))
          (hash-set! aux (cons bb fe) (cons op0 on-false))]
         [(and (ssa-name? op0) (or (invariant? op1) (ssa-name? op1)))
          (unless (and (honor-signed-zeros? (tree-type op0))
                       (not (and (rcst? op1)
                                 (let ([k (real-cst-key op1)]) (and k (not (zero? (cdr k))))))))
            (hash-set! aux (cons bb (if (eq? code 'eq_expr) te fe)) (cons op0 op1)))]
         [else (void)])]
      [(and g (gswitch? g) (ssa-name? (gswitch-index g)))
       (define idx (gswitch-index g))
       (define info (make-hasheqv))
       (for ([cs (in-pvector (pvector-cons-left (gswitch-cases g) (gswitch-default-case g)))])
         (define target (label-to-block cfg (tree-operand cs 2)))
         (if (or (tree-operand cs 1) (not (tree-operand cs 0)) (hash-ref info target #f))
             (hash-set! info target 'error)
             (hash-set! info target cs)))
       (for ([(target cs) (in-hash info)]
             #:when (< target nbb)
             #:unless (eq? cs 'error))
         (hash-set! aux (cons bb target)
                    (cons idx (build-int-cst st (tree-type idx) (integer-cst-value (tree-operand cs 0))))))]
      [else (void)]))

  ;; ---- the value -> names table (val_ssa_equiv) ---------------------
  (define (value-equal? a b)
    (cond
      [(eq? a b) #t]
      [(and (icst? a) (icst? b)) (= (integer-cst-value a) (integer-cst-value b))]
      [(or (icst? a) (icst? b)) #f]
      [(and (ssa-name? a) (ssa-name? b)) (= (ssa-name-version a) (ssa-name-version b))]
      [(or (ssa-name? a) (ssa-name? b)) #f]
      ;; real_identical: by value and sign; a NaN / Inf (no key) by its text
      [(and (rcst? a) (rcst? b))
       (define ka (real-cst-key a)) (define kb (real-cst-key b))
       (and (if (and ka kb) (equal? ka kb) (same-tree? a b))
            (eqv? (type-precision* st (tree-type a)) (type-precision* st (tree-type b))))]
      [else (same-tree? a b)]))
  (define table '())                            ; list of (mcons value names), names most recent first
  (define (entry v) (findf (lambda (p) (value-equal? (mcar p) v)) table))
  (define (record-equiv! v name)
    (define p (entry v))
    (if p (set-mcdr! p (cons name (mcdr p))) (set! table (cons (mcons v (list name)) table))))
  (define (remove-equivalence! v)
    (define p (entry v))
    (set-mcdr! p (cdr (mcdr p))))

  ;; ---- gimple_can_coalesce_p (-O1) ----------------------------------
  (define (ssa-var n)
    (define v (tree-attr n 'var #f))
    (and v (Tree? v) v))
  (define (align-of n)
    (define v (let ([v (ssa-var n)]) (and v (or (not (var-p v)) (not (tree-attr v 'ignored #f))) v)))
    (or (and v (tree-attr v 'align #f)) (type-attr st (tree-type n) 'align #f)))
  (define (can-coalesce? a b)
    (define t1 (tree-type a)) (define t2 (tree-type b))
    (or (eqv? t1 t2)
        (and (equal? (align-of a) (align-of b))
             (types-compatible-p st t1 t2))))

  ;; ---- uncprop_into_successor_phis ----------------------------------
  (define (into-successor-phis! bb)
    (for ([dest (in-list (succs bb))])
      (define phis (mfn-phis m dest))
      (unless (null? phis)
        (define eq (hash-ref aux (cons bb dest) #f))
        (when eq (record-equiv! (cdr eq) (car eq)))
        (for ([pid (in-list phis)])
          (define ph (mfn-stmt m pid))
          (define arg (phi-arg-for-pred ph bb))
          (define res (gphi-result ph))
          (unless (and (not (invariant? arg)) (can-coalesce? arg res))
            (define p (entry arg))
            (define equiv (and p (findf (lambda (n) (can-coalesce? n res)) (mcdr p))))
            (when equiv
              (define args*
                (for/pvector ([a (in-pvector (gphi-args ph))])
                  (if (= (car a) bb) (cons bb equiv) a)))
              (mfn-replace! m pid (phi-set-args ph args*)))))
        (when eq (remove-equivalence! (cdr eq))))))

  ;; single_pred_edge_ignoring_loop_edges (bb, false): the source
  (define (single-pred-ignoring-loop-edges bb)
    (let loop ([ps (pvector->list (cfg-preds cfg bb))] [found #f])
      (cond
        [(null? ps) found]
        [(dominated-by? (car ps) bb) (loop (cdr ps) found)]
        [found #f]
        [else (loop (cdr ps) (car ps))])))

  ;; ---- the dominator walk -------------------------------------------
  (let walk ([bb ENTRY])
    (define parent (idom bb))
    (define eq
      (and parent
           (let ([src (single-pred-ignoring-loop-edges bb)])
             (and src (= src parent) (hash-ref aux (cons src bb) #f)))))
    (when eq (record-equiv! (cdr eq) (car eq)))
    (into-successor-phis! bb)
    (for ([k (in-list (dom-kids bb))]) (walk k))
    (when eq (remove-equivalence! (cdr eq))))

  (values (mfn->gcfg m) st))
