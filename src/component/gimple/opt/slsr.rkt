#lang racket/base

;; ============================================================
;; opt: pass_strength_reduction (gcc/gimple-ssa-strength-reduction.cc)
;; ============================================================
;;
;; (slsr-pass st fndecl cfg) -> (values cfg st)
;;
;; 1. find_candidates_dom_walker: in dominator order (children by RPO),
;;    the PHIs, memory references and integral / pointer assignments
;;    become candidates (slsr_process_phi / _ref / _mul / _add / _neg /
;;    _cast / _copy), each with a basis: the latest dominating candidate
;;    of the same kind, base, stride and types (find_basis_for_candidate,
;;    also through a phi that hides it).
;; 2. analyze_candidates_and_replace: each tree of candidates rooted at
;;    one without a basis is replaced as GCC does: chains of CAND_REFs
;;    (replace_refs), known strides (replace_uncond_cands_and_
;;    profitable_phis) and SSA-name strides (record_increments,
;;    analyze_increments, insert_initializers,
;;    replace_profitable_candidates).
;; 3. GCC 15: simple_dce_from_worklist on the replaced right-hand sides.
;;
;; Version differences: the index arithmetic is widest_int (576 bits on
;; aarch64) up to GCC 13 and offset_int (128 bits) from GCC 14; the
;; simple DCE is GCC 15 only.  flag_expensive_optimizations is off at
;; -O1, so the alternative bases of CAND_REFs are not used.
;;
;; Costs come from target-costs.rkt (expmed: mult_by_coeff_cost with its
;; alg_hash, add / neg / mul / convert costs); optimize_bb_for_speed_p is
;; maybe_hot_bb_p over the block counts and the function's frequency
;; (cold, hot, noreturn, main).
;;
;; Statements inserted on edges (create_add_on_incoming_edge) are
;; committed at the end (gsi_commit_edge_inserts) where
;; gimple_find_edge_insert_loc puts them; an edge that would have to be
;; split raises an error.  replace_ref's get_object_alignment_1 knows no
;; pointer alignment info (SSA_NAME_PTR_INFO is not modelled), takes
;; TYPE_ALIGN for a decl's DECL_ALIGN, and raises an error where an
;; aligned access type would be needed.
;;
;; The candidate statements are mfn ids with a generation:
;; gsi_replace starts a new generation (the old statement leaves its
;; block), gimple_assign_set_rhs_with_ops does not.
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
         (only-in "../gimplify.rkt" is-gimple-val)
         (only-in "range-info.rkt" range-info)
         "irange.rkt"
         "ssa-ops.rkt"
         "mfn.rkt"
         "generic-fold.rkt"
         (only-in "tree-affine.rkt" get-inner-reference)
         "target-costs.rkt"
         (only-in "simplify.rkt" fold-stmt-no-follow))

(provide slsr-pass)

(define COST-NEUTRAL 0)
(define COST-INFINITE 1000)
(define MAX-SPREAD 16)
(define MAX-INCR-VEC-LEN 16)
(define PARAM-MAX-SLSR-CAND-SCAN 50)
(define PARAM-HOT-BB-FREQUENCY-FRACTION 1000)

;; slsr_cand_d; KIND is 'mult 'add 'ref or 'phi; SID / GEN the statement
(struct cand (num kind base stride index ctype stype def-phi
              [sid #:mutable] [gen #:mutable]
              [next-interp #:mutable] [first-interp #:mutable] [basis #:mutable]
              [dependent #:mutable] [sibling #:mutable] [dead-savings #:mutable]
              [visited #:mutable] [cached-basis #:mutable]))
;; incr_info_d
(struct incr ([incr #:mutable] [count #:mutable] [cost #:mutable] [initializer #:mutable] [init-bb #:mutable]))

(define (slsr-pass st0 fndecl cfg0)
  (define cfg (cfg-clear-messages cfg0))
  (define m (gcfg->mfn cfg))
  (define dom (compute-dom (pvector-cons-left (pvector-cons-left (cfg-bbs cfg) EXIT) ENTRY) ENTRY
                           (lambda (i) (for/pvector ([e (in-pvector (cfg-succs cfg i))]) (GEdge-dest e)))))
  (define-values (loops _back) (find-loops cfg dom))
  (define-values (cfg1 st1)
    (with-gs (gs-set-fndecl st0 fndecl)
      (lambda ()
        (run! m cfg dom loops fndecl)
        (mfn->gcfg m))))
  (values cfg1 st1))

(define (run! m cfg dom loops fndecl)
  (define st (gs))
  (define major (gcc-major-version st))
  (define prec (if (>= major 14) 128 576))      ; offset_int / widest_int

  ;; ---- wide integers ------------------------------------------------
  (define (wrap v)
    (define u (bitwise-and v (sub1 (arithmetic-shift 1 prec))))
    (if (bitwise-bit-set? u (sub1 prec)) (- u (arithmetic-shift 1 prec)) u))
  ;; wi::to_offset / wi::to_widest: the constant extended by its type's sign
  (define (to-wide t)
    (define ty (tree-type t)) (define p (ty-prec ty))
    (define u (bitwise-and (icst-val t) (sub1 (arithmetic-shift 1 p))))
    (wrap (if (or (ty-uns? ty) (not (bitwise-bit-set? u (sub1 p)))) u (- u (arithmetic-shift 1 p)))))
  (define (fits-type? v ty) (and (>= v (ty-min ty)) (<= v (ty-max ty))))
  (define (fits-shwi? v) (<= (- (arithmetic-shift 1 63)) v (sub1 (arithmetic-shift 1 63))))
  (define (cst-fits-shwi? t) (and (icst? t) (fits-shwi? (to-wide t))))
  (define (integer-onep t) (and (icst? t) (= 1 (to-wide t))))
  (define (int-type) (integer-type st))       ; integer_type_node
  (define (integer-one) (icst (int-type) 1))
  (define (szt) (sizetype st))
  (define (types-compat? a b) (types-compatible-p (gs) a b))

  ;; ---- the CFG ------------------------------------------------------
  (define (dominated-by? a b)
    (define ia (dom-index dom a)) (define ib (dom-index dom b))
    (and ia ib (dom-dominates? dom ib ia)))
  (define (ncd a b) (dom-node dom (dom-nearest-common-dominator dom (dom-index dom a) (dom-index dom b))))
  (define (loop-father bb) (or (loop-of loops bb) 'root))
  (define entry-succ (GEdge-dest (pvector-first (cfg-succs cfg ENTRY))))
  (define (preorder bb)
    (cons bb (append* (for/list ([k (in-pvector (dom-children-nodes dom bb))]) (preorder k)))))

  ;; optimize_bb_for_speed_p: maybe_hot_bb_p with a guessed profile
  (define attrs (let ([a (tree-attr fndecl 'attributes #f)]) (if (list? a) a '())))
  (define frequency
    (cond
      [(member "cold" attrs) 'unlikely]
      [(member "hot" attrs) 'hot]
      [(not (zero? (bitwise-and (decl-ecf-flags st fndecl) ECF-NORETURN))) 'once]
      [(equal? (tree-attr fndecl 'name #f) "main") 'once]
      [else 'normal]))
  (define entry-count (prof-count cfg ENTRY))
  (define (maybe-hot-bb? bb)
    (define count (prof-count cfg bb))
    (cond
      [(not count) #t]
      [(prof-count-zero? cfg bb) #f]
      [(eq? frequency 'unlikely) #f]
      [(eq? frequency 'hot) #t]
      [(and (eq? frequency 'once) entry-count (< count (quotient (+ (* entry-count 2) 1) 3))) #f]
      [(and entry-count (< (* count PARAM-HOT-BB-FREQUENCY-FRACTION) entry-count)) #f]
      [else #t]))
  (define (speed-bb? bb)
    (and (not (eq? frequency 'unlikely)) (not (prof-count-zero? cfg bb)) (maybe-hot-bb? bb)))

  ;; ---- statements ---------------------------------------------------
  (define gens (make-hasheqv))                  ; sid -> generation
  (define (gen-of sid) (hash-ref gens sid 0))
  (define (cstmt c) (mfn-stmt m (cand-sid c)))
  (define (replaced? c) (or (not (mfn-live? m (cand-sid c))) (not (= (cand-gen c) (gen-of (cand-sid c))))))
  (define (cbb c) (mfn-bb m (cand-sid c)))
  (define (same-stmt? a b) (and (= (cand-sid a) (cand-sid b)) (= (cand-gen a) (cand-gen b))))
  (define (lhs-of c) (gassign-lhs (cstmt c)))
  (define (mode-of t) (machine-mode-of t))

  ;; ---- the candidate table ------------------------------------------
  (define cands (make-hasheqv))                 ; cand_vec (0 is NULL)
  (define ncands 1)
  (define (lookup i) (and i (not (zero? i)) (hash-ref cands i)))
  (define stmt-map (make-hash))                 ; (sid . gen) -> cand
  (define (add-cand-for-stmt! sid c) (hash-set! stmt-map (cons sid (gen-of sid)) c))
  ;; base_cand_from_table: CAND_ADD / MULT / PHI only
  (define (base-cand-from-table name)
    (define id (mfn-def m name))
    (define c (and id (hash-ref stmt-map (cons id (gen-of id)) #f)))
    (and c (not (eq? (cand-kind c) 'ref)) c))
  (define (cand-of-phi id) (hash-ref stmt-map (cons id (gen-of id))))
  ;; base_cand_map: base -> chain (head first, then the newest)
  (define base-map '())                          ; list of (mcons base chain)
  (define (chain-of base) (let ([e (findf (lambda (e) (operand-equal? (mcar e) base)) base-map)]) (if e (mcdr e) '())))
  (define (record-potential-basis! c base)
    (define e (findf (lambda (e) (operand-equal? (mcar e) base)) base-map))
    (cond
      [e (set-mcdr! e (list* (car (mcdr e)) c (cdr (mcdr e))))]
      [else (set! base-map (append base-map (list (mcons base (list c)))))]))

  ;; find_phi_def
  (define (find-phi-def base)
    (cond
      [(not (ssa-name? base)) 0]
      [else (define c (base-cand-from-table base)) (if (and c (eq? (cand-kind c) 'phi)) (cand-num c) 0)]))

  ;; uses_consumed_by_stmt
  (define (uses-consumed-by? name sid [recurse 0])
    (for/and ([u (in-list (mfn-imm-uses m name))] #:unless (= u sid))
      (define g (mfn-stmt m u))
      (and (gassign? g) (ssa-name? (gassign-lhs g)) (< recurse 10)
           (uses-consumed-by? (gassign-lhs g) sid (add1 recurse)))))

  ;; find_basis_for_base_expr
  (define (find-basis-for-base-expr c base)
    (for/fold ([basis #f]) ([one (in-list (chain-of base))] [i (in-range PARAM-MAX-SLSR-CAND-SCAN)])
      (cond
        [(or (not (eq? (cand-kind one) (cand-kind c)))
             (same-stmt? one c)
             (not (operand-equal? (cand-stride one) (cand-stride c)))
             (not (types-compat? (cand-ctype one) (cand-ctype c)))
             (not (types-compat? (cand-stype one) (cand-stype c)))
             (not (dominated-by? (cbb c) (cbb one))))
         basis]
        [(or (not basis) (< (cand-num basis) (cand-num one))) one]
        [else basis])))
  ;; find_basis_for_candidate
  (define (find-basis-for-candidate! c)
    (define basis0 (find-basis-for-base-expr c (cand-base c)))
    (define basis
      (cond
        [(and (not basis0) (not (zero? (cand-def-phi c))))
         (define phi-cand (lookup (cand-def-phi c)))
         (define b (find-basis-for-base-expr c (cand-base phi-cand)))
         (cond
           [(not b) #f]
           [else
            (define phi-bb (cbb phi-cand)) (define basis-bb (cbb b))
            (define b* (if (or (= phi-bb basis-bb) (not (dominated-by? phi-bb basis-bb))) #f b))
            (define feeding-var (gphi-result (cstmt phi-cand)))
            (when (and b* (uses-consumed-by? feeding-var (cand-sid c)))
              (set-cand-dead-savings! c (+ (cand-dead-savings c) (cand-dead-savings phi-cand))))
            b*])]
        [else basis0]))
    (cond
      [basis
       (set-cand-sibling! c (cand-dependent basis))
       (set-cand-dependent! basis (cand-num c))
       (cand-num basis)]
      [else 0]))

  ;; alloc_cand_and_find_basis
  (define (alloc-cand! kind sid base index stride ctype stype savings)
    (define c (cand ncands kind base stride index ctype stype (if (eq? kind 'mult) (find-phi-def base) 0)
                    sid (gen-of sid) 0 ncands 0 0 0 savings 0 #f))
    (hash-set! cands ncands c)
    (set! ncands (add1 ncands))
    (set-cand-basis! c (if (eq? kind 'phi) 0 (find-basis-for-candidate! c)))
    (record-potential-basis! c base)
    c)

  ;; stmt_cost
  (define (stmt-cost sid speed)
    (define g (mfn-stmt m sid))
    (define mode (mode-of (tree-type (gassign-lhs g))))
    (case (gassign-code g)
      [(mult_expr)
       (define r2 (gassign-rhs2 g))
       (if (cst-fits-shwi? r2) (mult-by-coeff-cost (to-wide r2) mode speed) (mul-cost speed mode))]
      [(plus_expr pointer_plus_expr minus_expr) (add-cost speed mode)]
      [(negate_expr) (neg-cost speed mode)]
      [(nop_expr convert_expr) (convert-cost mode (mode-of (tree-type (gassign-rhs1 g))) speed)]
      [(ssa_name) 0]
      [else (error 'slsr "stmt_cost of ~a" (gassign-code g))]))

  ;; ---- candidate discovery ------------------------------------------

  ;; slsr_process_phi
  (define (process-phi! id speed)
    (define phi (mfn-stmt m id))
    (define cand-loop (loop-father (mfn-bb m id)))
    (let/ec return
      (define-values (arg0-base savings)
        (for/fold ([arg0 #f] [savings 0]) ([a (in-pvector (gphi-args phi))] [i (in-naturals)])
          (define arg (cdr a))
          (unless (ssa-name? arg) (return (void)))
          (define arg-cand0 (base-cand-from-table arg))
          (define-values (derived arg-bb sav)
            (cond
              [arg-cand0
               (define arg-cand
                 (let loop ([c arg-cand0])
                   (cond
                     [(memq (cand-kind c) '(add phi)) c]
                     [(zero? (cand-next-interp c)) (return (void))]
                     [else (loop (lookup (cand-next-interp c)))])))
               (unless (integer-onep (cand-stride arg-cand)) (return (void)))
               (define s
                 (if (uses-consumed-by? arg id)
                     (if (eq? (cand-kind arg-cand) 'phi) (cand-dead-savings arg-cand) (stmt-cost (cand-sid arg-cand) speed))
                     0))
               (values (cand-base arg-cand) (cbb arg-cand) s)]
              [(ssa-default-def? arg) (values arg entry-succ 0)]
              [else (values #f #f 0)]))
          (unless (and arg-bb (eq? (loop-father arg-bb) cand-loop)) (return (void)))
          (cond
            [(= i 0) (values derived (+ savings sav))]
            [(not (operand-equal? derived arg0)) (return (void))]
            [else (values arg0 (+ savings sav))])))
      (define c (alloc-cand! 'phi id arg0-base 0 (integer-one) (tree-type arg0-base) (szt) savings))
      (add-cand-for-stmt! id c)))

  ;; backtrace_base_for_ref: (values base index)
  (define (backtrace-base-for-ref base0)
    (define b1 (gf-strip-nops base0))
    (define b (if (and (memq (tree-code b1) '(nop_expr convert_expr))
                       (legal-cast-p-1 (tree-type b1) (tree-type (tree-operand b1 0))))
                  (get-unwidened b1)
                  b1))
    (cond
      [(not (ssa-name? b)) (values base0 0)]
      [else
       (let loop ([bc (base-cand-from-table b)])
         (cond
           [(or (not bc) (eq? (cand-kind bc) 'phi)) (values base0 0)]
           [(and (eq? (cand-kind bc) 'add) (= 1 (cand-index bc)) (icst? (cand-stride bc)))
            (values (cand-base bc) (to-wide (cand-stride bc)))]
           [(and (eq? (cand-kind bc) 'add) (icst? (cand-stride bc)) (integer-onep (cand-stride bc)))
            (values (cand-base bc) (cand-index bc))]
           [else (loop (lookup (cand-next-interp bc)))]))]))
  ;; get_unwidened (EXP, NULL): the narrowest operand behind widening conversions
  (define (get-unwidened e)
    (let loop ([e e])
      (define inner (tree-operand e 0))
      (if (and (memq (tree-code e) '(nop_expr convert_expr))
               (<= (ty-prec (tree-type inner)) (ty-prec (tree-type e))))
          (if (memq (tree-code inner) '(nop_expr convert_expr)) (loop inner) inner)
          e)))

  ;; restructure_reference: (values base offset index type) or #f
  (define (restructure-reference base offset index)
    (cond
      [(or (not base) (not offset) (not (eq? (tree-code base) 'mem_ref))
           (not (eq? (tree-code offset) 'mult_expr)) (not (icst? (tree-operand offset 1)))
           (not (zero? (modulo index 8))))
       #f]
      [else
       (define t1 (tree-operand base 0))
       ;; mem_ref_offset: the offset read as signed
       (define c1 (let* ([t (tree-operand base 1)] [p (ty-prec (tree-type t))] [u (bitwise-and (icst-val t) (sub1 (arithmetic-shift 1 p)))])
                    (if (bitwise-bit-set? u (sub1 p)) (- u (arithmetic-shift 1 p)) u)))
       (define type (tree-type (tree-operand base 1)))
       (define mult-op0 (tree-operand offset 0))
       (define c3 (to-wide (tree-operand offset 1)))
       (define-values (t2 c2)
         (case (tree-code mult-op0)
           [(plus_expr) (if (icst? (tree-operand mult-op0 1)) (values (tree-operand mult-op0 0) (to-wide (tree-operand mult-op0 1))) (values #f #f))]
           [(minus_expr) (if (icst? (tree-operand mult-op0 1)) (values (tree-operand mult-op0 0) (- (to-wide (tree-operand mult-op0 1)))) (values #f #f))]
           [else (values mult-op0 0)]))
       (cond
         [(not t2) #f]
         [else
          (define c4 (arithmetic-shift index -3))
          (define-values (t2* c5) (backtrace-base-for-ref t2))
          (list t1 (gf-build2 'mult_expr (szt) (gf-convert (szt) t2*) (icst (szt) c3))
                (wrap (+ c1 (* c2 c3) c4 (* c5 c3))) type)])]))

  ;; slsr_process_ref
  (define (process-ref! id)
    (define g (mfn-stmt m id))
    (define ref (if (stmt-vdef g) (gassign-lhs g) (gassign-rhs1 g)))
    (unless (or (not (handled-component-p ref))
                (eq? (tree-code ref) 'bit_field_ref)
                (and (eq? (tree-code ref) 'component_ref) (tree-attr (tree-operand ref 1) 'bit-field #f)))
      (let loop ([e ref])
        (when (handled-component-p e)
          (unless (memq (tree-code e) '(component_ref array_ref))
            (error 'slsr "slsr_process_ref: get_inner_reference of ~a is not ported" (tree-code e)))
          (loop (tree-operand e 0))))
      (define-values (base bitpos offset) (get-inner-reference ref))
      (define r (restructure-reference base offset bitpos))
      (when r
        ;; R: (base offset index type)
        (add-cand-for-stmt! id (alloc-cand! 'ref id (car r) (caddr r) (cadr r) (cadddr r) (szt) 0)))))

  ;; create_mul_ssa_cand
  (define (create-mul-ssa-cand! sid base-in stride-in speed)
    (define-values (base index stride ctype stype savings)
      (let loop ([bc (base-cand-from-table base-in)])
        (cond
          [(or (not bc) (eq? (cand-kind bc) 'phi)) (values #f #f #f #f #f 0)]
          [(and (eq? (cand-kind bc) 'mult) (integer-onep (cand-stride bc)))
           (values (cand-base bc) (cand-index bc) stride-in (cand-ctype bc) (tree-type stride-in)
                   (if (mfn-single-use? m base-in) (+ (cand-dead-savings bc) (stmt-cost (cand-sid bc) speed)) 0))]
          [(and (eq? (cand-kind bc) 'add) (icst? (cand-stride bc)))
           (values (cand-base bc) (wrap (* (cand-index bc) (to-wide (cand-stride bc)))) stride-in (cand-ctype bc) (tree-type stride-in)
                   (if (mfn-single-use? m base-in) (+ (cand-dead-savings bc) (stmt-cost (cand-sid bc) speed)) 0))]
          [else (loop (lookup (cand-next-interp bc)))])))
    (if base
        (alloc-cand! 'mult sid base index stride ctype stype savings)
        (alloc-cand! 'mult sid base-in 0 stride-in (tree-type base-in) (tree-type stride-in) 0)))

  ;; create_mul_imm_cand
  (define (create-mul-imm-cand! sid base-in stride-in speed)
    (define (sav bc) (if (mfn-single-use? m base-in) (+ (cand-dead-savings bc) (stmt-cost (cand-sid bc) speed)) 0))
    (define-values (base index stride ctype savings)
      (let loop ([bc (base-cand-from-table base-in)])
        (cond
          [(or (not bc) (eq? (cand-kind bc) 'phi)) (values #f #f #f #f 0)]
          [(and (eq? (cand-kind bc) 'mult) (icst? (cand-stride bc))
                (let ([temp (wrap (* (to-wide (cand-stride bc)) (to-wide stride-in)))]) (fits-type? temp (tree-type stride-in))))
           (define temp (wrap (* (to-wide (cand-stride bc)) (to-wide stride-in))))
           (values (cand-base bc) (cand-index bc) (icst (tree-type stride-in) temp) (cand-ctype bc) (sav bc))]
          [(and (eq? (cand-kind bc) 'mult) (icst? (cand-stride bc)))
           ;; the product does not fit: no propagation from this interpretation
           (loop (lookup (cand-next-interp bc)))]
          [(and (eq? (cand-kind bc) 'add) (integer-onep (cand-stride bc)))
           (values (cand-base bc) (cand-index bc) stride-in (cand-ctype bc) (sav bc))]
          [(and (eq? (cand-kind bc) 'add) (= 1 (cand-index bc)) (icst? (cand-stride bc)))
           (values (cand-base bc) (to-wide (cand-stride bc)) stride-in (cand-ctype bc) (sav bc))]
          [else (loop (lookup (cand-next-interp bc)))])))
    (if base
        (alloc-cand! 'mult sid base index stride ctype (szt) savings)
        (alloc-cand! 'mult sid base-in 0 stride-in (tree-type base-in) (szt) 0)))

  ;; slsr_process_mul
  (define (process-mul! sid rhs1 rhs2 speed)
    (cond
      [(and (ssa-name? rhs2) (ssa-name=? rhs1 rhs2)) (void)]
      [(ssa-name? rhs2)
       (define c (create-mul-ssa-cand! sid rhs1 rhs2 speed))
       (add-cand-for-stmt! sid c)
       (define c2 (create-mul-ssa-cand! sid rhs2 rhs1 speed))
       (set-cand-next-interp! c (cand-num c2))
       (set-cand-first-interp! c2 (cand-num c))]
      [(and (icst? rhs2) (not (integer-zerop rhs2)))
       (add-cand-for-stmt! sid (create-mul-imm-cand! sid rhs1 rhs2 speed))]
      [else (void)]))

  ;; create_add_ssa_cand
  (define (create-add-ssa-cand! sid base-in addend-in subtract? speed)
    (define (stype-of a) (if (icst? a) (szt) (tree-type a)))
    (define-values (base index stride ctype stype savings)
      (let/ec found
        ;; a multiply-immediate feeding the add
        (let loop ([ac (base-cand-from-table addend-in)])
          (when (and ac (not (eq? (cand-kind ac) 'phi)))
            (when (and (eq? (cand-kind ac) 'mult) (zero? (cand-index ac)) (icst? (cand-stride ac)))
              (define idx (to-wide (cand-stride ac)))
              (found base-in (if subtract? (wrap (- idx)) idx) (cand-base ac) (tree-type base-in) (cand-ctype ac)
                     (if (mfn-single-use? m addend-in) (+ (cand-dead-savings ac) (stmt-cost (cand-sid ac) speed)) 0)))
            (loop (lookup (cand-next-interp ac)))))
        (let loop ([bc (base-cand-from-table base-in)])
          (when (and bc (not (eq? (cand-kind bc) 'phi)))
            (cond
              [(and (eq? (cand-kind bc) 'add)
                    (or (zero? (cand-index bc)) (operand-equal? (cand-stride bc) (icst (int-type) 0))))
               (found (cand-base bc) (if subtract? -1 1) addend-in (cand-ctype bc) (stype-of addend-in)
                      (if (mfn-single-use? m base-in) (+ (cand-dead-savings bc) (stmt-cost (cand-sid bc) speed)) 0))]
              [subtract?
               (let sloop ([sc (base-cand-from-table addend-in)])
                 (when (and sc (not (eq? (cand-kind sc) 'phi)))
                   (when (and (eq? (cand-kind sc) 'mult) (zero? (cand-index sc)) (icst? (cand-stride sc)))
                     (found base-in (wrap (- (to-wide (cand-stride sc)))) (cand-base sc) (tree-type base-in) (cand-ctype sc)
                            (if (mfn-single-use? m addend-in) (+ (cand-dead-savings sc) (stmt-cost (cand-sid sc) speed)) 0)))
                   (sloop (lookup (cand-next-interp sc)))))]
              [else (void)])
            (loop (lookup (cand-next-interp bc)))))
        (values #f #f #f #f #f 0)))
    (if base
        (alloc-cand! 'add sid base index stride ctype stype savings)
        (alloc-cand! 'add sid base-in (if subtract? -1 1) addend-in (tree-type base-in) (stype-of addend-in) 0)))

  ;; wi::multiple_of_p (X, Y, SIGN): the quotient or #f
  (define (multiple-of x y uns?)
    (define (u v) (bitwise-and v (sub1 (arithmetic-shift 1 prec))))
    (cond
      [(zero? y) #f]
      [uns? (and (zero? (remainder (u x) (u y))) (wrap (quotient (u x) (u y))))]
      [else (and (zero? (remainder x y)) (wrap (quotient x y)))]))

  ;; create_add_imm_cand
  (define (create-add-imm-cand! sid base-in index-in speed)
    (define-values (kind base index stride ctype stype savings)
      (let loop ([bc (base-cand-from-table base-in)])
        (cond
          [(or (not bc) (eq? (cand-kind bc) 'phi)) (values 'add #f #f #f #f #f 0)]
          [(and (icst? (cand-stride bc))
                (multiple-of index-in (to-wide (cand-stride bc)) (ty-uns? (tree-type (cand-stride bc)))))
           => (lambda (multiple)
                (values (cand-kind bc) (cand-base bc) (wrap (+ (cand-index bc) multiple)) (cand-stride bc) (cand-ctype bc) (cand-stype bc)
                        (if (mfn-single-use? m base-in) (+ (cand-dead-savings bc) (stmt-cost (cand-sid bc) speed)) 0)))]
          [else (loop (lookup (cand-next-interp bc)))])))
    (if base
        (alloc-cand! kind sid base index stride ctype stype savings)
        (alloc-cand! 'add sid base-in index-in (integer-one) (tree-type base-in) (szt) 0)))

  ;; slsr_process_add
  (define (process-add! sid rhs1 rhs2 speed)
    (define subtract? (eq? (gassign-code (mfn-stmt m sid)) 'minus_expr))
    (cond
      [(ssa-name? rhs2)
       (define c (and (not (ty-ptr? (tree-type rhs2)))
                      (let ([c (create-add-ssa-cand! sid rhs1 rhs2 subtract? speed)]) (add-cand-for-stmt! sid c) c)))
       (unless (or (operand-equal? rhs1 rhs2) subtract?)
         (unless (ty-ptr? (tree-type rhs1))
           (define c2 (create-add-ssa-cand! sid rhs2 rhs1 #f speed))
           (cond
             [c (set-cand-next-interp! c (cand-num c2)) (set-cand-first-interp! c2 (cand-num c))]
             [else (add-cand-for-stmt! sid c2)])))]
      [(icst? rhs2)
       (define idx (to-wide rhs2))
       (add-cand-for-stmt! sid (create-add-imm-cand! sid rhs1 (if subtract? (wrap (- idx)) idx) speed))]
      [else (void)]))

  ;; slsr_process_neg
  (define (process-neg! sid rhs1 speed)
    (add-cand-for-stmt! sid (create-mul-imm-cand! sid rhs1 (icst (int-type) -1) speed)))

  ;; legal_cast_p_1 / legal_cast_p
  (define (legal-cast-p-1 lhs-type rhs-type)
    (define ls (ty-prec lhs-type)) (define rs (ty-prec rhs-type))
    (define lw (and (ty-int? lhs-type) (not (ty-ptr? lhs-type)) (ty-wraps? lhs-type)))
    (define rw (and (ty-int? rhs-type) (not (ty-ptr? rhs-type)) (ty-wraps? rhs-type)))
    (not (or (< ls rs) (and rw (not lw)) (and rw lw (not (= rs ls))))))
  (define (legal-cast? g rhs)
    (and (gassign? g) (memq (gassign-code g) '(nop_expr convert_expr))
         (legal-cast-p-1 (tree-type (gassign-lhs g)) (tree-type rhs))))

  ;; slsr_process_cast / slsr_process_copy
  (define (process-cast-or-copy! sid rhs1 speed cast?)
    (define g (mfn-stmt m sid))
    (when (or (not cast?) (legal-cast? g rhs1))
      (define bc0 (base-cand-from-table rhs1))
      (define c
        (cond
          [(and bc0 (not (eq? (cand-kind bc0) 'phi)))
           (let loop ([bc bc0] [first #f] [last #f])
             (cond
               [(not bc) last]
               [else
                (define savings (if (mfn-single-use? m rhs1) (+ (cand-dead-savings bc) (stmt-cost (cand-sid bc) speed)) 0))
                (define c (alloc-cand! (cand-kind bc) sid (cand-base bc) (cand-index bc) (cand-stride bc)
                                       (if cast? (tree-type (gassign-lhs g)) (cand-ctype bc)) (cand-stype bc) savings))
                (define first* (or first c))
                (unless (eq? first* c) (set-cand-first-interp! c (cand-num first*)))
                (loop (lookup (cand-next-interp bc)) first* c)]))]
          [else
           (define ctype (if cast? (tree-type (gassign-lhs g)) (tree-type rhs1)))
           (define c (alloc-cand! 'add sid rhs1 0 (integer-one) ctype (szt) 0))
           (define c2 (alloc-cand! 'mult sid rhs1 0 (integer-one) ctype (szt) 0))
           (set-cand-next-interp! c (cand-num c2))
           (set-cand-first-interp! c2 (cand-num c))
           c]))
      (add-cand-for-stmt! sid c)))

  ;; find_candidates_dom_walker
  (for ([bb (in-list (preorder entry-succ))])
    (define speed (speed-bb? bb))
    (for ([id (in-list (mfn-phis m bb))]) (process-phi! id speed))
    (for ([id (in-list (mfn-stmts m bb))])
      (define g (mfn-stmt m id))
      (cond
        [(and (stmt-vuse g) (gassign-single-p st g)) (process-ref! id)]
        [(and (gassign? g) (let ([t (tree-type (gassign-lhs g))]) (or (ty-int? t) (ty-ptr? t))))
         (define code (gassign-code g))
         (define r1 (gassign-rhs1 g)) (define r2 (gassign-rhs2 g))
         (when (ssa-name? r1)
           (case code
             [(mult_expr) (process-mul! id r1 r2 speed)]
             [(plus_expr pointer_plus_expr minus_expr) (process-add! id r1 r2 speed)]
             [(negate_expr) (process-neg! id r1 speed)]
             [(nop_expr convert_expr) (process-cast-or-copy! id r1 speed #t)]
             [(ssa_name) (process-cast-or-copy! id r1 speed #f)]
             [else (void)]))]
        [else (void)])))

  ;; ---- replacement --------------------------------------------------
  (define sdce (box intbits-empty))
  (define (mark-sdce! t) (when (and (>= major 15) (ssa-name? t)) (set-box! sdce (intbits-set (unbox sdce) (ssa-name-version t)))))
  (define address-arithmetic? #f)
  (define incr-vec (make-vector MAX-INCR-VEC-LEN #f))
  (define incr-vec-len 0)

  (define (new-slsr-name type)
    (let-values ([(n s) (make-ssa-name (gs) type #:name "slsr")]) (gs! s) n))
  (define (build-assign loc lhs code a b)
    (gassign loc (hasheq) lhs code a b #f))

  ;; gsi_insert_on_edge, committed by commit-edge-inserts!
  (define edge-inserts '())                     ; ((src . dest) . stmts), newest first
  (define (insert-on-edge! src dest g)
    (define k (cons src dest))
    (define e (assoc k edge-inserts))
    (if e
        (set! edge-inserts (for/list ([x (in-list edge-inserts)]) (if (equal? (car x) k) (cons k (append (cdr x) (list g))) x)))
        (set! edge-inserts (cons (cons k (list g)) edge-inserts))))
  ;; gsi_commit_edge_inserts: the entry edge, then each block's successors
  ;; in block order; gimple_find_edge_insert_loc without edge splitting
  (define (commit-edge-inserts!)
    (define order (cons (cons ENTRY entry-succ)
                        (for*/list ([bb (in-pvector (cfg-bbs cfg))] [e (in-pvector (cfg-succs cfg bb))]) (cons bb (GEdge-dest e)))))
    (for ([k (in-list order)])
      (define e (assoc k edge-inserts))
      (when e
        (define src (car k)) (define dest (cdr k)) (define gs* (cdr e))
        (cond
          [(and (= 1 (pvector-length (cfg-preds cfg dest))) (null? (mfn-phis m dest)) (not (= dest EXIT)))
           (define first (for/first ([id (in-list (mfn-stmts m dest))] #:unless (glabel? (mfn-stmt m id))) id))
           (if first
               (for ([g (in-list gs*)]) (mfn-insert-before! m first g))
               (for ([g (in-list gs*)]) (mfn-append! m dest g)))]
          [(and (= 1 (pvector-length (cfg-succs cfg src))) (not (= src ENTRY))
                (let ([ed (find-edge cfg src dest)]) (not (and ed (edge-flag? ed EDGE-COMPLEX)))))
           (define last (mfn-last m src))
           (cond
             [(or (not last) (not (stmt-ends-bb? (mfn-stmt m last)))) (for ([g (in-list gs*)]) (mfn-append! m src g))]
             [(greturn? (mfn-stmt m last)) (error 'slsr "inserting on edge ~a->~a needs a split" src dest)]
             [else (for ([g (in-list gs*)]) (mfn-insert-before! m last g))])]
          [else (error 'slsr "inserting on edge ~a->~a needs a split (split_edge is not ported)" src dest)]))))

  ;; force_gimple_operand_gsi (EXPR, true, NULL, true, GSI_SAME_STMT) before
  ;; statement SID: useless conversions stripped at each level, each new
  ;; assignment folded (maybe_fold_stmt)
  (define (force-val-before! sid e0)
    (define (val! x0)
      (define x (strip-useless-type-conversion (gs) x0))
      (cond
        [(is-gimple-val (gs) x) x]
        [else
         (define r (make-tree (tree-code x) #:type (tree-type x)
                              #:ops (for/list ([i (in-range (tree-operand-length x))]) (val! (tree-operand x i)))))
         (define n (let-values ([(n s) (make-ssa-name (gs) (tree-type x))]) (gs! s) n))
         (define g (case (gimple-rhs-class (gs) (tree-code r))
                     [(single) (gassign #f (hasheq) n (tree-code r) r #f #f)]
                     [(unary) (gassign #f (hasheq) n (tree-code r) (tree-operand r 0) #f #f)]
                     [else (gassign #f (hasheq) n (tree-code r) (tree-operand r 0) (tree-operand r 1) #f)]))
         (mfn-insert-before! m sid (fold-stmt-no-follow (gs) g))
         n]))
    (if (is-gimple-val (gs) e0) e0 (val! e0)))
  (define (copy-or-cast-rhs lhs rhs)
    (if (useless-type-conversion-p (gs) (tree-type lhs) (tree-type rhs)) 'ssa_name 'nop_expr))

  ;; the statement of C changed in place (gimple_assign_set_rhs_with_ops)
  (define (set-rhs! c code a b)
    (define g (cstmt c))
    (mfn-replace! m (cand-sid c) (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) code a b #f)))
  ;; gsi_replace: a new statement; the interpretations reached from C's
  ;; first follow it, the others are left with the old one
  (define (replace-stmt! c new)
    (define sid (cand-sid c))
    (define old-gen (gen-of sid))
    (define chain (let loop ([cc (lookup (cand-first-interp c))])
                    (if cc (cons cc (loop (lookup (cand-next-interp cc)))) '())))
    (mfn-replace! m sid new)
    (hash-set! gens sid (add1 old-gen))
    (for ([cc (in-list chain)]) (set-cand-gen! cc (add1 old-gen))))

  ;; phi_dependent_cand_p / cand_increment / cand_abs_increment
  (define (phi-dependent? c)
    (and (not (zero? (cand-def-phi c))) (not (zero? (cand-basis c)))
         (not (= (cand-def-phi (lookup (cand-basis c))) (cand-def-phi c)))))
  (define (cand-increment c)
    (cond
      [(or (zero? (cand-basis c)) (phi-dependent? c)) (cand-index c)]
      [else (wrap (- (cand-index c) (cand-index (lookup (cand-basis c)))))]))
  (define (cand-abs-increment c)
    (define i (cand-increment c))
    (if (and (not address-arithmetic?) (< i 0)) (wrap (- i)) i))

  ;; introduce_cast_before_cand
  (define (introduce-cast-before-cand! c to-type from)
    (define lhs (new-slsr-name to-type))
    (mfn-insert-before! m (cand-sid c) (build-assign (gassign-loc (cstmt c)) lhs 'nop_expr from #f))
    lhs)

  ;; replace_mult_candidate
  (define (replace-mult-candidate! c basis-name bump0)
    (define g (cstmt c))
    (define target-type (tree-type (gassign-lhs g)))
    (define code0 (gassign-code g))
    (unless (memq code0 '(ssa_name nop_expr convert_expr plus_expr pointer_plus_expr minus_expr negate_expr))
      (define-values (code bump) (if (< bump0 0) (values 'minus_expr (wrap (- bump0))) (values 'plus_expr bump0)))
      (when (fits-type? bump target-type)
        (define bump-tree (icst target-type bump))
        (define basis (if (useless-type-conversion-p (gs) target-type (tree-type basis-name))
                          basis-name
                          (introduce-cast-before-cand! c target-type basis-name)))
        (cond
          [(zero? bump)
           (replace-stmt! c (gassign (gassign-loc g) (hasheq) (gassign-lhs g) 'ssa_name basis #f #f))]
          [else
           (define rhs1 (gassign-rhs1 g)) (define rhs2 (gassign-rhs2 g))
           (mark-sdce! rhs1) (mark-sdce! rhs2)
           (unless (or (and (operand-equal? rhs1 basis) (operand-equal? rhs2 bump-tree))
                       (and (operand-equal? rhs1 bump-tree) (operand-equal? rhs2 basis)))
             (set-rhs! c code basis bump-tree))]))))

  ;; replace_unconditional_candidate
  (define (replace-unconditional! c)
    (unless (replaced? c)
      (define basis (lookup (cand-basis c)))
      (replace-mult-candidate! c (lhs-of basis) (wrap (* (cand-increment c) (to-wide (cand-stride c)))))))

  ;; clear_visited
  (define (clear-visited! phi-id)
    (define pc (cand-of-phi phi-id))
    (unless (zero? (cand-visited pc))
      (set-cand-visited! pc 0)
      (for ([a (in-pvector (gphi-args (mfn-stmt m phi-id)))])
        (define d (and (ssa-name? (cdr a)) (mfn-def m (cdr a))))
        (when (and d (mfn-phi? m d)) (clear-visited! d)))))
  (define (arg-def-phi arg) (let ([d (and (ssa-name? arg) (mfn-def m arg))]) (and d (mfn-phi? m d) d)))

  ;; phi_add_costs
  (define (phi-add-costs phi-id c one-add-cost)
    (define spread (box 0))
    (define (go phi-id)
      (define pc (cand-of-phi phi-id))
      (cond
        [(not (zero? (cand-visited pc))) 0]
        [else
         (set-cand-visited! pc 1)
         (set-box! spread (add1 (unbox spread)))
         (define phi-bb (mfn-bb m phi-id))
         (define basis-bb (cbb (lookup (cand-basis c))))
         (cond
           [(or (= phi-bb basis-bb) (not (dominated-by? phi-bb basis-bb))) COST-INFINITE]
           [else
            (let/ec return
              (for/fold ([cost 0]) ([a (in-pvector (gphi-args (mfn-stmt m phi-id)))])
                (define arg (cdr a))
                (cond
                  [(operand-equal? arg (cand-base pc)) cost]
                  [(arg-def-phi arg)
                   => (lambda (d)
                        (define cost* (+ cost (go d)))
                        (if (or (>= cost* COST-INFINITE) (> (unbox spread) MAX-SPREAD)) (return COST-INFINITE) cost*))]
                  [else
                   (define ac (base-cand-from-table arg))
                   (if (= (cand-index ac) (cand-index c)) cost (+ cost one-add-cost))])))])]))
    (define r (go phi-id))
    (clear-visited! phi-id)
    r)

  ;; replace_uncond_cands_and_profitable_phis
  (define (replace-uncond-and-profitable-phis! c)
    (cond
      [(phi-dependent? c)
       (when (and (eq? (cand-kind c) 'mult) (not (= 1 (to-wide (cand-stride c)))))
         (define speed (speed-bb? (cbb c)))
         (define mult-savings (stmt-cost (cand-sid c) speed))
         (define phi-id (cand-sid (lookup (cand-def-phi c))))
         (define one-add-cost (add-cost speed (mode-of (tree-type (gphi-result (mfn-stmt m phi-id))))))
         (define add-costs (+ one-add-cost (phi-add-costs phi-id c one-add-cost)))
         (define cost (- add-costs mult-savings (cand-dead-savings c)))
         (when (<= cost COST-NEUTRAL) (replace-conditional-candidate! c)))]
      [else (replace-unconditional! c)])
    (unless (zero? (cand-sibling c)) (replace-uncond-and-profitable-phis! (lookup (cand-sibling c))))
    (unless (zero? (cand-dependent c)) (replace-uncond-and-profitable-phis! (lookup (cand-dependent c)))))

  ;; create_add_on_incoming_edge: the adjusted basis on edge SRC->DEST
  (define (create-add-on-incoming-edge! c basis-name increment src dest loc known-stride?)
    (cond
      [(zero? increment) basis-name]
      [else
       (define basis-type (tree-type basis-name))
       (define lhs (new-slsr-name basis-type))
       (define ptr? (ty-ptr? basis-type))
       (define plus-code (if ptr? 'pointer_plus_expr 'plus_expr))
       (define-values (new-stmt cast-stmt)
         (cond
           [known-stride?
            (define bump0 (wrap (* increment (to-wide (cand-stride c)))))
            (define-values (code bump) (if (and (< bump0 0) (not ptr?)) (values 'minus_expr (wrap (- bump0))) (values plus-code bump0)))
            (values (build-assign loc lhs code basis-name (icst (if ptr? (szt) basis-type) bump)) #f)]
           [else
            (define negate? (and (not ptr?) (< increment 0)))
            (define i (incr-vec-index (if negate? (wrap (- increment)) increment)))
            (unless i (error 'slsr "create_add_on_incoming_edge: increment ~a not recorded" increment))
            (define init (incr-initializer (vector-ref incr-vec i)))
            (cond
              [init (values (build-assign loc lhs (if negate? 'minus_expr plus-code) basis-name init) #f)]
              [else
               (define-values (stride cast)
                 (if (types-compat? (tree-type (cand-stride c)) (cand-stype c))
                     (values (cand-stride c) #f)
                     (let ([n (new-slsr-name (cand-stype c))])
                       (values n (build-assign loc n 'nop_expr (cand-stride c) #f)))))
               (cond
                 [(= increment 1) (values (build-assign loc lhs plus-code basis-name stride) cast)]
                 [(= increment -1) (values (build-assign loc lhs 'minus_expr basis-name stride) cast)]
                 [else (error 'slsr "create_add_on_incoming_edge: increment ~a without initializer" increment)])])]))
       (when cast-stmt (insert-on-edge! src dest cast-stmt))
       (insert-on-edge! src dest new-stmt)
       lhs]))

  ;; create_phi_basis_1 / create_phi_basis
  (define (create-phi-basis-1! c phi-id basis-name loc known-stride?)
    (define basis (lookup (cand-basis c)))
    (define pc (cand-of-phi phi-id))
    (define phi-bb (mfn-bb m phi-id))
    (cond
      [(not (zero? (cand-visited pc))) (cand-cached-basis pc)]
      [else
       (set-cand-visited! pc 1)
       (define args
         (for/list ([a (in-pvector (gphi-args (mfn-stmt m phi-id)))])
           (define pred (car a)) (define arg (cdr a))
           (cons pred
                 (cond
                   [(operand-equal? arg (cand-base pc))
                    (if (zero? (cand-index basis))
                        (lhs-of basis)
                        (create-add-on-incoming-edge! c basis-name (wrap (- (cand-index basis))) pred phi-bb loc known-stride?))]
                   [(arg-def-phi arg) => (lambda (d) (create-phi-basis-1! c d basis-name loc known-stride?))]
                   [else
                    (define ac (base-cand-from-table arg))
                    (create-add-on-incoming-edge! c basis-name (wrap (- (cand-index ac) (cand-index basis))) pred phi-bb loc known-stride?)]))))
       (define name (new-slsr-name (tree-type basis-name)))
       (mfn-add-phi! m phi-bb (gphi loc (hasheq) #f name (list->pvector args)))
       (set-cand-cached-basis! pc name)
       name]))
  (define (create-phi-basis! c phi-id basis-name loc known-stride?)
    (define r (create-phi-basis-1! c phi-id basis-name loc known-stride?))
    (clear-visited! phi-id)
    r)

  ;; replace_conditional_candidate
  (define (replace-conditional-candidate! c)
    (define basis (lookup (cand-basis c)))
    (define name (create-phi-basis! c (cand-sid (lookup (cand-def-phi c))) (lhs-of basis) (gassign-loc (cstmt c)) #t))
    (replace-mult-candidate! c name (wrap (* (cand-index c) (to-wide (cand-stride c))))))

  ;; count_candidates
  (define (count-candidates c)
    (+ (if (replaced? c) 0 1)
       (if (zero? (cand-sibling c)) 0 (count-candidates (lookup (cand-sibling c))))
       (if (zero? (cand-dependent c)) 0 (count-candidates (lookup (cand-dependent c))))))

  ;; record_increment
  (define (record-increment! c increment0 phi-adjust?)
    (define increment (if (and (not address-arithmetic?) (< increment0 0)) (wrap (- increment0)) increment0))
    (define found
      (for/first ([i (in-range incr-vec-len)] #:when (= (incr-incr (vector-ref incr-vec i)) increment))
        (define e (vector-ref incr-vec i))
        (set-incr-count! e (add1 (incr-count e)))
        (when (and (incr-initializer e) (not (dominated-by? (cbb c) (incr-init-bb e))))
          (set-incr-initializer! e #f)
          (set-incr-init-bb! e #f))
        #t))
    (when (and (not found) (< incr-vec-len (sub1 MAX-INCR-VEC-LEN)))
      (define e (incr increment (if (or (not (zero? (cand-basis c))) phi-adjust?) 1 0) COST-INFINITE #f #f))
      (define g (cstmt c))
      (when (and (eq? (cand-kind c) 'add) (not phi-adjust?) (= (cand-index c) increment)
                 (or (> increment 1) (< increment 0))
                 (memq (gassign-code g) '(plus_expr pointer_plus_expr)))
        (define rhs1 (gassign-rhs1 g)) (define rhs2 (gassign-rhs2 g))
        (define t0 (cond [(operand-equal? rhs1 (cand-base c)) rhs2] [(operand-equal? rhs2 (cand-base c)) rhs1] [else #f]))
        (define d (and t0 (ssa-name? t0) (mfn-def m t0)))
        (when d
          (set-incr-initializer! e t0)
          (set-incr-init-bb! e (mfn-bb m d))))
      (vector-set! incr-vec incr-vec-len e)
      (set! incr-vec-len (add1 incr-vec-len))))

  ;; record_phi_increments
  (define (record-phi-increments! basis phi-id)
    (define (go phi-id)
      (define pc (cand-of-phi phi-id))
      (when (zero? (cand-visited pc))
        (set-cand-visited! pc 1)
        (for ([a (in-pvector (gphi-args (mfn-stmt m phi-id)))])
          (define arg (cdr a))
          (cond
            [(arg-def-phi arg) => go]
            [(operand-equal? arg (cand-base pc)) (record-increment! pc (wrap (- (cand-index basis))) #t)]
            [else
             (define ac (base-cand-from-table arg))
             (record-increment! ac (wrap (- (cand-index ac) (cand-index basis))) #t)]))))
    (go phi-id)
    (clear-visited! phi-id))

  ;; record_increments
  (define (record-increments! c)
    (unless (replaced? c)
      (cond
        [(not (phi-dependent? c)) (record-increment! c (cand-increment c) #f)]
        [else
         (record-increment! c (cand-index c) #f)
         (unless (zero? (cand-basis c))
           (record-phi-increments! (lookup (cand-basis c)) (cand-sid (lookup (cand-def-phi c)))))]))
    (unless (zero? (cand-sibling c)) (record-increments! (lookup (cand-sibling c))))
    (unless (zero? (cand-dependent c)) (record-increments! (lookup (cand-dependent c)))))

  ;; phi_incr_cost: (values cost savings)
  (define (phi-incr-cost c incr phi-id)
    (define basis (lookup (cand-basis c)))
    (define (go phi-id)
      (define pc (cand-of-phi phi-id))
      (cond
        [(not (zero? (cand-visited pc))) (values 0 0)]
        [else
         (set-cand-visited! pc 1)
         (for/fold ([cost 0] [savings 0]) ([a (in-pvector (gphi-args (mfn-stmt m phi-id)))])
           (define arg (cdr a))
           (cond
             [(arg-def-phi arg)
              => (lambda (d)
                   (define-values (fc fs) (go d))
                   (values (+ cost fc)
                           (if (uses-consumed-by? (gphi-result (mfn-stmt m d)) phi-id) (+ savings fs) savings)))]
             [else
              (define-values (ac diff)
                (if (operand-equal? arg (cand-base pc))
                    (values #f (wrap (- (cand-index basis))))
                    (let ([ac (base-cand-from-table arg)]) (values ac (wrap (- (cand-index ac) (cand-index basis)))))))
              (cond
                [(= incr diff)
                 (values (+ cost (add-cost #t (mode-of (tree-type (lhs-of basis)))))
                         (if (and ac (uses-consumed-by? (lhs-of ac) phi-id))
                             (+ savings (stmt-cost (cand-sid ac) #t))
                             savings))]
                [else (values cost savings)])]))]))
    (define-values (cost savings) (go phi-id))
    (clear-visited! phi-id)
    (values cost savings))

  ;; unreplaced_cand_in_tree / optimize_cands_for_speed_p
  (define (unreplaced-cand-in-tree c)
    (cond
      [(not (replaced? c)) c]
      [else (or (and (not (zero? (cand-sibling c))) (unreplaced-cand-in-tree (lookup (cand-sibling c))))
                (and (not (zero? (cand-dependent c))) (unreplaced-cand-in-tree (lookup (cand-dependent c)))))]))
  (define (optimize-cands-for-speed? c) (speed-bb? (cbb (unreplaced-cand-in-tree c))))

  ;; lowest_cost_path
  (define (lowest-cost-path cost-in repl-savings c incr count-phis?)
    (define cand-incr (cand-abs-increment c))
    (define local0
      (cond
        [(replaced? c) cost-in]
        [(= incr cand-incr) (- cost-in repl-savings (cand-dead-savings c))]
        [else (- cost-in (cand-dead-savings c))]))
    (define local1
      (cond
        [(and count-phis? (phi-dependent? c) (not (replaced? c)))
         (define phi-id (cand-sid (lookup (cand-def-phi c))))
         (define-values (pc savings) (phi-incr-cost c incr phi-id))
         (define l (+ local0 pc))
         (if (uses-consumed-by? (gphi-result (mfn-stmt m phi-id)) (cand-sid c)) (- l savings) l)]
        [else local0]))
    (define local2
      (if (zero? (cand-dependent c)) local1
          (lowest-cost-path local1 repl-savings (lookup (cand-dependent c)) incr count-phis?)))
    (if (zero? (cand-sibling c)) local2
        (min local2 (lowest-cost-path cost-in repl-savings (lookup (cand-sibling c)) incr count-phis?))))

  ;; total_savings
  (define (total-savings repl-savings c incr count-phis?)
    (define cand-incr (cand-abs-increment c))
    (define s0 (if (and (= incr cand-incr) (not (replaced? c))) (+ repl-savings (cand-dead-savings c)) 0))
    (define s1
      (cond
        [(and count-phis? (phi-dependent? c) (not (replaced? c)))
         (define phi-id (cand-sid (lookup (cand-def-phi c))))
         (define-values (pc phi-savings) (phi-incr-cost c incr phi-id))
         (+ (- s0 pc) (if (uses-consumed-by? (gphi-result (mfn-stmt m phi-id)) (cand-sid c)) phi-savings 0))]
        [else s0]))
    (+ s1
       (if (zero? (cand-dependent c)) 0 (total-savings repl-savings (lookup (cand-dependent c)) incr count-phis?))
       (if (zero? (cand-sibling c)) 0 (total-savings repl-savings (lookup (cand-sibling c)) incr count-phis?))))

  ;; analyze_increments
  (define (analyze-increments! first-dep mode speed)
    (for ([i (in-range incr-vec-len)])
      (define e (vector-ref incr-vec i))
      (define inc (incr-incr e))
      (define lhs-type (tree-type (lhs-of first-dep)))
      (set-incr-cost! e
        (cond
          [(or (not (fits-shwi? inc)) (zero? (incr-count e))) COST-INFINITE]
          [(or (= inc 0) (= inc 1) (and (= inc -1) (not (ty-ptr? (cand-ctype first-dep))))) COST-NEUTRAL]
          [(and (not (incr-initializer e)) (not (icst? (cand-stride first-dep)))
                (not (legal-cast-p-1 (cand-stype first-dep) lhs-type)))
           COST-INFINITE]
          [(and (not (incr-initializer e)) (not (icst? (cand-stride first-dep))) (ty-ptr? (cand-stype first-dep)))
           COST-INFINITE]
          [(eq? (cand-kind first-dep) 'mult)
           (define cost (mult-by-coeff-cost inc mode speed))
           (define repl-savings
             (- (if (cst-fits-shwi? (cand-stride first-dep))
                    (mult-by-coeff-cost (to-wide (cand-stride first-dep)) mode speed)
                    (mul-cost speed mode))
                (add-cost speed mode)))
           (if speed
               (lowest-cost-path cost repl-savings first-dep inc #t)
               (- cost (total-savings repl-savings first-dep inc #t)))]
          [else
           (define cost (if (incr-initializer e) 0 (mult-by-coeff-cost inc mode speed)))
           (if speed
               (lowest-cost-path cost 0 first-dep inc #f)
               (- cost (total-savings 0 first-dep inc #f)))]))))

  ;; ncd_for_two_cands: (values ncd where)
  (define (ncd-for-two bb1 bb2 c1 c2)
    (cond
      [(not bb1) (values bb2 c2)]
      [(not bb2) (values bb1 c1)]
      [else
       (define n (ncd bb1 bb2))
       (values n
               (cond
                 [(and (= bb1 n) (= bb2 n)) (if (or (not c1) (and c2 (< (cand-num c2) (cand-num c1)))) c2 c1)]
                 [(= bb1 n) c1]
                 [(= bb2 n) c2]
                 [else #f]))]))
  ;; ncd_with_phi
  (define (ncd-with-phi c incr phi-id ncd0 where0)
    (define basis (lookup (cand-basis c)))
    (define pc (cand-of-phi phi-id))
    (for/fold ([n ncd0] [w where0]) ([a (in-pvector (gphi-args (mfn-stmt m phi-id)))])
      (define arg (cdr a))
      (cond
        [(arg-def-phi arg) => (lambda (d) (ncd-with-phi c incr d n w))]
        [else
         (define diff (if (operand-equal? arg (cand-base pc))
                          (wrap (- (cand-index basis)))
                          (wrap (- (cand-index (base-cand-from-table arg)) (cand-index basis)))))
         (if (or (= incr diff) (and (not address-arithmetic?) (= incr (wrap (- diff)))))
             (ncd-for-two n (car a) w #f)
             (values n w))])))
  ;; ncd_of_cand_and_phis
  (define (ncd-of-cand-and-phis c incr)
    (define-values (n w) (if (= (cand-abs-increment c) incr) (values (cbb c) c) (values #f #f)))
    (if (phi-dependent? c)
        (ncd-with-phi c incr (cand-sid (lookup (cand-def-phi c))) n w)
        (values n w)))
  ;; nearest_common_dominator_for_cands: (values ncd where)
  (define (ncd-for-cands c incr)
    (define-values (sib-ncd sib-where)
      (if (zero? (cand-sibling c)) (values #f #f) (ncd-for-cands (lookup (cand-sibling c)) incr)))
    (define-values (dep-ncd dep-where)
      (if (zero? (cand-dependent c)) (values #f #f) (ncd-for-cands (lookup (cand-dependent c)) incr)))
    (define-values (n0 w0)
      (cond
        [(and (not sib-ncd) (not dep-ncd)) (values #f #f)]
        [(not dep-ncd) (values sib-ncd sib-where)]
        [(not sib-ncd) (values dep-ncd dep-where)]
        [else (ncd-for-two sib-ncd dep-ncd sib-where dep-where)]))
    (define-values (this-ncd this-where) (ncd-of-cand-and-phis c incr))
    (if (or (not this-ncd) (replaced? c))
        (values n0 w0)
        (ncd-for-two n0 this-ncd w0 this-where)))

  (define (profitable? i) (<= (incr-cost (vector-ref incr-vec i)) COST-NEUTRAL))

  ;; insert_initializers
  (define (insert-initializers! c)
    (for ([i (in-range incr-vec-len)])
      (define e (vector-ref incr-vec i))
      (define inc (incr-incr e))
      (unless (or (not (profitable? i)) (= inc 1)
                  (and (= inc -1) (not (ty-ptr? (cand-ctype (lookup (cand-basis c))))))
                  (= inc 0)
                  (incr-initializer e))
        (define-values (bb where) (ncd-for-cands c inc))
        (define stride-def (mfn-def m (cand-stride c)))
        (define stride-bb (and stride-def (mfn-bb m stride-def)))
        (cond
          [(and stride-bb (not (dominated-by? bb stride-bb))) (set-incr-cost! e COST-INFINITE)]
          [else
           (define-values (init-stride cast-stmt)
             (if (types-compat? (tree-type (cand-stride c)) (cand-stype c))
                 (values (cand-stride c) #f)
                 (let ([n (new-slsr-name (cand-stype c))]) (values n (list n (cand-stride c))))))
           (define new-name (new-slsr-name (cand-stype c)))
           (set-incr-initializer! e new-name)
           (define incr-tree (icst (cand-stype c) inc))
           (cond
             [where
              (define loc (gassign-loc (cstmt where)))
              (when cast-stmt (mfn-insert-before! m (cand-sid where) (build-assign loc (car cast-stmt) 'nop_expr (cadr cast-stmt) #f)))
              (mfn-insert-before! m (cand-sid where) (build-assign loc new-name 'mult_expr init-stride incr-tree))]
             [else
              (define loc (gassign-loc (cstmt (lookup (cand-basis c)))))
              (define last (mfn-last m bb))
              (define (ins! g)
                (cond
                  [(and last (stmt-ends-bb? (mfn-stmt m last))) (mfn-insert-before! m last g)]
                  [else (mfn-append! m bb g)]))
              (when cast-stmt (ins! (build-assign loc (car cast-stmt) 'nop_expr (cadr cast-stmt) #f)))
              (ins! (build-assign loc new-name 'mult_expr init-stride incr-tree))])]))))

  ;; all_phi_incrs_profitable
  (define (all-phi-incrs-profitable? c phi-id)
    (define spread (box 0))
    (define basis (lookup (cand-basis c)))
    (define basis-bb (cbb basis))
    (define (go phi-id)
      (define pc (cand-of-phi phi-id))
      (cond
        [(not (zero? (cand-visited pc))) #t]
        [else
         (set-cand-visited! pc 1)
         (set-box! spread (add1 (unbox spread)))
         (define phi-bb (mfn-bb m phi-id))
         (cond
           [(or (= phi-bb basis-bb) (not (dominated-by? phi-bb basis-bb))) #f]
           [else
            (for/and ([a (in-pvector (gphi-args (mfn-stmt m phi-id)))])
              (define arg (cdr a))
              (and (dominated-by? (car a) basis-bb)
                   (cond
                     [(arg-def-phi arg) => (lambda (d) (and (go d) (<= (unbox spread) MAX-SPREAD)))]
                     [else
                      (define inc0 (if (operand-equal? arg (cand-base pc))
                                       (wrap (- (cand-index basis)))
                                       (wrap (- (cand-index (base-cand-from-table arg)) (cand-index basis)))))
                      (define inc (if (and (not address-arithmetic?) (< inc0 0)) (wrap (- inc0)) inc0))
                      (define j (incr-vec-index inc))
                      (and j (profitable? j))])))])]))
    (define r (go phi-id))
    (clear-visited! phi-id)
    r)
  (define (incr-vec-index inc)
    (for/first ([i (in-range incr-vec-len)] #:when (= (incr-incr (vector-ref incr-vec i)) inc)) i))

  ;; replace_rhs_if_not_dup
  (define (replace-rhs-if-not-dup! c new-code a b old-code o1 o2)
    (when (or (not (eq? new-code old-code))
              (and (or (not (operand-equal? a o1)) (not (operand-equal? b o2)))
                   (or (not (operand-equal? a o2)) (not (operand-equal? b o1)))))
      (set-rhs! c new-code a b)))

  ;; replace_one_candidate
  (define (replace-one-candidate! c i basis-name)
    (define g (cstmt c))
    (define orig-code (gassign-code g))
    (define o1 (gassign-rhs1 g)) (define o2 (gassign-rhs2 g))
    (define cand-incr (cand-increment c))
    (when o2
      (mark-sdce! o1) (mark-sdce! o2)
      (define repl-code (if address-arithmetic? 'pointer_plus_expr 'plus_expr))
      (define e (vector-ref incr-vec i))
      (cond
        [(incr-initializer e)
         (define init (incr-initializer e))
         (define rhs2 (if (types-compat? (tree-type o2) (tree-type init)) init (introduce-cast-before-cand! c (tree-type o2) init)))
         (define code (if (= (incr-incr e) cand-incr) repl-code
                          (begin (unless (eq? repl-code 'plus_expr) (error 'slsr "replace_one_candidate: minus with pointer arithmetic"))
                                 'minus_expr)))
         (replace-rhs-if-not-dup! c code basis-name rhs2 orig-code o1 o2)]
        [(= cand-incr 1)
         (define rhs2 (if (types-compat? (tree-type o2) (tree-type (cand-stride c))) (cand-stride c)
                          (introduce-cast-before-cand! c (tree-type o2) (cand-stride c))))
         (replace-rhs-if-not-dup! c repl-code basis-name rhs2 orig-code o1 o2)]
        [(= cand-incr -1)
         (define rhs2 (if (types-compat? (tree-type o2) (tree-type (cand-stride c))) (cand-stride c)
                          (introduce-cast-before-cand! c (tree-type o2) (cand-stride c))))
         (unless (and (eq? orig-code 'minus_expr) (operand-equal? basis-name o1) (operand-equal? rhs2 o2))
           (set-rhs! c 'minus_expr basis-name rhs2))]
        [(= cand-incr 0)
         (define lhs (gassign-lhs g))
         (replace-stmt! c (gassign (gassign-loc g) (hasheq) lhs
                                   (if (types-compat? (tree-type lhs) (tree-type basis-name)) 'ssa_name 'nop_expr)
                                   basis-name #f #f))]
        [else (error 'slsr "replace_one_candidate: increment ~a" cand-incr)])))

  ;; replace_profitable_candidates
  (define (replace-profitable-candidates! c)
    (unless (replaced? c)
      (define i (incr-vec-index (cand-abs-increment c)))
      (define orig-code (gassign-code (cstmt c)))
      (when (and i (profitable? i) (not (memq orig-code '(ssa_name nop_expr convert_expr))))
        (cond
          [(phi-dependent? c)
           (define phi-id (cand-sid (lookup (cand-def-phi c))))
           (when (all-phi-incrs-profitable? c phi-id)
             (define name (create-phi-basis! c phi-id (lhs-of (lookup (cand-basis c))) (gassign-loc (cstmt c)) #f))
             (replace-one-candidate! c i name))]
          [else (replace-one-candidate! c i (lhs-of (lookup (cand-basis c))))])))
    (unless (zero? (cand-sibling c)) (replace-profitable-candidates! (lookup (cand-sibling c))))
    (unless (zero? (cand-dependent c)) (replace-profitable-candidates! (lookup (cand-dependent c)))))

  ;; valid_mem_ref_cand_p
  (define (valid-mem-ref-cand? c)
    (define s (cand-stride c))
    (and (icst? (tree-operand s 1))
         (let ([step (to-wide (tree-operand s 1))] [off (cand-index c)])
           (memory-address-valid? (mode-of (cand-ctype c))
                                  (mem-parts #f #t #t (and (not (= step 1)) step) (and (not (zero? off)) off))))))
  ;; tree_ctz
  (define (tree-ctz e)
    (define t (tree-type e))
    (cond
      [(not (or (ty-int? t) (ty-ptr? t))) 0]
      [else
       (define prec (ty-prec t))
       (define (ctz v) (if (zero? v) prec (let loop ([v v] [n 0]) (if (odd? v) n (loop (arithmetic-shift v -1) (add1 n))))))
       (case (tree-code e)
         [(integer_cst) (min (ctz (bitwise-and (icst-val e) (sub1 (arithmetic-shift 1 prec)))) prec)]
         [(ssa_name)
          (define r (and (ty-int? t) (not (ty-ptr? t)) (range-info (gs) fndecl e)))
          (if r (min (ctz (bitwise-and (ir-nonzero-bits r) (sub1 (arithmetic-shift 1 prec)))) prec) 0)]
         [(plus_expr minus_expr bit_ior_expr bit_xor_expr min_expr max_expr)
          (define a (tree-ctz (tree-operand e 0)))
          (if (zero? a) 0 (min a (tree-ctz (tree-operand e 1))))]
         [(pointer_plus_expr) (min (tree-ctz (tree-operand e 0)) (min (tree-ctz (tree-operand e 1)) prec))]
         [(bit_and_expr) (max (tree-ctz (tree-operand e 0)) (tree-ctz (tree-operand e 1)))]
         [(mult_expr) (min (+ (tree-ctz (tree-operand e 0)) (tree-ctz (tree-operand e 1))) prec)]
         [(nop_expr convert_expr)
          (define a (tree-ctz (tree-operand e 0)))
          (min (if (and (> a 0) (= a (ty-prec (tree-type (tree-operand e 0))))) prec a) prec)]
         [else (error 'slsr "tree_ctz of ~a is not ported" (tree-code e))])]))
  ;; get_object_alignment_1: (values align bitpos), in bits
  (define (object-alignment ref)
    (define-values (core bitpos offset) (get-inner-reference ref))
    (define (type-align t) (or (type-attr (gs) t 'align #f) 8))
    (define-values (align0 bitpos0)
      (cond
        [(memq (tree-code core) '(var_decl parm_decl result_decl)) (values (type-align (tree-type core)) bitpos)]
        [(memq (tree-code core) '(mem_ref target_mem_ref))
         ;; get_pointer_alignment_1 of an SSA pointer without ptr_info:
         ;; BITS_PER_UNIT, not known; min_align_of_type of the reference
         (unless (ssa-name? (tree-operand core 0))
           (error 'slsr "get_object_alignment_1 of a ~a base is not ported" (tree-code (tree-operand core 0))))
         (define talign (type-align (tree-type core)))
         (values (max 8 talign) bitpos)]
        [else (error 'slsr "get_object_alignment_1 of ~a is not ported" (tree-code core))]))
    (define align1
      (cond
        [offset
         (define tz (tree-ctz offset))
         (if (< tz 32) (min align0 (* 8 (arithmetic-shift 1 tz))) align0)]
        [else align0]))
    (values align1 (bitwise-and bitpos0 (sub1 align1))))
  ;; replace_ref
  (define (replace-ref! c lhs?)
    (define g (cstmt c))
    (define expr (if lhs? (gassign-lhs g) (gassign-rhs1 g)))
    (define acc-type (tree-type expr))
    (define-values (align0 misalign) (object-alignment expr))
    (define align (if (zero? misalign) align0 (let loop ([b 1]) (if (bitwise-bit-set? misalign (sub1 (integer-length b))) b (loop (* b 2))))))
    (when (< align (or (type-attr (gs) acc-type 'align #f) 8))
      (error 'slsr "replace_ref: build_aligned_type is not ported"))
    (define add-expr (gf-build2 'pointer_plus_expr (cand-ctype c) (cand-base c) (cand-stride c)))
    (define ptr (force-val-before! (cand-sid c) add-expr))
    (define mem (make-tree 'mem_ref #:type acc-type #:ops (list ptr (icst (cand-ctype c) (cand-index c)))))
    (define g2 (mfn-stmt m (cand-sid c)))
    (mfn-replace! m (cand-sid c)
                  (if lhs?
                      (gassign (gassign-loc g2) (gassign-flags g2) mem (gassign-code g2) (gassign-rhs1 g2) (gassign-rhs2 g2) (gassign-rhs3 g2))
                      (gassign (gassign-loc g2) (gassign-flags g2) (gassign-lhs g2) 'mem_ref mem #f #f))))
  ;; replace_refs
  (define (replace-refs! c)
    (define dep (lookup (cand-dependent c)))
    (unless (and (zero? (cand-basis c)) dep (zero? (cand-dependent dep))
                 (valid-mem-ref-cand? c) (valid-mem-ref-cand? dep))
      (replace-ref! c (and (stmt-vdef (cstmt c)) #t))
      (unless (zero? (cand-sibling c)) (replace-refs! (lookup (cand-sibling c))))
      (unless (zero? (cand-dependent c)) (replace-refs! (lookup (cand-dependent c))))))

  ;; analyze_candidates_and_replace
  (for ([i (in-range 1 ncands)])
    (define c (lookup i))
    (when (and (zero? (cand-basis c)) (not (zero? (cand-dependent c))))
      (define first-dep (lookup (cand-dependent c)))
      (cond
        [(eq? (cand-kind c) 'ref) (replace-refs! c)]
        [(icst? (cand-stride c)) (replace-uncond-and-profitable-phis! first-dep)]
        [else
         (set! address-arithmetic? (and (eq? (cand-kind c) 'add) (ty-ptr? (cand-ctype c))))
         (unless (zero? (count-candidates c))
           (set! incr-vec (make-vector MAX-INCR-VEC-LEN #f))
           (set! incr-vec-len 0)
           (record-increments! c)
           (define mode (mode-of (tree-type (lhs-of c))))
           (define speed (optimize-cands-for-speed? c))
           (analyze-increments! first-dep mode speed)
           (insert-initializers! first-dep)
           (replace-profitable-candidates! first-dep))])))

  (commit-edge-inserts!)

  ;; simple_dce_from_worklist (GCC 15): the released names are queued in order
  (when (>= major 15)
    (let loop ([wl (unbox sdce)])
      (unless (intbits-empty? wl)
        (define v (intbits-first wl))
        (define wl1 (intbits-clear wl v))
        (define id (mfn-def-of-version m v))
        (cond
          [(not id) (loop wl1)]
          [else
           (define g (mfn-stmt m id))
           (define def (car (stmt-def-names g)))
           (define self-only? (and (gphi? g) (for/and ([u (in-list (mfn-use-ids m def))]) (eqv? u id))))
           (cond
             [(and (> (mfn-num-uses m def) 0) (not self-only?)) (loop wl1)]
             [(and (not (gphi? g)) (stmt-has-side-effects? st g)) (loop wl1)]
             [else
              (define used (if (gphi? g) (map cdr (phi-ssa-args g)) (stmt-real-uses g)))
              (mfn-remove! m id)
              (gs! (ssa-queue-release (gs) (ssa-name-version def)))
              (loop (for/fold ([wl wl1]) ([u (in-list used)])
                      (if (ssa-default-def? u) wl (intbits-set wl (ssa-name-version u)))))])])))))
