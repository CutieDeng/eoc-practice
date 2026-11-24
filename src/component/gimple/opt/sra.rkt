#lang racket/base

;; ============================================================
;; opt: early intraprocedural SRA (gcc/tree-sra.cc, pass_sra_early)
;; ============================================================
;;
;; (early-sra st fndecl cfg) -> (values cfg st)
;;
;; perform_intra_sra in SRA_MODE_EARLY_INTRA, 12.5 and 15.2:
;;   1. find_var_candidates: the aggregate parameters and local
;;      VAR_DECLs (FOR_EACH_LOCAL_DECL, newest first) that are not
;;      global, addressable or volatile, of a complete fixed nonzero size,
;;      without volatile / variable-offset fields.  GCC 15 rejects an
;;      addressable variable only when it is in the escaped_return
;;      points-to set; before the first points-to analysis that set is
;;      `anything', so at esra both versions reject every addressable one;
;;   2. scan_function: accesses of returns, assignments (assign links
;;      between aggregate copies), call arguments and lhs; GCC 15's
;;      scan_visit_addr on non-call statements;
;;   3. analyze_all_variable_accesses: sort_and_splice_var_accesses
;;      (gcc_qsort with compare_access_positions), build_access_trees,
;;      propagate_all_subaccesses (the RHS then the LHS work queue, the
;;      propagation budget 32), total scalarization of the variables
;;      read as a whole in assignments (should_scalarize_away) up to
;;      MOVE_RATIO * UNITS_PER_WORD = 2 * 8 bytes (aarch64 without
;;      -mstrict-align), analyze_access_subtree creating the replacements
;;      ("Created a replacement for ...", SR.N or the fancy base$field
;;      name; create_tmp_var takes a tmp-var number either way);
;;   4. sra_modify_function_body (sra_modify_assign, sra_modify_expr,
;;      generate_subtree_copies, load_assign_lhs_subreplacements,
;;      clobbers and empty constructors) and
;;      initialize_parameter_reductions; then TODO_update_ssa for the
;;      replacements that occur in statements and `.MEM' when a
;;      statement got a bare virtual operand.
;; Version differences ported: analyze_access_subtree's coverage under
;; total scalarization and grp_partial_lhs, the TBAA hazard and
;; grp_same_access_path propagation, build_ref_for_model's offset test,
;; BIT_FIELD_REF reads handled by GCC 15, sort_and_splice's
;; incompatible-aggregate test, and sra_modify_assign removing a fully
;; covered aggregate load (GCC 15 only: GCC 12 keeps `D = *p').
;; Not ported (an error if reached): constant-pool decls, GIMPLE_ASM,
;; .DEFERRED_INIT, statements that end a block needing insertions on an
;; edge, default-definition replacements (get_repl_default_def_ssa_name),
;; force_gimple_operand of partial lhs and VIEW_CONVERT_EXPR stores,
;; the address of a candidate passed to a call, debug binds (no -g),
;; reverse storage order, build_aligned_type (the MEM_REF keeps the
;; element type; alignment is not printed).
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../gimple-fold.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "../print.rkt"
         "mfn.rkt"
         "ssa-ops.rkt"
         "gcc-sort.rkt"
         (only-in "generic-fold.rkt" with-gs gs gs! nonstandard-int-type))

(provide early-sra)

;; ------------------------------------------------------------
;; accesses
;; ------------------------------------------------------------

(struct access (base offset size expr type write reverse stmt
                parent first-child next-sibling next-grp rep
                rhs-links lhs-links rhs-queued lhs-queued
                repl
                read wr aread awrite sread swrite total hint covered unreg unscal-data same-path partial-lhs
                replaced debug-replaced prop-from-lhs no-warning)
  #:mutable)
(define (make-access base offset size)
  (define a (apply access base offset size (make-list 32 #f)))
  (set-access-rhs-links! a '())
  (set-access-lhs-links! a '())
  a)
(struct alink (lacc racc))

;; per-pass state
(define major 15)
(define cands (make-hasheqv))           ; uid -> decl (candidate_bitmap)
(define should-away (make-hasheqv))
(define cannot-away (make-hasheqv))
(define passed-by-ref (make-hasheqv))
(define base-vec (make-hasheqv))        ; uid -> accesses (pushed: newest first; sorted after splicing)
(define rhs-queue '())
(define lhs-queue '())
(define budget (make-hasheqv))
(define msgs '())
(define (msg! fmt . args) (set! msgs (cons (apply format fmt args) msgs)))

(define (S) (gs))
(define (cst t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst) (integer-cst-value t)))
(define (tcode ty) (type-code (S) ty))
(define (tsize ty) (type-size-bits (S) ty))
(define (reg-type? ty) (is-gimple-reg-type (S) ty))
(define (aggregate? ty) (aggregate-type-p (S) ty))
(define (integral? ty) (integral-type-p (S) ty))
(define (tprec ty) (type-attr (S) ty 'precision #f))
(define (tmain ty) (type-main-variant (S) ty))
(define (decl? t) (and t (decl-p (S) t)))
(define (decl-size d) (or (cst (tree-attr d 'size #f)) (tsize (tree-type d))))   ; DECL_SIZE (layout_decl: TYPE_SIZE)
(define (candidate? d) (and (decl? d) (hash-ref cands (decl-uid d) #f) #t))
(define (disqualify! d) (when (decl? d) (hash-remove! cands (decl-uid d))))

(define (type-fields ty)
  (for/list ([f (in-pvector (type-attr (S) ty 'fields (pvector-empty)))] #:when (eq? (tree-code f) 'field_decl)) f))
;; int_bit_position, or #f when not constant
(define (fld-pos f)
  (define o (cst (tree-attr f 'offset #f)))
  (define b (cst (tree-attr f 'bit-offset #f)))
  (and o b (+ (* 8 o) b)))
(define (fld-size f) (cst (tree-attr f 'size #f)))
(define (bit-field? f) (and (tree-attr f 'bit-field #f) #t))
(define (bf-component-ref? e) (and (eq? (tree-code e) 'component_ref) (bit-field? (tree-operand e 1))))

(define (get-base-address t)
  (let loop ([t t])
    (cond
      [(handled-component-p t) (loop (tree-operand t 0))]
      [(and (eq? (tree-code t) 'mem_ref) (eq? (tree-code (tree-operand t 0)) 'addr_expr)) (tree-operand (tree-operand t 0) 0)]
      [else t])))
(define (disqualify-base! t) (let ([b (get-base-address t)]) (when (decl? b) (disqualify! b))))

;; operand_equal_p (OEP_ADDRESS_OF) on reference chains
(define (ref-equal? a b)
  (cond
    [(eq? a b) #t]
    [(or (not (Tree? a)) (not (Tree? b))) (equal? a b)]
    [(not (eq? (tree-code a) (tree-code b))) #f]
    [(memq (tree-code a) '(var_decl parm_decl result_decl field_decl)) (eqv? (decl-uid a) (decl-uid b))]
    [(eq? (tree-code a) 'ssa_name) (= (ssa-name-version a) (ssa-name-version b))]
    [(eq? (tree-code a) 'integer_cst) (= (integer-cst-value a) (integer-cst-value b))]
    [else (and (= (tree-operand-length a) (tree-operand-length b))
               (for/and ([i (in-range (tree-operand-length a))]) (ref-equal? (tree-operand a i) (tree-operand b i))))]))

;; ------------------------------------------------------------
;; candidates
;; ------------------------------------------------------------

(define (type-internals-preclude? ty0)
  (define visited (make-hasheqv))
  (let loop ([ty ty0])
    (cond
      [(hash-ref visited ty #f) #f]
      [else
       (hash-set! visited ty #t)
       (case (tcode ty)
         [(record_type union_type qual_union_type)
          (for/or ([f (in-list (type-fields ty))])
            (define ft (tree-type f))
            (or (tree-this-volatile f)
                (not (cst (tree-attr f 'offset #f)))
                (not (fld-size f))
                (not (fld-pos f))
                (and (aggregate? ft) (not (zero? (modulo (fld-pos f) 8))))
                (and (aggregate? ft) (loop ft))))]
         [(array_type)
          (define et (type-type (S) ty))
          (or (bitwise-bit-set? (type-attr (S) et 'quals 0) 1)
              (and (aggregate? et) (loop et)))]
         [else #f])])))

(define (maybe-add-candidate! var)
  (define ty (tree-type var))
  (cond
    [(not (aggregate? ty)) #f]
    [(or (decl-flag (S) var 'static #f) (decl-flag (S) var 'external #f) (decl-flag (S) var 'addressable #f)) #f]
    [(tree-this-volatile var) #f]
    [(not (tsize ty)) #f]
    [(zero? (tsize ty)) #f]
    [(type-internals-preclude? ty) #f]
    [else (hash-set! cands (decl-uid var) var) #t]))

(define (find-var-candidates! fndecl)
  (define r1 (for/fold ([r #f]) ([p (in-pvector (decl-arguments fndecl))]) (or (maybe-add-candidate! p) r)))
  (for/fold ([r r1]) ([v (in-pvector (pvector-reverse (decl-flag (S) fndecl 'local-decls (pvector-empty))))]
                      #:when (eq? (tree-code v) 'var_decl))
    (or (maybe-add-candidate! v) r)))

;; ------------------------------------------------------------
;; scan_function
;; ------------------------------------------------------------

(define (contains-vce? ref)
  (let loop ([r ref])
    (and (handled-component-p r)
         (or (eq? (tree-code r) 'view_convert_expr) (loop (tree-operand r 0))))))

;; contains_vce_or_bfcref_p -> (values found? type-changing?)
(define (vce-or-bfcref ref)
  (let loop ([r ref])
    (cond
      [(handled-component-p r)
       (if (or (eq? (tree-code r) 'view_convert_expr) (bf-component-ref? r)) (values #t #t) (loop (tree-operand r 0)))]
      [(and (eq? (tree-code r) 'mem_ref) (eq? (tree-code (tree-operand r 0)) 'addr_expr))
       (define mem (tree-operand (tree-operand r 0) 0))
       (values #f (not (equal? (tmain (tree-type r)) (tmain (tree-type mem)))))]
      [else (values #f #f)])))
(define (contains-vce-or-bfcref? ref) (let-values ([(f _t) (vce-or-bfcref ref)]) f))

(define (handled-bf-read? e)
  (define size (cst (tree-operand e 1)))
  (define off (cst (tree-operand e 2)))
  (and size off (zero? (modulo size 8)) (zero? (modulo off 8)) (> size 0) (zero? (bitwise-and size (sub1 size)))))

(define (create-access! expr g write?)
  (define-values (base off size0 maxsize) (get-ref-base-and-extent (S) expr))
  (cond
    [(not (candidate? base)) #f]
    [(and write? (decl-flag (S) base 'readonly #f)) (disqualify! base) #f]
    [else
     (define unreg? (not (= size0 maxsize)))
     (define size maxsize)
     (cond
       [(= size 0) #f]
       [(< off 0) (disqualify! base) #f]
       [(< size 0) (disqualify! base) #f]
       [(> (+ off size) (decl-size base)) (disqualify! base) #f]
       [else
        (define a (make-access base off size))
        (hash-update! base-vec (decl-uid base) (lambda (l) (cons a l)) '())
        (set-access-expr! a expr)
        (set-access-type! a (tree-type expr))
        (set-access-write! a write?)
        (set-access-unreg! a unreg?)
        (set-access-same-path! a (>= major 15))
        (set-access-stmt! a g)
        a])]))

(define (build-access-from-expr-1 expr0 g write?)
  (cond
    [(eq? (tree-code expr0) 'addr_expr)
     (when (candidate? (get-base-address (tree-operand expr0 0))) (error 'sra "ADDR_EXPR of a candidate"))
     #f]
    [else
     (define partial?
       (or (and (eq? (tree-code expr0) 'bit_field_ref) (or (< major 15) write? (not (handled-bf-read? expr0))))
           (and (memq (tree-code expr0) '(imagpart_expr realpart_expr)) #t)))
     (define expr1 (if partial? (tree-operand expr0 0) expr0))
     (define expr (if (eq? (tree-code expr1) 'view_convert_expr) (tree-operand expr1 0) expr1))
     (cond
       [(contains-vce? expr) (disqualify-base! expr) #f]
       [(tree-this-volatile expr) (disqualify-base! expr) #f]
       [else
        (define ret
          (case (tree-code expr)
            [(mem_ref) (and (eq? (tree-code (tree-operand expr 0)) 'addr_expr) (create-access! expr g write?))]
            [(var_decl parm_decl result_decl component_ref array_ref array_range_ref) (create-access! expr g write?)]
            [(bit_field_ref) (create-access! expr g write?)]
            [else #f]))
        (when (and write? partial? ret) (set-access-partial-lhs! ret #t))
        ret])]))

(define (build-access-from-expr! expr g write?)
  (define a (build-access-from-expr-1 expr g write?))
  (cond
    [a (hash-set! cannot-away (decl-uid (access-base a)) #t) #t]
    [else #f]))

(define (bad-bb-terminating! cfg bb g lhs rhs)
  (cond
    [(and (stmt-ends-bb? g) (not (single-succ-p cfg bb)))
     (disqualify-base! lhs)
     (when rhs (disqualify-base! rhs))
     #t]
    [else #f]))

;; types_equal_for_same_type_for_tbaa_p (not LTO): TYPE_CANONICAL of the
;; main variants
(define (types-equal-for-tbaa? a b)
  (define ca (type-attr (S) (tmain a) 'canonical-uid #f))
  (define cb (type-attr (S) (tmain b) 'canonical-uid #f))
  (cond
    [(and (not ca) (not cb)) #t]
    [(or (not ca) (not cb)) #f]
    [else (= ca cb)]))

(define (push-rhs-queue! a)
  (when (and (pair? (access-rhs-links a)) (not (access-rhs-queued a)))
    (set-access-rhs-queued! a #t)
    (set! rhs-queue (cons a rhs-queue))))
(define (push-lhs-queue! a)
  (when (and (pair? (access-lhs-links a)) (not (access-lhs-queued a)))
    (set-access-lhs-queued! a #t)
    (set! lhs-queue (cons a lhs-queue))))

(define (build-accesses-from-assign! cfg bb g)
  (cond
    [(not (gassign-single-p (S) g)) #f]
    [(tree-clobber-p (gassign-rhs1 g)) #f]
    [else
     (define lhs (gassign-lhs g))
     (define rhs (gassign-rhs1 g))
     (cond
       [(bad-bb-terminating! cfg bb g lhs rhs) #f]
       [else
        (define racc (build-access-from-expr-1 rhs g #f))
        (define lacc (build-access-from-expr-1 lhs g #t))
        (define hazard? (and (>= major 15) (not (types-equal-for-tbaa? (tree-type lhs) (tree-type rhs)))))
        (when lacc
          (set-access-awrite! lacc #t)
          (unless (reg-type? (access-type lacc))
            (define-values (_f tc) (vce-or-bfcref lhs))
            (when tc (hash-set! cannot-away (decl-uid (access-base lacc)) #t)))
          (when hazard? (set-access-same-path! lacc #f)))
        (when racc
          (set-access-aread! racc #t)
          (unless (reg-type? (access-type racc))
            (define-values (_f tc) (vce-or-bfcref rhs))
            (if (or tc (stmt-has-volatile-ops? g))
                (hash-set! cannot-away (decl-uid (access-base racc)) #t)
                (hash-set! should-away (decl-uid (access-base racc)) #t)))
          (when hazard? (set-access-same-path! racc #f)))
        (when (and lacc racc
                   (not (access-unreg lacc)) (not (access-unreg racc))
                   (aggregate? (tree-type lhs))
                   (= (access-size lacc) (access-size racc))
                   (useless-type-conversion-p (S) (access-type lacc) (access-type racc)))
          (define l (alink lacc racc))
          (set-access-rhs-links! racc (append (access-rhs-links racc) (list l)))
          (set-access-lhs-links! lacc (append (access-lhs-links lacc) (list l)))
          (push-rhs-queue! racc)
          (push-lhs-queue! lacc)
          (unless (eq? (tree-code (access-base racc)) 'parm_decl) (set-access-write! lacc #f)))
        (and (or lacc racc) #t)])]))

;; GCC 15 scan_visit_addr (walk_stmt_load_store_addr_ops' visit_addr)
(define (visit-addrs! g)
  (define (v op) (when (and op (Tree? op) (eq? (tree-code op) 'addr_expr)) (disqualify-base! (tree-operand op 0))))
  (cond
    [(gassign? g) (v (gassign-rhs1 g)) (v (gassign-rhs2 g)) (v (gassign-rhs3 g))]
    [(gcond? g) (v (gcond-lhs g)) (v (gcond-rhs g))]
    [(greturn? g) (v (greturn-retval g))]
    [(gphi? g) (for ([a (in-pvector (gphi-args g))]) (v (cdr a)))]
    [else (void)]))

(define (scan-function! cfg)
  (for*/fold ([ret #f]) ([bb (in-pvector (cfg-bbs cfg))])
    (define b (cfg-block cfg bb))
    (when (>= major 15) (for ([p (in-pvector (GBlock-phis b))]) (visit-addrs! p)))
    (for/fold ([ret ret]) ([g (in-pvector (GBlock-stmts b))])
      (when (and (>= major 15) (not (gcall? g))) (visit-addrs! g))
      (cond
        [(greturn? g) (or (and (greturn-retval g) (build-access-from-expr! (greturn-retval g) g #f)) ret)]
        [(gassign? g) (or (build-accesses-from-assign! cfg bb g) ret)]
        [(gcall? g)
         (define twice? (not (zero? (bitwise-and (call-ecf (S) g) ECF-RETURNS-TWICE))))
         (define r1
           (for/fold ([ret ret]) ([arg (in-pvector (gcall-args g))])
             (cond
               [twice? (disqualify-base! (if (eq? (tree-code arg) 'addr_expr) (tree-operand arg 0) arg)) ret]
               [(eq? (tree-code arg) 'addr_expr)
                (when (candidate? (get-base-address (tree-operand arg 0)))
                  (error 'sra "the address of a candidate passed to a call is not ported"))
                ret]
               [else (or (build-access-from-expr! arg g #f) ret)])))
         (define lhs (gcall-lhs g))
         (cond
           [(and lhs (not (bad-bb-terminating! cfg bb g lhs #f)))
            (when (gcall-internal? g) (error 'sra "internal call lhs (.DEFERRED_INIT) is not ported"))
            (or (build-access-from-expr! lhs g #t) r1)]
           [else r1])]
        [else ret]))))

;; ------------------------------------------------------------
;; sort_and_splice_var_accesses, build_access_trees
;; ------------------------------------------------------------

(define (compare-access-positions f1 f2)
  (define t1 (access-type f1)) (define t2 (access-type f2))
  (define (cv? t) (memq (tcode t) '(complex_type vector_type)))
  (cond
    [(not (= (access-offset f1) (access-offset f2))) (if (< (access-offset f1) (access-offset f2)) -1 1)]
    [(= (access-size f1) (access-size f2))
     (cond
       [(equal? t1 t2) 0]
       [(and (not (reg-type? t1)) (reg-type? t2)) 1]
       [(and (reg-type? t1) (not (reg-type? t2))) -1]
       [(and (not (cv? t1)) (cv? t2)) 1]
       [(and (cv? t1) (not (cv? t2))) -1]
       [(and (integral? t1) (not (integral? t2))) -1]
       [(and (not (integral? t1)) (integral? t2)) 1]
       [(and (integral? t1) (integral? t2) (not (= (tprec t1) (tprec t2)))) (- (tprec t2) (tprec t1))]
       [else (- t1 t2)])]
    [else (if (> (access-size f1) (access-size f2)) -1 1)]))

(define (path-comparable? expr)
  (let loop ([e expr])
    (cond
      [(handled-component-p e)
       (if (and (eq? (tree-code e) 'array_ref) (not (cst (tree-operand e 1)))) #f (loop (tree-operand e 0)))]
      [(eq? (tree-code e) 'mem_ref) (integer-zerop (tree-operand e 1))]
      [else #t])))

(define (same-access-path? e1 e2)
  (define e1*
    (cond
      [(eq? (tree-code e1) (tree-code e2)) e1]
      [(and (reg-type? (tree-type e1)) (eq? (tree-code e1) 'component_ref)
            (equal? (tmain (tree-type (tree-operand e1 0))) (tmain (tree-type e2))))
       (tree-operand e1 0)]
      [else #f]))
  (and e1* (ref-equal? e1* e2)))

(define (sort-and-splice! var)
  (define lst (hash-ref base-vec (decl-uid var) #f))
  (cond
    [(not lst) #f]
    [else
     (define v (list->vector (gcc-qsort (reverse lst) compare-access-positions)))
     (hash-set! base-vec (decl-uid var) (vector->list v))
     (define n (vector-length v))
     (let/ec return
       (let loop ([i 0] [first? #t] [low -1] [high 0] [reps '()])
         (cond
           [(>= i n)
            (define rs (reverse reps))
            (for ([a (in-list rs)] [b (in-list (append (cdr rs) (list #f)))]) (set-access-next-grp! a b))
            (car rs)]
           [else
            (define a (vector-ref v i))
            (define ty (access-type a))
            (define grp-write (access-write a))
            (define grp-read (not (access-write a)))
            (define swrite (and (access-write a) (reg-type? ty)))
            (define sread (and (not (access-write a)) (reg-type? ty)))
            (define aread (access-aread a))
            (define awrite (access-awrite a))
            (define multi-sreads #f)
            (define partial (access-partial-lhs a))
            (define first-scalar (reg-type? ty))
            (define unreg (access-unreg a))
            (define same (if (>= major 15) (access-same-path a) #t))
            (define bf-non-full
              (and (integral? ty) (not (eqv? (tprec ty) (access-size a))) (bf-component-ref? (access-expr a))))
            (define-values (low1 high1)
              (cond
                [(or first? (>= (access-offset a) high)) (values (access-offset a) (+ (access-offset a) (access-size a)))]
                [(and (> (access-offset a) low) (> (+ (access-offset a) (access-size a)) high)) (return #f)]
                [else (values low high)]))
            (when (and (>= major 15) (integral? ty) (not (eqv? (tprec ty) (access-size a)))
                       (hash-ref passed-by-ref (decl-uid (access-base a)) #f))
              (return #f))
            (when same (set! same (path-comparable? (access-expr a))))
            (define j
              (let jloop ([j (add1 i)])
                (cond
                  [(>= j n) j]
                  [else
                   (define ac2 (vector-ref v j))
                   (cond
                     [(or (not (= (access-offset ac2) (access-offset a))) (not (= (access-size ac2) (access-size a)))) j]
                     [else
                      (cond
                        [(access-write ac2)
                         (set! grp-write #t)
                         (set! swrite (or swrite (reg-type? (access-type ac2))))]
                        [else
                         (set! grp-read #t)
                         (when (reg-type? (access-type ac2))
                           (if sread (set! multi-sreads #t) (set! sread #t)))])
                      (set! aread (or aread (access-aread ac2)))
                      (set! awrite (or awrite (access-awrite ac2)))
                      (set! partial (or partial (access-partial-lhs ac2)))
                      (set! unreg (or unreg (access-unreg ac2)))
                      ;; relink_to_new_repr
                      (set-access-rhs-links! a (append (access-rhs-links a) (access-rhs-links ac2)))
                      (set-access-rhs-links! ac2 '())
                      (set-access-lhs-links! a (append (access-lhs-links a) (access-lhs-links ac2)))
                      (set-access-lhs-links! ac2 '())
                      ;; types_risk_mangled_binary_repr_p is false for every mode
                      ;; here (mode_can_transfer_bits)
                      (when (and bf-non-full (not (integral? (access-type ac2)))) (set! unreg #t))
                      (when (and (>= major 15) (not first-scalar) (not (types-compatible-p (S) ty (access-type ac2))))
                        (hash-set! cannot-away (decl-uid (access-base a)) #t))
                      (when (and same (or (and (>= major 15) (not (access-same-path ac2)))
                                          (not (same-access-path? (access-expr a) (access-expr ac2)))))
                        (set! same #f))
                      (set-access-rep! ac2 a)
                      (jloop (add1 j))])])))
            (set-access-rep! a a)
            (set-access-wr! a grp-write)
            (set-access-read! a grp-read)
            (set-access-sread! a sread)
            (set-access-swrite! a swrite)
            (set-access-aread! a aread)
            (set-access-awrite! a awrite)
            (set-access-hint! a multi-sreads)
            (set-access-partial-lhs! a partial)
            (set-access-unreg! a unreg)
            (set-access-same-path! a same)
            (loop j #f low1 high1 (cons a reps))])))]))

;; build_access_subtree -> (values ok? next)
(define (build-access-subtree root)
  (define limit (+ (access-offset root) (access-size root)))
  (let loop ([cur (access-next-grp root)] [last #f])
    (cond
      [(and cur (<= (+ (access-offset cur) (access-size cur)) limit))
       (if last (set-access-next-sibling! last cur) (set-access-first-child! root cur))
       (set-access-parent! cur root)
       (set-access-wr! cur (or (access-wr cur) (access-wr root)))
       (define-values (ok? nxt) (build-access-subtree cur))
       (if ok? (loop nxt cur) (values #f nxt))]
      [(and cur (< (access-offset cur) limit)) (values #f cur)]
      [else (values #t cur)])))
(define (build-access-trees! first)
  (let loop ([a first])
    (cond
      [(not a) #t]
      [else
       (define-values (ok? nxt) (build-access-subtree a))
       (cond [ok? (set-access-next-grp! a nxt) (loop nxt)] [else #f])])))

(define (children a) (let loop ([c (access-first-child a)]) (if c (cons c (loop (access-next-sibling c))) '())))
(define (roots-of var) (let loop ([a (first-repr var)]) (if a (cons a (loop (access-next-grp a))) '())))
(define (first-repr var) (let ([l (hash-ref base-vec (decl-uid var) #f)]) (and l (pair? l) (car l))))

;; ------------------------------------------------------------
;; references
;; ------------------------------------------------------------

;; reference_alias_ptr_type (the C subset, as ivopts.rkt)
(define (reference-alias-ptr-type ref)
  (define-values (inner t)
    (let loop ([x ref] [t ref])
      (if (handled-component-p x)
          (loop (tree-operand x 0) (if (eq? (tree-code x) 'view_convert_expr) (tree-operand x 0) t))
          (values x t))))
  (define (offset-type r) (tree-type (tree-operand r 1)))
  (cond
    [(and (eq? (tree-code inner) 'mem_ref) (type-attr (S) (offset-type inner) 'ref-all #f)) (offset-type inner)]
    [(eq? (tree-code inner) 'target_mem_ref) (offset-type inner)]
    [(and (eq? (tree-code inner) 'mem_ref)
          (not (equal? (tmain (tree-type inner)) (tmain (type-type (S) (offset-type inner)))))
          (or (< major 15)
              (let ([pointee (tmain (type-type (S) (offset-type inner)))])
                (let loop ([x t])
                  (if (and (handled-component-p x) (not (equal? (tmain (tree-type x)) pointee)))
                      (loop (tree-operand x 0))
                      (eq? (tree-code x) 'mem_ref))))))
     (offset-type inner)]
    [(memq (tree-code t) '(mem_ref target_mem_ref)) (offset-type t)]
    [else (ptr-to (tmain (tree-type t)))]))

(define (ptr-to ty) (let-values ([(pt s) (pointer-to (S) ty)]) (gs! s) pt))
(define (addr-of d) (build1 (S) 'addr_expr (ptr-to (tree-type d)) d))

;; build_ref_for_offset (GSI #f: no statement may be needed)
(define (build-ref-for-offset base offset exp-type gsi insert-after?)
  (define byte-offset (quotient offset 8))
  (define-values (b boff) (get-addr-base-and-unit-offset (S) base))
  (define-values (ptr off)
    (cond
      [(not b) (error 'sra "build_ref_for_offset of a variable-offset reference is not ported")]
      [(eq? (tree-code b) 'mem_ref)
       (define o1 (tree-operand b 1))
       (values (tree-operand b 0) (build-int-cst (S) (tree-type o1) (+ (integer-cst-value o1) boff byte-offset)))]
      [else
       (values (addr-of b) (build-int-cst (S) (reference-alias-ptr-type base) (+ boff byte-offset)))]))
  (define m (build2 (S) 'mem_ref exp-type ptr off))
  (if (tree-this-volatile base) (tree-set-attr m 'volatile #t) m))

(define (tree-set-op0 t x) (tree-set-operand t 0 x))

;; build_reconstructed_reference
(define (build-reconstructed-reference base model)
  (define chain
    (let loop ([e (access-expr model)])
      (if (handled-component-p e) (cons e (loop (tree-operand e 0))) (list e))))
  ;; start just below the outermost union (the deepest component whose
  ;; operand has a union type)
  (define start
    (for/fold ([s 0]) ([e (in-list chain)] [i (in-naturals)] #:when (handled-component-p e))
      (if (eq? (tcode (tree-type (tree-operand e 0))) 'union_type) i s)))
  (define prev
    (let loop ([i start] [prev #f])
      (define e (list-ref chain i))
      (cond
        [(types-compatible-p (S) (tree-type e) (tree-type base)) prev]
        [(not (handled-component-p e)) 'fail]
        [else (loop (add1 i) i)])))
  (cond
    [(or (eq? prev 'fail) (not prev)) #f]
    [else
     (let rebuild ([i 0])
       (define e (list-ref chain i))
       (if (= i prev) (tree-set-op0 e base) (tree-set-op0 e (rebuild (add1 i)))))]))

(define (build-ref-for-model base offset model gsi insert-after?)
  (define mexpr (access-expr model))
  (cond
    [(bf-component-ref? mexpr)
     (define fld (tree-operand mexpr 1))
     (define t (build-ref-for-offset base (- offset (fld-pos fld)) (tree-type (tree-operand mexpr 0)) gsi insert-after?))
     (build3 (S) 'component_ref (tree-type fld) t fld #f)]
    [else
     (define res
       (and (access-same-path model)
            (not (tree-this-volatile base))
            (if (>= major 15)
                (or (= offset (access-offset model)) (and gsi (<= offset (access-offset model))))
                (<= offset (access-offset model)))
            (build-reconstructed-reference base model)))
     (or res (build-ref-for-offset base offset (access-type model) gsi insert-after?))]))

;; build_user_friendly_ref_for_offset -> expr or #f
(define (build-user-friendly-ref res0 type0 offset0 exp-type)
  (let loop ([res res0] [type type0] [offset offset0])
    (cond
      [(and (= offset 0) exp-type (types-compatible-p (S) exp-type type)) res]
      [else
       (case (tcode type)
         [(union_type qual_union_type record_type)
          (for/or ([fld (in-list (type-fields type))])
            (define pos (fld-pos fld))
            (define size (fld-size fld))
            (and pos size
                 (if (= size 0) (= pos offset) (and (<= pos offset) (> (+ pos size) offset)))
                 (loop (build3 (S) 'component_ref (tree-type fld) res fld #f) (tree-type fld) (- offset pos))))]
         [(array_type)
          (define et (type-type (S) type))
          (define el-size (tsize et))
          (define dom (type-attr (S) type 'domain #f))
          (define minidx (and dom (cst (type-attr (S) dom 'min #f))))
          (cond
            [(or (not el-size) (not minidx) (= el-size 0)) #f]
            [else
             (define index (build-int-cst (S) dom (+ (quotient offset el-size) minidx)))
             (loop (build4 (S) 'array_ref et res index #f #f) et (remainder offset el-size))])]
         [else (and (= offset 0) (not exp-type) res)])])))

;; ------------------------------------------------------------
;; propagation across assign links
;; ------------------------------------------------------------

(define (child-would-conflict acc norm-offset size)   ; -> (values conflict? exact-match)
  (let loop ([c (access-first-child acc)])
    (cond
      [(not c) (values #f #f)]
      [(and (= (access-offset c) norm-offset) (= (access-size c) size)) (values #t c)]
      [(and (< (access-offset c) (+ norm-offset size)) (> (+ (access-offset c) (access-size c)) norm-offset)) (values #t #f)]
      [else (loop (access-next-sibling c))])))

(define (create-artificial-child-access! parent model new-offset set-read? set-write?)
  (define base (access-base parent))
  (define a (make-access base new-offset (access-size model)))
  (define fr (build-user-friendly-ref base (tree-type base) new-offset (access-type model)))
  (set-access-expr! a (or fr (begin (set-access-no-warning! a #t) (build-ref-for-model base new-offset model #f #f))))
  (set-access-type! a (access-type model))
  (set-access-parent! a parent)
  (set-access-read! a set-read?)
  (set-access-wr! a set-write?)
  ;; insert among the children by offset
  (let loop ([prev #f] [c (access-first-child parent)])
    (cond
      [(and c (< (access-offset c) new-offset)) (loop c (access-next-sibling c))]
      [else
       (set-access-next-sibling! a c)
       (if prev (set-access-next-sibling! prev a) (set-access-first-child! parent a))]))
  a)

(define (subtree-mark-written-and-rhs-enqueue! a)
  (unless (access-wr a)
    (set-access-wr! a #t)
    (push-rhs-queue! a)
    (for ([c (in-list (children a))]) (subtree-mark-written-and-rhs-enqueue! c))))

(define (budget-for-propagation! decl)
  (define b (hash-ref budget (decl-uid decl) 32))
  (cond
    [(= b 0) #f]
    [else (hash-set! budget (decl-uid decl) (sub1 b)) #t]))

(define (access-or-child-written? a)
  (or (access-wr a) (for/or ([c (in-list (children a))]) (access-or-child-written? c))))

(define (propagate-from-rhs! lacc racc)
  (define norm-delta (- (access-offset lacc) (access-offset racc)))
  (define ret #f)
  (unless (access-wr lacc)
    (when (access-wr racc) (subtree-mark-written-and-rhs-enqueue! lacc) (set! ret #t)))
  (cond
    [(or (reg-type? (access-type lacc)) (access-unreg lacc) (access-unreg racc))
     (unless (access-wr lacc) (set! ret #t) (subtree-mark-written-and-rhs-enqueue! lacc))
     ret]
    [(reg-type? (access-type racc))
     (unless (access-wr lacc) (set! ret #t) (subtree-mark-written-and-rhs-enqueue! lacc))
     (when (and (not (access-first-child lacc)) (not (access-first-child racc)))
       (define t (build-user-friendly-ref (access-base lacc) (tree-type (access-base lacc)) (access-offset lacc) (access-type racc)))
       (set-access-type! lacc (access-type racc))
       (cond
         [t (set-access-expr! lacc t) (set-access-same-path! lacc #t)]
         [else
          (set-access-expr! lacc (build-ref-for-model (access-base lacc) (access-offset lacc) racc #f #f))
          (set-access-no-warning! lacc #t)
          (set-access-same-path! lacc #f)]))
     ret]
    [else
     (for ([rchild (in-list (children racc))])
       (define norm-offset (+ (access-offset rchild) norm-delta))
       (define-values (conflict? new-acc) (child-would-conflict lacc norm-offset (access-size rchild)))
       (cond
         [conflict?
          (cond
            [new-acc
             (when (and (not (access-wr new-acc)) (access-wr rchild))
               (subtree-mark-written-and-rhs-enqueue! new-acc)
               (set! ret #t))
             (set-access-hint! rchild #t)
             (set-access-hint! new-acc (or (access-hint new-acc) (access-read new-acc)))
             (when (and (access-first-child rchild) (propagate-from-rhs! new-acc rchild))
               (set! ret #t)
               (push-rhs-queue! new-acc))]
            [else
             (unless (access-wr lacc) (set! ret #t) (subtree-mark-written-and-rhs-enqueue! lacc))])]
         [(or (access-unreg rchild) (not (budget-for-propagation! (access-base lacc))))
          (when (and (not (access-wr lacc)) (access-or-child-written? rchild))
            (set! ret #t)
            (subtree-mark-written-and-rhs-enqueue! lacc))]
         [else
          (set-access-hint! rchild #t)
          (define na
            (if (not (types-compatible-p (S) (access-type lacc) (access-type rchild)))
                (create-artificial-child-access! lacc rchild norm-offset #f (or (access-wr lacc) (access-wr rchild)))
                lacc))
          (when (access-first-child racc) (propagate-from-rhs! na rchild))
          (push-rhs-queue! lacc)
          (set! ret #t)]))
     ret]))

(define (propagate-from-lhs! lacc racc)
  (cond
    [(or (reg-type? (access-type racc)) (access-unreg lacc) (access-unreg racc)) #f]
    [else
     (define norm-delta (- (access-offset racc) (access-offset lacc)))
     (for/fold ([ret #f]) ([lchild (in-list (children lacc))])
       (define norm-offset (+ (access-offset lchild) norm-delta))
       (define-values (conflict? matching)
         (if (access-unreg lchild) (values #t #f) (child-would-conflict racc norm-offset (access-size lchild))))
       (cond
         [(or (access-unreg lchild) conflict? (not (budget-for-propagation! (access-base racc))))
          (when (and matching (propagate-from-lhs! lchild matching)) (push-lhs-queue! matching))
          ret]
         [else
          (cond
            [(not (types-compatible-p (S) (access-type racc) (access-type lchild)))
             (define na (create-artificial-child-access! racc lchild norm-offset #t #f))
             (set-access-prop-from-lhs! na #t)
             (propagate-from-lhs! lchild na)]
            [else (propagate-from-lhs! lchild racc)])
          #t]))]))

(define (propagate-all-subaccesses!)
  (let loop ()
    (when (pair? rhs-queue)
      (define r0 (car rhs-queue))
      (set! rhs-queue (cdr rhs-queue))
      (set-access-rhs-queued! r0 #f)
      (define racc (or (access-rep r0) r0))
      (for ([l (in-list (access-rhs-links racc))])
        (define lacc0 (alink-lacc l))
        (when (candidate? (access-base lacc0))
          (define lacc (access-rep lacc0))
          (define reque?
            (cond
              [(not (candidate? (access-base racc)))
               (cond [(not (access-wr lacc)) (subtree-mark-written-and-rhs-enqueue! lacc) #t] [else #f])]
              [else (propagate-from-rhs! lacc racc)]))
          (when reque?
            (let up ([a lacc]) (when a (push-rhs-queue! a) (up (access-parent a)))))))
      (loop)))
  (let loop ()
    (when (pair? lhs-queue)
      (define l0 (car lhs-queue))
      (set! lhs-queue (cdr lhs-queue))
      (set-access-lhs-queued! l0 #f)
      (define lacc (or (access-rep l0) l0))
      (when (candidate? (access-base lacc))
        (for ([l (in-list (access-lhs-links lacc))])
          (define racc (let ([r (alink-racc l)]) (or (access-rep r) r)))
          (when (and (candidate? (access-base racc)) (propagate-from-lhs! lacc racc))
            (push-lhs-queue! racc))))
      (loop))))

;; ------------------------------------------------------------
;; total scalarization
;; ------------------------------------------------------------

(define (can-totally-scalarize-forest? root)
  (let loop ([a root])
    (and (not (access-unreg a))
         (zero? (modulo (access-offset a) 8))
         (zero? (modulo (access-size a) 8))
         (not (and (reg-type? (access-type a)) (access-first-child a)))
         (for/and ([c (in-list (children a))]) (loop c)))))

;; totally_scalarizable_type_p (GCC 15, without padding collection) =
;; GCC 12's scalarizable_type_p
(define (totally-scalarizable-type? type)
  (cond
    [(reg-type? type) #t]
    [else
     (case (tcode type)
       [(record_type)
        (let loop ([fs (type-fields type)] [prev #f])
          (cond
            [(null? fs) #t]
            [else
             (define f (car fs))
             (define sz (fld-size f))
             (cond
               [(not (tree-attr f 'size #f)) #f]
               [(eqv? sz 0) (loop (cdr fs) prev)]
               [else
                (define pos (fld-pos f))
                (cond
                  [(and prev (<= pos prev)) #f]
                  [(bit-field? f) #f]
                  [(not (totally-scalarizable-type? (tree-type f))) #f]
                  [else (loop (cdr fs) pos)])])]))]
       [(array_type)
        (define dom (type-attr (S) type 'domain #f))
        (define et (type-type (S) type))
        (define tsz (tsize type))
        (define esz (tsize et))
        (cond
          [(or (not dom) (not tsz) (not esz) (<= esz 8) (not (cst (type-attr (S) dom 'min #f)))) #f]
          [(and (= tsz 0) (not (type-attr (S) dom 'max #f))) (totally-scalarizable-type? et)]
          [(or (<= tsz 0) (not (cst (type-attr (S) dom 'max #f)))) #f]
          [else (totally-scalarizable-type? et)])]
       [else #f])]))

;; a slot: (cons 'child parent) or (cons 'sib access)
(define (slot-ref s) (if (eq? (car s) 'child) (access-first-child (cdr s)) (access-next-sibling (cdr s))))
(define (slot-set! s v) (if (eq? (car s) 'child) (set-access-first-child! (cdr s) v) (set-access-next-sibling! (cdr s) v)))

(define (create-total-access-and-reshape! parent pos size type expr ptr)
  (let/ec return
    (define p
      (let loop ([p ptr])
        (define c (slot-ref p))
        (cond
          [(and c (< (access-offset c) (+ pos size)))
           (when (> (+ (access-offset c) (access-size c)) (+ pos size)) (return #f))
           (loop (cons 'sib c))]
          [else p])))
    (define next-child (slot-ref ptr))
    (define next-sib (slot-ref p))
    (define a (make-access (access-base parent) pos size))
    (set-access-expr! a expr)
    (set-access-type! a type)
    (set-access-parent! a parent)
    (set-access-wr! a (access-wr parent))
    (set-access-total! a #t)
    (set-access-hint! a #t)
    (set-access-same-path! a #f)
    (set-access-next-sibling! a next-sib)
    (slot-set! ptr a)
    (unless (equal? p ptr)
      (set-access-first-child! a next-child)
      (slot-set! p #f)
      (let loop ([c next-child]) (when c (set-access-parent! c a) (loop (access-next-sibling c)))))
    a))

(define (access-and-field-type-match? outer inner)
  (cond
    [(equal? (tmain outer) (tmain inner)) #t]
    [(not (eq? (tcode outer) 'record_type)) #f]
    [else
     (let loop ([fs (type-fields outer)])
       (cond
         [(null? fs) #f]
         [else
          (define f (car fs))
          (cond
            [(not (eqv? (cst (tree-attr f 'offset #f)) 0)) #f]
            [(equal? (tmain (tree-type f)) inner) #t]
            [(eq? (tcode (tree-type f)) 'record_type) (loop (type-fields (tree-type f)))]
            [else #f])]))]))

;; total_should_skip_creating_access; LAST is a box holding the last seen sibling
(define (total-should-skip parent last type pos size)
  (let/ec return
    (define next
      (let loop ([n (if (unbox last) (access-next-sibling (unbox last)) (access-first-child parent))])
        (cond
          [(and n (< (access-offset n) pos))
           (when (> (+ (access-offset n) (access-size n)) pos) (return 'failed))
           (set-box! last n)
           (loop (access-next-sibling n))]
          [else n])))
    (cond
      [(and next (= (access-offset next) pos) (= (access-size next) size))
       (when (and (not (reg-type? (access-type next)))
                  (or (not (access-and-field-type-match? type (access-type next)))
                      (not (totally-scalarize-subtree! next))))
         (return 'failed))
       (set-box! last next)
       'done]
      [(and next (< (access-offset next) (+ pos size)) (> (+ (access-offset next) (access-size next)) (+ pos size))) 'failed]
      [(reg-type? type)
       (let loop ([n next] [covered pos] [skipping #f])
         (cond
           [(and n (<= (+ (access-offset n) (access-size n)) (+ pos size)))
            (when (or (not (= (access-offset n) covered)) (not (reg-type? (access-type n)))) (return 'failed))
            (set-box! last n)
            (loop (access-next-sibling n) (+ covered (access-size n)) #t)]
           [skipping (if (= covered (+ pos size)) 'done 'failed)]
           [else 'create]))]
      [else 'create])))

(define (totally-scalarize-subtree! root)
  (define last (box #f))
  (define (slot) (if (unbox last) (cons 'sib (unbox last)) (cons 'child root)))
  (define (one! type pos size nref)
    (case (total-should-skip root last type pos size)
      [(failed) #f]
      [(done) #t]
      [else
       (define nc (create-total-access-and-reshape! root pos size type nref (slot)))
       (cond
         [(not nc) #f]
         [(and (not (reg-type? type)) (not (totally-scalarize-subtree! nc))) #f]
         [else (set-box! last nc) #t])]))
  (case (tcode (access-type root))
    [(record_type)
     (for/and ([f (in-list (type-fields (access-type root)))])
       (define fsize (fld-size f))
       (cond
         [(eqv? fsize 0) #t]
         [else
          (define pos (+ (access-offset root) (fld-pos f)))
          (and (<= (+ pos fsize) (+ (access-offset root) (access-size root)))
               (one! (tree-type f) pos fsize (build3 (S) 'component_ref (tree-type f) (access-expr root) f #f)))]))]
    [(array_type)
     (define rt (access-type root))
     (define et (type-type (S) rt))
     (define el-size (tsize et))
     (define dom (type-attr (S) rt 'domain #f))
     (define minv (cst (type-attr (S) dom 'min #f)))
     (define maxt (type-attr (S) dom 'max #f))
     (cond
       [(not maxt) #t]
       [else
        (define prec (or (type-attr (S) dom 'precision #f) 64))
        (define (sx v) (if (type-attr (S) dom 'unsigned #f) v
                           (let ([m (bitwise-and v (sub1 (arithmetic-shift 1 prec)))])
                             (if (bitwise-bit-set? m (sub1 prec)) (- m (arithmetic-shift 1 prec)) m))))
        (define maxv (sx (cst maxt)))
        (let loop ([idx (sx minv)] [pos (access-offset root)])
          (cond
            [(> idx maxv) #t]
            [(one! et pos el-size (build4 (S) 'array_ref et (access-expr root) (build-int-cst (S) dom idx) #f #f))
             (loop (add1 idx) (+ pos el-size))]
            [else #f]))])]
    [else (error 'sra "totally_scalarize_subtree: unexpected type")]))

;; ------------------------------------------------------------
;; analysis
;; ------------------------------------------------------------

(define (uid-name d) (let ([n (decl-name d)]) (if n (format "~aD.~a" n (decl-uid d)) (format "D.~a" (decl-uid d)))))

;; make_fancy_name
(define (fancy-name expr)
  (define (dname d) (or (decl-name d) (format "D~a" (decl-uid d))))
  (let loop ([e expr])
    (cond
      [(decl? e) (dname e)]
      [else
       (case (tree-code e)
         [(component_ref) (string-append (loop (tree-operand e 0)) "$" (dname (tree-operand e 1)))]
         [(array_ref)
          (define idx (tree-operand e 1))
          (string-append (loop (tree-operand e 0)) "$" (if (cst idx) (number->string (cst idx)) ""))]
         [(bit_field_ref addr_expr) (loop (tree-operand e 0))]
         [(mem_ref)
          (string-append (loop (tree-operand e 0))
                         (if (integer-zerop (tree-operand e 1)) "" (format "$~a" (integer-cst-value (tree-operand e 1)))))]
         [else ""])])))

(define (create-access-replacement! a)
  (define type (access-type a))
  (define base (access-base a))
  (define-values (v st1) (create-tmp-var-raw (S) type "SR"))
  (gs! (gimple-add-tmp-var st1 v))
  (define named? (and (decl-name base) (not (decl-flag (S) base 'ignored #f)) (not (decl-flag (S) base 'artificial #f))))
  (define repl
    (let* ([r (tree-set-attr v 'ignored (and (decl-flag (S) base 'ignored #f) #t))]
           [r (if named? (tree-set-attr r 'name (fancy-name (access-expr a))) r)]
           [r (if (and (access-partial-lhs a) (reg-type? type)) (tree-set-attr r 'not-gimple-reg #t) r)])
      r))
  (when (and (access-partial-lhs a) (reg-type? type)) (error 'sra "a partial-lhs replacement is not ported"))
  ;; the declaration recorded by gimple_add_tmp_var gets the final name
  (gs! (set-decl-flag (S) (S-fndecl) 'added-locals
                      (for/list ([d (in-list (decl-flag (S) (S-fndecl) 'added-locals '()))])
                        (if (eqv? (decl-uid d) (decl-uid repl)) repl d))))
  (msg! "Created a replacement for ~a offset: ~a, size: ~a: ~a"
        (print-expr (S) base) (access-offset a) (access-size a) (uid-name repl))
  repl)
(define (S-fndecl) (GS-fndecl (S)))

(define (analyze-access-subtree! root parent allow? totally?)
  (define limit (+ (access-offset root) (access-size root)))
  (define scalar? (reg-type? (access-type root)))
  (when parent
    (when (access-read parent) (set-access-read! root #t))
    (when (access-aread parent) (set-access-aread! root #t))
    (when (access-wr parent) (set-access-wr! root #t))
    (when (access-awrite parent) (set-access-awrite! root #t))
    (unless (access-same-path parent) (set-access-same-path! root #f)))
  (define allow1 (and allow? (not (access-unreg root)) (not (and (not totally?) (access-prop-from-lhs root)))))
  (define-values (covered-to hole sth)
    (for/fold ([covered-to (access-offset root)] [hole #f] [sth #f]) ([c (in-list (children root))])
      (define-values (ct0 hole0)
        (if (and totally? (>= major 15)) (values (access-offset c) hole) (values covered-to (or hole (< covered-to (access-offset c))))))
      (define s (analyze-access-subtree! c root (and allow1 (not scalar?) (or (< major 15) (not (access-partial-lhs root)))) totally?))
      (set-access-unscal-data! root (or (access-unscal-data root) (access-unscal-data c)))
      (define-values (ct1 hole1) (if (access-covered c) (values (+ ct0 (access-size c)) hole0) (values ct0 #t)))
      (values (if (and totally? (>= major 15) (not hole1)) limit ct1) hole1 (or sth s))))
  (define-values (hole2 sth2)
    (cond
      [(and allow1 scalar? (not (access-first-child root))
            (or totally? (not (access-total root)))
            (or totally? (access-hint root)
                (and (or (access-sread root) (access-aread root)) (or (access-swrite root) (access-awrite root)))))
       (define rt (access-type root))
       (when (and (integral? rt)
                  (or (not (memq (tcode rt) '(integer_type bitint_type))) (not (eqv? (tprec rt) (access-size root))))
                  (not (bf-component-ref? (access-expr root))))
         (when (eq? (tcode rt) 'bitint_type) (error 'sra "_BitInt replacement type is not ported"))
         (define nt (nonstandard-int-type (access-size root) (and (type-attr (S) rt 'unsigned #f) #t)))
         (set-access-type! root nt)
         (set-access-expr! root (build-ref-for-offset (access-base root) (access-offset root) nt #f #f)))
       (set-access-replaced! root #t)
       (set-access-repl! root (create-access-replacement! root))
       (values #f #t)]
      [else
       (define sth1
         (or sth
             (and allow1 scalar? (not (access-first-child root)) (not (access-total root))
                  (or (access-swrite root) (access-awrite root))
                  (not (hash-ref cannot-away (decl-uid (access-base root)) #f)))))
       (when (or scalar? (not allow1)) (set-access-total! root #f))
       (values (or hole (< covered-to limit)) sth1)]))
  (define hole3 (and hole2 (not (and (< major 15) totally?))))
  (cond
    [(not hole3) (set-access-covered! root #t)]
    [(or (access-wr root) (eq? (tree-code (access-base root)) 'parm_decl)) (set-access-unscal-data! root #t)])
  sth2)

(define (analyze-all! fndecl)
  (for ([uid (in-list (sort (hash-keys cands) <))])
    (define var (hash-ref cands uid))
    (define a (sort-and-splice! var))
    (unless (and a (build-access-trees! a)) (disqualify! var)))
  (propagate-all-subaccesses!)
  (define max-size (* 2 8 8))
  (for ([uid (in-list (sort (hash-keys cands) <))]
        #:when (and (hash-ref should-away uid #f) (not (hash-ref cannot-away uid #f))))
    (define var (hash-ref cands uid))
    (when (and (eq? (tree-code var) 'var_decl)
               (<= (tsize (tree-type var)) max-size)
               (for/and ([r (in-list (roots-of var))])
                 (and (can-totally-scalarize-forest? r) (totally-scalarizable-type? (access-type r)))))
      (define ok?
        (for/and ([r (in-list (roots-of var))])
          (or (reg-type? (access-type r)) (totally-scalarize-subtree! r))))
      (when ok? (for ([r (in-list (roots-of var))]) (set-access-total! r #t)))))
  (for/fold ([res 0]) ([uid (in-list (sort (hash-keys cands) <))])
    (define var (hash-ref cands uid))
    (define any?
      (for/fold ([any #f]) ([r (in-list (roots-of var))])
        (or (analyze-access-subtree! r #f #t (access-total r)) any)))
    (cond [any? (add1 res)] [else (disqualify! var) res])))

;; ------------------------------------------------------------
;; modification
;; ------------------------------------------------------------

(define m #f)              ; the mfn
(define the-vop #f)
(define rename-vops? #f)

(define (find-access-in-subtree a0 offset size)
  (define a
    (let loop ([a a0])
      (cond
        [(and a (or (not (= (access-offset a) offset)) (not (= (access-size a) size))))
         (loop (let cl ([c (access-first-child a)])
                 (if (and c (<= (+ (access-offset c) (access-size c)) offset)) (cl (access-next-sibling c)) c)))]
        [else a])))
  (and a
       (let loop ([a a])
         (define c (access-first-child a))
         (if (and c (= (access-offset c) offset) (= (access-size c) size)) (loop c) a))))

(define (get-var-base-offset-size-access base offset size)
  (define a (let loop ([a (first-repr base)])
              (if (and a (<= (+ (access-offset a) (access-size a)) offset)) (loop (access-next-grp a)) a)))
  (and a (find-access-in-subtree a offset size)))

(define (get-access-for-expr expr0)
  (define expr (if (eq? (tree-code expr0) 'view_convert_expr) (tree-operand expr0 0) expr0))
  (define-values (base off size maxsize) (get-ref-base-and-extent (S) expr))
  (cond
    [(or (< maxsize 0) (not (decl? base))) #f]
    [(let ([ds (decl-size base)]) (and ds (or (< off 0) (<= ds off)))) #f]
    [(or (= maxsize 0) (not (candidate? base))) #f]
    [else (get-var-base-offset-size-access base off maxsize)]))

(define (has-children? a) (and a (access-first-child a) #t))
(define (has-replacements? a)
  (or (access-replaced a) (for/or ([c (in-list (children a))]) (has-replacements? c))))

;; a statement built here: the operand scanner gives a load or store bare
;; `.MEM' operands (rename_vops)
(define (with-bare-vops g)
  (define-values (vu? vd?) (stmt-vops (S) g))
  (cond
    [(or vu? vd?)
     (unless the-vop (error 'sra "a memory statement without a virtual operand"))
     (set! rename-vops? #t)
     (let* ([g (if vu? (stmt-set-flag g 'vuse the-vop) g)]
            [g (if vd? (stmt-set-flag g 'vdef the-vop) g)])
       g)]
    [else g]))

(define (build-assign lhs rhs loc) (with-bare-vops (gimple-build-assign (S) lhs rhs loc)))
;; gsi: a box holding the current statement id
(define (insert! gsi g after?)
  (cond
    [after? (set-box! gsi (mfn-insert-after! m (unbox gsi) g))]
    [else (mfn-insert-before! m (unbox gsi) g)]))

(define (release! name)
  (mfn-release-name! m name)
  (gs! (ssa-queue-release (S) (ssa-name-version name))))
;; unlink_stmt_vdef + gsi_remove + release_defs
(define (remove-stmt! id)
  (define g (mfn-stmt m id))
  (mfn-unlink-vdef! m id)
  (define defs (stmt-defs-for-release (mfn-stmt m id)))
  (mfn-remove! m id)
  (for ([d (in-list defs)]) (gs! (ssa-queue-release (S) (ssa-name-version d))))
  (void g))
(define (gsi-remove! gsi)
  (define id (unbox gsi))
  (define nxt (mfn-next m id))
  (remove-stmt! id)
  (set-box! gsi nxt))

;; update_stmt of a modified statement: operands rescanned
(define (update-stmt! id g1)
  (mfn-replace! m id g1)
  (define-values (vu? vd?) (stmt-vops (S) g1))
  (define vdef (stmt-vdef (mfn-stmt m id)))
  (when (and vdef (not vd?))
    (mfn-unlink-vdef! m id)
    (when (ssa-name? vdef) (release! vdef))
    (mfn-replace! m id (stmt-set-flag (mfn-stmt m id) 'vdef #f)))
  (when (and vd? (not vdef))
    (set! rename-vops? #t)
    (mfn-replace! m id (stmt-set-flag (mfn-stmt m id) 'vdef the-vop)))
  (define g2 (mfn-stmt m id))
  (when (and (stmt-vuse g2) (not vu?)) (mfn-replace! m id (stmt-set-flag g2 'vuse #f)))
  (when (and vu? (not (stmt-vuse (mfn-stmt m id))))
    (set! rename-vops? #t)
    (mfn-replace! m id (stmt-set-flag (mfn-stmt m id) 'vuse the-vop))))

(define (generate-subtree-copies! a0 agg top-offset start-offset chunk-size gsi write? insert-after? loc)
  (let loop ([a a0])
    (when a
      (cond
        [(and (> chunk-size 0) (>= (access-offset a) (+ start-offset chunk-size))) (void)]
        [else
         (when (and (access-replaced a) (or (= chunk-size 0) (> (+ (access-offset a) (access-size a)) start-offset)))
           (define repl (access-repl a))
           (define expr (build-ref-for-model agg (- (access-offset a) top-offset) a gsi insert-after?))
           (when (access-partial-lhs a) (error 'sra "force_gimple_operand of a partial lhs is not ported"))
           (insert! gsi (if write? (build-assign repl expr loc) (build-assign expr repl loc)) insert-after?))
         (when (access-first-child a)
           (generate-subtree-copies! (access-first-child a) agg top-offset start-offset chunk-size gsi write? insert-after? loc))
         (loop (access-next-sibling a))]))))

(define (init-subtree-with-zero! a gsi after? loc)
  (when (access-replaced a)
    (insert! gsi (build-assign (access-repl a) (build-zero-cst (S) (access-type a)) loc) after?))
  (for ([c (in-list (children a))]) (init-subtree-with-zero! c gsi after? loc)))

(define (clobber-subtree! a gsi after? loc)
  (when (access-replaced a)
    (insert! gsi (build-assign (access-repl a) (build-clobber (access-type a) 'undef) loc) after?))
  (for ([c (in-list (children a))]) (clobber-subtree! c gsi after? loc)))

;; sra_modify_expr -> (values new-expr modified?)
(define (modify-expr! expr0 write? stmt-gsi refresh-gsi g)
  (define bfr? (and (eq? (tree-code expr0) 'bit_field_ref) (or (< major 15) write? (not (handled-bf-read? expr0)))))
  (define e1 (if bfr? (tree-operand expr0 0) expr0))
  (define cplx? (memq (tree-code e1) '(realpart_expr imagpart_expr)))
  (define e (if cplx? (tree-operand e1 0) e1))
  (define a (get-access-for-expr e))
  (cond
    [(not a) (values expr0 #f)]
    [else
     (define type (tree-type e))
     (define loc (stmt-loc g))
     (when (and write? (stmt-ends-bb? g)) (error 'sra "insertion on an outgoing edge is not ported"))
     (define new-e
       (cond
         [(access-replaced a)
          (define repl (access-repl a))
          (cond
            [(and (not bfr?) (not (useless-type-conversion-p (S) type (access-type a))))
             (when cplx? (error 'sra "partial complex access is not ported"))
             (define ref (build-ref-for-model e 0 a stmt-gsi #f))
             (cond
               [write? (insert! refresh-gsi (build-assign repl ref loc) #t)]
               [(decl-flag (S) (access-base a) 'readonly #f) (void)]
               [else (insert! stmt-gsi (build-assign ref repl loc) #f)])
             e]
            [else repl])]
         [else e]))
     (when (and (access-first-child a) (not (decl-flag (S) (access-base a) 'readonly #f)))
       (define-values (start chunk)
         (if (and bfr? (cst (tree-operand expr0 1)) (cst (tree-operand expr0 2)))
             (values (+ (access-offset a) (cst (tree-operand expr0 2))) (cst (tree-operand expr0 1)))
             (values 0 0)))
       (generate-subtree-copies! (access-first-child a) e (access-offset a) start chunk
                                 (if write? refresh-gsi stmt-gsi) write? write? loc))
     (define rebuilt
       (let* ([x (if cplx? (tree-set-op0 e1 new-e) new-e)]
              [x (if bfr? (tree-set-op0 expr0 x) x)])
         x))
     (values (if (and (eq? new-e e)) expr0 rebuilt) #t)]))


(define (set-assign-lhs g lhs) (gassign (gassign-loc g) (gassign-flags g) lhs (gassign-code g) (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g)))
(define (set-assign-rhs-from-tree g rhs)
  (define-values (code a b c) (extract-ops-from-tree (S) rhs))
  (gassign (gassign-loc g) (gassign-flags g) (gassign-lhs g) code a b c))

;; handle_unscalarized_data_in_subtree; SAD a mutable hash
(define (handle-unscalarized! sad)
  (define top (hash-ref sad 'top-racc))
  (cond
    [(decl-flag (S) (access-base top) 'readonly #f) (hash-set! sad 'refreshed 'right)]
    [else
     (define src
       (cond
         [(access-unscal-data top) (hash-set! sad 'refreshed 'right) (hash-ref sad 'rhs)]
         [else (hash-set! sad 'refreshed 'left) (hash-ref sad 'lhs)]))
     (generate-subtree-copies! (access-first-child top) src (access-offset top) 0 0 (hash-ref sad 'old-gsi) #f #f (hash-ref sad 'loc))]))

(define (load-assign-lhs-subreplacements! lacc0 sad)
  (for ([lacc (in-list (children lacc0))])
    (define top (hash-ref sad 'top-racc))
    (define offset (+ (- (access-offset lacc) (hash-ref sad 'left-offset)) (access-offset top)))
    (cond
      [(access-replaced lacc)
       (define racc (find-access-in-subtree top offset (access-size lacc)))
       (define rhs
         (cond
           [(and racc (access-replaced racc))
            (define r (access-repl racc))
            (define vce? (not (useless-type-conversion-p (S) (access-type lacc) (access-type racc))))
            (define r1 (if vce? (fold-build1 (S) 'view_convert_expr (access-type lacc) r) r))
            (when (and (access-partial-lhs lacc) (if (>= major 15) (or vce? (access-partial-lhs racc)) (access-partial-lhs racc)))
              (error 'sra "force_gimple_operand of a partial lhs is not ported"))
            r1]
           [else
            (when (eq? (hash-ref sad 'refreshed) 'none) (handle-unscalarized! sad))
            (define r
              (build-ref-for-model (if (eq? (hash-ref sad 'refreshed) 'left) (hash-ref sad 'lhs) (hash-ref sad 'rhs))
                                   (- (access-offset lacc) (hash-ref sad 'left-offset)) lacc (hash-ref sad 'new-gsi) #t))
            (when (access-partial-lhs lacc) (error 'sra "force_gimple_operand of a partial lhs is not ported"))
            r]))
       (insert! (hash-ref sad 'new-gsi) (build-assign (access-repl lacc) rhs (hash-ref sad 'loc)) #t)]
      [else
       (when (and (eq? (hash-ref sad 'refreshed) 'none) (access-read lacc) (not (access-covered lacc)))
         (handle-unscalarized! sad))])
    (when (access-first-child lacc) (load-assign-lhs-subreplacements! lacc sad))))

;; sra_modify_constructor_assign -> 'none / 'modified / 'removed
(define (modify-constructor-assign! id gsi g)
  (define lhs (gassign-lhs g))
  (define acc (get-access-for-expr lhs))
  (define loc (gassign-loc g))
  (cond
    [(not acc) 'none]
    [(tree-clobber-p (gassign-rhs1 g))
     (clobber-subtree! acc gsi (not (access-covered acc)) loc)
     (cond [(access-covered acc) (gsi-remove! gsi) 'removed] [else 'modified])]
    [(> (pvector-length (tree-attr (gassign-rhs1 g) 'elts (pvector-empty))) 0)
     (when (has-children? acc) (generate-subtree-copies! (access-first-child acc) lhs (access-offset acc) 0 0 gsi #t #t loc))
     'modified]
    [(access-covered acc) (init-subtree-with-zero! acc gsi #f loc) (gsi-remove! gsi) 'removed]
    [else (init-subtree-with-zero! acc gsi #t loc) 'modified]))

;; sra_modify_assign -> (values result new-stmt-or-#f)
(define (modify-assign! id gsi)
  (define g (mfn-stmt m id))
  (cond
    [(not (gassign-single-p (S) g)) (values 'none #f)]
    [(eq? (tree-code (gassign-rhs1 g)) 'constructor) (values (modify-constructor-assign! id gsi g) #f)]
    [else
     (define lhs0 (gassign-lhs g))
     (define rhs0 (gassign-rhs1 g))
     (cond
       [(or (memq (tree-code rhs0) '(realpart_expr imagpart_expr)) (memq (tree-code lhs0) '(realpart_expr imagpart_expr bit_field_ref))
            (and (eq? (tree-code rhs0) 'bit_field_ref) (or (< major 15) (not (handled-bf-read? rhs0)))))
        (define-values (r1 m1) (modify-expr! rhs0 #f gsi gsi g))
        (define-values (l1 m2) (modify-expr! lhs0 #t gsi gsi g))
        (if (or m1 m2)
            (values 'modified (gassign (gassign-loc g) (gassign-flags g) l1 (gassign-code g) r1 #f #f))
            (values 'none #f))]
       [else
        (define lacc (get-access-for-expr lhs0))
        (define racc (get-access-for-expr rhs0))
        (cond
          [(and (not lacc) (not racc)) (values 'none #f)]
          [(and racc (access-repl racc) (eq? (access-repl racc) lhs0)) (values 'none #f)]
          [else
           (define loc (gassign-loc g))
           (define modify? #f)
           (define lhs lhs0)
           (define rhs rhs0)
           (define stmt g)
           (when (and lacc (access-replaced lacc))
             (set! lhs (access-repl lacc))
             (set! stmt (set-assign-lhs stmt lhs))
             (set! modify? #t)
             (when (access-partial-lhs lacc) (error 'sra "force_gimple_rhs is not ported")))
           (cond
             [(and racc (access-replaced racc))
              (set! rhs (access-repl racc))
              (set! modify? #t)
              (when (access-partial-lhs racc) (error 'sra "force_gimple_rhs is not ported"))]
             [(and racc (not (access-unscal-data racc)) (not (access-unreg racc))
                   (ssa-name? lhs) (not (has-replacements? racc)))
              (error 'sra "get_repl_default_def_ssa_name is not ported")])
           (when (and modify? (not (useless-type-conversion-p (S) (tree-type lhs) (tree-type rhs))))
             (cond
               [(and (aggregate? (tree-type lhs)) (not (contains-bf-component-ref? lhs)))
                (set! lhs (build-ref-for-model lhs 0 racc gsi #f))
                (set! stmt (set-assign-lhs stmt lhs))]
               [(and lacc (aggregate? (tree-type rhs)) (not (contains-vce-or-bfcref? rhs)))
                (set! rhs (build-ref-for-model rhs 0 lacc gsi #f))])
             (unless (useless-type-conversion-p (S) (tree-type lhs) (tree-type rhs))
               (set! rhs (fold-build1 (S) 'view_convert_expr (tree-type lhs) rhs))
               (when (and (reg-type? (tree-type lhs)) (not (ssa-name? lhs)))
                 (error 'sra "force_gimple_rhs is not ported"))))
           (cond
             [(or modify? (stmt-has-volatile-ops? g) (contains-vce-or-bfcref? rhs) (contains-vce-or-bfcref? lhs) (stmt-ends-bb? g))
              (when (and (has-children? racc) (not (decl-flag (S) (access-base racc) 'readonly #f)))
                (generate-subtree-copies! (access-first-child racc) rhs (access-offset racc) 0 0 gsi #f #f loc))
              (when (has-children? lacc)
                (when (stmt-ends-bb? g) (error 'sra "insertion on an outgoing edge is not ported"))
                (generate-subtree-copies! (access-first-child lacc) lhs (access-offset lacc) 0 0 gsi #t #t loc))
              (cond
                [(not (eq? (gassign-rhs1 stmt) rhs)) (values 'modified (set-assign-rhs-from-tree stmt rhs))]
                [modify? (values 'modified stmt)]
                [else (values 'none #f)])]
             [(and (has-children? lacc) (has-children? racc) (not (access-unreg lacc)) (not (access-unreg racc)))
              (define sad (make-hasheq (list (cons 'left-offset (access-offset lacc)) (cons 'lhs lhs) (cons 'rhs rhs)
                                             (cons 'top-racc racc) (cons 'old-gsi (box id)) (cons 'new-gsi gsi)
                                             (cons 'loc loc) (cons 'refreshed 'none))))
              (when (and (access-read lacc) (not (access-covered lacc))) (handle-unscalarized! sad))
              (load-assign-lhs-subreplacements! lacc sad)
              (cond
                [(not (eq? (hash-ref sad 'refreshed) 'right))
                 (set-box! gsi (mfn-next m (unbox gsi)))
                 (remove-stmt! id)
                 (values 'removed #f)]
                [else (values 'none #f)])]
             [(and (has-children? racc) (not (access-unscal-data racc)) (not (ssa-name? lhs)))
              (msg! "Removing load: ~a" (stmt->string (S) (mfn-cfg m) (mfn-bb m id) g))
              (generate-subtree-copies! (access-first-child racc) lhs (access-offset racc) 0 0 gsi #f #f loc)
              (gsi-remove! gsi)
              (values 'removed #f)]
             [else
              (when (and (has-children? racc) (not (decl-flag (S) (access-base racc) 'readonly #f)))
                (generate-subtree-copies! (access-first-child racc) rhs (access-offset racc) 0 0 gsi #f #f loc))
              (cond
                [(has-children? lacc)
                 (generate-subtree-copies! (access-first-child lacc) rhs (access-offset lacc) 0 0 gsi #t #t loc)
                 (cond
                   [(and (>= major 15) (access-covered lacc)) (remove-stmt! id) (values 'removed #f)]
                   [else (values 'none #f)])]
                [else (values 'none #f)])])])])]))

(define (contains-bf-component-ref? ref)
  (let loop ([r ref]) (and (handled-component-p r) (or (bf-component-ref? r) (loop (tree-operand r 0))))))

(define (modify-function-body!)
  (for ([bb (in-pvector (cfg-bbs (mfn-cfg m)))])
    (define gsi (box (mfn-first m bb)))
    (let loop ()
      (define id (unbox gsi))
      (when id
        (define g (mfn-stmt m id))
        (define deleted?
          (cond
            [(greturn? g)
             (define t (greturn-retval g))
             (when t
               (define-values (t1 mod?) (modify-expr! t #f gsi gsi g))
               (when mod? (update-stmt! id (greturn (greturn-loc g) (greturn-flags g) t1))))
             #f]
            [(gassign? g)
             (define-values (r g1) (modify-assign! id gsi))
             (when (eq? r 'modified) (update-stmt! id (or g1 (mfn-stmt m id))))
             (eq? r 'removed)]
            [(gcall? g)
             (when (gcall-internal? g) (when (gcall-lhs g) (void)))
             (define call-gsi (box id))
             (define-values (args mod1)
               (for/fold ([acc '()] [mod? #f] #:result (values (reverse acc) mod?)) ([a (in-pvector (gcall-args g))])
                 (cond
                   [(and (>= major 15) (eq? (tree-code a) 'addr_expr))
                    (define b (get-base-address (tree-operand a 0)))
                    (when (and (decl? b) (get-access-for-expr b)) (error 'sra "sra_modify_call_arg of an address is not ported"))
                    (values (cons a acc) mod?)]
                   [else
                    (define-values (a1 m1) (modify-expr! a #f (if (>= major 15) call-gsi gsi) gsi g))
                    (values (cons a1 acc) (or mod? m1))])))
             (define-values (lhs mod2)
               (if (gcall-lhs g) (modify-expr! (gcall-lhs g) #t (if (>= major 15) call-gsi gsi) gsi g) (values #f #f)))
             (when (or mod1 mod2)
               (update-stmt! id (gcall (gcall-loc g) (gcall-flags g) lhs (gcall-fn g) (list->pvector args) (gcall-fntype g)
                                       (gcall-internal? g) (gcall-ecf g))))
             #f]
            [else #f]))
        (unless deleted? (set-box! gsi (mfn-next m (unbox gsi))))
        (loop)))))

;; initialize_parameter_reductions: the copies go on the edge from ENTRY
;; (gsi_insert_seq_on_edge_immediate: at the start of its single-pred,
;; PHI-less destination)
(define (initialize-parameter-reductions! fndecl)
  (define cfg (mfn-cfg m))
  (define dest (single-succ cfg ENTRY))
  (define parms (for/list ([parm (in-pvector (decl-arguments fndecl))] #:when (and (candidate? parm) (first-repr parm))) parm))
  (unless (null? parms)
    (unless (and (single-pred-p cfg dest) (null? (mfn-phis m dest)))
      (error 'sra "parameter reductions on a split edge are not ported"))
    ;; one sequence for all parameters, in order, at the start of DEST
    (define first (mfn-first m dest))
    (define holder (if first (mfn-insert-before! m first (gimple-build-nop)) (mfn-append! m dest (gimple-build-nop))))
    (define gsi (box holder))
    (for* ([parm (in-list parms)] [r (in-list (roots-of parm))])
      (generate-subtree-copies! r parm 0 0 0 gsi #t #t (tree-loc parm)))
    (mfn-remove! m holder)))

;; the operands of the statements that are replacement declarations
(define (replacements-in-statements repl-uids)
  (define found (make-hasheqv))
  (define (walk t)
    (when (and t (Tree? t))
      (if (and (eq? (tree-code t) 'var_decl) (hash-ref repl-uids (decl-uid t) #f))
          (hash-set! found (decl-uid t) t)
          (for ([o (in-pvector (tree-ops t))]) (walk o)))))
  (define cfg (mfn-cfg m))
  (for* ([bb (in-pvector (cfg-bbs cfg))] [id (in-list (mfn-stmts m bb))])
    (define g (mfn-stmt m id))
    (cond
      [(gassign? g) (walk (gassign-lhs g)) (walk (gassign-rhs1 g)) (walk (gassign-rhs2 g)) (walk (gassign-rhs3 g))]
      [(gcall? g) (walk (gcall-lhs g)) (for ([a (in-pvector (gcall-args g))]) (walk a))]
      [(greturn? g) (walk (greturn-retval g))]
      [(gcond? g) (walk (gcond-lhs g)) (walk (gcond-rhs g))]
      [else (void)]))
  (sort (hash-values found) < #:key decl-uid))

;; update_ssa's dump with symbols to rename
(define (ssa-update-messages cfg syms)
  (define lbb (last-basic-block cfg))
  (define c (add1 (pvector-length (cfg-bbs cfg))))
  (define pct (number->string (inexact->exact (round (/ (* c 100) lbb)))))
  (for/fold ([cfg cfg])
            ([l (list "" "Symbols to be put in SSA form"
                      (format "{ ~a}" (apply string-append (for/list ([d (in-list (sort syms < #:key decl-uid))]) (format "D.~a " (decl-uid d)))))
                      "Incremental SSA update started at block: 0"
                      (format "Number of blocks in CFG: ~a" lbb)
                      (format "Number of blocks to update: ~a (~a~a%)" c (make-string (max 0 (- 3 (string-length pct))) #\space) pct)
                      "" "")])
    (cfg-add-message cfg l)))

;; ------------------------------------------------------------
;; the pass
;; ------------------------------------------------------------

(define (early-sra st0 fndecl cfg0)
  (set! major (gcc-major-version st0))
  (set! cands (make-hasheqv)) (set! should-away (make-hasheqv)) (set! cannot-away (make-hasheqv))
  (set! passed-by-ref (make-hasheqv)) (set! base-vec (make-hasheqv)) (set! rhs-queue '()) (set! lhs-queue '())
  (set! budget (make-hasheqv)) (set! msgs '()) (set! m #f) (set! rename-vops? #f)
  (define cfg (cfg-clear-messages cfg0))
  (define-values (res st1)
    (with-gs (gs-set-fndecl st0 fndecl)
      (lambda ()
        (cond
          [(not (find-var-candidates! fndecl)) #f]
          [(not (scan-function! cfg)) #f]
          [(zero? (analyze-all! fndecl)) #f]
          [else
           (set! the-vop
                 (or (for/first ([p (in-list (decl-flag (S) fndecl 'default-defs '()))] #:when (ssa-virtual? (cdr p))) (ssa-name-var (cdr p)))
                     (for*/first ([i (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg i)))]
                                  #:when (or (stmt-vuse g) (stmt-vdef g)))
                       (ssa-name-var (or (stmt-vuse g) (stmt-vdef g))))))
           (set! m (gcfg->mfn cfg))
           (modify-function-body!)
           (initialize-parameter-reductions! fndecl)
           (define repl-uids
             (for*/hasheqv ([uid (in-list (hash-keys cands))] [r (in-list (roots-of (hash-ref cands uid)))]
                            [a (in-list (let all ([a r]) (cons a (append-map all (children a)))))]
                            #:when (access-repl a))
               (values (decl-uid (access-repl a)) #t)))
           (define syms (replacements-in-statements repl-uids))
           (define cfg1 (mfn->gcfg m))
           (define vop (and rename-vops? the-vop))
           (define kept (decl-flag (S) fndecl 'dom-sons-kept #f))
           (define-values (cfg2 st2)
             (update-ssa-vars (S) fndecl cfg1 syms #:vop vop
                              #:dom-sons (and kept (equal? (car kept) (cfg-shape cfg1)) (cdr kept))))
           (gs! st2)
           (define cfg3 (for/fold ([c cfg2]) ([l (in-list (reverse msgs))]) (cfg-add-message c l)))
           (if (or vop (pair? syms)) (ssa-update-messages cfg3 (append (if vop (list vop) '()) syms)) cfg3)]))))
  (cond
    [res (values res st1)]
    [else (values (for/fold ([c cfg]) ([l (in-list (reverse msgs))]) (cfg-add-message c l)) st1)]))
