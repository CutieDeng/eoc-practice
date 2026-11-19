#lang racket/base

;; ============================================================
;; opt: execute_update_addresses_taken (gcc/tree-ssa.cc), the
;; TODO_update_address_taken of execute_function_todo
;; ============================================================
;;
;; (update-addresses-taken st fndecl cfg [#:into-ssa? #f]) -> (values cfg st)
;;
;; #:into-ssa? #t is the call at the start of pass_build_ssa (before the
;; function is in SSA form): steps 1 and 2 only, the variables that
;; became gimple registers are renamed by into-SSA itself.  Not ported in
;; that mode: step 3's MEM[&sym] rewrites (the gimplifier leaves none
;; here).
;;
;; 12.5 and 15.2 alike except non_rewritable_mem_ref_base (GCC 12 strips
;; invariant references first; GCC 15 looks only at a top-level
;; REALPART / IMAGPART / BIT_FIELD_REF / VIEW_CONVERT_EXPR of a decl):
;;   1. the variables whose address is taken (gimple_ior_addresses_taken,
;;      walk_stmt_load_store_addr_ops' visit_addr, PHI arguments), and the
;;      ones that need memory (a non-rewritable lvalue, a call lhs that is
;;      no decl, non_rewritable_mem_ref_base of a single rhs or call
;;      argument);
;;   2. maybe_optimize_var over DECL_ARGUMENTS, then the local decls:
;;      "No longer having address taken", "Has partial defs", "Now a
;;      gimple register";
;;   3. for the variables to put into SSA form: MEM[&sym] lvalues become
;;      SYM, maybe_rewrite_mem_ref_base on single rhs and call arguments
;;      (SYM, VIEW_CONVERT_EXPR, REALPART / IMAGPART_EXPR, BIT_FIELD_REF),
;;      a type mismatch on a rewritten lvalue as VIEW_CONVERT_EXPR (a
;;      clobber gets a clobber of the new type); update_stmt of the
;;      statements with virtual operands (a VDEF no longer needed is
;;      unlinked and released, a VUSE dropped), and of every statement
;;      with a VUSE (gimple_references_memory_p) all uses relinked, in
;;      block order;
;;   4. update_ssa (TODO_update_ssa) for those symbols (ssa.rkt
;;      update-ssa-vars: PHIs at the pruned iterated dominance frontier,
;;      renaming from ENTRY, a clobber replaced by the default
;;      definition), with dump_update_ssa's lines.
;; Not ported: the vector and complex lvalue rewrites (BIT_INSERT_EXPR,
;; COMPLEX_EXPR; an error if reached), __atomic_compare_exchange,
;; ASAN marks, GIMPLE_ASM, debug binds, GCC 15's _BitInt case,
;; rewrite_into_loop_closed_ssa (the loop pipeline's LCSSA update).  The
;; renaming walk follows the dominator son order the pass's last CFG
;; cleanup left (cfg.rkt 'dom-sons; freshly computed dominators when the
;; pass ran no cleanup); dominators kept from an earlier pass are not
;; modelled.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../gimplify.rkt"
         "../gimple-fold.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "../print.rkt"
         "mfn.rkt"
         "ssa-ops.rkt")

(provide update-addresses-taken)

(define (icst? t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst)))
(define (cst-value t) (and (icst? t) (integer-cst-value t)))
(define (addr? t) (and t (Tree? t) (eq? (tree-code t) 'addr_expr)))

;; get_base_address
(define (get-base-address t)
  (let loop ([t t])
    (cond
      [(and (Tree? t) (handled-component-p t)) (loop (tree-operand t 0))]
      [(and (Tree? t) (memq (tree-code t) '(mem_ref target_mem_ref)) (addr? (tree-operand t 0)))
       (tree-operand (tree-operand t 0) 0)]
      [else t])))

(define (update-addresses-taken st0 fndecl cfg0 #:into-ssa? [into-ssa? #f])
  (define st (gs-set-fndecl st0 fndecl))
  (define major (gcc-major-version st))
  (define (decl? t) (and t (Tree? t) (decl-p st t)))
  (define (size-of d) (cst-value (tree-attr d 'size #f)))                ; DECL_SIZE
  (define (size-unit-of d) (cst-value (tree-attr d 'size-unit #f)))      ; DECL_SIZE_UNIT
  (define (type-size ty) (cst-value (type-attr st ty 'size #f)))
  (define (type-size-unit ty) (cst-value (type-attr st ty 'size-unit #f)))
  (define (prec ty) (type-attr st ty 'precision #f))
  (define (type-has-mode-precision? ty) (eqv? (prec ty) (type-size ty)))
  (define (mem-ref-offset t) (integer-cst-value (tree-operand t 1)))
  (define (vector-or-complex? ty) (memq (type-code st ty) '(vector_type complex_type)))
  (define (volatile? t) (and (tree-this-volatile t) #t))
  (define (local-var? d) (and (decl? d) (not (tree-static d)) (not (decl-external d))))

  ;; ---- 1. the scan ----
  (define taken (make-hasheqv))      ; decl uid -> #t
  (define not-reg (make-hasheqv))
  (define (mark-addr! op)            ; gimple_ior_addresses_taken_1 on the ADDR_EXPR's operand
    (define b (get-base-address op))
    (when (decl? b) (hash-set! taken (decl-uid b) #t)))
  (define (visit-addr-expr! t) (when (addr? t) (mark-addr! (tree-operand t 0))))

  ;; non_rewritable_lvalue_p (the vector-insert cases are taken as not
  ;; rewritable: no vectors here)
  (define (non-rewritable-lvalue? lhs)
    (cond
      [(decl? lhs) #f]
      [(and (memq (tree-code lhs) '(realpart_expr imagpart_expr)) (decl? (tree-operand lhs 0))) #f]
      [(and (eq? (tree-code lhs) 'mem_ref) (addr? (tree-operand lhs 0)))
       (define decl (tree-operand (tree-operand lhs 0) 0))
       (define dty (and (decl? decl) (tree-type decl)))
       (not (and (integer-zerop (tree-operand lhs 1)) (decl? decl)
                 (eqv? (size-of decl) (type-size (tree-type lhs)))
                 (or (not (integral-type-p st dty)) (eqv? (size-of decl) (prec dty))
                     (and (integral-type-p st (tree-type lhs)) (>= (prec dty) (prec (tree-type lhs)))))
                 (or (not (scalar-float-type-p st dty)) (useless-type-conversion-p st (tree-type lhs) dty))
                 (eq? (volatile? decl) (volatile? lhs))))]
      [else #t]))

  ;; non_rewritable_mem_ref_base -> the decl that must stay in memory or #f
  (define (non-rewritable-mem-ref-base ref)
    (define (mem-ref-case base)
      (define decl (tree-operand (tree-operand base 0) 0))
      (define bty (tree-type base))
      (cond
        [(not (decl? decl)) #f]
        [(or (not (is-gimple-reg-type st bty)) (void-type-p st bty) (not (eq? (volatile? decl) (volatile? base)))) decl]
        [(and (vector-or-complex? (tree-type decl))
              (useless-type-conversion-p st bty (type-type st (tree-type decl)))
              (>= (mem-ref-offset base) 0)
              (> (type-size-unit (tree-type decl)) (mem-ref-offset base))
              (zero? (remainder (mem-ref-offset base) (type-size-unit bty))))
         #f]
        ;; same sizes and zero offset: a VIEW_CONVERT_EXPR
        [(and (integer-zerop (tree-operand base 1)) (eqv? (size-of decl) (type-size bty))) #f]
        ;; integral extracts: a BIT_FIELD_REF
        [(and (size-of decl) (size-unit-of decl)
              (>= (mem-ref-offset base) 0)
              (<= (+ (mem-ref-offset base) (type-size-unit bty)) (size-unit-of decl))
              (or (not (integral-type-p st bty)) (eqv? (type-size bty) (prec bty)))
              (or (not (integral-type-p st (tree-type decl))) (type-has-mode-precision? (tree-type decl)))
              (zero? (remainder (type-size bty) 8)))
         #f]
        [else decl]))
    (cond
      [(decl? ref) #f]
      [(< major 13)
       (define base (strip-invariant-refs ref))
       (cond
         [(not base) (let ([b (get-base-address ref)]) (and (decl? b) b))]
         [(and (eq? (tree-code base) 'mem_ref) (addr? (tree-operand base 0))) (mem-ref-case base)]
         [(and (eq? (tree-code base) 'target_mem_ref) (addr? (tree-operand base 0)))
          (let ([d (tree-operand (tree-operand base 0) 0)]) (and (decl? d) d))]
         [else #f])]
      [else
       (define early
         (case (tree-code ref)
           [(realpart_expr imagpart_expr bit_field_ref) (and (decl? (tree-operand ref 0)) 'none)]
           [(view_convert_expr)
            (and (decl? (tree-operand ref 0))
                 (if (eqv? (type-size (tree-type ref)) (type-size (tree-type (tree-operand ref 0))))
                     'none
                     (tree-operand ref 0)))]
           [else #f]))
       (cond
         [(eq? early 'none) #f]
         [early early]
         [(and (eq? (tree-code ref) 'mem_ref) (addr? (tree-operand ref 0))) (mem-ref-case ref)]
         [else
          (define b (get-base-address ref))
          (cond
            [(decl? b) b]
            [(and (eq? (tree-code b) 'target_mem_ref) (addr? (tree-operand b 0)))
             (let ([d (tree-operand (tree-operand b 0) 0)]) (and (decl? d) d))]
            [else #f])])]))
  (define (need-mem! d) (when d (hash-set! not-reg (decl-uid d) #t)))

  (define (scan-stmt! g)
    (cond
      [(gassign? g)
       (define code (gassign-code g))
       (cond
         ;; walk_stmt_load_store_addr_ops on a single assignment
         [(eq? (gimple-rhs-class st code) 'single)
          (define rhs (let loop ([r (gassign-rhs1 g)]) (if (handled-component-p r) (loop (tree-operand r 0)) r)))
          (cond
            [(addr? rhs) (mark-addr! (tree-operand rhs 0))]
            [(eq? (tree-code rhs) 'constructor)
             (for ([e (in-pvector (constructor-elts rhs))]) (visit-addr-expr! (cdr e)))]
            [else (void)])]
         [else
          (for ([op (list (gassign-rhs1 g) (gassign-rhs2 g) (gassign-rhs3 g))] [i (in-naturals 1)])
            (cond
              [(not op) (void)]
              [(addr? op) (mark-addr! (tree-operand op 0))]
              ;; a COND_EXPR's embedded comparison
              [(and (= i 1) (comparison-class-p st op))
               (visit-addr-expr! (tree-operand op 0)) (visit-addr-expr! (tree-operand op 1))]
              [else (void)]))])
       (define lhs (gassign-lhs g))
       (when (and lhs (not (ssa-name? lhs)) (non-rewritable-lvalue? lhs))
         (define d (get-base-address lhs))
         (when (decl? d) (need-mem! d)))
       (when (eq? (gimple-rhs-class st code) 'single)
         (need-mem! (non-rewritable-mem-ref-base (gassign-rhs1 g))))]
      [(gcond? g)
       (visit-addr-expr! (gcond-lhs g)) (visit-addr-expr! (gcond-rhs g))]
      [(gcall? g)
       (for ([a (in-pvector (gcall-args g))]) (visit-addr-expr! a))
       (define lhs (gcall-lhs g))
       (when (and lhs (not (ssa-name? lhs)) (or (not (decl? lhs)) (non-rewritable-lvalue? lhs)))
         (define d (get-base-address lhs))
         (when (decl? d) (need-mem! d)))
       (for ([a (in-pvector (gcall-args g))]) (need-mem! (non-rewritable-mem-ref-base a)))]
      [(greturn? g) (visit-addr-expr! (greturn-retval g))]
      [(ggoto? g) (visit-addr-expr! (ggoto-dest g))]
      [else (void)]))

  (for ([bb (in-pvector (cfg-bbs cfg0))])
    (define b (cfg-block cfg0 bb))
    (for ([g (in-pvector (GBlock-stmts b))]) (scan-stmt! g))
    (for ([ph (in-pvector (GBlock-phis b))])
      (for ([a (in-pvector (gphi-args ph))]) (visit-addr-expr! (cdr a)))))

  ;; ---- 2. maybe_optimize_var ----
  (define msgs '())
  (define (msg! fmt . args) (set! msgs (cons (apply format fmt args) msgs)))
  (define st1 st)
  (define suitable '())              ; decls, in visiting order
  (define (maybe-optimize-var! var)
    (unless (or (not (local-var? var)) (eq? (tree-code var) 'result_decl) (hash-ref taken (decl-uid var) #f))
      (define maybe-reg #f)
      (when (decl-flag st1 var 'addressable #f)
        (set! st1 (set-decl-flag st1 var 'addressable #f))
        (set! maybe-reg #t)
        (msg! "No longer having address taken: ~a" (print-expr st1 var)))
      (when (is-gimple-reg-type st1 (tree-type var))
        (cond
          [(hash-ref not-reg (decl-uid var) #f)
           (set! st1 (set-decl-flag st1 var 'not-gimple-reg #t))
           (msg! "Has partial defs: ~a" (print-expr st1 var))]
          [(decl-flag st1 var 'not-gimple-reg #f)
           (set! maybe-reg #t)
           (set! st1 (set-decl-flag st1 var 'not-gimple-reg #f))])
        (when maybe-reg
          (cond
            [(is-gimple-reg st1 var)
             (msg! "Now a gimple register: ~a" (print-expr st1 var))
             (set! suitable (cons var suitable))]
            [else (set! st1 (set-decl-flag st1 var 'not-gimple-reg #t))])))))
  (for ([v (in-pvector (decl-arguments fndecl))]) (maybe-optimize-var! v))
  (for ([v (in-pvector (decl-flag st fndecl 'local-decls (pvector-empty)))]) (maybe-optimize-var! v))
  (define (with-msgs c) (for/fold ([c c]) ([m (in-list (reverse msgs))]) (cfg-add-message c m)))

  (cond
    [(or (null? suitable) into-ssa?) (values (with-msgs cfg0) st1)]
    [else
     (define suitable-uids (for/hasheqv ([d (in-list suitable)]) (values (decl-uid d) #t)))
     (define (suitable? d) (and (decl? d) (hash-ref suitable-uids (decl-uid d) #f)))
     (define (renamed-sym t)                 ; MEM[&sym, ...] with SYM to rename, else #f
       (and (eq? (tree-code t) 'mem_ref) (addr? (tree-operand t 0))
            (let ([sym (tree-operand (tree-operand t 0) 0)])
              (and (decl? sym) (not (decl-flag st1 sym 'addressable #f)) (suitable? sym) sym))))

     ;; maybe_rewrite_mem_ref_base
     (define (rewrite-base t)
       (cond
         [(handled-component-p t)
          (define inner (rewrite-base (tree-operand t 0)))
          (if (eq? inner (tree-operand t 0)) t (tree-set-operand t 0 inner))]
         [(and (renamed-sym t) (is-gimple-reg-type st1 (tree-type t)) (not (void-type-p st1 (tree-type t))))
          (define sym (renamed-sym t))
          (define ty (tree-type t))
          (define off (mem-ref-offset t))
          (cond
            [(and (eq? (type-code st1 (tree-type sym)) 'vector_type)
                  (useless-type-conversion-p st1 ty (type-type st1 (tree-type sym))))
             (error 'update-addresses-taken "vector element rewrite is not ported")]
            [(and (eq? (type-code st1 (tree-type sym)) 'complex_type)
                  (useless-type-conversion-p st1 ty (type-type st1 (tree-type sym)))
                  (or (zero? off) (eqv? off (type-size-unit ty))))
             (build1 st1 (if (zero? off) 'realpart_expr 'imagpart_expr) ty sym)]
            [(and (zero? off) (eqv? (size-of sym) (type-size ty)))
             (if (useless-type-conversion-p st1 ty (tree-type sym)) sym (build1 st1 'view_convert_expr ty sym))]
            [(and (size-of sym) (size-unit-of sym)
                  (>= off 0) (<= (+ off (type-size-unit ty)) (size-unit-of sym))
                  (or (not (integral-type-p st1 ty)) (eqv? (type-size ty) (prec ty)))
                  (or (not (integral-type-p st1 (tree-type sym))) (type-has-mode-precision? (tree-type sym)))
                  (zero? (remainder (type-size ty) 8)))
             ;; the position is a bitsizetype constant in GCC (not modelled:
             ;; a sizetype constant, printed the same)
             (build3 st1 'bit_field_ref ty sym (type-attr st1 ty 'size #f) (build-int-cst st1 (sizetype st1) (* off 8)))]
            [else t])]
         [else t]))

     ;; ---- 3. the statements ----
     (define (rewrite-assign g)
       (define lhs0 (gassign-lhs g))
       (when (and (memq (tree-code lhs0) '(realpart_expr imagpart_expr)) (suitable? (tree-operand lhs0 0)))
         (error 'update-addresses-taken "complex part lvalue rewrite is not ported"))
       (when (and (eq? (tree-code lhs0) 'bit_field_ref) (suitable? (tree-operand lhs0 0)))
         (error 'update-addresses-taken "BIT_FIELD_REF lvalue rewrite is not ported"))
       (when (let ([s (renamed-sym lhs0)]) (and s (eq? (type-code st1 (tree-type s)) 'vector_type)))
         (error 'update-addresses-taken "vector insert rewrite is not ported"))
       (define l (let loop ([l lhs0]) (if (eq? (tree-code l) 'view_convert_expr) (loop (tree-operand l 0)) l)))
       (define sym (and (eq? (tree-code l) 'mem_ref) (integer-zerop (tree-operand l 1)) (renamed-sym l)))
       (define lhs (or sym lhs0))
       (define rhs0 (gassign-rhs1 g))
       (define rhs1 (rewrite-base rhs0))
       (define rhs
         (if (and sym (not (useless-type-conversion-p st1 (tree-type lhs) (tree-type rhs1))))
             (if (tree-clobber-p rhs0) (build-clobber (tree-type lhs) 'undef) (build1 st1 'view_convert_expr (tree-type lhs) rhs1))
             rhs1))
       (cond
         [(and (not sym) (eq? rhs rhs0)) g]
         [else
          (define-values (code a b c) (extract-ops-from-tree st1 rhs))
          (gassign (gassign-loc g) (gassign-flags g) lhs code a b c)]))
     (define (rewrite-stmt g)
       (cond
         [(and (gassign? g) (eq? (gimple-rhs-class st1 (gassign-code g)) 'single)) (rewrite-assign g)]
         [(gcall? g)
          (define args (for/pvector ([a (in-pvector (gcall-args g))]) (rewrite-base a)))
          (if (for/and ([a (in-pvector args)] [o (in-pvector (gcall-args g))]) (eq? a o))
              g
              (gcall (gcall-loc g) (gcall-flags g) (gcall-lhs g) (gcall-fn g) args (gcall-fntype g) (gcall-internal? g) (gcall-ecf g)))]
         [else g]))
     (define m (gcfg->mfn cfg0))
     (for* ([bb (in-pvector (cfg-bbs cfg0))] [id (in-list (mfn-stmts m bb))])
       (define g0 (mfn-stmt m id))
       (define g1 (rewrite-stmt g0))
       (unless (eq? g1 g0) (mfn-replace! m id g1))
       ;; update_stmt of a statement with virtual operands
       (when (or (stmt-vuse g1) (stmt-vdef g1))
         (define-values (vu? vd?) (stmt-vops st1 g1))
         (define vdef (stmt-vdef g1))
         (when (and vdef (not vd?))
           (mfn-unlink-vdef! m id)
           (mfn-release-name! m vdef)
           (set! st1 (ssa-queue-release st1 (ssa-name-version vdef))))
         (define g2 (mfn-stmt m id))
         (define g3 (let* ([g (if (and (stmt-vdef g2) (not vd?)) (stmt-set-flag g2 'vdef #f) g2)]
                           [g (if (and (stmt-vuse g) (not vu?)) (stmt-set-flag g 'vuse #f) g)])
                      g))
         (unless (eq? g3 g2) (mfn-replace! m id g3)))
       ;; gimple_references_memory_p (a VUSE): update_stmt relinks every
       ;; use of the statement, changed or not, in block order
       (when (stmt-vuse g1) (mfn-relink! m id)))
     (define cfg1 (mfn->gcfg m))

     ;; ---- 4. update_ssa (TODO_update_ssa) ----
     (define syms (sort suitable < #:key decl-uid))
     ;; the walk follows the dominator tree the TODO's CFG cleanup left
     (define-values (cfg2 st2) (update-ssa-vars st1 fndecl cfg1 syms #:dom-sons (decl-flag st1 fndecl 'dom-sons #f)))
     (msg! "")
     (msg! "Symbols to be put in SSA form")
     (msg! "{ ~a}" (apply string-append (for/list ([d (in-list syms)]) (format "D.~a " (decl-uid d)))))
     (msg! "Incremental SSA update started at block: 0")
     ;; prepare_block_for_update marks every block of the dominator tree
     ;; from ENTRY (EXIT is not in it)
     (define lbb (last-basic-block cfg2))
     (define c (add1 (pvector-length (cfg-bbs cfg2))))
     (msg! "Number of blocks in CFG: ~a" lbb)
     (msg! "Number of blocks to update: ~a (~a%)" c (~r3 (round (/ (* c 100) lbb))))
     (msg! "") (msg! "")
     (values (with-msgs cfg2) st2)]))

(define (~r3 x) (let ([s (number->string (inexact->exact x))]) (string-append (make-string (max 0 (- 3 (string-length s))) #\space) s)))
