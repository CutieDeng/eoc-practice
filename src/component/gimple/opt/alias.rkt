#lang racket/base

;; ============================================================
;; opt: the alias oracle (gcc/tree-ssa-alias.cc, tree-dfa.cc), the
;; subset the -O1 passes use, without type-based aliasing
;; ============================================================
;;
;; -fstrict-aliasing is off at -O1, so every alias set is 0 and the
;; TBAA tails of the oracle are not taken; points-to information does
;; not exist (pass_build_ealias is not ported), so a pointer may point
;; to any variable whose address is taken (ptr_deref_may_alias_decl_p
;; without SSA_NAME_PTR_INFO), as GCC does without it.
;;
;;   ao-ref            : (ref base offset size max-size volatile?) in bits,
;;                       -1 = unknown (ao_ref with ao_ref_base applied)
;;   (make-ao-ref st t), (ao-ref-of-decl st d)
;;   (get-ref-base-and-extent st exp) -> (values base offset size max-size)
;;   (refs-may-alias? st r1 r2)
;;   (stmt-may-clobber-ref? st m g r)       (stmt_may_clobber_ref_p_1)
;;   (ref-maybe-used-by-stmt? st m g r)     (ref_maybe_used_by_stmt_p)
;;   (walk-non-aliased-vuses st m dom r vuse walker translate valueize limit)
;;
;; Not ported: TARGET_MEM_REF, bit fields with variable position,
;; variable array indices with ranges, modref summaries, fnspecs,
;; MR_DEPENDENCE cliques, nonoverlapping_component_refs refinements
;; (a conservative "may alias" is returned where they would decide).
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
         "fold.rkt"
         "mfn.rkt"
         "simplify.rkt"
         (only-in "fnspec.rkt" call-fnspec fnspec-known? fnspec-global-memory-read? fnspec-arg-specified?
                  fnspec-arg-maybe-read? fnspec-arg-max-size-arg fnspec-arg-size-by-type?
                  fnspec-global-memory-written? fnspec-arg-maybe-written? fnspec-errno-maybe-written? call-builtin-code)
         (only-in "../gimple-fold.rkt" get-ref-base-and-extent type-size-bits))

(provide pta-call-hooks call-kills-hook store-kills-ref? (struct-out ao-ref) make-ao-ref ao-ref-of-decl get-ref-base-and-extent
         ranges-maybe-overlap? ranges-known-overlap? known-subrange?
         refs-may-alias? stmt-may-clobber-ref? ref-maybe-used-by-stmt? stmt-kills-ref? ref-may-alias-global?
         ref-may-be-aliased? stmt-may-clobber-global?
         walk-non-aliased-vuses walk-aliased-vdefs may-be-aliased? is-global-var? type-size-bits)

(define (icst? t) (and t (eq? (tree-code t) 'integer_cst)))
(define (cst-value t) (and (icst? t) (integer-cst-value t)))


;; ------------------------------------------------------------
;; ranges (bits); size -1 = unknown
;; ------------------------------------------------------------

;; ranges_maybe_overlap_p (poly-int.h): a size of -1 is unknown, the
;; range [POS, +inf); maybe_in_range_p (VAL, POS, SIZE)
(define (maybe-in-range? val pos size)
  (and (>= val pos) (or (= size -1) (< (- val pos) size))))
(define (ranges-maybe-overlap? pos1 size1 pos2 size2)
  (cond
    [(maybe-in-range? pos2 pos1 size1) (not (= size2 0))]
    [(maybe-in-range? pos1 pos2 size2) (not (= size1 0))]
    [else #f]))
(define (ranges-known-overlap? pos1 size1 pos2 size2)
  (and (>= size1 0) (>= size2 0) (> size1 0) (> size2 0)
       (< pos1 (+ pos2 size2)) (< pos2 (+ pos1 size1))))
(define (known-subrange? pos1 size1 pos2 size2)
  (and (>= size1 0) (>= size2 0) (>= pos1 pos2) (<= (+ pos1 size1) (+ pos2 size2))))


;; ------------------------------------------------------------
;; ao_ref (get_ref_base_and_extent: gimple-fold.rkt)
;; ------------------------------------------------------------

(struct ao-ref (ref base offset size max-size volatile?) #:transparent)

(define (make-ao-ref st t)
  (define-values (base off size max-size) (get-ref-base-and-extent st t))
  (ao-ref t base off size max-size (and (tree-this-volatile t) #t)))

;; a whole declaration
(define (ao-ref-of-decl st d)
  (define sz (or (cst-value (tree-attr d 'size #f)) -1))
  (ao-ref d d 0 sz sz #f))

;; ------------------------------------------------------------
;; refs_may_alias_p_2 without TBAA
;; ------------------------------------------------------------

(define (is-global-var? d) (or (tree-static d) (decl-external d)))
;; points-to (pta.rkt): (cons clobber? use?), each (st call decl) -> 'no
;; when the call's clobber / use set cannot include the local DECL
(define pta-call-hooks (box #f))
(define (pta-says-no? which st g decl)
  (define h (unbox pta-call-hooks))
  (and h (auto-local? decl) (eq? 'no ((which h) st g decl))))
(define (auto-local? d)
  (and (memq (tree-code d) '(var_decl parm_decl result_decl)) (not (tree-static d)) (not (decl-external d))))

;; may_be_aliased: public, external or address-taken, and not a
;; read-only global (DECL_NONALIASED is not imported); a static that is
;; neither public nor address-taken cannot be reached through a pointer
(define (may-be-aliased? st d)
  (and (not (eq? (tree-code d) 'const_decl))
       (or (tree-attr d 'public #f) (decl-external d) (decl-flag st d 'addressable #f))
       (not (and (or (tree-static d) (tree-attr d 'public #f) (decl-external d))
                 (decl-flag st d 'readonly #f)))))

;; get_base_address: through handled components and MEM_REF[&x]
(define (get-base-address t)
  (let loop ([t t])
    (cond
      [(handled-component-p t) (loop (tree-operand t 0))]
      [(and (eq? (tree-code t) 'mem_ref) (eq? (tree-code (tree-operand t 0)) 'addr_expr)) (loop (tree-operand (tree-operand t 0) 0))]
      [else t])))

;; ptr_deref_may_alias_decl_p
(define (ptr-deref-may-alias-decl? st ptr decl)
  (define p (strip-nops st ptr))
  (cond
    [(not (memq (tree-code decl) '(var_decl parm_decl result_decl))) #t]
    [(eq? (tree-code p) 'pointer_plus_expr) (ptr-deref-may-alias-decl? st (tree-operand p 0) decl)]
    [(eq? (tree-code p) 'addr_expr)
     (define base (get-base-address (tree-operand p 0)))
     (cond
       [(and base (eq? (tree-code base) 'mem_ref)) (ptr-deref-may-alias-decl? st (tree-operand base 0) decl)]
       [(and base (decl-p st base)) (decl-eq? base decl)]
       [(and base (constant-class-p st base)) #f]
       [else #t])]
    [(not (may-be-aliased? st decl)) #f]
    [else #t]))     ; no points-to information

;; ptr_derefs_may_alias_p
(define (ptr-derefs-may-alias? st ptr1 ptr2)
  (define p1 (strip-nops st ptr1)) (define p2 (strip-nops st ptr2))
  (cond
    [(eq? (tree-code p1) 'pointer_plus_expr) (ptr-derefs-may-alias? st (tree-operand p1 0) p2)]
    [(eq? (tree-code p2) 'pointer_plus_expr) (ptr-derefs-may-alias? st p1 (tree-operand p2 0))]
    [(eq? (tree-code p1) 'addr_expr)
     (define base (get-base-address (tree-operand p1 0)))
     (cond
       [(and base (eq? (tree-code base) 'mem_ref)) (ptr-derefs-may-alias? st (tree-operand base 0) p2)]
       [(and base (decl-p st base)) (ptr-deref-may-alias-decl? st p2 base)]
       [(and base (not (constant-class-p st base))) #t]
       [else (ptr-derefs-may-alias-2 st p1 p2)])]
    [else (ptr-derefs-may-alias-2 st p1 p2)]))
(define (ptr-derefs-may-alias-2 st p1 p2)
  (cond
    [(eq? (tree-code p2) 'addr_expr)
     (define base (get-base-address (tree-operand p2 0)))
     (cond
       [(and base (eq? (tree-code base) 'mem_ref)) (ptr-derefs-may-alias? st p1 (tree-operand base 0))]
       [(and base (decl-p st base)) (ptr-deref-may-alias-decl? st p1 base)]
       [else #t])]
    [else #t]))     ; two SSA pointers: no points-to information

(define (decl-refs-may-alias? st base1 off1 max1 size1 base2 off2 max2 size2)
  (cond
    [(not (decl-eq? base1 base2)) #f]
    [(not (ranges-maybe-overlap? off1 max1 off2 max2)) #f]
    [else #t]))

;; indirect_ref_may_alias_decl_p (base1 a MEM_REF, base2 a decl), no TBAA
(define (indirect-ref-may-alias-decl? st base1 off1 max1 size1 base2 off2 max2 size2)
  (define ptr1 (tree-operand base1 0))
  (define moff (* 8 (mem-ref-offset base1)))
  (cond
    [(not (ranges-maybe-overlap? (+ off1 moff) -1 off2 max2)) #f]
    [(let ([dsize2 (cst-value (tree-attr base2 'size #f))]) (and (>= size1 0) dsize2 (< dsize2 size1))) #f]
    [(not (ptr-deref-may-alias-decl? st ptr1 base2)) #f]
    [else #t]))

;; indirect_refs_may_alias_p, no TBAA
(define (indirect-refs-may-alias? st base1 off1 max1 size1 base2 off2 max2 size2)
  (define ptr1 (tree-operand base1 0)) (define ptr2 (tree-operand base2 0))
  (cond
    [(equal? ptr1 ptr2)
     (define moff1 (* 8 (mem-ref-offset base1))) (define moff2 (* 8 (mem-ref-offset base2)))
     (cond
       [(not (ranges-maybe-overlap? (+ off1 moff1) max1 (+ off2 moff2) max2)) #f]
       [else #t])]
    [(not (ptr-derefs-may-alias? st ptr1 ptr2)) #f]
    [else #t]))

(define (refs-may-alias? st r1 r2)
  (define base1 (ao-ref-base r1)) (define base2 (ao-ref-base r2))
  (define (const-ish? b) (or (ssa-name? b) (memq (tree-code b) '(const_decl constructor addr_expr)) (constant-class-p st b)))
  (cond
    [(or (const-ish? base1) (const-ish? base2)) #f]
    [(and (ao-ref-volatile? r1) (ao-ref-volatile? r2)) #t]
    [else
     (define var1? (decl-p st base1)) (define var2? (decl-p st base2))
     (cond
       [(and var1? var2?)
        (decl-refs-may-alias? st base1 (ao-ref-offset r1) (ao-ref-max-size r1) (ao-ref-size r1)
                              base2 (ao-ref-offset r2) (ao-ref-max-size r2) (ao-ref-size r2))]
       [(or (memq (tree-code base1) '(function_decl label_decl)) (memq (tree-code base2) '(function_decl label_decl))) #t]
       [(and var1? (eq? (tree-code base2) 'mem_ref))
        (indirect-ref-may-alias-decl? st base2 (ao-ref-offset r2) (ao-ref-max-size r2) (ao-ref-size r2)
                                      base1 (ao-ref-offset r1) (ao-ref-max-size r1) (ao-ref-size r1))]
       [(and var2? (eq? (tree-code base1) 'mem_ref))
        (indirect-ref-may-alias-decl? st base1 (ao-ref-offset r1) (ao-ref-max-size r1) (ao-ref-size r1)
                                      base2 (ao-ref-offset r2) (ao-ref-max-size r2) (ao-ref-size r2))]
       [(and (eq? (tree-code base1) 'mem_ref) (eq? (tree-code base2) 'mem_ref))
        (indirect-refs-may-alias? st base1 (ao-ref-offset r1) (ao-ref-max-size r1) (ao-ref-size r1)
                                  base2 (ao-ref-offset r2) (ao-ref-max-size r2) (ao-ref-size r2))]
       [else #t])]))

;; ------------------------------------------------------------
;; statements
;; ------------------------------------------------------------

;; call_may_clobber_ref_p_1 without modref / points-to
(define (call-may-clobber-ref? st g r)
  (define ecf (call-ecf st g))
  (cond
    [(not (zero? (bitwise-and ecf (bitwise-ior ECF-CONST ECF-PURE ECF-LOOPING)))) #f]
    [else
     (define base (ao-ref-base r))
     (cond
       [(not base) #t]
       [(or (ssa-name? base) (constant-class-p st base)) #f]
       [(ao-ref-volatile? r) #t]
       [(and (decl-p st base) (not (may-be-aliased? st base))
             (or (decl-flag st base 'readonly #f) (not (is-global-var? base))))
        #f]
       [(check-fnspec st g r #t) => (lambda (res) (= res 1))]
       ;; pt_solution_includes (gimple_call_clobber_set (call), base)
       [(and (decl-p st base) (pta-says-no? car st g base)) #f]
       [else #t])]))

;; stmt_may_clobber_ref_p_1
(define (stmt-may-clobber-ref? st g r)
  (cond
    [(gcall? g)
     (define lhs (gcall-lhs g))
     (or (and lhs (not (ssa-name? lhs)) (refs-may-alias? st r (make-ao-ref st lhs)))
         (call-may-clobber-ref? st g r))]
    [(and (gassign? g) (gassign-single-p st g))
     (define lhs (gassign-lhs g))
     (and (not (ssa-name? lhs)) (refs-may-alias? st r (make-ao-ref st lhs)))]
    [else #f]))

;; ref_may_alias_global_p: a global declaration, or memory behind a
;; pointer (no points-to information: may be global)
(define (ref-may-alias-global? st r)
  (define base (ao-ref-base r))
  (cond
    [(decl-p st base) (is-global-var? base)]
    [(eq? (tree-code base) 'mem_ref) #t]
    [else #t]))

;; ref_may_be_aliased (tree-ssa-dce.cc): everything but a non-aliased declaration
(define (ref-may-be-aliased? st ref)
  (define b (get-base-address ref))
  (not (and (decl-p st b) (not (may-be-aliased? st b)))))

;; stmt_may_clobber_global_p
(define (stmt-may-clobber-global? st g)
  (cond
    [(not (stmt-vdef g)) #f]
    [(gassign? g) (let ([lhs (gassign-lhs g)]) (and (not (ssa-name? lhs)) (ref-may-alias-global? st (make-ao-ref st lhs))))]
    [else #t]))

;; ref_maybe_used_by_stmt_p (no modref / fnspec / points-to)
(define (ref-maybe-used-by-stmt? st g r)
  (define (tree-uses? t)
    (and t (not (ssa-name? t)) (not (is-gimple-min-invariant st t))
         (refs-may-alias? st (make-ao-ref st t) r)))
  (cond
    [(gassign? g)
     (and (gassign-single-p st g)
          (let ([rhs (gassign-rhs1 g)])
            (and (not (is-gimple-reg st rhs)) (not (is-gimple-min-invariant st rhs)) (not (eq? (tree-code rhs) 'constructor))
                 (refs-may-alias? st (make-ao-ref st rhs) r))))]
    [(gcall? g)
     (define ecf (call-ecf st g))
     (cond
       [(not (zero? (bitwise-and ecf ECF-CONST))) (for/or ([a (in-pvector (gcall-args g))]) (tree-uses? a))]
       [(ao-ref-volatile? r) #t]
       [else
        (define base (ao-ref-base r))
        (cond
          [(not base) #t]
          [(and (decl-p st base) (not (may-be-aliased? st base)) (not (is-global-var? base)))
           (for/or ([a (in-pvector (gcall-args g))]) (tree-uses? a))]
          ;; check_fnspec (call, ref, false): 1 used, 0 only the arguments
          [(check-fnspec-use st g r)
           => (lambda (res) (or (= res 1) (for/or ([a (in-pvector (gcall-args g))]) (tree-uses? a))))]
          ;; pt_solution_includes (gimple_call_use_set (call), base)
          [(and (decl-p st base) (pta-says-no? cdr st g base))
           (for/or ([a (in-pvector (gcall-args g))]) (tree-uses? a))]
          [else #t])])]
    [(greturn? g)
     (define v (greturn-retval g))
     (or (and v (not (ssa-name? v)) (not (is-gimple-min-invariant st v)) (refs-may-alias? st (make-ao-ref st v) r))
         ;; the caller sees global memory after the return
         (let ([base (ao-ref-base r)])
           (cond
             [(not base) #f]
             [(decl-p st base) (is-global-var? base)]
             [(eq? (tree-code base) 'mem_ref) #t]
             [else #f])))]
    [else #f]))

;; check_fnspec (CALL, REF, CLOBBER?): a known fnspec that does not
;; read (CLOBBER? #f) or write (CLOBBER? #t) global memory accesses only
;; what its pointer arguments point to (each argument's access from
;; ao_ref_init_from_ptr_and_range, its maximum size from the size
;; argument or the parameter type): 1 when one of them may alias REF or,
;; for a clobber, the call may set errno and REF may be errno, else 0.
;; Without such a fnspec: 1 for the __sync_* / __atomic_* and GOMP
;; barrier builtins, else #f (-1)
(define (check-fnspec st g r clobber?)
  (define spec (call-fnspec st g))
  (cond
    [(and (fnspec-known? spec)
          (not (if clobber? (fnspec-global-memory-written? spec) (fnspec-global-memory-read? spec))))
     (define args (gcall-args g))
     (if (or (for/or ([a (in-pvector args)] [i (in-naturals)])
               (and (pointer-type-p st (tree-type a))
                    (or (not (fnspec-arg-specified? spec i))
                        (if clobber? (fnspec-arg-maybe-written? spec i) (fnspec-arg-maybe-read? spec i)))
                    (let* ([size
                            (cond
                              [(not (fnspec-arg-specified? spec i)) #f]
                              [(fnspec-arg-max-size-arg spec i) => (lambda (k) (and (< k (pvector-length args)) (pvector-ref args k)))]
                              [(fnspec-arg-size-by-type? spec i)
                               (let loop ([t (type-attr st (tree-type (gcall-fndecl g)) 'arg-types #f)] [p i])
                                 (cond [(not t) #f]
                                       [(zero? p) (type-attr st (tree-attr t 'value) 'size-unit #f)]
                                       [else (loop (tree-attr t 'chain #f) (sub1 p))]))]
                              [else #f])]
                           [bits (and size (icst? size) (>= (integer-cst-value size) 0) (* 8 (integer-cst-value size)))])
                      (refs-may-alias? st (ptr-range-ref st a bits) r))))
             ;; flag_errno_math is on (C default, not overridden on Darwin)
             (and clobber? (fnspec-errno-maybe-written? spec) (ref-may-alias-errno? st r)))
         1 0)]
    [(barrier-builtin? (call-builtin-code st g)) 1]
    [else #f]))
(define (check-fnspec-use st g r) (check-fnspec st g r #f))
;; sync-builtins.def and the GOMP barriers of check_fnspec
(define (barrier-builtin? code)
  (and code
       (or (regexp-match? #rx"^BUILT_IN_(SYNC|ATOMIC)_" code)
           (member code '("BUILT_IN_GOMP_ATOMIC_START" "BUILT_IN_GOMP_ATOMIC_END" "BUILT_IN_GOMP_BARRIER"
                          "BUILT_IN_GOMP_BARRIER_CANCEL" "BUILT_IN_GOMP_TASKWAIT" "BUILT_IN_GOMP_TASKGROUP_END"
                          "BUILT_IN_GOMP_CRITICAL_START" "BUILT_IN_GOMP_CRITICAL_END"
                          "BUILT_IN_GOMP_CRITICAL_NAME_START" "BUILT_IN_GOMP_CRITICAL_NAME_END"
                          "BUILT_IN_GOMP_LOOP_END" "BUILT_IN_GOMP_LOOP_END_CANCEL" "BUILT_IN_GOMP_ORDERED_START"
                          "BUILT_IN_GOMP_ORDERED_END" "BUILT_IN_GOMP_SECTIONS_END" "BUILT_IN_GOMP_SECTIONS_END_CANCEL"
                          "BUILT_IN_GOMP_SINGLE_COPY_START" "BUILT_IN_GOMP_SINGLE_COPY_END"))
           #t)))
;; default_ref_may_alias_errno (aarch64-apple-darwin does not override
;; it): REF's base has a signed SImode type and is an external
;; declaration, or is a dereference of an SSA pointer (no points-to
;; information: may point to nonlocal memory)
(define (ref-may-alias-errno? st r)
  (define base (ao-ref-base r))
  (define ty (and base (tree-type base)))
  (cond
    [(not ty) #t]
    [(or (type-attr st ty 'unsigned #f) (not (equal? (type-attr st ty 'mode #f) "SI"))) #f]
    [(decl-p st base) (and (decl-external base) (not (tree-static base)))]
    [(eq? (tree-code base) 'mem_ref) (ssa-name? (tree-operand base 0))]
    [else #f]))
;; ao_ref_init_from_ptr_and_range (PTR, known, 0, -1, MAX) without
;; looking through an SSA pointer's definition
(define (ptr-range-ref st ptr max-bits)
  (cond
    [(eq? (tree-code ptr) 'addr_expr)
     (define-values (b u) (get-addr-base-and-unit-offset st (tree-operand ptr 0)))
     (if b
         (ao-ref #f b (* 8 u) -1 (or max-bits -1) #f)
         (ao-ref #f (get-base-address (tree-operand ptr 0)) 0 -1 -1 #f))]
    [else
     (ao-ref #f (make-tree 'mem_ref #:type (type-type st (tree-type ptr)) #:ops (list ptr (build-int-cst st (tree-type ptr) 0)))
             0 -1 (or max-bits -1) #f)]))

;; store_kills_ref_p (same_addr_size_stores_p needs points-to: not ported)
(define (store-kills-ref? st base off size max-size r)
  (define rbase (ao-ref-base r))
  (define-values (off1 roff size1)
    (cond
      [(or (equal? base rbase) (and (decl-p st base) (decl-p st rbase) (decl-eq? base rbase))) (values off (ao-ref-offset r) size)]
      [(and (eq? (tree-code base) 'mem_ref) (eq? (tree-code rbase) 'mem_ref)
            (equal? (tree-operand base 0) (tree-operand rbase 0)))
       (if (= (mem-ref-offset base) (mem-ref-offset rbase))
           (values off (ao-ref-offset r) size)
           (values (+ (* 8 (mem-ref-offset base)) off) (+ (* 8 (mem-ref-offset rbase)) (ao-ref-offset r)) size))]
      [else (values off (ao-ref-offset r) -1)]))
  (and (= size1 max-size) (known-subrange? roff (ao-ref-max-size r) off1 size1)))

;; stmt_kills_ref_p of a call through its callee's modref kills
;; (modref.rkt): (st call ref) -> #t when a kill covers REF and the call
;; does not read it first
(define call-kills-hook (box #f))

;; stmt_kills_ref_p: a store that covers REF completely, or a call whose
;; modref summary kills it
(define (stmt-kills-ref? st g r)
  (or (stmt-lhs-kills-ref? st g r)
      (and (gcall? g) (ao-ref-base r) (unbox call-kills-hook) ((unbox call-kills-hook) st g r) #t)))
(define (stmt-lhs-kills-ref? st g r)
  (define lhs (stmt-get-lhs g))
  (cond
    [(not (ao-ref-base r)) #f]
    [(and lhs (not (ssa-name? lhs)))
     (or (and (ao-ref-ref r)
              ;; the same reference, or a component path of it
              (let loop ([base (ao-ref-ref r)])
                (cond
                  [(and (equal? (strip-base lhs) (strip-base base))
                        (let ([s1 (type-size-bits st (tree-type lhs))] [s2 (type-size-bits st (tree-type base))])
                          (or (equal? lhs base) (and s1 s2 (= s1 s2) (equal? lhs base)))))
                   #t]
                  [(handled-component-p base) (loop (tree-operand base 0))]
                  [else #f])))
         (and (>= (ao-ref-max-size r) 0)
              (let-values ([(base off size max-size) (get-ref-base-and-extent st lhs)])
                (store-kills-ref? st base off size max-size r))))]
    [else #f]))
(define (strip-base t) t)

;; walk_aliased_vdefs: WALKER : vdef -> stop? ; returns the count or -1 (limit)
(define (walk-aliased-vdefs st m r vdef0 walker limit)
  (define visited (make-hasheqv))
  (let walk ([vdef vdef0] [cnt 0])
    (cond
      [(hash-ref visited (ssa-name-version vdef) #f) cnt]
      [else
       (hash-set! visited (ssa-name-version vdef) #t)
       (define did (mfn-def m vdef))
       (define g (and did (mfn-stmt m did)))
       (cond
         [(not g) cnt]
         [(gphi? g)
          (let loop ([args (map cdr (pvector->list (gphi-args g)))] [cnt cnt])
            (cond
              [(null? args) cnt]
              [else
               (define res (walk (car args) cnt))
               (if (= res -1) -1 (loop (cdr args) res))]))]
         [else
          (define cnt1 (add1 cnt))
          (cond
            [(= cnt1 limit) -1]
            [(and (or (not r) (stmt-may-clobber-ref? st g r)) (walker vdef)) cnt1]
            [else (let ([nv (stmt-vuse g)]) (if nv (walk nv cnt1) cnt1))])])])))

;; ------------------------------------------------------------
;; walk_non_aliased_vuses
;; ------------------------------------------------------------
;;
;; walker    : vuse -> result | 'stop | #f
;; translate : vuse -> result | 'stop | #f   (called on a clobbering definition)
;; valueize  : vuse -> vuse | #f
;; returns the result or #f; LIMIT is a box with the remaining alias queries

(define (walk-non-aliased-vuses st m dom r vuse0 walker translate valueize limit)
  (define visited (make-hasheqv))
  (define (def-of v) (let ([id (mfn-def m v)]) (and id id)))
  (define (bb-of-def v) (let ([id (mfn-def m v)]) (and id (mfn-bb m id))))
  (define (dominates? a b) (dom-dominates? dom (dom-index dom a) (dom-index dom b)))

  ;; maybe_skip_until: #t when TARGET (a box) was reached / set, #f on a clobber or limit
  (define (maybe-skip-until phi-id target target-bb vuse)
    (hash-set! visited (ssa-name-version (gphi-result (mfn-stmt m phi-id))) #t)
    (let loop ([vuse vuse] [bb (mfn-bb m phi-id)])
      (cond
        [(and (unbox target) (ssa-name=? vuse (unbox target))) #t]
        [else
         (define did (def-of vuse))
         (cond
           [(and (not (unbox target)) (or (not did) (dominates? target-bb (mfn-bb m did))))
            (set-box! target vuse) #t]
           [(and did (eqv? did phi-id)) #t]
           [(and did (gphi? (mfn-stmt m did)))
            (cond
              [(hash-ref visited (ssa-name-version (gphi-result (mfn-stmt m did))) #f) #t]
              [else
               (define v2 (get-continuation-for-phi did))
               (and v2 (loop v2 bb))])]
           [(not did) #f]
           [else
            (define g (mfn-stmt m did))
            (cond
              [(<= (unbox limit) 0) #f]
              [else
               (set-box! limit (sub1 (unbox limit)))
               ;; a clobber fails the skip: GCC asks translate in disambiguate-only
               ;; mode (TR_DISAMBIGUATE), which never translates a reference;
               ;; the VN callback has no further disambiguation
               (cond
                 [(stmt-may-clobber-ref? st g r) #f]
                 [else
                  (define bb2 (mfn-bb m did))
                  (cond
                    [(and (not (= bb2 bb)) (hash-ref visited (ssa-name-version vuse) #f)) #t]
                    [else
                     (unless (= bb2 bb) (hash-set! visited (ssa-name-version vuse) #t))
                     (loop (stmt-vuse g) bb2)])])])])])))

  ;; get_continuation_for_phi
  (define (get-continuation-for-phi phi-id)
    (define ph (mfn-stmt m phi-id))
    (define args (map cdr (pvector->list (gphi-args ph))))
    (define phi-bb (mfn-bb m phi-id))
    (cond
      [(= 1 (length args)) (car args)]
      [else
       ;; an argument defined in a block dominating the PHI is the candidate target
       (define arg0
         (for/first ([a (in-list args)]
                     #:when (or (ssa-default-def? a)
                                (let ([db (bb-of-def a)]) (and db (not (= db phi-bb)) (dominates? db phi-bb)))))
           a))
       (define idom (dom-node dom (dom-idom dom (dom-index dom phi-bb))))
       (define target (box arg0))
       (define sorted (sort (remove-duplicates args ssa-name=?) < #:key ssa-name-version))
       (and (for/and ([a (in-list sorted)])
              (or (and (unbox target) (ssa-name=? a (unbox target)))
                  (maybe-skip-until phi-id target idom a)))
            (unbox target))]))

  (let loop ([vuse vuse0])
    (define res (walker vuse))
    (cond
      [(eq? res 'stop) #f]
      [res res]
      [else
       (define v (if valueize (valueize vuse) vuse))
       (cond
         [(not v) #f]
         [else
          (define did (def-of v))
          (cond
            [(not did) #f]
            [(gphi? (mfn-stmt m did))
             (define v2 (get-continuation-for-phi did))
             (and v2 (loop v2))]
            [(<= (unbox limit) 0) #f]
            [else
             (set-box! limit (sub1 (unbox limit)))
             (define g (mfn-stmt m did))
             (cond
               [(stmt-may-clobber-ref? st g r)
                (cond
                  [(not translate) #f]
                  [else
                   (define tr (translate v))
                   (cond
                     [(eq? tr 'stop) #f]
                     [tr tr]
                     [else
                      (hash-clear! visited)
                      (let ([nv (stmt-vuse g)]) (and nv (loop nv)))])])]
               [else (let ([nv (stmt-vuse g)]) (and nv (loop nv)))])])])])))
