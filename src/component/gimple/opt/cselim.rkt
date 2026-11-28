#lang racket/base

;; ============================================================
;; opt: pass_cselim (tree-ssa-phiopt.cc at the 12.5.0 / 15.2.0 release
;; tags): conditional store elimination
;; ============================================================
;;
;; loop_optimizer_init (LOOPS_NORMAL), then get_non_trapping, then the
;; blocks in single_pred_before_succ_order (12.5 tree_ssa_phiopt_worker
;; with do_store_elim; 15.2 execute_over_cond_phis, same conditions):
;;   - a half diamond (the middle block BB1 falls through into the join
;;     block BB2, BB1's only predecessor is the condition block, BB2 has
;;     at most two predecessors): cond_store_replacement;
;;   - a diamond (both arms fall through into BB3, which has exactly two
;;     predecessors): cond_if_else_store_replacement, at -O1 only its
;;     single trailing store case (the data-reference sinking needs the
;;     vectorizer and if-conversion flags).
;;
;; get_non_trapping: a dominator walk (sons in RPO order, dom_walker's
;; sort_bbs_postorder) recording each MEM_REF / ARRAY_REF / COMPONENT_REF
;; of a single assignment (stores, and loads of a local that is not
;; address-taken); a reference is non-trapping when the same reference
;; (operand_equal_p, same size) was seen in a block on the path from the
;; root, in the same call phase (a call that may free or is a barrier
;; (the IL has no asm statements), or a block entered before all its predecessors were
;; visited starts a new phase).  nonfreeing_call_p: a builtin with the leaf
;; attribute other than the freeing ones; the IPA nonfreeing_fn flag of a
;; pure / const function of this unit is not modelled (such a call starts
;; a new phase).
;;
;; cond_store_replacement: the middle block's only statement (after a
;; label) is a non-volatile single store of a register type, the middle
;; block has no PHI; the store is non-trapping, or else (12.5) its base is
;; an automatic variable that is not addressable and the reference cannot
;; trap, (15.2) the reference cannot have store data races (an automatic
;; variable that may not be aliased), cannot trap and its base is not
;; read-only or a string.  The store is removed (its VDEF released); the
;; reference with its base as a MEM_REF (a declaration becomes MEM[&decl,
;; 0], the offset converted to ptr_type_node) is loaded into cstore_N on
;; the condition -> join edge (gsi_insert_on_edge, committed after the
;; walk: the edge is split), a PHI cstore_M <rhs (middle edge), cstore_N
;; (condition edge)> joins them and the reference is stored from it after
;; the join block's labels.
;;
;; cond_if_else_store_replacement_1: the virtual PHI of the join block
;; gives each arm's last VDEF; each arm's store is the only store of its
;; block with no later memory use there; both are non-clobber,
;; non-volatile single stores of a register type with equal left-hand
;; sides whose base is a declaration or a MEM_REF.  Both are removed (then
;; first), a PHI cstore_N <then rhs, else rhs> and the store after the
;; labels are added.
;;
;; Something changed: gsi_commit_edge_inserts, then TODO_cleanup_cfg |
;; TODO_update_ssa_only_virtuals (the virtual operand is renamed between
;; the control-flow cleanup and the block merging, with its dump lines).
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../../../driver/dominance/dom.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         (only-in "../ssa.rkt" stmt-vuse stmt-vdef update-ssa-vars)
         (only-in "../print.rkt" print-cond-rhs)
         (only-in "../gimplify.rkt" is-gimple-reg-type)
         "ssa-ops.rkt"
         "mfn.rkt"
         "loops.rkt"
         (only-in "alias.rkt" may-be-aliased?)
         (only-in "generic-fold.rkt" with-gs operand-equal? addr-operand-constant?)
         (only-in "fnspec.rkt" call-builtin-code)
         (only-in "phiopt.rkt" single-pred-before-succ-order))

(provide cselim-pass)

(define EDGE-ABNORMAL 2)

(define (icst? t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst)))

;; get_base_address
(define (base-address t)
  (let loop ([t t])
    (cond
      [(handled-component-p t) (loop (tree-operand t 0))]
      [(and (eq? (tree-code t) 'mem_ref) (eq? (tree-code (tree-operand t 0)) 'addr_expr)) (loop (tree-operand (tree-operand t 0) 0))]
      [else t])))

;; auto_var_p
(define (auto-var? d)
  (and d (Tree? d)
       (or (and (eq? (tree-code d) 'var_decl) (not (tree-attr d 'static #f)) (not (tree-attr d 'external #f)))
           (memq (tree-code d) '(parm_decl result_decl)))
       #t))

;; int_size_in_bytes > 0
(define (positive-size? st t)
  (define u (type-attr st (tree-type t) 'size-unit #f))
  (and (icst? u) (positive? (integer-cst-value u))))

;; tree_could_trap_p of a reference (TREE_THIS_NOTRAP is not imported)
(define (tree-could-trap? st t)
  (case (tree-code t)
    [(component_ref realpart_expr imagpart_expr bit_field_ref view_convert_expr) (tree-could-trap? st (tree-operand t 0))]
    [(array_ref)
     (or (tree-could-trap? st (tree-operand t 0))
         (not (in-array-bounds? st t)))]
    [(array_range_ref) #t]
    [(mem_ref target_mem_ref)
     (define p (tree-operand t 0))
     (cond
       [(and (eq? (tree-code p) 'addr_expr) (tree-could-trap? st (tree-operand p 0))) #t]
       [(eq? (tree-code t) 'target_mem_ref) #t]
       [(eq? (tree-code p) 'addr_expr)
        (define base (tree-operand p 0))
        (define off (let ([o (integer-cst-value (tree-operand t 1))]) (if (>= o (expt 2 63)) (- o (expt 2 64)) o)))
        (define size (if (decl-p st base) (type-attr st (tree-type base) 'size-unit #f) #f))
        (cond
          [(< off 0) #t]
          [(eq? (tree-code base) 'string_cst) (<= (string-length (tree-attr base 'string "")) off)]
          [(not (icst? size)) #t]
          [else (<= (integer-cst-value size) off)])]
       [else #t])]
    [(indirect_ref) #t]
    [else #f]))
;; in_array_bounds_p
(define (in-array-bounds? st t)
  (define idx (tree-operand t 1))
  (define dom (type-attr st (tree-type (tree-operand t 0)) 'domain #f))
  (define lo (or (tree-operand t 2) (and dom (type-attr st dom 'min #f))))
  (define hi (and dom (type-attr st dom 'max #f)))
  (and (icst? idx) (icst? lo) (icst? hi)
       (<= (integer-cst-value lo) (integer-cst-value idx) (integer-cst-value hi))))

;; nonfreeing_call_p && nonbarrier_call_p
(define (phase-neutral-call? st g)
  (define ecf (call-ecf st g))
  (and (not (zero? (bitwise-and ecf (bitwise-ior ECF-PURE ECF-CONST))))
       (let ([b (call-builtin-code st g)] [callee (call-fndecl g)])
         (and b callee
              (let ([a (tree-attr callee 'attributes #f)]) (and (list? a) (member "leaf" a)))
              (not (member b '("BUILT_IN_FREE" "BUILT_IN_TM_FREE" "BUILT_IN_REALLOC" "BUILT_IN_STACK_RESTORE"
                               "BUILT_IN_GOMP_FREE" "BUILT_IN_GOMP_REALLOC")))
              #t))))

;; get_non_trapping -> hasheqv of the ids of the stores whose lhs cannot trap
(define (non-trapping-stores st c m)
  (define dom (cfg-dom c))
  (define rpo-pos (for/hasheqv ([b (in-pvector (dom-rpo dom))] [i (in-naturals)]) (values b i)))
  (define aux (make-hasheqv))                   ; bb -> 1|2 on the path, 2 visited
  (define phase 0)
  (define seen '())                             ; (vector exp size phase bb), newest first
  (define nontrap (make-hasheqv))
  (define (add-or-mark! bb id exp store?)
    (when (and (memq (tree-code exp) '(mem_ref array_ref component_ref)) (positive-size? st exp))
      (define size (integer-cst-value (type-attr st (tree-type exp) 'size-unit #f)))
      (define base (base-address exp))
      (when (or store? (and (auto-var? base) (not (decl-flag st base 'addressable #f))))
        (define r (for/first ([r (in-list seen)]
                              #:when (and (= (vector-ref r 1) size) (operand-equal? (vector-ref r 0) exp)))
                    r))
        (define found (and r (>= (vector-ref r 2) phase) (vector-ref r 3)))
        (cond
          [(and found (= 1 (bitwise-and (hash-ref aux found 0) 1)))
           (when store? (hash-set! nontrap id #t))]
          [r (vector-set! r 2 phase) (vector-set! r 3 bb)]
          [else (set! seen (cons (vector exp size phase bb) seen))]))))
  (define (walk bb)
    (when (for/or ([p (in-pvector (cfg-preds c bb))]) (zero? (bitwise-and (hash-ref aux p 0) 2)))
      (set! phase (add1 phase)))
    (hash-set! aux bb 3)
    (unless (= bb ENTRY)
      (for ([id (in-list (mfn-stmts m bb))])
        (define g (mfn-stmt m id))
        (cond
          [(and (gcall? g) (not (phase-neutral-call? st g))) (set! phase (add1 phase))]
          [(and (gassign-single-p st g) (not (stmt-has-volatile-ops? g)))
           (add-or-mark! bb id (gassign-lhs g) #t)
           (add-or-mark! bb id (gassign-rhs1 g) #f)])))
    (define kids (sort (for/list ([k (in-pvector (dom-children-nodes dom bb))] #:unless (= k EXIT)) k)
                       < #:key (lambda (b) (hash-ref rpo-pos b 0))))
    (for ([k (in-list kids)])
      (when (or (positive? (pvector-length (cfg-preds c k))) (= k EXIT))
        (walk k)))
    (hash-set! aux bb 2))
  (hash-set! aux ENTRY 0)
  (walk ENTRY)
  nontrap)

;; last_and_only_stmt (a label may precede it)
(define (last-and-only-stmt m bb)
  (define ids (mfn-stmts m bb))
  (cond
    [(null? ids) #f]
    [(null? (cdr ids)) (car ids)]
    [(and (null? (cddr ids)) (glabel? (mfn-stmt m (car ids)))) (cadr ids)]
    [else #f]))

(define (pass-entry st0 fndecl cfg0)
  (normalize-loops/st (gs-set-fndecl st0 fndecl) (cfg-clear-messages cfg0)))

(define (cselim-pass st0 fndecl cfg0)
  (define-values (cfg st1) (pass-entry st0 fndecl cfg0))
  ;; operand_equal_p reads the state through generic-fold.rkt's parameter
  (define-values (r _st)
    (with-gs (gs-set-fndecl st1 fndecl)
      (lambda () (call-with-values (lambda () (cselim st1 fndecl cfg)) cons))))
  (values (car r) (cdr r)))

(define (cselim st1 fndecl cfg)
  (define major (gcc-major-version st1))
  (define stb (box st1))
  (define (S) (unbox stb))
  (define m (gcfg->mfn cfg))
  (define vop
    (or (for/first ([p (in-list (decl-flag st1 fndecl 'default-defs '()))] #:when (ssa-virtual? (cdr p))) (ssa-name-var (cdr p)))
        (for*/first ([i (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg i)))]
                     #:when (or (stmt-vuse g) (stmt-vdef g)))
          (ssa-name-var (or (stmt-vuse g) (stmt-vdef g))))))
  (define nontrap (non-trapping-stores st1 cfg m))
  (define edge-inserts '())                     ; ((src . dest) . stmt), oldest first
  (define changed #f)

  (define (release-defs! g) (for ([d (in-list (stmt-defs-for-release g))]) (log-ssa-release! (ssa-name-version d))))
  (define (remove-store! id)
    (define g (mfn-stmt m id))
    (mfn-unlink-vdef! m id)
    (mfn-remove! m id)
    (release-defs! g))
  (define (new-cstore type)
    (define-values (n s) (make-ssa-name (S) type #:name "cstore"))
    (set-box! stb s)
    n)
  (define (with-vops g #:vuse [vu? #t] #:vdef [vd? #f])
    (let* ([g (if vu? (stmt-set-flag g 'vuse vop) g)]
           [g (if vd? (stmt-set-flag g 'vdef vop) g)])
      g))
  ;; the store after the join block's labels (gsi_after_labels; at the end
  ;; of a block without other statements)
  (define (insert-after-labels! bb g)
    (define first (for/first ([id (in-list (mfn-stmts m bb))] #:unless (glabel? (mfn-stmt m id))) id))
    (if first (mfn-insert-before! m first g) (mfn-append! m bb g)))
  ;; the PHI arguments in the order of BB's predecessors
  (define (phi-args bb alist)
    (for/pvector ([p (in-pvector (cfg-preds cfg bb))]) (cons p (cdr (assv p alist)))))
  ;; the reference with its base as a MEM_REF, offsets of ptr_type_node
  (define (mem-ref-based lhs)
    (let loop ([t lhs])
      (cond
        [(handled-component-p t)
         (tree-set-operand t 0 (loop (tree-operand t 0)))]
        [(memq (tree-code t) '(mem_ref target_mem_ref))
         (tree-set-operand t 1 (build-int-cst (S) (ptr-type (S)) (integer-cst-value (tree-operand t 1))))]
        [else
         (define-values (pt st2) (pointer-to (S) (tree-type t)))
         (set-box! stb st2)
         (define addr (make-tree 'addr_expr #:type pt #:ops (list t) #:attrs (list (cons 'constant (addr-operand-constant? t)))))
         (make-tree 'mem_ref #:type (tree-type t) #:ops (list addr (build-int-cst (S) (ptr-type (S)) 0)))])))

  ;; cond_store_replacement
  (define (cond-store-replacement! cond-bb middle join)
    (define id (last-and-only-stmt m middle))
    (define g (and id (mfn-stmt m id)))
    (cond
      [(not (and g (gassign-single-p (S) g) (not (stmt-has-volatile-ops? g)))) #f]
      [(pair? (mfn-phis m middle)) #f]
      [else
       (define lhs (gassign-lhs g))
       (define rhs (gassign-rhs1 g))
       (define base (base-address lhs))
       (cond
         [(not (or (eq? (tree-code-class (S) (tree-code lhs)) 'tcc_reference) (decl-p (S) lhs))) #f]
         [(not (is-gimple-reg-type (S) (tree-type lhs))) #f]
         [(and (not (hash-ref nontrap id #f))
               (if (< major 13)
                   (or (not (auto-var? base)) (decl-flag (S) base 'addressable #f) (tree-could-trap? (S) lhs))
                   (or (not (and (auto-var? base) (not (may-be-aliased? (S) base))))
                       (tree-could-trap? (S) lhs)
                       (and (decl-p (S) base) (decl-flag (S) base 'readonly #f))
                       (eq? (tree-code base) 'string_cst))))
          #f]
         [else
          (define loc (gassign-loc g))
          (remove-store! id)
          (define ref (mem-ref-based lhs))
          (define name (new-cstore (tree-type lhs)))
          (set! edge-inserts (append edge-inserts (list (cons (cons cond-bb join)
                                                              (with-vops (gassign loc (hasheq) name (tree-code ref) ref #f #f))))))
          (define name2 (new-cstore (tree-type lhs)))
          (mfn-add-phi! m join (gphi loc (hasheq) #f name2 (phi-args join (list (cons middle rhs) (cons cond-bb name)))))
          (insert-after-labels! join (with-vops (gassign loc (hasheq) ref 'ssa_name name2 #f #f) #:vdef #t))
          #t])]))

  ;; single_trailing_store_in_bb
  (define (single-trailing-store bb vdef)
    (define did (and vdef (not (ssa-default-def? vdef)) (mfn-def m vdef)))
    (define g (and did (mfn-stmt m did)))
    (and g (not (gphi? g)) (= (mfn-bb m did) bb)
         (let* ([vu (stmt-vuse g)]
                [vid (and vu (not (ssa-default-def? vu)) (mfn-def m vu))])
           (not (and vid (= (mfn-bb m vid) bb) (not (gphi? (mfn-stmt m vid))))))
         (for/and ([u (in-list (mfn-use-ids m vdef))])
           (or (= u did) (not (= (mfn-bb m u) bb))))
         did))
  ;; cond_if_else_store_replacement (the single-store case)
  (define (cond-if-else-store-replacement! then-bb else-bb join)
    (define vphi (for/first ([pid (in-list (mfn-phis m join))] #:when (ssa-virtual? (gphi-result (mfn-stmt m pid)))) (mfn-stmt m pid)))
    (define (arg-from bb) (and vphi (for/first ([a (in-pvector (gphi-args vphi))] #:when (= (car a) bb)) (cdr a))))
    (define tid (and vphi (single-trailing-store then-bb (arg-from then-bb))))
    (define eid (and tid (single-trailing-store else-bb (arg-from else-bb))))
    (define tg (and eid (mfn-stmt m tid)))
    (define eg (and eid (mfn-stmt m eid)))
    (define (simple-store? g)
      (and (gassign-single-p (S) g) (not (tree-clobber-p (gassign-rhs1 g))) (not (stmt-has-volatile-ops? g))))
    (cond
      [(not (and tg eg (simple-store? tg) (simple-store? eg))) #f]
      [else
       (define lhs (gassign-lhs tg))
       (define base (base-address lhs))
       (cond
         [(not (and (is-gimple-reg-type (S) (tree-type lhs)) (operand-equal? lhs (gassign-lhs eg)))) #f]
         [(not (or (decl-p (S) base) (eq? (tree-code base) 'mem_ref))) #f]
         [else
          (remove-store! tid)
          (remove-store! eid)
          (define name (new-cstore (tree-type lhs)))
          (mfn-add-phi! m join (gphi (gassign-loc tg) (hasheq) #f name
                                     (phi-args join (list (cons then-bb (gassign-rhs1 tg)) (cons else-bb (gassign-rhs1 eg))))))
          (insert-after-labels! join (with-vops (gassign (gassign-loc tg) (hasheq) lhs 'ssa_name name #f #f) #:vdef #t))
          #t])]))

  ;; the driver
  (define (succs i) (if (= i EXIT) (pvector-empty) (cfg-succs cfg i)))
  (define (s0 x) (GEdge-dest (pvector-first (succs x))))
  (define (fallthru-single? x) (and (single-succ-p cfg x) (edge-flag? (pvector-first (succs x)) EDGE-FALLTHRU)))
  (for ([bb (in-list (single-pred-before-succ-order cfg))])
    (define g (bb-last-stmt cfg bb))
    (define ss (and g (gcond? g) (cfg-succs cfg bb)))
    (when (and ss (= 2 (pvector-length ss))
               (not (for/or ([e (in-pvector ss)]) (edge-flag? e EDGE-ABNORMAL))))
      (define d1 (GEdge-dest (pvector-ref ss 0))) (define d2 (GEdge-dest (pvector-ref ss 1)))
      (unless (or (pvector-empty? (succs d1)) (pvector-empty? (succs d2)))
        (cond
          [(or (= (s0 d1) d2) (= (s0 d2) d1))
           (define-values (bb1 bb2) (if (= (s0 d1) d2) (values d1 d2) (values d2 d1)))
           (when (and (fallthru-single? bb1)
                      (single-pred-p cfg bb1) (= (pvector-first (cfg-preds cfg bb1)) bb)
                      (<= (pvector-length (cfg-preds cfg bb2)) 2))
             (when (cond-store-replacement! bb bb1 bb2) (set! changed #t)))]
          [(and (= (s0 d1) (s0 d2)) (fallthru-single? d2) (fallthru-single? d1)
                (= 2 (pvector-length (cfg-preds cfg (s0 d1)))))
           (when (cond-if-else-store-replacement! d1 d2 (s0 d1)) (set! changed #t))]
          [else (void)]))))

  (cond
    [(not changed) (values (mfn->gcfg m) (S))]
    [else
     ;; gsi_commit_edge_inserts: the condition -> join edges are critical
     ;; (two successors, a join block with PHIs): each is split
     (define cfg1
       (for/fold ([c (mfn->gcfg m)]) ([ins (in-list (commit-order cfg edge-inserts))])
         (define src (car (car ins))) (define dest (cdr (car ins)))
         (define-values (nb c1) (split-edge c src dest))
         (set-block c1 (block-set-stmts (cfg-block c1 nb) (pvector-cons-right (GBlock-stmts (cfg-block c1 nb)) (cdr ins))))))
     (cleanup-tree-cfg (S) cfg1 print-cond-rhs
                       #:after-pre
                       (lambda (st c _pre)
                         (define-values (c1 st1) (update-ssa-vars st fndecl c '() #:vop vop))
                         (values (ssa-update-messages c1 (list vop)) st1)))]))

;; gsi_commit_edge_inserts: the entry edge, then each block's successors in
;; block order
(define (commit-order cfg ins)
  (define order (for*/list ([bb (in-pvector (cfg-bbs cfg))] [e (in-pvector (cfg-succs cfg bb))]) (cons bb (GEdge-dest e))))
  (append* (for/list ([k (in-list order)]) (filter (lambda (x) (equal? (car x) k)) ins))))

;; update_ssa's dump lines for the renamed symbols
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
