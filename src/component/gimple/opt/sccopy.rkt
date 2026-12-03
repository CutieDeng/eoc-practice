#lang racket/base

;; ============================================================
;; opt: pass_sccopy (gcc/gimple-ssa-sccopy.cc, GCC >= 14), dumps
;; "sccopy1" / "sccopy2"
;; ============================================================
;;
;; Strongly connected copy propagation (Braun et al. 2013, 3.2, extended
;; to copy assignments), as GCC 15.2 does it:
;;   - the candidates (stmt_may_generate_copy), per block in block order,
;;     its statements before its PHIs: a PHI (virtual ones included) with
;;     at most one distinct non-SSA argument; an assignment `_2 = _1` or
;;     `_2 = <invariant>`, where a copy between names needs equal
;;     SSA_NAME_RANGE_INFO (non-pointers: neither has range info) or
;;     SSA_NAME_PTR_INFO (pointers);
;;   - Tarjan's SCCs (scc_discovery::compute_sccs: an iterative DFS with
;;     a worklist and a stack, vertices by SSA version), taken in
;;     topological order;
;;   - for each SCC, the values from outside it: exactly one -> every name
;;     of the SCC is replaced by it (replace_uses_by, which folds the
;;     changed statements), "Replacing SCC of size N"; more -> the SCCs of
;;     the statements whose operands all lie inside it;
;;   - simple_dce_from_worklist on the replaced names, then
;;     TODO_cleanup_cfg.
;; Approximations: outer values are compared by value (GCC hashes the tree
;; pointers: an INTEGER_CST is shared, an ADDR_EXPR or REAL_CST built twice
;; is not); every pointer SSA name is taken to have points-to information
;; (ealias / alias run before both instances), so a copy between two
;; pointer names is never propagated.
;;
;; (sccopy st fndecl cfg) -> (values cfg st)
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../gimplify.rkt"
         "../cfg.rkt"
         "../print.rkt"
         "mfn.rkt"
         "ssa-ops.rkt"
         (only-in "forwprop.rkt" simple-dce!))

(provide sccopy same-tree?)

(define (icst? t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst)))

(define (sccopy st0 fndecl cfg0)
  (define st (gs-set-fndecl st0 fndecl))
  (define cfg (cfg-clear-messages cfg0))
  ;; SSA_NAME_RANGE_INFO: an irange or an frange
  (define ri (let ([a (decl-flag st fndecl 'range-info (hasheqv))] [b (decl-flag st fndecl 'frange-info (hasheqv))])
               (for/fold ([a a]) ([(k v) (in-hash b)]) (hash-set a k v))))
  (define (ver t) (ssa-name-version t))
  (define (ptr? t) (pointer-type-p st (tree-type t)))
  ;; operand_equal_p on the non-SSA values compared here
  (define (value-equal? a b)
    (cond
      [(and (ssa-name? a) (ssa-name? b)) (= (ver a) (ver b))]
      [(or (ssa-name? a) (ssa-name? b)) #f]
      [(and (icst? a) (icst? b))
       (and (= (integer-cst-value a) (integer-cst-value b)) (eqv? (tree-type a) (tree-type b)))]
      [else (same-tree? a b)]))

  ;; stmt_may_generate_copy
  (define (phi-may-copy? ph)
    (let loop ([args (pvector->list (gphi-args ph))] [const #f])
      (cond
        [(null? args) #t]
        [(ssa-name? (cdr (car args))) (loop (cdr args) const)]
        [(and const (not (value-equal? (cdr (car args)) const))) #f]
        [else (loop (cdr args) (cdr (car args)))])))
  (define (assign-may-copy? g)
    (and (gassign? g) (gassign-single-p st g)
         (let ([lhs (gassign-lhs g)] [rhs (gassign-rhs1 g)])
           (and (ssa-name? lhs)
                (cond
                  [(is-gimple-min-invariant st rhs) #t]
                  [(not (ssa-name? rhs)) #f]
                  [(and (ptr? lhs) (ptr? rhs)) #f]
                  [(and (not (ptr? lhs)) (not (ptr? rhs)))
                   (and (not (hash-has-key? ri (ver lhs))) (not (hash-has-key? ri (ver rhs))))]
                  [else #t])))))
  ;; the candidates as versions, in get_all_stmt_may_generate_copy order
  (define (candidates c)
    (for*/fold ([acc '()] #:result (reverse acc)) ([bb (in-pvector (cfg-bbs c))])
      (define b (cfg-block c bb))
      (define acc1 (for/fold ([acc acc]) ([g (in-pvector (GBlock-stmts b))])
                     (if (assign-may-copy? g) (cons (ver (gassign-lhs g)) acc) acc)))
      (for/fold ([acc acc1]) ([ph (in-pvector (GBlock-phis b))])
        (if (phi-may-copy? ph) (cons (ver (gphi-result ph)) acc) acc))))
  ;; version -> its current defining PHI / statement
  (define (def-table c)
    (define h (make-hasheqv))
    (for ([bb (in-pvector (cfg-bbs c))])
      (define b (cfg-block c bb))
      (for ([ph (in-pvector (GBlock-phis b))]) (hash-set! h (ver (gphi-result ph)) ph))
      (for ([g (in-pvector (GBlock-stmts b))])
        (when (and (gassign? g) (ssa-name? (gassign-lhs g))) (hash-set! h (ver (gassign-lhs g)) g))))
    h)
  (define (operands g)
    (if (gphi? g) (for/list ([a (in-pvector (gphi-args g))]) (cdr a)) (list (gassign-rhs1 g))))

  ;; scc_discovery::compute_sccs over the versions VS -> list of SCCs (each
  ;; a list of versions in stack-pop order), in discovery order
  (define (compute-sccs c vs)
    (define defs (def-table c))
    (define active (for/hasheqv ([v (in-list vs)]) (values v #t)))
    (define state (make-hasheqv))       ; v -> 'unvisited 'vopen 'closed 'in-scc
    (define index (make-hasheqv))
    (define lowlink (make-hasheqv))
    (for ([v (in-list vs)]) (hash-set! state v 'unvisited) (hash-set! index v 0) (hash-set! lowlink v 0))
    (define worklist (reverse vs))      ; top first
    (define stack '())
    (define sccs '())
    (define curr 0)
    (define (visit-neighbor! op parent)
      (when (and (ssa-name? op) (hash-ref active (ver op) #f))
        (define n (ver op))
        (case (hash-ref state parent)
          [(vopen)
           (case (hash-ref state n)
             [(unvisited) (set! worklist (cons n worklist))]
             [(vopen closed) (hash-set! lowlink parent (min (hash-ref lowlink parent) (hash-ref index n)))]
             [else (void)])]
          [(closed)
           (when (eq? (hash-ref state n) 'closed)
             (hash-set! lowlink parent (min (hash-ref lowlink parent) (hash-ref lowlink n))))]
          [else (void)])))
    (let loop ()
      (unless (null? worklist)
        (define i (car worklist))
        (set! worklist (cdr worklist))
        (define s (hash-ref state i))
        (cond
          [(eq? s 'unvisited)
           (hash-set! state i 'vopen)
           (hash-set! index i curr) (hash-set! lowlink i curr)
           (set! curr (add1 curr))
           (set! stack (cons i stack))
           (set! worklist (cons i worklist))]
          [(eq? s 'vopen) (hash-set! state i 'closed)]
          [else (void)])
        (for ([op (in-list (operands (hash-ref defs i)))]) (visit-neighbor! op i))
        (when (and (eq? s 'vopen) (= (hash-ref lowlink i) (hash-ref index i)))
          (define scc
            (let pop ([acc '()])
              (define j (car stack))
              (set! stack (cdr stack))
              (hash-set! state j 'in-scc)
              (if (= j i) (reverse (cons j acc)) (pop (cons j acc)))))
          (set! sccs (cons scc sccs)))
        (loop)))
    (reverse sccs))

  ;; scc_copy_prop::propagate
  (define dead '())
  (let loop ([worklist (reverse (compute-sccs cfg (candidates cfg)))])   ; popped from the end
    (unless (null? worklist)
      (define defs (def-table cfg))
      (define scc (filter (lambda (v) (hash-ref defs v #f)) (car worklist)))
      (define rest (cdr worklist))
      (cond
        [(null? scc) (loop rest)]
        [else
         (define in-scc (for/hasheqv ([v (in-list scc)]) (values v #t)))
         (define-values (inner outer last)
           (for/fold ([inner '()] [outer '()] [last #f] #:result (values (reverse inner) outer last)) ([v (in-list scc)])
             (define-values (inner? outer* last*)
               (for/fold ([inner? #t] [outer outer] [last last]) ([op (in-list (operands (hash-ref defs v)))])
                 (if (and (ssa-name? op) (hash-ref in-scc (ver op) #f))
                     (values inner? outer last)
                     (values #f (if (memf (lambda (o) (value-equal? o op)) outer) outer (cons op outer)) op))))
             (values (if inner? (cons v inner) inner) outer* last*)))
         (cond
           [(= (length outer) 1)
            ;; replace_scc_by_value
            (for ([v (in-list scc)])
              (define g (hash-ref (def-table cfg) v))
              (define name (if (gphi? g) (gphi-result g) (gassign-lhs g)))
              (set! cfg (replace-uses-by st cfg name last))
              (set! dead (cons v dead)))
            (set! cfg (cfg-add-message cfg (format "Replacing SCC of size ~a" (length scc))))
            (loop rest)]
           [else (loop (append (reverse (compute-sccs cfg inner)) rest))])])))

  ;; ~scc_copy_prop: simple_dce_from_worklist on the replaced names
  (define m (gcfg->mfn cfg))
  (define released (simple-dce! st m (for/fold ([s intbits-empty]) ([v (in-list dead)]) (intbits-set s v))))
  (define cfg1 (mfn->gcfg m))
  (define st1 (for/fold ([st st]) ([v (in-list released)]) (ssa-queue-release st v)))
  ;; TODO_update_ssa (nothing to update) | TODO_cleanup_cfg
  (cleanup-tree-cfg st1 cfg1 print-cond-rhs))

;; structural equality ignoring locations: declarations by uid, SSA
;; names by version, the rest by code, type, operands and attributes
(define (same-tree? a b)
  (cond
    [(eq? a b) #t]
    [(or (not (Tree? a)) (not (Tree? b))) (equal? a b)]
    [(not (eq? (tree-code a) (tree-code b))) #f]
    [(ssa-name? a) (= (ssa-name-version a) (ssa-name-version b))]
    [(tree-attr a 'uid #f) (eqv? (tree-attr a 'uid #f) (tree-attr b 'uid #f))]
    [else
     (and (equal? (tree-type a) (tree-type b))
          ;; the attribute table (the last field of the Tree prefab)
          (equal? (vector-ref (struct->vector a) 5) (vector-ref (struct->vector b) 5))
          (= (pvector-length (tree-ops a)) (pvector-length (tree-ops b)))
          (for/and ([x (in-pvector (tree-ops a))] [y (in-pvector (tree-ops b))]) (same-tree? x y)))]))
