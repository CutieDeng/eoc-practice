#lang racket/base

;; ============================================================
;; iterate_fix_dominators (dominance.cc) and the graphds.cc algorithms it
;; uses (12.5 and 15.2 alike), on a dominator tree kept as two mutable
;; tables: IDOM (bb -> immediate dominator, absent for a root) and SONS
;; (bb -> sons, newest first, as first_dom_son / next_dom_son iterate an
;; et-forest node whose newest son is et_set_father's last).
;;
;; The order of the set_immediate_dominator calls matters to the callers
;; (each re-fathered block becomes the newest son), so the port keeps
;; GCC's:
;;   - prune_bbs_to_update_dominators walks BBS with unordered_remove (the
;;     last element takes a settled one's slot);
;;   - graph G's edge lists are prepended (add_edge, identify_vertices);
;;   - graphds_dfs / graphds_scc number components in GCC's order and
;;     determine_dominators_for_sons sets the SCCs from the last one.
;; ============================================================

(require racket/list)

(provide iterate-fix-dominators!)

;; ---- the dominator tree --------------------------------------------------

(define (tree-idom T b) (hash-ref (car T) b #f))
(define (tree-sons T b) (hash-ref (cdr T) b '()))
(define (tree-detach! T b)
  (define old (tree-idom T b))
  (when old
    (hash-set! (cdr T) old (remv b (tree-sons T old)))
    (hash-remove! (car T) b)))
;; set_immediate_dominator: unchanged father -> nothing; else et_split and
;; et_set_father (the newest son); P #f only splits
(define (set-idom! T b p)
  (unless (and p (eqv? (tree-idom T b) p))
    (tree-detach! T b)
    (when p
      (hash-set! (car T) b p)
      (hash-set! (cdr T) p (cons b (tree-sons T p))))))
(define (dominated-by? T x d)
  (let loop ([x x]) (cond [(not x) #f] [(eqv? x d) #t] [else (loop (tree-idom T x))])))
(define (root-of T x) (let loop ([x x]) (let ([p (tree-idom T x)]) (if p (loop p) x))))
;; nearest_common_dominator (A #f -> B)
(define (nca T a b)
  (cond
    [(not a) b]
    [(not b) a]
    [else
     (define (chain x) (let loop ([x x] [acc '()]) (if x (loop (tree-idom T x) (cons x acc)) (reverse acc))))
     (define ca (chain a))
     (for/first ([x (in-list (chain b))] #:when (memv x ca)) x)]))
(define (recompute-dominator T preds bb)
  (for/fold ([dom #f]) ([p (in-list (preds bb))] #:unless (dominated-by? T p bb)) (nca T dom p)))

;; ---- graphds -------------------------------------------------------------

(struct gedge (src dest succ-next pred-next) #:mutable)
(struct vertex (succ pred component post) #:mutable)
(define (new-graph n) (for/vector ([i (in-range n)]) (vertex #f #f -1 -1)))
(define (add-edge! g f t)
  (define e (gedge f t #f #f))
  (set-gedge-pred-next! e (vertex-pred (vector-ref g t)))
  (set-vertex-pred! (vector-ref g t) e)
  (set-gedge-succ-next! e (vertex-succ (vector-ref g f)))
  (set-vertex-succ! (vector-ref g f) e)
  e)
(define (edge-dest e forward) (if forward (gedge-dest e) (gedge-src e)))
(define (edge-src e forward) (if forward (gedge-src e) (gedge-dest e)))
(define (foll e forward sub)
  (let loop ([e e])
    (cond
      [(not e) #f]
      [(or (not sub) (hash-ref sub (edge-dest e forward) #f)) e]
      [else (loop (if forward (gedge-succ-next e) (gedge-pred-next e)))])))
(define (fst-edge g v forward sub)
  (foll (if forward (vertex-succ (vector-ref g v)) (vertex-pred (vector-ref g v))) forward sub))
(define (next-edge e forward sub)
  (foll (if forward (gedge-succ-next e) (gedge-pred-next e)) forward sub))

;; graphds_dfs: -> (values number-of-components postorder-list)
(define (graphds-dfs! g qs forward sub)
  (for ([i (in-range (vector-length g))] #:when (or (not sub) (hash-ref sub i #f)))
    (set-vertex-component! (vector-ref g i) -1)
    (set-vertex-post! (vector-ref g i) -1))
  (define tick 0) (define comp 0) (define qt '())
  (for ([v0 (in-list qs)] #:unless (not (= (vertex-post (vector-ref g v0)) -1)))
    (set-vertex-component! (vector-ref g v0) comp)
    (set! comp (add1 comp))
    (let loop ([v v0] [e (fst-edge g v0 forward sub)] [stack '()])
      (define e1 (let skip ([e e]) (if (and e (not (= (vertex-component (vector-ref g (edge-dest e forward))) -1)))
                                       (skip (next-edge e forward sub))
                                       e)))
      (cond
        [(not e1)
         (set! qt (cons v qt))
         (set-vertex-post! (vector-ref g v) tick)
         (set! tick (add1 tick))
         (unless (null? stack)
           (define top (car stack))
           (loop (edge-src top forward) (next-edge top forward sub) (cdr stack)))]
        [else
         (define d (edge-dest e1 forward))
         (set-vertex-component! (vector-ref g d) (sub1 comp))
         (loop d (fst-edge g d forward sub) (cons e1 stack))])))
  (values comp (reverse qt)))

;; graphds_scc on the subgraph SUB (a hash of vertices); components in
;; the vertices' component field; -> number of components
(define (graphds-scc! g sub)
  (define queue (sort (hash-keys sub) <))
  (define-values (_c post) (graphds-dfs! g queue #f sub))
  (define-values (comp _p) (graphds-dfs! g (reverse post) #t sub))
  comp)

(define (tree-nca x y parent)
  (cond
    [(or (= x -1) (= x y)) y]
    [else
     (define marks (make-hasheqv))
     (hash-set! marks x #t) (hash-set! marks y #t)
     (let loop ([x x] [y y])
       (define x1 (vector-ref parent x))
       (cond
         [(= x1 -1) (let up ([y (vector-ref parent y)]) (if (hash-ref marks y #f) y (up (vector-ref parent y))))]
         [(hash-ref marks x1 #f) x1]
         [else
          (hash-set! marks x1 #t)
          (define y1 (vector-ref parent y))
          (cond
            [(= y1 -1) (let up ([x (vector-ref parent x1)]) (if (hash-ref marks x #f) x (up (vector-ref parent x))))]
            [(hash-ref marks y1 #f) y1]
            [else (hash-set! marks y1 #t) (loop x1 y1)])]))]))

;; graphds_domtree: (values parent son brother) vectors
(define (graphds-domtree g entry)
  (define n (vector-length g))
  (define parent (make-vector n -1)) (define son (make-vector n -1)) (define brother (make-vector n -1))
  (define-values (_c post0) (graphds-dfs! g (list entry) #t #f))
  (define post (list->vector post0))
  (let loop ()
    (define changed #f)
    (for ([i (in-range (- n 2) -1 -1)])
      (define v (vector-ref post i))
      (define idom
        (let eloop ([e (vertex-pred (vector-ref g v))] [idom -1])
          (cond
            [(not e) idom]
            [(and (not (= (gedge-src e) entry)) (= (vector-ref parent (gedge-src e)) -1)) (eloop (gedge-pred-next e) idom)]
            [else (eloop (gedge-pred-next e) (tree-nca idom (gedge-src e) parent))])))
      (unless (= idom (vector-ref parent v))
        (vector-set! parent v idom)
        (set! changed #t)))
    (when changed (loop)))
  (for ([i (in-range n)] #:unless (= (vector-ref parent i) -1))
    (vector-set! brother i (vector-ref son (vector-ref parent i)))
    (vector-set! son (vector-ref parent i) i))
  (values parent son brother))

;; identify_vertices: U's edges move to V (prepended, in U's list order)
(define (identify-vertices! g v u)
  (define vv (vector-ref g v)) (define uu (vector-ref g u))
  (let loop ([e (vertex-succ uu)])
    (when e
      (define next (gedge-succ-next e))
      (set-gedge-src! e v)
      (set-gedge-succ-next! e (vertex-succ vv))
      (set-vertex-succ! vv e)
      (loop next)))
  (set-vertex-succ! uu #f)
  (let loop ([e (vertex-pred uu)])
    (when e
      (define next (gedge-pred-next e))
      (set-gedge-dest! e v)
      (set-gedge-pred-next! e (vertex-pred vv))
      (set-vertex-pred! vv e)
      (loop next)))
  (set-vertex-pred! uu #f))

;; ---- iterate_fix_dominators (CONSERVATIVE) ---------------------------------

;; T: (cons idom-table sons-table), mutated.  PREDS: bb -> predecessors in
;; edge order; EDGE?: (src dest) -> bool; ENTRY: the entry block.
(define (iterate-fix-dominators! T preds edge? entry bbs0)
  ;; prune_bbs_to_update_dominators
  (define v (list->vector bbs0))
  (define n
    (let loop ([i 0] [n (vector-length v)])
      (cond
        [(>= i n) n]
        [else
         (define bb (vector-ref v i))
         (define ps (preds bb))
         (define (succeed!) (vector-set! v i (vector-ref v (sub1 n))) (loop i (sub1 n)))
         (cond
           [(eqv? bb entry) (succeed!)]
           [(= (length ps) 1) (set-idom! T bb (car ps)) (succeed!)]
           [else
            (define-values (single dom)
              (for/fold ([single #t] [dom #f]) ([p (in-list ps)] #:unless (dominated-by? T p bb))
                (if (not dom) (values single p) (values #f (nca T dom p)))))
            (cond
              [(and dom (or single (edge? dom bb))) (set-idom! T bb dom) (succeed!)]
              [else (loop (add1 i) n)])])])))
  (define bbs (for/vector ([i (in-range n)]) (vector-ref v i)))
  (cond
    [(= n 0) (void)]
    [(= n 1) (let ([bb (vector-ref bbs 0)]) (set-idom! T bb (recompute-dominator T preds bb)))]
    [else
     (define index (make-hasheqv))
     (for ([bb (in-vector bbs)] [i (in-naturals)])
       (set-idom! T bb #f)
       (hash-set! index bb i))
     (hash-set! index entry n)
     (define g (new-graph (add1 n)))
     (define seen (make-hash))
     (for ([bb (in-vector bbs)] [i (in-naturals)])
       (for ([p (in-list (preds bb))])
         (define dom (root-of T p))
         (unless (eqv? dom bb)
           (define di (hash-ref index dom (lambda () (error 'iterate-fix-dominators "a predecessor outside the forest"))))
           (unless (hash-ref seen (cons di i) #f)
             (hash-set! seen (cons di i) #t)
             (add-edge! g di i)))))
     (define-values (parent son brother) (graphds-domtree g n))
     ;; determine_dominators_for_sons
     (define (determine! y)
       (unless (= (vector-ref son y) -1)
         (define ybb (if (= y n) entry (vector-ref bbs y)))
         (cond
           [(= (vector-ref brother (vector-ref son y)) -1)
            (define bb (vector-ref bbs (vector-ref son y)))
            (set-idom! T bb (recompute-dominator T preds bb))
            (identify-vertices! g y (vector-ref son y))]
           [else
            (define sons-y (let loop ([a (vector-ref son y)] [acc '()]) (if (= a -1) (reverse acc) (loop (vector-ref brother a) (cons a acc)))))
            (define gprime (for/hasheqv ([a (in-list sons-y)]) (values a #t)))
            (define nc (graphds-scc! g gprime))
            (define sccs (make-vector nc '()))
            (for ([a (in-list sons-y)])
              (define c (vertex-component (vector-ref g a)))
              (vector-set! sccs c (append (vector-ref sccs c) (list a))))
            (for ([i (in-range (sub1 nc) -1 -1)])
              (define dom
                (for*/fold ([dom #f]) ([a (in-list (vector-ref sccs i))] [p (in-list (preds (vector-ref bbs a)))]
                                       #:when (eqv? (root-of T p) ybb))
                  (nca T dom p)))
              (for ([a (in-list (vector-ref sccs i))]) (set-idom! T (vector-ref bbs a) dom)))
            (for ([a (in-list sons-y)]) (identify-vertices! g y a))])))
     (let loop ([y (let down ([y n]) (if (= (vector-ref son y) -1) y (down (vector-ref son y))))])
       (unless (= y -1)
         (determine! y)
         (cond
           [(not (= (vector-ref brother y) -1))
            (loop (let down ([y (vector-ref brother y)]) (if (= (vector-ref son y) -1) y (down (vector-ref son y)))))]
           [else (loop (vector-ref parent y))])))]))
