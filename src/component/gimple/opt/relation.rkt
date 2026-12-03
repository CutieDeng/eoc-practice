#lang racket/base

;; ============================================================
;; opt: the relation oracle (gcc/value-relation.cc, GCC 15):
;; equiv_oracle and dom_oracle with transitive relations
;; ============================================================
;;
;; Relations are the symbols 'varying 'undefined 'lt 'le 'gt 'ge 'eq 'ne
;; between SSA versions.  (make-relation-oracle idom def-bb live?) builds
;; a dom_oracle (do_trans_p): IDOM gives a block's immediate dominator
;; (#f at the root), DEF-BB a version's defining block (#f for a default
;; definition), LIVE? whether a version is still an SSA name (valid_equivs
;; skips the free list).
;;
;;   (rel-record! o bb kind v1 v2)   dom_oracle::record (bb)
;;   (rel-query o bb v1 v2)          dom_oracle::query (bb)
;;   (rel-equiv-set o v bb)          equiv_set: a mutable hasheqv set,
;;                                   compared by identity as GCC compares
;;                                   the bitmap pointers
;;   (rel-full-equivs o bb v)        the members of V's equivalence set
;;                                   at BB other than V, ascending
;;
;; Equivalence sets live per block (equiv_chain: the summary head holds
;; the union, the sets newest first); find_equiv_dom walks the immediate
;; dominators.  Relations live per block in a list, newest first, at
;; most param_relation_block_limit (200) per block; a new LT / LE / GT /
;; GE relation between names already related elsewhere registers the
;; transitive relations found in the dominating blocks
;; (param_transitive_relations_work_bound 256).
;;
;; Partial equivalences ('pe8 ... 'pe64, of casts and masks) live in one
;; global set per base (add_partial_equiv, not per block); queries answer
;; them before the dominator search (partial_equiv); the relation tables
;; have no entries for them (VARYING).  The path oracle is at the end.
;;
;; Not ported: dumps.
;; ============================================================

(provide make-relation-oracle rel-record! rel-query rel-equiv-set rel-full-equivs rel-partial-equivs
         rel-negate rel-swap rel-intersect rel-union rel-transitive
         rel-equiv? rel-partial? pe->bits bits->pe)

(define kinds '#(varying undefined lt le gt ge eq ne))
(define (ix k) (case k [(varying) 0] [(undefined) 1] [(lt) 2] [(le) 3] [(gt) 4] [(ge) 5] [(eq) 6] [(ne) 7] [else 8]))
;; partial equivalences: the low 8 / 16 / 32 / 64 bits are equal.  The
;; tables have no entries for them (GCC's are zero there: VREL_VARYING)
(define (rel-partial? k) (and (memq k '(pe8 pe16 pe32 pe64)) #t))
(define (rel-equiv? k) (or (eq? k 'eq) (rel-partial? k)))
(define (pe->bits k) (case k [(pe8) 8] [(pe16) 16] [(pe32) 32] [(pe64) 64] [else 0]))
(define (bits->pe b) (case b [(8) 'pe8] [(16) 'pe16] [(32) 'pe32] [(64) 'pe64] [else 'varying]))
(define (pe-min a b) (if (<= (pe->bits a) (pe->bits b)) a b))
(define (tref t a b) (if (or (> (ix a) 7) (> (ix b) 7)) 'varying (vector-ref (vector-ref t (ix a)) (ix b))))
(define (tbl rows) (for/vector ([row (in-list rows)]) (for/vector ([k (in-list row)]) k)))

(define negate-table '#(varying undefined ge gt le lt ne eq))
(define swap-table '#(varying undefined gt ge lt le eq ne))
(define (rel-negate r) (if (> (ix r) 7) 'varying (vector-ref negate-table (ix r))))
(define (rel-swap r) (if (> (ix r) 7) 'varying (vector-ref swap-table (ix r))))

(define intersect-table
  (tbl '((varying undefined lt le gt ge eq ne)
         (undefined undefined undefined undefined undefined undefined undefined undefined)
         (lt undefined lt lt undefined undefined undefined lt)
         (le undefined lt le undefined eq eq lt)
         (gt undefined undefined undefined gt gt undefined gt)
         (ge undefined undefined eq gt ge eq gt)
         (eq undefined undefined eq undefined eq eq undefined)
         (ne undefined lt lt gt gt undefined ne))))
(define union-table
  (tbl '((varying varying varying varying varying varying varying varying)
         (varying undefined lt le gt ge eq ne)
         (varying lt lt le ne varying le ne)
         (varying le le le varying varying le varying)
         (varying gt ne varying gt ge ge ne)
         (varying ge varying varying ge ge ge varying)
         (varying eq le le ge ge eq varying)
         (varying ne ne varying ne varying varying ne))))
(define transitive-table
  (tbl '((varying varying varying varying varying varying varying varying)
         (varying varying varying varying varying varying varying varying)
         (varying varying lt lt varying varying lt varying)
         (varying varying lt le varying varying le varying)
         (varying varying varying varying gt gt gt varying)
         (varying varying varying varying gt ge ge varying)
         (varying varying lt le gt ge eq varying)
         (varying varying varying varying varying varying varying varying))))
(define (rel-intersect a b) (tref intersect-table a b))
(define (rel-union a b) (tref union-table a b))
(define (rel-transitive a b) (tref transitive-table a b))

(define PARAM-RELATION-BLOCK-LIMIT 200)
(define PARAM-TRANSITIVE-WORK-BOUND 256)

;; equiv_chain: the summary head (NAMES the union, SETS newest first)
(struct ehead (names [sets #:mutable]))
(struct eset (names bb))                       ; NAMES: mutable hasheqv
;; relation_chain_head / relation_chain
(struct rhead (names [head #:mutable] [num #:mutable]))
(struct rchain ([kind #:mutable] [op1 #:mutable] [op2 #:mutable]))

(struct oracle (idom def-bb live?
                zero-uses?    ; v -> has_zero_uses
                prec-of       ; v -> TYPE_PRECISION
                partial       ; v -> pslice (m_partial)
                equiv         ; bb -> ehead
                equiv-set     ; v -> #t (m_equiv_set)
                self          ; v -> singleton set (m_self_equiv)
                rels          ; bb -> rhead
                rel-set))     ; v -> #t (m_relation_set)

(define (make-relation-oracle idom def-bb live? #:zero-uses? [zero-uses? (lambda (v) #f)] #:prec-of [prec-of (lambda (v) 0)])
  (oracle idom def-bb live? zero-uses? prec-of (make-hasheqv)
          (make-hasheqv) (make-hasheqv) (make-hasheqv) (make-hasheqv) (make-hasheqv)))

;; pe_slice: the partial equivalence set MEMBERS (shared by its members),
;; the member's CODE and the set's BASE
(struct pslice ([code #:mutable] [base #:mutable] [members #:mutable]))
(define (pslice-of o v) (hash-ref (oracle-partial o) v #f))
(define (slice! o v)
  (or (pslice-of o v) (let ([x (pslice 'varying #f #f)]) (hash-set! (oracle-partial o) v x) x)))

;; equiv_oracle::add_partial_equiv (R, OP1, OP2)
(define (add-partial-equiv! o r v1 v2)
  (define pe1 (slice! o v1)) (define pe2 (slice! o v2))
  (cond
    [(pslice-members pe1)
     (unless (or (pslice-members pe2) ((oracle-zero-uses? o) v2))
       (set-pslice-code! pe2 (pe-min r (pslice-code pe1)))
       (set-pslice-base! pe2 v2)
       (set-pslice-members! pe2 (pslice-members pe1))
       (for ([x (in-list (sorted (pslice-members pe1)))])
         (define px (slice! o x))
         (set-pslice-base! px v2)
         (set-pslice-code! px (pe-min (pslice-code px) (pslice-code pe2))))
       (hash-set! (pslice-members pe1) v2 #t))]
    [(pslice-members pe2)
     (unless ((oracle-zero-uses? o) v1)
       (set-pslice-base! pe1 (pslice-base pe2))
       (set-pslice-code! pe1 (pe-min r (pslice-code pe2)))
       (set-pslice-members! pe1 (pslice-members pe2))
       (hash-set! (pslice-members pe1) v1 #t))]
    [(or ((oracle-zero-uses? o) v1) ((oracle-zero-uses? o) v2)) (void)]
    [else
     (define c2 (bits->pe ((oracle-prec-of o) v2)))
     (unless (eq? c2 'varying)
       (set-pslice-code! pe2 c2)
       (set-pslice-base! pe2 v2)
       (set-pslice-members! pe2 (set-of v2))
       (set-pslice-base! pe1 v2)
       (set-pslice-code! pe1 r)
       (set-pslice-members! pe1 (pslice-members pe2))
       (hash-set! (pslice-members pe1) v1 #t))]))

;; equiv_oracle::partial_equiv
(define (partial-equiv o v1 v2)
  (define p1 (pslice-of o v1)) (define p2 (pslice-of o v2))
  (if (and p1 p2 (pslice-members p1) (eq? (pslice-members p2) (pslice-members p1)))
      (pe-min (pslice-code p1) (pslice-code p2))
      'varying))

;; the partial equivalences of V other than V: (member . kind), ascending
(define (rel-partial-equivs o v)
  (define p (pslice-of o v))
  (cond
    [(not (and p (pslice-members p))) '()]
    [else
     (for*/list ([i (in-list (sorted (pslice-members p)))]
                 #:unless (= i v)
                 [k (in-value (partial-equiv o v i))]
                 #:when (rel-equiv? k))
       (cons i k))]))

(define (set-of . vs) (let ([h (make-hasheqv)]) (for ([v (in-list vs)]) (hash-set! h v #t)) h))
(define (in? s v) (hash-ref s v #f))
(define (ior-into! dst src) (for ([k (in-hash-keys src)]) (hash-set! dst k #t)))
(define (intersect? a b)
  (define-values (small big) (if (< (hash-count a) (hash-count b)) (values a b) (values b a)))
  (for/or ([k (in-hash-keys small)]) (in? big k)))
(define (set-equal? a b) (and (= (hash-count a) (hash-count b)) (for/and ([k (in-hash-keys a)]) (in? b k))))
(define (sorted s) (sort (hash-keys s) <))

;; ---- equiv_oracle ---------------------------------------------------

(define (find-equiv-block o v bb)
  (define h (hash-ref (oracle-equiv o) bb #f))
  (and h (in? (ehead-names h) v)
       (for/first ([s (in-list (ehead-sets h))] #:when (in? (eset-names s) v)) s)))

(define (find-equiv-dom o v bb)
  (and (in? (oracle-equiv-set o) v)
       (let loop ([b bb])
         (and b (or (find-equiv-block o v b) (loop ((oracle-idom o) b)))))))

(define (rel-equiv-set o v bb)
  (define e (find-equiv-dom o v bb))
  (cond
    [e (eset-names e)]
    [else
     (or (hash-ref (oracle-self o) v #f)
         (let ([s (set-of v)]) (hash-set! (oracle-self o) v s) s))]))

;; valid_equivs: the members of EQUIVS whose equivalence set at BB is EQUIVS
(define (valid-equivs! o b equivs bb)
  (for ([i (in-list (sorted equivs))])
    (when (and ((oracle-live? o) i) (eq? (rel-equiv-set o i bb) equivs))
      (hash-set! b i #t))))

(define (add-equiv-to-block! o bb s)
  (define h (or (hash-ref (oracle-equiv o) bb #f)
                (let ([h (ehead (hash-copy s) '())]) (hash-set! (oracle-equiv o) bb h) h)))
  (set-ehead-sets! h (cons (eset s bb) (ehead-sets h)))
  (ior-into! (ehead-names h) s))

(define (register-initial-def! o v)
  (define bb ((oracle-def-bb o) v))
  (when bb
    (hash-set! (oracle-equiv-set o) v #t)
    (add-equiv-to-block! o bb (set-of v))))

;; register_equiv (BB, V, EQUIV)
(define (register-equiv1 o bb v e)
  (hash-set! (oracle-equiv-set o) v #t)
  (cond
    [(eqv? (eset-bb e) bb)
     (hash-set! (eset-names e) v #t)
     (hash-set! (ehead-names (hash-ref (oracle-equiv o) bb)) v #t)
     #f]
    [else
     (define b (make-hasheqv))
     (valid-equivs! o b (eset-names e) bb)
     (hash-set! b v #t)
     b]))

;; register_equiv (BB, EQUIV_1, EQUIV_2)
(define (register-equiv2 o bb e1 e2)
  (cond
    [(eqv? (eset-bb e1) bb)
     (valid-equivs! o (eset-names e1) (eset-names e2) bb)
     (if (eqv? (eset-bb e2) bb)
         (hash-clear! (eset-names e2))
         (ior-into! (ehead-names (hash-ref (oracle-equiv o) bb)) (eset-names e1)))
     #f]
    [(eqv? (eset-bb e2) bb)
     (valid-equivs! o (eset-names e2) (eset-names e1) bb)
     (ior-into! (ehead-names (hash-ref (oracle-equiv o) bb)) (eset-names e2))
     #f]
    [else
     (define b (make-hasheqv))
     (valid-equivs! o b (eset-names e1) bb)
     (valid-equivs! o b (eset-names e2) bb)
     b]))

(define (equiv-record! o bb v1 v2)
  (unless (in? (oracle-equiv-set o) v1) (register-initial-def! o v1))
  (unless (in? (oracle-equiv-set o) v2) (register-initial-def! o v2))
  (define e1 (find-equiv-dom o v1 bb))
  (define e2 (find-equiv-dom o v2 bb))
  (unless (and e1 (eq? e1 e2))
    (define s
      (cond
        [(and (not e1) (not e2))
         (hash-set! (oracle-equiv-set o) v1 #t)
         (hash-set! (oracle-equiv-set o) v2 #t)
         (set-of v1 v2)]
        [(not e1) (register-equiv1 o bb v1 e2)]
        [(not e2) (register-equiv1 o bb v2 e1)]
        [else (register-equiv2 o bb e1 e2)]))
    (when s (add-equiv-to-block! o bb s))))

(define (rel-full-equivs o bb v)
  (define s (rel-equiv-set o v bb))
  (for/list ([i (in-list (sorted s))] #:unless (= i v)) i))

;; ---- dom_oracle -----------------------------------------------------

;; find_relation_block (BB, V1, V2) -> (values kind chain-or-#f)
(define (find-relation-block o bb v1 v2)
  (define h (hash-ref (oracle-rels o) bb #f))
  (cond
    [(not (and h (in? (rhead-names h) v1) (in? (rhead-names h) v2))) (values 'varying #f)]
    [else
     (let loop ([cs (rhead-head h)])
       (cond
         [(null? cs) (values 'varying #f)]
         [else
          (define c (car cs))
          (cond
            [(and (= v1 (rchain-op1 c)) (= v2 (rchain-op2 c))) (values (rchain-kind c) c)]
            [(and (= v1 (rchain-op2 c)) (= v2 (rchain-op1 c))) (values (rel-swap (rchain-kind c)) c)]
            [else (loop (cdr cs))])]))]))

(define (find-relation-dom o bb v1 v2)
  (cond
    [(not (and (in? (oracle-rel-set o) v1) (in? (oracle-rel-set o) v2))) 'varying]
    [else
     (let loop ([b bb])
       (cond
         [(not b) 'varying]
         [else
          (define-values (k _c) (find-relation-block o b v1 v2))
          (if (eq? k 'varying) (loop ((oracle-idom o) b)) k)]))]))

;; relation_chain_head::find_relation (B1, B2)
(define (find-relation-sets o bb b1 b2)
  (define h (hash-ref (oracle-rels o) bb #f))
  (cond
    [(not h) 'varying]
    [(not (and (intersect? (rhead-names h) b1) (intersect? (rhead-names h) b2))) 'varying]
    [else
     (or (for/first ([c (in-list (rhead-head h))]
                     #:when (or (and (in? b1 (rchain-op1 c)) (in? b2 (rchain-op2 c)))
                                (and (in? b1 (rchain-op2 c)) (in? b2 (rchain-op1 c)))))
           (if (and (in? b1 (rchain-op1 c)) (in? b2 (rchain-op2 c))) (rchain-kind c) (rel-swap (rchain-kind c))))
         'varying)]))

(define (query-sets o bb b1 b2)
  (cond
    [(set-equal? b1 b2) 'eq]
    [(not (and (intersect? (oracle-rel-set o) b1) (intersect? (oracle-rel-set o) b2))) 'varying]
    [else
     (let loop ([b bb])
       (cond
         [(not b) 'varying]
         [else
          (define k (find-relation-sets o b b1 b2))
          (if (eq? k 'varying) (loop ((oracle-idom o) b)) k)]))]))

;; value_relation::intersect: CHAIN with (K, V1, V2) -> changed?
(define (chain-intersect! c k v1 v2)
  (define old (rchain-kind c))
  (cond
    [(and (= v1 (rchain-op1 c)) (= v2 (rchain-op2 c))) (set-rchain-kind! c (rel-intersect old k))]
    [(and (= v2 (rchain-op1 c)) (= v1 (rchain-op2 c))) (set-rchain-kind! c (rel-intersect old (rel-swap k)))]
    [else (void)])
  (not (eq? old (rchain-kind c))))

;; set_one_relation -> the chain or #f
(define (set-one-relation! o bb k v1 v2)
  (define h (or (hash-ref (oracle-rels o) bb #f)
                (let ([h (rhead (make-hasheqv) '() 0)]) (hash-set! (oracle-rels o) bb h) h)))
  (define-values (curr c) (find-relation-block o bb v1 v2))
  (cond
    [(not (eq? curr 'varying)) (and (chain-intersect! c k v1 v2) c)]
    [(>= (rhead-num h) PARAM-RELATION-BLOCK-LIMIT) #f]
    [else
     (set-rhead-num! h (add1 (rhead-num h)))
     (define cd (find-relation-dom o bb v1 v2))
     (define k2 (if (eq? cd 'varying) k (rel-intersect cd k)))
     (hash-set! (rhead-names h) v1 #t) (hash-set! (rhead-names h) v2 #t)
     (hash-set! (oracle-rel-set o) v1 #t) (hash-set! (oracle-rel-set o) v2 #t)
     (define nc (rchain k2 v1 v2))
     (set-rhead-head! h (cons nc (rhead-head h)))
     nc]))

;; value_relation::apply_transitive: (K N1 N2) with REL -> (values ok? k n1 n2)
(define (apply-transitive k name1 name2 rel)
  (define rk (rchain-kind rel)) (define r1 (rchain-op1 rel)) (define r2 (rchain-op2 rel))
  (define (try k* a b) (if (eq? k* 'varying) (values #f k name1 name2) (values #t k* a b)))
  (cond
    [(= r1 name2) (if (= r2 name1) (values #f k name1 name2) (try (rel-transitive k rk) name1 r2))]
    [(= r1 name1) (if (= r2 name2) (values #f k name1 name2) (try (rel-transitive (rel-swap k) rk) name2 r2))]
    [(= r2 name2) (if (= r1 name1) (values #f k name1 name2) (try (rel-transitive k (rel-swap rk)) name1 r1))]
    [(= r2 name1) (if (= r1 name2) (values #f k name1 name2) (try (rel-transitive (rel-swap k) (rel-swap rk)) name2 r1))]
    [else (values #f k name1 name2)]))

(define (register-transitives! o root c)
  (when (memq (rchain-kind c) '(le lt gt ge))
    (define kind (rchain-kind c)) (define op1 (rchain-op1 c)) (define op2 (rchain-op2 c))
    (define equiv1 (rel-equiv-set o op1 root))
    (define equiv2 (rel-equiv-set o op2 root))
    (let/ec return
      (let loop ([bb root] [budget PARAM-TRANSITIVE-WORK-BOUND])
        (when bb
          (define h (hash-ref (oracle-rels o) bb #f))
          (define budget*
            (cond
              [(not (and h (or (intersect? (rhead-names h) equiv1) (intersect? (rhead-names h) equiv2)))) budget]
              [else
               (for/fold ([b budget]) ([p (in-list (rhead-head h))])
                 (define p1 (rchain-op1 p)) (define p2 (rchain-op2 p))
                 (define r1 (cond [(in? equiv1 p1) p1] [(in? equiv1 p2) p2] [else #f]))
                 (define r2 (cond [(in? equiv2 p1) p1] [(in? equiv2 p2) p2] [else #f]))
                 (unless (eqv? r1 r2)
                   (define-values (ok k n1 n2) (apply-transitive kind (or r1 op1) (or r2 op2) p))
                   (when ok
                     (unless (set-one-relation! o root k n1 n2) (return (void)))))
                 (define b* (sub1 b))
                 (when (= b* 0) (return (void)))
                 b*)]))
          ;; advancing to the next immediate dominator eats from the budget
          (define next (sub1 budget*))
          (when (> next 0) (loop ((oracle-idom o) bb) next)))))))

(define (rel-record! o bb k v1 v2)
  (unless (or (= v1 v2) (eq? k 'varying))
    (cond
      [(rel-partial? k) (add-partial-equiv! o k v1 v2)]
      [(eq? k 'eq) (equiv-record! o bb v1 v2)]
      [else
       (define check (or (in? (oracle-rel-set o) v1) (in? (oracle-rel-set o) v2)))
       (define c (set-one-relation! o bb k v1 v2))
       (when (and c check (< (rhead-num (hash-ref (oracle-rels o) bb)) PARAM-RELATION-BLOCK-LIMIT))
         (register-transitives! o bb c))])))

(define (rel-query o bb v1 v2)
  (cond
    [(= v1 v2) 'eq]
    [(or (and (not (in? (oracle-rel-set o) v1)) (not (in? (oracle-equiv-set o) v1)))
         (and (not (in? (oracle-rel-set o) v2)) (not (in? (oracle-equiv-set o) v2))))
     (partial-equiv o v1 v2)]
    [else
     (define e1 (rel-equiv-set o v1 bb))
     (define e2 (rel-equiv-set o v2 bb))
     (define pk (partial-equiv o v1 v2))
     (cond
       [(and (in? e1 v2) (in? e2 v1)) 'eq]
       [(not (eq? pk 'varying)) pk]
       [else
        (define k (find-relation-dom o bb v1 v2))
        (if (eq? k 'varying) (query-sets o bb e1 e2) k)])]))

;; ============================================================
;; path_oracle (GCC 15 gimple-range-path.cc's relation oracle)
;; ============================================================
;; Relations and equivalences registered along a path, on top of a root
;; dom_oracle (#f after a reset across a back edge).  Equivalence sets
;; newest first; a killed definition (a name defined on the path) gets
;; its own set and loses its path relations, and its queries do not fall
;; back to the root.

(provide make-path-oracle path-reset! path-killing-def! path-record! path-query)

(struct poracle ([root #:mutable] [equivs #:mutable] equiv-names rel-names [rels #:mutable] killed live?))

(define (make-path-oracle root live?)
  (poracle root '() (make-hasheqv) (make-hasheqv) '() (make-hasheqv) live?))

;; reset_path (ROOT)
(define (path-reset! p root)
  (set-poracle-root! p root)
  (set-poracle-equivs! p '())
  (hash-clear! (poracle-equiv-names p))
  (set-poracle-rels! p '())
  (hash-clear! (poracle-rel-names p))
  (hash-clear! (poracle-killed p)))

;; equiv_set: the path's set, else the root's, else a fresh {V}
(define (path-equiv-set p v bb)
  (cond
    [(and (in? (poracle-equiv-names p) v)
          (for/first ([s (in-list (poracle-equivs p))] #:when (in? s v)) s))
     => values]
    [(poracle-root p) (rel-equiv-set (poracle-root p) v bb)]
    [else (set-of v)]))

(define (path-valid-equivs! p b equivs bb)
  (for ([i (in-list (sorted equivs))])
    (when (and ((poracle-live? p) i) (eq? (path-equiv-set p i bb) equivs))
      (hash-set! b i #t))))

(define (path-register-equiv! p bb v1 v2)
  (define e1 (path-equiv-set p v1 bb))
  (define e2 (path-equiv-set p v2 bb))
  (unless (set-equal? e1 e2)
    (define b (make-hasheqv))
    (path-valid-equivs! p b e1 bb)
    (path-valid-equivs! p b e2 bb)
    (set-poracle-equivs! p (cons b (poracle-equivs p)))
    (ior-into! (poracle-equiv-names p) b)))

(define (path-killing-def! p v)
  (hash-set! (poracle-killed p) v #t)
  (hash-set! (poracle-equiv-names p) v #t)
  (set-poracle-equivs! p (cons (set-of v) (poracle-equivs p)))
  (when (in? (poracle-rel-names p) v)
    (hash-remove! (poracle-rel-names p) v)
    (set-poracle-rels! p (filter (lambda (c) (not (or (= (rchain-op1 c) v) (= (rchain-op2 c) v)))) (poracle-rels p)))))

(define (path-record! p bb k v1 v2)
  (unless (or (= v1 v2) (eq? k 'varying))
    (define curr (path-query p bb v1 v2))
    (define k2 (if (eq? curr 'varying) k (rel-intersect curr k)))
    (cond
      [(eq? k2 'eq) (path-register-equiv! p bb v1 v2)]
      [else
       (hash-set! (poracle-rel-names p) v1 #t)
       (hash-set! (poracle-rel-names p) v2 #t)
       (set-poracle-rels! p (cons (rchain k2 v1 v2) (poracle-rels p)))])))

(define (path-query-sets p bb b1 b2)
  (cond
    [(set-equal? b1 b2) 'eq]
    [else
     (define names (poracle-rel-names p))
     (define k
       (cond
         [(not (and (intersect? names b1) (intersect? names b2))) 'varying]
         [else
          (or (for/first ([c (in-list (poracle-rels p))]
                          #:when (or (and (in? b1 (rchain-op1 c)) (in? b2 (rchain-op2 c)))
                                     (and (in? b1 (rchain-op2 c)) (in? b2 (rchain-op1 c)))))
                (if (and (in? b1 (rchain-op1 c)) (in? b2 (rchain-op2 c))) (rchain-kind c) (rel-swap (rchain-kind c))))
              'varying)]))
     (cond
       [(or (intersect? (poracle-killed p) b1) (intersect? (poracle-killed p) b2)) k]
       [(and (eq? k 'varying) (poracle-root p)) (query-sets (poracle-root p) bb b1 b2)]
       [else k])]))

(define (path-query p bb v1 v2)
  (cond
    [(= v1 v2) 'eq]
    [else
     (define e1 (path-equiv-set p v1 bb))
     (define e2 (path-equiv-set p v2 bb))
     (if (and (in? e1 v2) (in? e2 v1)) 'eq (path-query-sets p bb e1 e2))]))
