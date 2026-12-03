#lang racket/base

;; ============================================================
;; dump-canon: GIMPLE dumps compared modulo numbering
;; ============================================================
;;
;; (canon-function-text text) -> string
;;   TEXT is one function's chunk of a dump (split-functions: the pass
;;   messages printed before the signature, the signature, "{", the local
;;   declarations, a blank line, the body, "}"; ";;" lines already gone).
;;   The canonical form is invariant under the renumbering of
;;     - SSA versions (x_N, _N, .MEM_N, name.K_N: N; "ssa_name N [to M]"
;;       / "ssa name N [to M]" in the messages),
;;     - temporaries' ids (name.K_N: K) and D.N decls / labels,
;;     - basic-block indices (<bb N>, and in the messages "basic block N",
;;       "blocks N and M", "bb N", "block: N"),
;;   each renamed by its first occurrence: the body first (statement
;;   order), then the messages, then the declarations.  The renaming is a
;;   bijection per kind, so the def-use structure is kept: a different
;;   operand still differs.  The declarations are sorted after renaming
;;   (compared as a set); release_ssa's "Released N names, P%, removed H
;;   holes" counts follow the numbering and are masked.
;;
;; (canon-diff ours gcc) -> list of hunks
;;   a line diff of two canonical texts: (hunk region kind ours-lines
;;   gcc-lines), region 'messages / 'decls / 'body, kind 'changed /
;;   'order (the region holds the same lines in another order).
;; ============================================================

(require racket/list racket/string)

(provide canon-function-text canon-diff format-hunks)

(define name-rx
  #px"D\\.[0-9]+|([A-Za-z_][A-Za-z0-9_]*)\\.([0-9]+)_([0-9]+)|([A-Za-z_][A-Za-z0-9_]*)_([0-9]+)\\b|(?<![A-Za-z0-9_.])_[0-9]+\\b")
;; bare SSA versions in pass messages (modref: "ssa_name 18 to 4",
;; "ssa name 9 to 2")
(define ver-rx #px"(ssa[_ ]name) ([0-9]+)(?: to ([0-9]+))?")
(define bb-rx
  #px"<bb ([0-9]+)>|basic block ([0-9]+)|[Bb]locks ([0-9]+) and ([0-9]+)|\\bbb ([0-9]+)\\b|block: ([0-9]+)")
(define legend "N_i -> { O_1 ... O_j } means that N_i replaces O_1, ..., O_j")

;; the regions of a chunk: (values messages signature decls body)
(define (regions lines)
  (define sig-i (for/first ([l (in-list lines)] [i (in-naturals)] #:when (string=? l "{")) (sub1 i)))
  (cond
    [(not (and sig-i (>= sig-i 0))) (values '() #f '() lines)]
    [else
     (define msgs (take lines sig-i))
     (define after (drop lines (+ sig-i 2)))
     (define-values (decls rest) (splitf-at after (lambda (l) (not (string=? l "")))))
     ;; no blank line: no declaration block
     (if (null? rest)
         (values msgs (list-ref lines sig-i) '() after)
         (values msgs (list-ref lines sig-i) decls (cdr rest)))]))

(define (canon-function-text text)
  (define lines (string-split (string-replace text legend "<update_ssa legend>") "\n" #:trim? #f))
  (define-values (msgs sig decls body) (regions lines))
  ;; per kind: old number -> new number, in order of first occurrence
  (define ssa (make-hash)) (define tmp (make-hash)) (define dn (make-hash)) (define bb (make-hash))
  (define (num m k) (hash-ref! m k (lambda () (add1 (hash-count m)))))
  (define (scan! l)
    (for ([m (in-list (regexp-match* name-rx l #:match-select values))])
      (define-values (all name k n vname vn) (apply values m))
      (cond
        [(string-prefix? all "D.") (num dn all)]
        [name (num tmp k) (num ssa n)]
        [vname (num ssa vn)]
        [else (num ssa (substring all 1))]))
    (for ([m (in-list (regexp-match* ver-rx l #:match-select cddr))])
      (for ([x (in-list m)] #:when x) (num ssa x)))
    (for ([m (in-list (regexp-match* bb-rx l #:match-select cdr))])
      (for ([x (in-list m)] #:when x) (num bb x))))
  (for-each scan! body) (for-each scan! msgs) (for-each scan! decls)
  (define (rename l)
    (define l1
      (regexp-replace* name-rx l
                       (lambda (all name k n vname vn)
                         (cond
                           [(string-prefix? all "D.") (format "D.~a" (num dn all))]
                           [name (format "~a.~a_~a" name (num tmp k) (num ssa n))]
                           [vname (format "~a_~a" vname (num ssa vn))]
                           [else (format "_~a" (num ssa (substring all 1)))]))))
    (define l2 (regexp-replace* ver-rx l1 (lambda (all w n to)
                                            (if to
                                                (format "~a ~a to ~a" w (num ssa n) (num ssa to))
                                                (format "~a ~a" w (num ssa n))))))
    (regexp-replace* bb-rx l2
                     (lambda (all . gs)
                       ;; each number of the match, renamed in place
                       (regexp-replace* #px"[0-9]+" all (lambda (d) (number->string (num bb d)))))))
  (define (mask-release l)
    (regexp-replace #px"^Released [0-9]+ names, [0-9.]+%, removed [0-9]+ holes$" l "Released <n> names, <p>%, removed <h> holes"))
  (define (restore l) (string-replace l "<update_ssa legend>" legend))
  (string-join
   (map restore
        (append (map (lambda (l) (mask-release (rename l))) msgs)
                (if sig (list sig "{") '())
                (sort (map rename decls) string<?)
                (if sig (list "") '())
                (map rename body)))
   "\n"))

;; ---- diff ------------------------------------------------------------------

;; the lines of a canonical text by region
(define (text-regions s)
  (define-values (msgs sig decls body) (regions (string-split s "\n" #:trim? #f)))
  (list (cons 'messages msgs) (cons 'decls decls) (cons 'body body)))

;; longest common subsequence alignment (common prefix / suffix stripped)
;; -> list of hunks (list ours-lines gcc-lines)
(define (line-hunks a b)
  (define va (list->vector a)) (define vb (list->vector b))
  (define n (vector-length va)) (define m (vector-length vb))
  (define pre (let loop ([i 0]) (if (and (< i n) (< i m) (string=? (vector-ref va i) (vector-ref vb i))) (loop (add1 i)) i)))
  (define suf (let loop ([j 0]) (if (and (< (+ pre j) n) (< (+ pre j) m)
                                          (string=? (vector-ref va (- n 1 j)) (vector-ref vb (- m 1 j))))
                                     (loop (add1 j)) j)))
  (define xa (for/vector ([i (in-range pre (- n suf))]) (vector-ref va i)))
  (define xb (for/vector ([i (in-range pre (- m suf))]) (vector-ref vb i)))
  (define p (vector-length xa)) (define q (vector-length xb))
  (cond
    [(and (= p 0) (= q 0)) '()]
    [(> (* p q) 4000000) (list (list (vector->list xa) (vector->list xb)))]   ; too large: one hunk
    [else
     ;; L[i][j]: LCS length of xa[i..] and xb[j..]
     (define L (for/vector ([i (in-range (add1 p))]) (make-vector (add1 q) 0)))
     (for* ([i (in-range (sub1 p) -1 -1)] [j (in-range (sub1 q) -1 -1)])
       (vector-set! (vector-ref L i) j
                    (if (string=? (vector-ref xa i) (vector-ref xb j))
                        (add1 (vector-ref (vector-ref L (add1 i)) (add1 j)))
                        (max (vector-ref (vector-ref L (add1 i)) j) (vector-ref (vector-ref L i) (add1 j))))))
     (let loop ([i 0] [j 0] [ca '()] [cb '()] [acc '()])
       (define (flush) (if (and (null? ca) (null? cb)) acc (cons (list (reverse ca) (reverse cb)) acc)))
       (cond
         [(and (= i p) (= j q)) (reverse (flush))]
         [(and (< i p) (< j q) (string=? (vector-ref xa i) (vector-ref xb j))) (loop (add1 i) (add1 j) '() '() (flush))]
         [(and (< i p) (or (= j q) (>= (vector-ref (vector-ref L (add1 i)) j) (vector-ref (vector-ref L i) (add1 j)))))
          (loop (add1 i) j (cons (vector-ref xa i) ca) cb acc)]
         [else (loop i (add1 j) ca (cons (vector-ref xb j) cb) acc)]))]))

(define (canon-diff ours gcc)
  (define ro (text-regions ours)) (define rg (text-regions gcc))
  (append*
   (for/list ([r (in-list '(messages decls body))])
     (define a (cdr (assq r ro))) (define b (cdr (assq r rg)))
     (cond
       [(equal? a b) '()]
       ;; the same lines in another order
       [(equal? (sort a string<?) (sort b string<?)) (list (list r 'order a b))]
       [else (for/list ([h (in-list (line-hunks a b))]) (list r 'changed (car h) (cadr h)))]))))

;; a readable report of hunks, at most MAX lines per side
(define (format-hunks hunks #:max [mx 12])
  (define (side tag ls)
    (define shown (if (> (length ls) mx) (append (take ls mx) (list (format "... (~a more)" (- (length ls) mx)))) ls))
    (for/list ([l (in-list shown)]) (format "  ~a ~a" tag l)))
  (string-join
   (for/list ([h (in-list hunks)])
     (define-values (region kind a b) (apply values h))
     (string-join (append (list (format "[~a ~a]" region (if (eq? kind 'order) "order only" "changed")))
                          (if (eq? kind 'order) '() (append (side "-ours" a) (side "+gcc " b))))
                  "\n"))
   "\n"))

(module+ test
  (require rackunit)
  ;; versions, D.N, temporaries and blocks renumbered alike are equal
  (define a "Removing basic block 6\nvoid f (int x)\n{\n  int _7;\n  int r.3_9;\n\n  <bb 2> :\n  _7 = x_2(D) + 1;\n  r.3_9 = _7;\n  goto <bb 5>;\n  <bb 5> :\n  return;\n}")
  (define b "Removing basic block 4\nvoid f (int x)\n{\n  int r.1_4;\n  int _3;\n\n  <bb 2> :\n  _3 = x_1(D) + 1;\n  r.1_4 = _3;\n  goto <bb 3>;\n  <bb 3> :\n  return;\n}")
  (check-equal? (canon-function-text a) (canon-function-text b))
  ;; a different operand (the def-use structure) still differs
  (define c "void f (int x)\n{\n  int _3;\n\n  <bb 2> :\n  _3 = x_1(D) + 1;\n  _4 = _3 + _3;\n}")
  (define d "void f (int x)\n{\n  int _3;\n\n  <bb 2> :\n  _3 = x_1(D) + 1;\n  _4 = _3 + x_1(D);\n}")
  (check-not-equal? (canon-function-text c) (canon-function-text d))
  ;; order-only and changed hunks
  (define e "void f ()\n{\n\n  <bb 2> :\n  a ();\n  b ();\n}")
  (define g "void f ()\n{\n\n  <bb 2> :\n  b ();\n  a ();\n}")
  (check-equal? (map car (canon-diff (canon-function-text e) (canon-function-text g))) '(body))
  (check-equal? (cadr (car (canon-diff (canon-function-text e) (canon-function-text g)))) 'order)
  (check-equal? (canon-function-text "Released 3 names, 21.43%, removed 3 holes\nvoid f ()\n{\n\n  return;\n}")
                (canon-function-text "Released 5 names, 25.00%, removed 4 holes\nvoid f ()\n{\n\n  return;\n}")))
