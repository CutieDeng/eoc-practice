#lang racket/base
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Coverage of the C fragments in match.pd: parse every (if (C)) condition
;; and {...} block of the lowered simplifiers and list the GCC API names each
;; source pattern needs.  The greedy table answers: translating the K most
;; blocking names makes how many source patterns free of untranslated C.
;;
;;   racket gcc-match/ccover.rkt [--version 15.2.0] [--mode gimple] [--top 40]

(require racket/list racket/string racket/format racket/runtime-path racket/cmdline
         "genmatch.rkt" "cparse.rkt")
(provide pattern-fragments parse-fragment coverage)

(define-runtime-path vendor-dir "vendor")

;; every c-expr of a simplify, in source order
(define (simplify-c-exprs s)
  (define acc '())
  (let walk ([o (simplify-match s)])
    (cond
      [(c-expr? o) (set! acc (cons o acc))]
      [(capture? o) (when (capture-what o) (walk (capture-what o)))]
      [(expr? o) (for-each walk (expr-ops o))]
      [(if-expr? o) (walk (if-expr-cond o)) (walk (if-expr-true o)) (when (if-expr-false o) (walk (if-expr-false o)))]
      [(with-expr? o) (walk (with-expr-with o)) (walk (with-expr-sub o))]
      [else (void)]))
  (let walk ([o (simplify-result s)])
    (cond
      [(c-expr? o) (set! acc (cons o acc))]
      [(capture? o) (when (capture-what o) (walk (capture-what o)))]
      [(expr? o) (for-each walk (expr-ops o))]
      [(if-expr? o) (walk (if-expr-cond o)) (walk (if-expr-true o)) (when (if-expr-false o) (walk (if-expr-false o)))]
      [(with-expr? o) (walk (with-expr-with o)) (walk (with-expr-sub o))]
      [else (void)]))
  (reverse acc))

;; source pattern id -> (list c-expr ...), plus for-iterator names
(define (pattern-fragments fr)
  (define ss (append (front-simplifiers fr)
                     (append-map predicate-id-matchers (front-predicates fr))))
  (define frags (make-hasheqv))
  (define iters (make-hasheqv))
  (for ([s (in-list ss)])
    (define id (simplify-id s))
    (hash-update! frags id (lambda (old) (remove-duplicates (append old (simplify-c-exprs s)))) '())
    (hash-update! iters id (lambda (old) (remove-duplicates (append old (map user-id-id (append* (simplify-for-vec s))))))
                  '()))
  (values frags iters))

;; -> ast, or a c-parse-error
;; MACROS: #define table shared by the fragments in source order
(define (parse-fragment c mode [macros (make-hash)])
  (with-handlers ([c-parse-error? values])
    (if (eq? (c-expr-kind c) 'paren)
        (parse-c-expr (c-expr-code c) #:mode mode #:macros macros)
        (cons 'stmts (parse-c-block (c-expr-code c) #:mode mode #:macros macros)))))

;; -> hash with 'patterns 'fragments 'failures (list (cons code msg)) 'needs (id -> names)
(define (coverage version mode)
  (define fr (genmatch-front (build-path vendor-dir version "match.pd") #:mode mode))
  (define-values (frags iters) (pattern-fragments fr))
  (define failures '())
  (define parsed (make-hash))                    ; code+kind -> ast
  (define needs (make-hasheqv))
  (define macros (make-hash))
  (for ([id (in-list (sort (hash-keys frags) <))])
    (define cs (hash-ref frags id))
    (define asts
      (for/list ([c (in-list cs)])
        (hash-ref! parsed c (lambda ()
                              (define a (parse-fragment c mode macros))
                              (when (c-parse-error? a) (set! failures (cons (cons (c-expr-code c) (c-parse-error-msg a)) failures)))
                              a))))
    (cond
      [(ormap c-parse-error? asts) (hash-set! needs id #f)]
      [else
       (define-values (ns ms) (c-free-names asts (cons "type" (hash-ref iters id))))
       (hash-set! needs id (append ns (map (lambda (m) (string-append "." m)) ms)))]))
  (hash 'patterns (hash-count frags) 'fragments (hash-count parsed)
        'failures (reverse failures) 'needs needs))

;; code: tree codes and combined_fn / internal_fn / built-in constants;
;; option: flag_* and the optimize / canonicalize predicates; member: .m / ->m;
;; function: every other function, macro, global or type name
(define (name-category n)
  (cond
    [(regexp-match? #px"^\\." n) 'member]
    [(regexp-match? #px"(_EXPR$|^CFN_|^IFN_|^BUILT_IN_|^CASE_CFN_)" n) 'code]
    [(regexp-match? #px"^(flag_|optimize_|canonicalize_math)" n) 'option]
    [else 'function]))

;; greedy: repeatedly translate the name that blocks the most still-blocked patterns
(define (greedy needs top)
  (define open (for/hasheqv ([(id ns) (in-hash needs)] #:when (and ns (pair? ns))) (values id ns)))
  (define free0 (for/sum ([(id ns) (in-hash needs)]) (if (and ns (null? ns)) 1 0)))
  (let loop ([k 0] [open open] [done '()] [free free0] [rows '()])
    (cond
      [(or (= k top) (zero? (hash-count open))) (reverse rows)]
      [else
       ;; the name whose translation completes the most patterns; ties: most uses
       (define uses (make-hash))
       (define last1 (make-hash))
       (for ([(id ns) (in-hash open)])
         (for ([n ns]) (hash-update! uses n add1 0))
         (when (= 1 (length ns)) (hash-update! last1 (car ns) add1 0)))
       (define best
         (car (sort (hash-keys uses)
                    (lambda (a b)
                      (define la (hash-ref last1 a 0)) (define lb (hash-ref last1 b 0))
                      (if (= la lb)
                          (let ([ua (hash-ref uses a)] [ub (hash-ref uses b)])
                            (if (= ua ub) (string<? a b) (> ua ub)))
                          (> la lb))))))
       (define open2 (for/hasheqv ([(id ns) (in-hash open)]) (values id (remove best ns))))
       (define freed (for/sum ([(id ns) (in-hash open2)]) (if (null? ns) 1 0)))
       (define open3 (for/hasheqv ([(id ns) (in-hash open2)] #:when (pair? ns)) (values id ns)))
       (loop (add1 k) open3 (cons best done) (+ free freed)
             (cons (list (add1 k) best (hash-ref uses best) (+ free freed)) rows))])))

(define (report version mode top)
  (define c (coverage version mode))
  (define needs (hash-ref c 'needs))
  (define n (hash-ref c 'patterns))
  (define with-c (for/sum ([(id ns) (in-hash needs)]) (if (and ns (pair? ns)) 1 0)))
  (define no-c (for/sum ([(id ns) (in-hash needs)]) (if (and ns (null? ns)) 1 0)))
  (define names (remove-duplicates (append* (filter values (hash-values needs)))))
  (printf "~a ~a: ~a source patterns, ~a distinct fragments, ~a parse failures\n"
          version mode n (hash-ref c 'fragments) (length (hash-ref c 'failures)))
  (printf "  patterns with no C names: ~a; needing C names: ~a; distinct names: ~a\n" no-c with-c (length names))
  (define cats (for/fold ([h (hash)]) ([n (in-list names)]) (hash-update h (name-category n) add1 0)))
  (printf "  names by category:~a\n"
          (apply string-append (for/list ([c (in-list '(code option member function))]) (format " ~a ~a" c (hash-ref cats c 0)))))
  (for ([f (in-list (take (hash-ref c 'failures) (min 10 (length (hash-ref c 'failures)))))])
    (printf "  FAIL ~a\n    ~a\n" (cdr f) (string-replace (car f) "\n" "\n    ")))
  (printf "  greedy: k name uses free-patterns\n")
  (for ([r (in-list (greedy needs top))])
    (printf "  ~a ~a ~a ~a\n" (~a (car r) #:min-width 4) (~a (cadr r) #:min-width 32) (~a (caddr r) #:min-width 5) (cadddr r))))

(module+ main
  (define version "15.2.0")
  (define mode 'gimple)
  (define top 40)
  (command-line
   #:once-each
   ["--version" v "GCC version" (set! version v)]
   ["--mode" m "gimple or generic" (set! mode (string->symbol m))]
   ["--top" k "greedy rows" (set! top (string->number k))])
  (report version mode top))

(module+ test
  (require rackunit)
  ;; every fragment of the vendored match.pd files parses
  (for* ([v '("12.5.0" "15.2.0")] [m '(gimple generic)])
    (check-equal? (map cdr (hash-ref (coverage v m) 'failures)) '() (format "~a ~a" v m))))
