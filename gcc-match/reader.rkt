#lang racket/base
;; gcc-match/reader.rkt: read match.pd (genmatch's input) into Racket data.
;;
;;   (read-match-pd path #:mode 'gimple|'generic) -> (listof top)
;;   top = (top line datum): a top-level form and the line it starts on
;;
;; genmatch reads match.pd through libcpp; the subset match.pd uses is
;; handled here:
;;   - comments /* */ and //, line continuations (backslash-newline);
;;   - #if GIMPLE / #if GENERIC / #else / #endif (genmatch runs once per
;;     mode, the other mode's name is 0);
;;   - #define NAME body and #define NAME(params) body (and #undef), expanded at the
;;     token level with ## pasting;
;;   - #include "file" relative to the including file; a file that is not
;;     present (cfn-operators.pd is generated in GCC's build directory)
;;     becomes the form (missing-include "file").
;; The expression syntax: ( ) lists; { ... } a C++ block kept as text
;; (a cxx struct); everything else an atom read as a symbol (genmatch's
;; own syntax inside atoms, e.g. bit_and:c, @0, convert?, is decoded by
;; later stages).
(require racket/string racket/list racket/file racket/path)
(provide read-match-pd (struct-out top) (struct-out cxx) (struct-out cexpr))

(struct top (line datum) #:prefab)
(struct cxx (text line) #:prefab)
(struct cexpr (text line) #:prefab)            ; the parenthesized C expression of (if ...)

;; ---- tokens ----------------------------------------------------------
;; (tok kind text line): kind 'lp 'rp 'comma 'atom 'cxx 'directive
(struct tok (kind text line [src #:auto #:mutable] [start #:auto #:mutable] [end #:auto #:mutable]) #:transparent)
(define (tok* k s l src start end) (let ([t (tok k s l)]) (set-tok-src! t src) (set-tok-start! t start) (set-tok-end! t end) t))

(define (tokenize text)
  (define n (string-length text))
  (define toks '())
  (define line 1)
  (define (emit! k s l [start #f] [end #f]) (set! toks (cons (tok* k s l text start end) toks)))
  (define (at i) (if (< i n) (string-ref text i) #\nul))
  (define (skip-comment i)                      ; i at "/*" -> index after "*/"
    (let loop ([j (+ i 2)])
      (cond
        [(>= j n) j]
        [(and (char=? (at j) #\*) (char=? (at (add1 j)) #\/)) (+ j 2)]
        [else (when (char=? (at j) #\newline) (set! line (add1 line))) (loop (add1 j))])))
  (define (line-start? i)                       ; only blanks since the last newline
    (let loop ([j (sub1 i)])
      (cond [(< j 0) #t] [(char=? (at j) #\newline) #t] [(memv (at j) '(#\space #\tab)) (loop (sub1 j))] [else #f])))
  (let loop ([i 0])
    (when (< i n)
      (define c (at i))
      (cond
        [(char=? c #\newline) (set! line (add1 line)) (loop (add1 i))]
        [(char-whitespace? c) (loop (add1 i))]
        [(and (char=? c #\/) (char=? (at (add1 i)) #\*)) (loop (skip-comment i))]
        [(and (char=? c #\/) (char=? (at (add1 i)) #\/))
         (let l2 ([j i]) (if (or (>= j n) (char=? (at j) #\newline)) (loop j) (l2 (add1 j))))]
        [(and (char=? c #\#) (line-start? i))
         ;; a directive: to the end of the line, joining continuations
         (define start-line line)
         (define out (open-output-string))
         (let l2 ([j (add1 i)])
           (cond
             [(>= j n) (emit! 'directive (get-output-string out) start-line) (loop j)]
             [(and (char=? (at j) #\\) (char=? (at (add1 j)) #\newline)) (set! line (add1 line)) (write-char #\space out) (l2 (+ j 2))]
             [(char=? (at j) #\newline) (emit! 'directive (get-output-string out) start-line) (loop j)]
             [(and (char=? (at j) #\/) (char=? (at (add1 j)) #\*)) (l2 (skip-comment j))]
             [else (write-char (at j) out) (l2 (add1 j))]))]
        [(char=? c #\() (emit! 'lp "(" line i (add1 i)) (loop (add1 i))]
        [(char=? c #\)) (emit! 'rp ")" line i (add1 i)) (loop (add1 i))]
        [(char=? c #\,) (emit! 'comma "," line i (add1 i)) (loop (add1 i))]
        [(char=? c #\{)
         ;; a C++ block: balanced braces, skipping strings, characters and comments
         (define start-line line)
         (let l2 ([j (add1 i)] [depth 1])
           (define d (at j))
           (cond
             [(>= j n) (error 'read-match-pd "unterminated { at line ~a" start-line)]
             [(char=? d #\newline) (set! line (add1 line)) (l2 (add1 j) depth)]
             [(and (char=? d #\/) (char=? (at (add1 j)) #\*)) (l2 (skip-comment j) depth)]
             [(memv d '(#\" #\'))
              (let l3 ([k (add1 j)])
                (cond [(>= k n) (l2 k depth)]
                      [(char=? (at k) #\\) (l3 (+ k 2))]
                      [(char=? (at k) d) (l2 (add1 k) depth)]
                      [else (l3 (add1 k))]))]
             [(char=? d #\{) (l2 (add1 j) (add1 depth))]
             [(char=? d #\})
              (if (= depth 1)
                  (begin (emit! 'cxx (substring text (add1 i) j) start-line i (add1 j)) (loop (add1 j)))
                  (l2 (add1 j) (sub1 depth)))]
             [else (l2 (add1 j) depth)]))]
        [else
         (let l2 ([j i])
           (define d (at j))
           (if (or (>= j n) (char-whitespace? d) (memv d '(#\( #\) #\{ #\} #\,))
                   (and (char=? d #\/) (memv (at (add1 j)) '(#\* #\/))))
               (begin (emit! 'atom (substring text i j) line i j) (loop j))
               (l2 (add1 j))))])))
  (reverse toks))

;; ---- preprocessing ----------------------------------------------------
(struct macro (params body) #:transparent)     ; params #f: object-like; body: tokens

(define (preprocess path mode)
  (define macros (make-hash))
  (define (pp-file p)
    (define dir (path-only (path->complete-path p)))
    (let loop ([ts (tokenize (file->string p))] [stack '()] [acc '()])
      (define active? (andmap values stack))
      (cond
        [(null? ts) (reverse acc)]
        [(eq? (tok-kind (car ts)) 'directive)
         (define t (car ts))
         (define words (string-split (string-trim (tok-text t))))
         (define kw (if (null? words) "" (car words)))
         (cond
           [(equal? kw "if")
            (define cnd (string-join (cdr words)))
            (define v (cond [(equal? cnd "GIMPLE") (eq? mode 'gimple)]
                            [(equal? cnd "GENERIC") (eq? mode 'generic)]
                            [else (error 'read-match-pd "#if ~a at line ~a is not handled" cnd (tok-line t))]))
            (loop (cdr ts) (cons v stack) acc)]
           [(equal? kw "else") (loop (cdr ts) (cons (not (car stack)) (cdr stack)) acc)]
           [(equal? kw "endif") (loop (cdr ts) (cdr stack) acc)]
           [(not active?) (loop (cdr ts) stack acc)]
           [(equal? kw "define")
            (define rest (string-trim (substring (string-trim (tok-text t)) 6)))
            (define m (regexp-match #px"^([A-Za-z_][A-Za-z0-9_]*)(\\(([^)]*)\\))?(.*)$" rest))
            (define name (cadr m))
            (define params (and (caddr m) (map string-trim (string-split (cadddr m) ","))))
            (define body (tokenize (list-ref m 4)))
            (hash-set! macros name (macro params body))
            (loop (cdr ts) stack acc)]
           [(equal? kw "undef") (hash-remove! macros (cadr words)) (loop (cdr ts) stack acc)]
           [(equal? kw "include")
            (define f (cadr (regexp-match #rx"\"([^\"]+)\"" (tok-text t))))
            (define ip (build-path dir f))
            (define inc (if (file-exists? ip)
                            (pp-file ip)
                            (list (tok 'lp "(" (tok-line t)) (tok 'atom "missing-include" (tok-line t))
                                  (tok 'atom (format "~s" f) (tok-line t)) (tok 'rp ")" (tok-line t)))))
            (loop (cdr ts) stack (append (reverse inc) acc))]
           [else (error 'read-match-pd "directive #~a at line ~a is not handled" kw (tok-line t))])]
        [(not active?) (loop (cdr ts) stack acc)]
        [else
         (define-values (out rest) (expand (car ts) (cdr ts) macros))
         (loop rest stack (append (reverse out) acc))])))
  (pp-file path))

;; expand one token (a macro use and its arguments) -> (values tokens rest)
(define (expand t rest macros)
  (define m (and (eq? (tok-kind t) 'atom) (hash-ref macros (tok-text t) #f)))
  (cond
    [(not m) (values (list t) rest)]
    [(not (macro-params m)) (expand-all (macro-body m) macros rest)]
    [(and (pair? rest) (eq? (tok-kind (car rest)) 'lp))
     ;; collect the arguments: balanced parentheses, split at top-level commas
     (let loop ([ts (cdr rest)] [depth 0] [cur '()] [args '()])
       (define x (car ts))
       (case (tok-kind x)
         [(lp) (loop (cdr ts) (add1 depth) (cons x cur) args)]
         [(rp) (if (= depth 0)
                   (let ([args (reverse (cons (reverse cur) args))])
                     (expand-all (substitute (macro-body m) (macro-params m) args (tok-line t)) macros (cdr ts)))
                   (loop (cdr ts) (sub1 depth) (cons x cur) args))]
         [(comma) (if (= depth 0) (loop (cdr ts) depth '() (cons (reverse cur) args)) (loop (cdr ts) depth (cons x cur) args))]
         [else (loop (cdr ts) depth (cons x cur) args)]))]
    [else (values (list t) rest)]))
(define (expand-all body macros rest)
  (let loop ([ts body] [acc '()])
    (cond
      [(null? ts) (values (reverse acc) rest)]
      [else
       (define-values (out r) (expand (car ts) (cdr ts) macros))
       (loop r (append (reverse out) acc))])))
;; parameter substitution with ## pasting inside atoms
(define (substitute body params args line)
  (define env (for/hash ([p (in-list params)] [a (in-list args)]) (values p a)))
  (append*
   (for/list ([b (in-list body)])
     (cond
       [(and (eq? (tok-kind b) 'atom) (regexp-match? #rx"##" (tok-text b)))
        (define pieces (for/list ([piece (in-list (string-split (tok-text b) "##" #:trim? #f))])
                         (define a (hash-ref env piece #f))
                         (if a (string-append* (map tok-text a)) piece)))
        (list (tok 'atom (string-append* pieces) line))]
       [(and (eq? (tok-kind b) 'atom) (hash-ref env (tok-text b) #f))
        => (lambda (a) (for/list ([x (in-list a)]) (tok (tok-kind x) (tok-text x) line)))]
       [else (list (tok (tok-kind b) (tok-text b) line))]))))

;; ---- forms -------------------------------------------------------------
;; TS starts with ( : the balanced token run as text (the original source
;; when every token comes from one file, else the tokens joined)
(define (c-expression ts)
  (define t0 (car ts))
  (let loop ([r (cdr ts)] [depth 1] [seen (list t0)])
    (define x (car r))
    (define d (case (tok-kind x) [(lp) (add1 depth)] [(rp) (sub1 depth)] [else depth]))
    (cond
      [(= d 0)
       (define all (reverse (cons x seen)))
       (define inner (cdr (drop-right all 1)))
       (define text
         (if (and (pair? inner) (andmap (lambda (k) (and (tok-start k) (eq? (tok-src k) (tok-src t0)))) all))
             (substring (tok-src t0) (tok-start (car inner)) (tok-end (last inner)))
             (string-join (map tok-text inner) " ")))
       (values (cexpr text (tok-line t0)) (cdr r))]
      [else (loop (cdr r) d (cons x seen))])))
(define (parse toks)
  (define (datum ts)
    (define t (car ts))
    (case (tok-kind t)
      [(lp)
       (let loop ([ts (cdr ts)] [acc '()])
         (cond
           [(null? ts) (error 'read-match-pd "unbalanced ( at line ~a" (tok-line t))]
           [(eq? (tok-kind (car ts)) 'rp) (values (reverse acc) (cdr ts))]
           ;; (if (C-EXPR) ...): the condition is C, kept as its source text
           [(and (equal? acc '(if)) (eq? (tok-kind (car ts)) 'lp))
            (define-values (e r) (c-expression ts))
            (loop r (cons e acc))]
           [else (define-values (d r) (datum ts)) (loop r (cons d acc))]))]
      [(rp) (error 'read-match-pd "unexpected ) at line ~a" (tok-line t))]
      [(cxx) (values (cxx (tok-text t) (tok-line t)) (cdr ts))]
      [(comma) (error 'read-match-pd "unexpected , at line ~a" (tok-line t))]
      [else (values (atom (tok-text t)) (cdr ts))]))
  (let loop ([ts toks] [acc '()])
    (cond
      [(null? ts) (reverse acc)]
      [else
       (define line (tok-line (car ts)))
       (define-values (d r) (datum ts))
       (loop r (cons (top line d) acc))])))
(define (atom s)
  (cond
    [(regexp-match? #px"^-?[0-9]+$" s) (string->number s)]
    [(regexp-match? #rx"^\".*\"$" s) (read (open-input-string s))]
    [else (string->symbol s)]))

(define (read-match-pd path #:mode [mode 'gimple])
  (parse (preprocess path mode)))

(module+ test
  (require rackunit racket/runtime-path)
  (define-runtime-path vendor "vendor")
  (define (heads forms) (for/fold ([h (hash)]) ([f (in-list forms)])
                          (define d (top-datum f))
                          (hash-update h (if (pair? d) (car d) d) add1 0)))
  (define (count-in d sym)                      ; occurrences of (SYM ...) anywhere
    (cond [(pair? d) (+ (if (eq? (car d) sym) 1 0) (for/sum ([x (in-list d)]) (count-in x sym)))]
          [else 0]))
  (for ([v '("12.5.0" "15.2.0")])
    (define p (build-path vendor v "match.pd"))
    (define src (file->string p))
    (for ([mode '(gimple generic)])
      (define forms (read-match-pd p #:mode mode))
      (define h (heads forms))
      ;; every top-level form is one of genmatch's
      (check-equal? (for/list ([k (in-hash-keys h)] #:unless (memq k '(simplify match for define_predicates define_operator_list
                                                                          if with define_operator missing-include)))
                      k)
                    '()
                    (format "~a ~a" v mode))
      ;; cfn-operators.pd is vendored next to match.pd
      (check-equal? (hash-ref h 'missing-include 0) 0))
    ;; (simplify ...) occurrences: the text count equals the GIMPLE and
    ;; GENERIC readings together minus the ones outside #if (read twice)
    (define text-count (length (regexp-match* #px"\\(simplify\\b" src)))
    (define g (for/sum ([f (in-list (read-match-pd p #:mode 'gimple))]) (count-in (top-datum f) 'simplify)))
    (define e (for/sum ([f (in-list (read-match-pd p #:mode 'generic))]) (count-in (top-datum f) 'simplify)))
    (check-true (and (<= g text-count) (<= e text-count) (>= (+ g e) text-count)) (format "~a: ~a ~a ~a" v text-count g e))))
