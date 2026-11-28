#lang racket/base
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Parser for the C/C++ fragments embedded in match.pd: the condition of
;; (if (C)) and the {...} blocks of with / result positions.  The subset is
;; what match.pd uses: declarations, if/else, for, while, do, switch, return,
;; break, continue, and C++ expressions with ::-qualified names, a handful of
;; templates (as_a, dyn_cast, vec ...), casts to known types and @captures.
;;
;; Fragments may still contain #if GIMPLE / #if GENERIC / #else / #endif
;; lines (match.pd keeps them inside C++ blocks); they are resolved here with
;; the same mode as the reader.
;;
;; Expressions:
;;   (id "a::b") (cap "0") (num "1u") (str "\"x\"") (chr "'x'") (lit true|false|nullptr)
;;   (call f (arg ...)) (tmpl "as_a" (targ ...)) (bin op a b) (un op a) (post op a)
;;   (assign op a b) (?: c a b) (index a i) (dot a "m") (arrow a "m")
;;   (cast type e) (comma a b) (init (e ...))
;; Statements:
;;   (decl type ((name init) ...))  init: #f | expr | (ctor (arg ...)) | (array n init)
;;   (expr e) (if c t e) (for init c step body) (while c body) (do body c)
;;   (switch e body) (case e) (label "CASE_CFN_EXP") (default) (break) (continue) (return e) (block (s ...)) (empty)
;; Types are normalized strings: "unsigned int", "tree", "vec<constructor_elt, va_gc> *".

(require racket/list racket/string racket/match)
(provide c-tokenize parse-c-expr parse-c-block c-parse-error? c-parse-error-msg
         c-free-names)

(struct c-parse-error (msg) #:transparent)

;; ---- tokens --------------------------------------------------------------
;; kind: 'id 'num 'str 'chr 'cap 'punct; text: string
(struct ctok (kind text) #:transparent)

(define puncts
  ;; longest first
  '("<<=" ">>=" "..." "->" "++" "--" "<<" ">>" "<=" ">=" "==" "!=" "&&" "||"
    "+=" "-=" "*=" "/=" "%=" "&=" "|=" "^=" "::"
    "+" "-" "*" "/" "%" "<" ">" "=" "!" "~" "&" "|" "^" "?" ":" ";" "," "." "(" ")" "[" "]" "{" "}"))

;; resolve #if GIMPLE / GENERIC lines; record #define / #undef in MACROS
;; (name -> (cons params-or-#f body-tokens)) and drop them from the text
(define (preprocess text mode macros)
  (define lines
    ;; join backslash continuations
    (string-split (regexp-replace* #px"\\\\[ \t]*\n" text " ") "\n" #:trim? #f))
  (let loop ([ls lines] [stack '()] [out '()])
    (define live? (andmap values stack))
    (cond
      [(null? ls) (string-join (reverse out) "\n")]
      [else
       (define l (car ls))
       (cond
         [(regexp-match #px"^\\s*#\\s*if\\s+(\\w+)\\s*$" l)
          => (lambda (m)
               (define v (case (cadr m) [("GIMPLE") (eq? mode 'gimple)] [("GENERIC") (eq? mode 'generic)]
                           [else (raise (c-parse-error (format "unknown #if ~a" (cadr m))))]))
               (loop (cdr ls) (cons v stack) (cons "" out)))]
         [(regexp-match? #px"^\\s*#\\s*else\\s*$" l)
          (loop (cdr ls) (cons (not (car stack)) (cdr stack)) (cons "" out))]
         [(regexp-match? #px"^\\s*#\\s*endif\\s*$" l) (loop (cdr ls) (cdr stack) (cons "" out))]
         [(not live?) (loop (cdr ls) stack (cons "" out))]
         [(regexp-match #px"^\\s*#\\s*define\\s+([A-Za-z_][A-Za-z0-9_]*)(\\(([^)]*)\\))?(.*)$" l)
          => (lambda (m)
               (define params (and (caddr m) (map string-trim (string-split (cadddr m) ","))))
               (hash-set! macros (cadr m) (cons params (vector->list (tokenize-raw (list-ref m 4)))))
               (loop (cdr ls) stack (cons "" out)))]
         [(regexp-match #px"^\\s*#\\s*undef\\s+([A-Za-z_][A-Za-z0-9_]*)\\s*$" l)
          => (lambda (m) (hash-remove! macros (cadr m)) (loop (cdr ls) stack (cons "" out)))]
         [(regexp-match? #px"^\\s*#" l) (raise (c-parse-error (format "directive ~a" l)))]
         [else (loop (cdr ls) stack (cons l out))])])))

;; expand MACROS in a token list; ACTIVE: names being expanded (no recursion)
(define (expand toks macros active)
  (let loop ([ts toks] [acc '()])
    (cond
      [(null? ts) (reverse acc)]
      [else
       (define t (car ts))
       (define m (and (eq? (ctok-kind t) 'id) (not (member (ctok-text t) active)) (hash-ref macros (ctok-text t) #f)))
       (cond
         [(not m) (loop (cdr ts) (cons t acc))]
         [(not (car m))                           ; object-like
          (loop (cdr ts) (append (reverse (expand (cdr m) macros (cons (ctok-text t) active))) acc))]
         [(and (pair? (cdr ts)) (equal? (ctok-text (cadr ts)) "("))
          ;; collect the arguments
          (define-values (args rest)
            (let aloop ([ts (cddr ts)] [depth 0] [cur '()] [args '()])
              (when (null? ts) (raise (c-parse-error (format "unterminated call of macro ~a" (ctok-text t)))))
              (define x (car ts)) (define s (ctok-text x))
              (cond
                [(and (= depth 0) (equal? s ")")) (values (reverse (cons (reverse cur) args)) (cdr ts))]
                [(and (= depth 0) (equal? s ",")) (aloop (cdr ts) depth '() (cons (reverse cur) args))]
                [(member s '("(" "[" "{")) (aloop (cdr ts) (add1 depth) (cons x cur) args)]
                [(member s '(")" "]" "}")) (aloop (cdr ts) (sub1 depth) (cons x cur) args)]
                [else (aloop (cdr ts) depth (cons x cur) args)])))
          (define params (car m))
          (define args* (if (and (null? params) (equal? args '(()))) '() args))
          (unless (= (length args*) (length params))
            (raise (c-parse-error (format "macro ~a takes ~a arguments" (ctok-text t) (length params)))))
          (define env (for/hash ([p params] [a args*]) (values p (expand a macros active))))
          (define body (append* (for/list ([b (cdr m)])
                                  (if (and (eq? (ctok-kind b) 'id) (hash-ref env (ctok-text b) #f))
                                      (hash-ref env (ctok-text b))
                                      (list b)))))
          (loop rest (append (reverse (expand body macros (cons (ctok-text t) active))) acc))]
         [else (loop (cdr ts) (cons t acc))])])))

(define (c-tokenize text0 #:mode [mode 'gimple] #:macros [macros (make-hash)])
  (define text (preprocess text0 mode macros))
  (list->vector (expand (vector->list (tokenize-raw text)) macros '())))

(define (tokenize-raw text)
  (define n (string-length text))
  (let loop ([i 0] [acc '()])
    (define (rx px) (regexp-match px text i))
    (cond
      [(>= i n) (list->vector (reverse acc))]
      [(char-whitespace? (string-ref text i)) (loop (add1 i) acc)]
      [(rx #px"^//[^\n]*") => (lambda (m) (loop (+ i (string-length (car m))) acc))]
      [(rx #px"^/\\*.*?\\*/") => (lambda (m) (loop (+ i (string-length (car m))) acc))]
      [(rx #px"^@([0-9]+|[A-Za-z_][A-Za-z0-9_]*)")
       => (lambda (m) (loop (+ i (string-length (car m))) (cons (ctok 'cap (cadr m)) acc)))]
      [(rx #px"^[A-Za-z_][A-Za-z0-9_]*")
       => (lambda (m) (loop (+ i (string-length (car m))) (cons (ctok 'id (car m)) acc)))]
      [(rx #px"^(0[xX][0-9a-fA-F]+|[0-9]+\\.?[0-9]*([eE][-+]?[0-9]+)?|\\.[0-9]+([eE][-+]?[0-9]+)?)[uUlLfF]*")
       => (lambda (m) (loop (+ i (string-length (car m))) (cons (ctok 'num (car m)) acc)))]
      [(rx #px"^\"(\\\\.|[^\"\\\\])*\"")
       => (lambda (m) (loop (+ i (string-length (car m))) (cons (ctok 'str (car m)) acc)))]
      [(rx #px"^'(\\\\.|[^'\\\\])*'")
       => (lambda (m) (loop (+ i (string-length (car m))) (cons (ctok 'chr (car m)) acc)))]
      [(for/first ([p (in-list puncts)]
                   #:when (and (<= (+ i (string-length p)) n)
                               (string=? p (substring text i (+ i (string-length p))))))
         p)
       => (lambda (p) (loop (+ i (string-length p)) (cons (ctok 'punct p) acc)))]
      [else (raise (c-parse-error (format "bad character ~s" (string-ref text i))))])))

;; ---- parser state --------------------------------------------------------
(define builtin-type-kws
  '("unsigned" "signed" "int" "long" "short" "char" "bool" "void" "float" "double" "auto"))
(define cv-kws '("const" "static" "volatile"))
;; typedef / class names that may appear in a cast "(T) e"
(define known-types
  '("tree" "HOST_WIDE_INT" "machine_mode" "scalar_int_mode" "scalar_mode" "signop" "wide_int"
    "widest_int" "offset_int" "poly_int64" "poly_uint64" "poly_widest_int" "combined_fn"
    "built_in_function" "internal_fn" "tree_code" "gimple" "gassign" "gcall" "REAL_VALUE_TYPE"
    "int_range_max" "value_range" "irange" "frange" "vec_perm_builder" "vec_perm_indices"
    "tree_vector_builder" "uint64_t" "int64_t" "uint32_t" "size_t" "fixed_size_mode"
    "opt_machine_mode" "bitint_info" "wi::overflow_type" "unsigned_type" "location_t"
    "constructor_elt" "va_gc"))
(define template-names '("as_a" "dyn_cast" "is_a" "safe_as_a" "vec" "auto_vec" "int_range" "generic_wide_int"))

(define (parse-with text mode macros proc)
  (define toks (c-tokenize text #:mode mode #:macros macros))
  (define pos 0)
  (define (peek [k 0]) (let ([j (+ pos k)]) (and (< j (vector-length toks)) (vector-ref toks j))))
  (define (peek-is? s [k 0]) (let ([t (peek k)]) (and t (memq (ctok-kind t) '(punct id)) (string=? (ctok-text t) s))))
  (define (peek-kind? kd [k 0]) (let ([t (peek k)]) (and t (eq? (ctok-kind t) kd))))
  (define (fail what) (raise (c-parse-error (format "~a at token ~a (~a)" what pos (let ([t (peek)]) (and t (ctok-text t)))))))
  (define (next!) (begin0 (or (peek) (fail "unexpected end")) (set! pos (add1 pos))))
  (define (expect! s) (if (peek-is? s) (next!) (fail (format "expected ~a" s))))
  (define (accept! s) (and (peek-is? s) (next!)))
  ;; a '>' closing a template list may be the first half of '>>'
  (define (expect-close-angle!)
    (cond
      [(peek-is? ">") (next!)]
      [(peek-is? ">>") (vector-set! toks pos (ctok 'punct ">"))]
      [else (fail "expected >")]))

  ;; qualified name: [::] id (:: id)*
  (define (parse-qname)
    (define lead (if (accept! "::") "::" ""))
    (unless (peek-kind? 'id) (fail "expected name"))
    (let loop ([acc (string-append lead (ctok-text (next!)))])
      (if (and (peek-is? "::") (peek-kind? 'id 1))
          (begin (next!) (loop (string-append acc "::" (ctok-text (next!)))))
          acc)))

  ;; ---- types ----
  (define (type-start?)
    (define t (peek))
    (and t (eq? (ctok-kind t) 'id)
         (or (member (ctok-text t) builtin-type-kws) (member (ctok-text t) cv-kws)
             (member (ctok-text t) '("enum" "struct" "class" "typename")))))
  ;; try to parse a type; #f (position restored) if none
  (define (try-type #:strict? strict?)
    (define start pos)
    (with-handlers ([c-parse-error? (lambda (e) (set! pos start) #f)])
      (define parts '())
      (define (add! s) (set! parts (cons s parts)))
      (let cv () (when (and (peek-kind? 'id) (member (ctok-text (peek)) cv-kws)) (add! (ctok-text (next!))) (cv)))
      (cond
        [(and (peek-kind? 'id) (member (ctok-text (peek)) builtin-type-kws))
         (let kw () (when (and (peek-kind? 'id) (member (ctok-text (peek)) builtin-type-kws)) (add! (ctok-text (next!))) (kw)))
         (when (and (member (car parts) '("unsigned" "signed" "long")) (peek-is? "HOST_WIDE_INT"))
           (add! (ctok-text (next!))))]
        [(and (peek-kind? 'id) (member (ctok-text (peek)) '("enum" "struct" "class" "typename")))
         (add! (ctok-text (next!))) (add! (parse-qname))]
        [(or (peek-kind? 'id) (peek-is? "::"))
         (define q (parse-qname))
         (when (and strict? (not (member q known-types)) (not (member q template-names))
                    (not (or (peek-is? "*") (peek-is? "&"))))
           (fail "not a known type"))
         (add! (if (and (member q template-names) (peek-is? "<")) (string-append q (parse-targs-text)) q))]
        [else (fail "expected type")])
      (let cv () (when (and (peek-kind? 'id) (member (ctok-text (peek)) cv-kws)) (add! (ctok-text (next!))) (cv)))
      (let ptr () (when (or (peek-is? "*") (peek-is? "&"))
                    (add! (ctok-text (next!)))
                    (let cv () (when (and (peek-kind? 'id) (member (ctok-text (peek)) cv-kws)) (add! (ctok-text (next!))) (cv)))
                    (ptr)))
      (string-join (reverse parts) " ")))
  ;; template argument list as text: "<a, b *>"
  (define (parse-targs-text)
    (expect! "<")
    (define args
      (let loop ([acc '()])
        (define a (or (try-type #:strict? #f) (unparse (parse-binary 11))))   ; above relational
        (if (accept! ",") (loop (cons a acc)) (reverse (cons a acc)))))
    (expect-close-angle!)
    (string-append "<" (string-join args ", ") ">"))
  (define (parse-targs)
    (expect! "<")
    (define args
      (let loop ([acc '()])
        (define a (or (try-type #:strict? #f) (parse-binary 11)))
        (if (accept! ",") (loop (cons a acc)) (reverse (cons a acc)))))
    (expect-close-angle!)
    args)

  ;; ---- expressions ----
  (define binops
    (hash "||" 4 "&&" 5 "|" 6 "^" 7 "&" 8 "==" 9 "!=" 9 "<" 10 ">" 10 "<=" 10 ">=" 10
          "<<" 11 ">>" 11 "+" 12 "-" 12 "*" 13 "/" 13 "%" 13))
  (define assign-ops '("=" "+=" "-=" "*=" "/=" "%=" "&=" "|=" "^=" "<<=" ">>="))
  ;; prec 1: comma, 2: assignment, 3: conditional, 4..13: binary
  (define (parse-expr [min 1])
    (define lhs (parse-assign))
    (let loop ([lhs lhs])
      (if (and (<= min 1) (peek-is? ","))
          (begin (next!) (loop (list 'comma lhs (parse-assign))))
          lhs)))
  (define (parse-assign)
    (define c (parse-cond))
    (cond
      [(and (peek-kind? 'punct) (member (ctok-text (peek)) assign-ops))
       (define op (ctok-text (next!)))
       (list 'assign op c (parse-assign))]
      [else c]))
  (define (parse-cond)
    (define c (parse-binary 4))
    (cond
      [(accept! "?")
       (define a (parse-expr))
       (expect! ":")
       (list '?: c a (parse-assign))]
      [else c]))
  (define (parse-binary min)
    (let loop ([lhs (parse-unary)])
      (define t (peek))
      (define p (and t (eq? (ctok-kind t) 'punct) (hash-ref binops (ctok-text t) #f)))
      (if (and p (>= p min))
          (let ([op (ctok-text (next!))])
            (loop (list 'bin op lhs (parse-binary (add1 p)))))
          lhs)))
  (define (parse-unary)
    (cond
      [(and (peek-kind? 'punct) (member (ctok-text (peek)) '("!" "~" "-" "+" "*" "&" "++" "--")))
       (define op (ctok-text (next!)))
       (list 'un op (parse-unary))]
      [(and (peek-is? "sizeof")) (next!) (list 'un "sizeof" (parse-unary))]
      [(peek-is? "(")
       ;; cast?
       (define start pos)
       (next!)
       (define ty (try-type #:strict? #t))
       (cond
         [(and ty (peek-is? ")")
               (let ([t (peek 1)])
                 (and t (or (memq (ctok-kind t) '(id num cap str chr))
                            (member (ctok-text t) '("(" "-" "~" "!" "*" "&"))))))
          (next!)
          (list 'cast ty (parse-unary))]
         [else (set! pos start) (parse-postfix)])]
      [else (parse-postfix)]))
  (define (parse-args close)
    (if (accept! close) '()
        (let loop ([acc '()])
          (define a (parse-assign))
          (cond [(accept! ",") (loop (cons a acc))]
                [else (expect! close) (reverse (cons a acc))]))))
  (define (parse-primary)
    (define t (peek))
    (cond
      [(not t) (fail "expected expression")]
      [(eq? (ctok-kind t) 'cap) (next!) (list 'cap (ctok-text t))]
      [(eq? (ctok-kind t) 'num) (next!) (list 'num (ctok-text t))]
      [(eq? (ctok-kind t) 'str)
       (let loop ([s (ctok-text (next!))])          ; adjacent literals
         (if (peek-kind? 'str) (loop (string-append s (ctok-text (next!)))) (list 'str s)))]
      [(eq? (ctok-kind t) 'chr) (next!) (list 'chr (ctok-text t))]
      [(peek-is? "(") (next!) (begin0 (parse-expr) (expect! ")"))]
      [(peek-is? "{") (next!) (list 'init (parse-args "}"))]
      [(member (ctok-text t) '("true" "false" "nullptr")) (next!) (list 'lit (string->symbol (ctok-text t)))]
      [(or (eq? (ctok-kind t) 'id) (peek-is? "::"))
       (define q (parse-qname))
       (if (and (member q template-names) (peek-is? "<"))
           (list 'tmpl q (parse-targs))
           (list 'id q))]
      [else (fail "expected expression")]))
  (define (parse-postfix)
    (let loop ([e (parse-primary)])
      (cond
        [(accept! "(") (loop (list 'call e (parse-args ")")))]
        [(accept! "[") (loop (begin0 (list 'index e (parse-expr)) (expect! "]")))]
        [(accept! ".") (loop (list 'dot e (parse-member)))]
        [(accept! "->") (loop (list 'arrow e (parse-member)))]
        [(or (peek-is? "++") (peek-is? "--")) (loop (list 'post (ctok-text (next!)) e))]
        [else e])))
  (define (parse-member)
    (unless (peek-kind? 'id) (fail "expected member name"))
    (ctok-text (next!)))

  ;; ---- statements ----
  (define (decl-start?)
    (define start pos)
    (begin0
      (and (or (type-start?) (peek-kind? 'id) (peek-is? "::"))
           (try-type #:strict? #f)
           (peek-kind? 'id)
           (not (member (ctok-text (peek)) builtin-type-kws))
           (let ([t (peek 1)])
             (and t (member (ctok-text t) '("=" ";" "," "[" "(" "{")))))
      (set! pos start)))
  (define (parse-decl)
    (define ty (try-type #:strict? #f))
    (define ds
      (let loop ([acc '()])
        (define stars (let s ([k ""]) (if (or (peek-is? "*") (peek-is? "&")) (s (string-append k (ctok-text (next!)))) k)))
        (unless (peek-kind? 'id) (fail "expected declarator"))
        (define name (ctok-text (next!)))
        (define init
          (cond
            [(accept! "[")
             (define n (if (peek-is? "]") #f (parse-expr)))
             (expect! "]")
             (list 'array n (and (accept! "=") (parse-assign)))]
            [(accept! "=") (parse-assign)]
            [(accept! "(") (list 'ctor (parse-args ")"))]
            [(peek-is? "{") (next!) (list 'ctor (parse-args "}"))]
            [else #f]))
        (define d (list (if (string=? stars "") name (string-append stars name)) init))
        (if (accept! ",") (loop (cons d acc)) (reverse (cons d acc)))))
    (list 'decl ty ds))
  ;; LAST-OPTIONAL: the final statement of a block may omit its ';'
  (define (parse-stmt [last-optional? #f])
    (define (semi!) (unless (and last-optional? (not (peek))) (expect! ";")))
    (cond
      [(accept! ";") '(empty)]
      [(accept! "{")
       (define ss (let loop ([acc '()]) (if (accept! "}") (reverse acc) (loop (cons (parse-stmt) acc)))))
       (list 'block ss)]
      [(accept! "if")
       (expect! "(") (define c (parse-cond-or-decl)) (expect! ")")
       (define th (parse-stmt))
       (list 'if c th (and (accept! "else") (parse-stmt)))]
      [(accept! "for")
       (expect! "(")
       (define init (if (peek-is? ";") (begin (next!) #f)
                        (if (decl-start?) (begin0 (parse-decl) (expect! ";")) (begin0 (parse-expr) (expect! ";")))))
       (define c (if (peek-is? ";") #f (parse-expr)))
       (expect! ";")
       (define step (if (peek-is? ")") #f (parse-expr)))
       (expect! ")")
       (list 'for init c step (parse-stmt))]
      [(accept! "while")
       (expect! "(") (define c (parse-expr)) (expect! ")")
       (list 'while c (parse-stmt))]
      [(accept! "do")
       (define body (parse-stmt))
       (expect! "while") (expect! "(") (define c (parse-expr)) (expect! ")") (semi!)
       (list 'do body c)]
      [(accept! "switch")
       (expect! "(") (define c (parse-expr)) (expect! ")")
       (list 'switch c (parse-stmt))]
      [(accept! "case") (define e (parse-cond)) (expect! ":") (list 'case e)]
      [(and (peek-is? "default") (peek-is? ":" 1)) (next!) (next!) '(default)]
      [(and (peek-kind? 'id) (peek-is? ":" 1)) (define l (ctok-text (next!))) (next!) (list 'label l)]
      [(accept! "break") (semi!) '(break)]
      [(accept! "continue") (semi!) '(continue)]
      [(accept! "return") (define e (if (peek-is? ";") #f (parse-expr))) (semi!) (list 'return e)]
      [(decl-start?) (begin0 (parse-decl) (semi!))]
      [else (begin0 (list 'expr (parse-expr)) (semi!))]))
  (define (parse-cond-or-decl) (if (decl-start?) (parse-decl) (parse-expr)))

  (proc (lambda () (peek)) parse-expr parse-stmt))

(define (parse-c-expr text #:mode [mode 'gimple] #:macros [macros (make-hash)])
  (parse-with text mode macros
              (lambda (peek parse-expr parse-stmt)
                (begin0 (parse-expr)
                  (when (peek) (raise (c-parse-error (format "trailing tokens: ~a" (ctok-text (peek))))))))))

;; a {...} fragment (without the braces): list of statements
(define (parse-c-block text #:mode [mode 'gimple] #:macros [macros (make-hash)])
  (parse-with text mode macros
              (lambda (peek parse-expr parse-stmt)
                (let loop ([acc '()])
                  (if (peek) (loop (cons (parse-stmt #t) acc)) (reverse acc))))))

;; ---- printing (template arguments) ----------------------------------------
(define (unparse e)
  (match e
    [(list (or 'id 'num 'str 'chr) s) s]
    [(list 'cap s) (string-append "@" s)]
    [(list 'lit s) (symbol->string s)]
    [(list 'bin op a b) (format "~a ~a ~a" (unparse a) op (unparse b))]
    [(list 'un op a) (format "~a~a" op (unparse a))]
    [(list 'call f as) (format "~a (~a)" (unparse f) (string-join (map unparse as) ", "))]
    [_ (format "~s" e)]))

;; ---- free names ----------------------------------------------------------
;; (c-free-names asts bound) -> (values names members)
;; names: identifiers used as values or callees, not declared in the fragments
;; and not in BOUND; members: names after . or ->.
(define (c-free-names asts bound)
  (define declared (make-hash))
  (define names (make-hash))
  (define members (make-hash))
  (define (strip n) (regexp-replace #px"^[*&]+" n ""))
  (define (decls! s)
    (match s
      [(list 'decl _ ds) (for ([d ds]) (hash-set! declared (strip (car d)) #t))]
      [(list 'block ss) (for-each decls! ss)]
      [(list 'if c t e) (decls! c) (decls! t) (when e (decls! e))]
      [(list 'for i _ _ b) (when i (decls! i)) (decls! b)]
      [(list 'while _ b) (decls! b)]
      [(list 'do b _) (decls! b)]
      [(list 'switch _ b) (decls! b)]
      [_ (void)]))
  (for ([a asts]) (when (and (pair? a) (eq? (car a) 'stmts)) (for-each decls! (cdr a))))
  (define (ex e)
    (match e
      [#f (void)]
      [(list 'id n) (unless (or (hash-ref declared n #f) (member n bound)) (hash-set! names n #t))]
      [(list (or 'cap 'num 'str 'chr 'lit) _) (void)]
      [(list 'call f as) (ex f) (for-each ex as)]
      [(list 'tmpl n targs) (hash-set! names n #t) (for ([t targs]) (unless (string? t) (ex t)))]
      [(list 'bin _ a b) (ex a) (ex b)]
      [(list (or 'un 'post) _ a) (ex a)]
      [(list 'assign _ a b) (ex a) (ex b)]
      [(list '?: c a b) (ex c) (ex a) (ex b)]
      [(list 'index a i) (ex a) (ex i)]
      [(list (or 'dot 'arrow) a m) (ex a) (hash-set! members m #t)]
      [(list 'cast _ a) (ex a)]
      [(list 'comma a b) (ex a) (ex b)]
      [(list 'init es) (for-each ex es)]
      [(list 'ctor es) (for-each ex es)]
      [(list 'array n i) (ex n) (ex i)]
      [_ (error 'c-free-names "unknown expression ~s" e)]))
  (define (st s)
    (match s
      [(list 'decl _ ds) (for ([d ds]) (ex (cadr d)))]
      [(list 'expr e) (ex e)]
      [(list 'if c t e) (if (and (pair? c) (eq? (car c) 'decl)) (st c) (ex c)) (st t) (when e (st e))]
      [(list 'for i c step b) (when i (if (eq? (car i) 'decl) (st i) (ex i))) (ex c) (ex step) (st b)]
      [(list 'while c b) (ex c) (st b)]
      [(list 'do b c) (st b) (ex c)]
      [(list 'switch c b) (ex c) (st b)]
      [(list 'case e) (ex e)]
      [(list 'return e) (ex e)]
      [(list 'block ss) (for-each st ss)]
      [(list 'label l) (hash-set! names l #t)]
      [(list (or 'default 'break 'continue 'empty)) (void)]
      [_ (error 'c-free-names "unknown statement ~s" s)]))
  (for ([a asts])
    (if (and (pair? a) (eq? (car a) 'stmts)) (for-each st (cdr a)) (ex a)))
  (values (sort (hash-keys names) string<?) (sort (hash-keys members) string<?)))

(module+ test
  (require rackunit)
  (check-equal? (parse-c-expr "INTEGRAL_TYPE_P (type) && TYPE_PRECISION (type) == 1")
                '(bin "&&" (call (id "INTEGRAL_TYPE_P") ((id "type")))
                      (bin "==" (call (id "TYPE_PRECISION") ((id "type"))) (num "1"))))
  (check-equal? (parse-c-expr "wi::to_widest (@1) == element_precision (TREE_TYPE (@0)) - 1")
                '(bin "==" (call (id "wi::to_widest") ((cap "1")))
                      (bin "-" (call (id "element_precision") ((call (id "TREE_TYPE") ((cap "0"))))) (num "1"))))
  (check-equal? (parse-c-expr "(int) valw == valw") '(bin "==" (cast "int" (id "valw")) (id "valw")))
  (check-equal? (parse-c-expr "(TREE_TYPE (@0))") '(call (id "TREE_TYPE") ((cap "0"))))
  (check-equal? (parse-c-expr "as_a <scalar_int_mode> (m)") '(call (tmpl "as_a" ("scalar_int_mode")) ((id "m"))))
  (check-equal? (parse-c-block " tree utype = unsigned_type_for (TREE_TYPE (@0)); ")
                '((decl "tree" (("utype" (call (id "unsigned_type_for") ((call (id "TREE_TYPE") ((cap "0"))))))))))
  (check-equal? (parse-c-block "build_zero_cst (type)") '((expr (call (id "build_zero_cst") ((id "type"))))))
  (check-equal? (parse-c-block "unsigned HOST_WIDE_INT x = 1, *y;")
                '((decl "unsigned HOST_WIDE_INT" (("x" (num "1")) ("*y" #f)))))
  (check-equal? (parse-c-block "#if GIMPLE\n a = 1;\n#else\n a = 2;\n#endif\n")
                '((expr (assign "=" (id "a") (num "1")))))
  (check-equal? (parse-c-block "#if GIMPLE\n a = 1;\n#else\n a = 2;\n#endif\n" #:mode 'generic)
                '((expr (assign "=" (id "a") (num "2")))))
  (check-equal? (parse-c-block "vec<constructor_elt, va_gc> *v = CONSTRUCTOR_ELTS (c);")
                '((decl "vec<constructor_elt, va_gc> *" (("v" (call (id "CONSTRUCTOR_ELTS") ((id "c"))))))))
  (check-equal? (parse-c-block "switch (c) { case EQ_EXPR: v = 1; break; default: gcc_unreachable (); }")
                '((switch (id "c") (block ((case (id "EQ_EXPR")) (expr (assign "=" (id "v") (num "1"))) (break)
                                           (default) (expr (call (id "gcc_unreachable") ())))))))
  (check-equal? (parse-c-expr "get_range_query (cfun)->range_of_expr (vr0, @0) && !vr0.undefined_p ()")
                '(bin "&&" (call (arrow (call (id "get_range_query") ((id "cfun"))) "range_of_expr") ((id "vr0") (cap "0")))
                      (un "!" (call (dot (id "vr0") "undefined_p") ()))))
  (define-values (ns ms)
    (c-free-names (list (cons 'stmts (parse-c-block "tree t = f (type, @0); x.y (t);"))) '("type")))
  (check-equal? ns '("f" "x"))
  (define mt (make-hash))
  (check-equal? (parse-c-block "int n = 2;\n#define half(v) (v / n \\\n  + 0)\n" #:macros mt)
                '((decl "int" (("n" (num "2"))))))
  (check-equal? (parse-c-expr "half (@1) > 0" #:macros mt)
                '(bin ">" (bin "+" (bin "/" (cap "1") (id "n")) (num "0")) (num "0")))
  (check-equal? (parse-c-block "switch (f) { CASE_CFN_EXP: x = 1; break; }")
                '((switch (id "f") (block ((label "CASE_CFN_EXP") (expr (assign "=" (id "x") (num "1"))) (break))))))
  (check-equal? ms '("y")))
