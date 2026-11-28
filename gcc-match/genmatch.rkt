#lang racket/base
;; gcc-match/genmatch.rkt: genmatch's front end (gcc/genmatch.cc at the
;; 12.5.0 / 15.2.0 tags) over reader.rkt's data: the operator table from
;; tree.def, the parser (parse_pattern / parse_simplify / parse_expr /
;; parse_for / parse_if / parse_operator_list / match predicates), and the
;; AST lowering (lower_opt, lower_commutative, lower_for, lower_cond),
;; and the decision tree (decision_tree::insert / insert_operand /
;; find_node with its DT_TRUE ordering barrier), with genmatch -vv's
;; printing (print_matches, decision_tree::print) so the result can be
;; compared with genmatch built from the same tag.
;;
;;   (genmatch-front path #:mode 'gimple|'generic) -> front
;;   (front-listing front) -> the "for expression:" lines, predicates first
;;   (front-vv front) -> the -vv lines (per predicate, then the main
;;      simplifiers: the lowered patterns and the tree); normalize-vv
;;      renumbers the addresses
(require racket/list racket/string racket/file racket/path "reader.rkt")
(provide genmatch-front front-listing front-vv normalize-vv build-decision-tree (struct-out front) (struct-out dt)
         (struct-out simplify) (struct-out capture) (struct-out expr) (struct-out predicate)
         (struct-out c-expr) (struct-out if-expr) (struct-out with-expr)
         (struct-out operator-id) (struct-out fn-id) (struct-out user-id) (struct-out predicate-id))

;; ---- ids -----------------------------------------------------------------
(struct operator-id (id code tcc nargs) #:transparent)      ; id: "PLUS_EXPR"
(struct fn-id (id) #:transparent)                            ; "CFN_BUILT_IN_SQRT", nargs -1
(struct user-id (id [substitutes #:mutable] [nargs #:mutable] oper-list?) #:transparent)
(struct predicate-id (id [nargs #:mutable] [matchers #:mutable]) #:transparent)
(define null-id 'null)
(define (id-nargs x)
  (cond [(operator-id? x) (operator-id-nargs x)] [(user-id? x) (user-id-nargs x)]
        [(predicate-id? x) (predicate-id-nargs x)] [else -1]))
(define (id-name x)
  (cond [(operator-id? x) (operator-id-id x)] [(fn-id? x) (fn-id-id x)] [(user-id? x) (user-id-id x)]
        [(predicate-id? x) (predicate-id-id x)] [(eq? x null-id) "null"] [else (format "~a" x)]))

;; ---- operands ------------------------------------------------------------
(struct capture (where what value-match) #:transparent)
(struct predicate (p) #:transparent)
(struct c-expr (code kind ids) #:transparent)                ; kind: 'brace / 'paren; code: text;
                                                             ; ids: ((user-id-name . oper) ...) from lower_for (c_expr::ids)
(struct expr (operation ops commutative? opt-grp single-use? type force-leaf? match-phi? generic?) #:transparent)
(struct if-expr (cond true false) #:transparent)
(struct with-expr (with sub) #:transparent)
(define (mk-expr op) (expr op '() #f 0 #f #f #f #f #f))
(define (expr-copy e #:op [op (expr-operation e)] #:ops [ops (expr-ops e)] #:commutative? [c (expr-commutative? e)]
                   #:opt-grp [g (expr-opt-grp e)] #:generic? [gen (expr-generic? e)])
  (expr op ops c g (expr-single-use? e) (expr-type e) (expr-force-leaf? e) (expr-match-phi? e) gen))

;; kind: 'simplify / 'match; for-vec: list of lists of user-ids (outermost first);
;; for-subst: ((user-id . oper) ...), genmatch's for_subst_vec (delayed substitutions)
(struct simplify (kind id match result for-vec capture-ids for-subst) #:transparent)

(struct front (predicates simplifiers commutative-op) #:transparent) ; predicates: user predicate-ids in order;
                                                             ; commutative-op: genmatch commutative_op of the version

;; ---- the operator table (tree.def) --------------------------------------
(define (read-tree-def path)
  (define src (file->string path))
  (for/list ([m (in-list (regexp-match* #px"DEFTREECODE\\s*\\(\\s*([A-Z_0-9]+)\\s*,\\s*\"[^\"]*\"\\s*,\\s*(tcc_[a-z_]+)\\s*,\\s*([0-9]+)\\s*\\)" src #:match-select values))])
    (list (cadr m) (caddr m) (string->number (cadddr m)))))
(define allowed-tcc '("tcc_unary" "tcc_binary" "tcc_comparison" "tcc_expression" "tcc_reference" "tcc_constant"))

(define comparison-swap
  (hash "LT_EXPR" "GT_EXPR" "GT_EXPR" "LT_EXPR" "LE_EXPR" "GE_EXPR" "GE_EXPR" "LE_EXPR"
        "EQ_EXPR" "EQ_EXPR" "NE_EXPR" "NE_EXPR" "UNLT_EXPR" "UNGT_EXPR" "UNGT_EXPR" "UNLT_EXPR"
        "UNLE_EXPR" "UNGE_EXPR" "UNGE_EXPR" "UNLE_EXPR" "UNEQ_EXPR" "UNEQ_EXPR" "LTGT_EXPR" "LTGT_EXPR"
        "ORDERED_EXPR" "ORDERED_EXPR" "UNORDERED_EXPR" "UNORDERED_EXPR"))
;; commutative_tree_code / commutative_ternary_tree_code (tree.cc)
(define commutative-codes
  '("PLUS_EXPR" "MULT_EXPR" "MULT_HIGHPART_EXPR" "MIN_EXPR" "MAX_EXPR" "BIT_IOR_EXPR" "BIT_XOR_EXPR" "BIT_AND_EXPR"
    "NE_EXPR" "EQ_EXPR" "UNORDERED_EXPR" "ORDERED_EXPR" "UNEQ_EXPR" "LTGT_EXPR" "TRUTH_AND_EXPR" "TRUTH_XOR_EXPR"
    "TRUTH_OR_EXPR" "WIDEN_MULT_EXPR" "VEC_WIDEN_MULT_HI_EXPR" "VEC_WIDEN_MULT_LO_EXPR" "VEC_WIDEN_MULT_EVEN_EXPR"
    "VEC_WIDEN_MULT_ODD_EXPR"))
(define commutative-ternary-codes '("WIDEN_MULT_PLUS_EXPR" "WIDEN_MULT_MINUS_EXPR" "DOT_PROD_EXPR"))
;; commutative_op's fn cases (CASE_CFN_FMA, CASE_CFN_HYPOT, ...)
(define (fn-commutative-op name)
  (cond
    [(regexp-match? #px"^CFN_(BUILT_IN_)?(FMA|HYPOT)(F|L|F16|F32|F64|F128|F32X|F64X|F128X)?$" name) 0]
    [(member name '("CFN_FMA" "CFN_FMS" "CFN_FNMA" "CFN_FNMS" "CFN_ADD_OVERFLOW" "CFN_MUL_OVERFLOW")) 0]
    [(regexp-match? #px"^CFN_COND_(LEN_)?(ADD|MUL|MIN|MAX|FMIN|FMAX|AND|IOR|XOR|FMA|FMS|FNMA|FNMS)$" name) 1]
    [else -1]))

;; the GCC major version from vendor/<version>/match.pd
(define (version-major path)
  (define m (regexp-match #px"([0-9]+)\\.[0-9]+\\.[0-9]+" (path->string (path->complete-path path))))
  (if m (string->number (cadr m)) 15))

;; ---- the front end ---------------------------------------------------------
(define (genmatch-front path #:mode [mode 'gimple] #:tree-def [tree-def (build-path (path-only (path->complete-path path)) "tree.def")]
                        #:major [major (version-major path)])
  (define gimple? (eq? mode 'gimple))
  (define v12? (< major 13))
  (define operators (make-hash))                  ; name -> id
  (for ([e (in-list (read-tree-def tree-def))])
    (define-values (sym tcc nargs) (apply values e))
    (when (or (member tcc allowed-tcc) (member sym '("CONSTRUCTOR" "SSA_NAME")))
      (hash-set! operators sym (operator-id sym sym tcc (if (equal? sym "ADDR_EXPR") 0 nargs)))))
  (define (fn? name) (regexp-match? #rx"^CFN_" name))
  ;; get_operator
  (define (get-operator id [allow-null #f])
    (cond
      [(and allow-null (equal? id "null")) null-id]
      [(hash-ref operators id #f) => values]
      [else
       (define all-lower (not (regexp-match? #rx"[A-Z]" id)))
       (define all-upper (not (regexp-match? #rx"[a-z]" id)))
       (define id2
         (cond
           [all-lower (string-upcase (string-append id "_EXPR"))]
           [(and all-upper (string-prefix? id "IFN_")) (string-append "CFN_" (substring id 4))]
           [(and all-upper (string-prefix? id "BUILT_IN_")) (string-append "CFN_" id)]
           [else #f]))
       (cond
         [(not id2) #f]
         [(hash-ref operators id2 #f) => values]
         [(fn? id2) (let ([f (fn-id id2)]) (hash-set! operators id2 f) f)]
         [else #f])]))
  (define (comparison? x) (and (operator-id? x) (equal? (operator-id-tcc x) "tcc_comparison")))
  ;; commutative_op (12.5: no compares argument, fewer functions, and a user
  ;; id whose first substitute is not commutative counts as commutative)
  (define (commutative-op x [compares? #f])
    (if v12? (commutative-op-12 x) (commutative-op-15 x compares?)))
  (define (commutative-op-12 x)
    (cond
      [(operator-id? x) (if (or (member (operator-id-code x) commutative-codes) (member (operator-id-code x) commutative-ternary-codes)) 0 -1)]
      [(fn-id? x) (if (regexp-match? #px"^CFN_((BUILT_IN_)?FMA(F|L|F16|F32|F64|F128|F32X|F64X|F128X)?|FMA|FMS|FNMA|FNMS)$" (fn-id-id x)) 0 -1)]
      [(user-id? x)
       (define subs (user-id-substitutes x))
       (define r (commutative-op-12 (car subs)))
       (cond [(< r 0) 0]
             [(for/and ([s (in-list (cdr subs))]) (= r (commutative-op-12 s))) r]
             [else -1])]
      [else -1]))
  (define (commutative-op-15 x [compares? #f])
    (cond
      [(operator-id? x)
       (if (or (member (operator-id-code x) commutative-codes) (member (operator-id-code x) commutative-ternary-codes)
               (and compares? (comparison? x)))
           0 -1)]
      [(fn-id? x) (fn-commutative-op (fn-id-id x))]
      [(user-id? x)
       (define subs (user-id-substitutes x))
       (define r (commutative-op-15 (car subs) compares?))
       (if (and (>= r 0) (for/and ([s (in-list (cdr subs))]) (= r (commutative-op-15 s compares?)))) r -1)]
      [else -1]))

  (define predicates '())                        ; user predicates, newest first
  (define simplifiers '())                       ; newest first
  (define active-ifs '())                        ; innermost first
  (define active-fors '())                       ; innermost first
  (define last-id 0)
  ;; per simplify
  (define capture-ids #f)                        ; hash name -> number
  (define parsing-match? #f)
  (define oper-lists '())                        ; in order of first use
  (define (capture-number! name require-existing)
    (or (hash-ref capture-ids name #f)
        (begin
          (when require-existing (error 'genmatch "unknown capture id ~a" name))
          (let ([n (hash-count capture-ids)]) (hash-set! capture-ids name n) n))))
  (define (internal-capture-id!)
    (define n (hash-count capture-ids))
    (hash-set! capture-ids (format "__~a" n) n)
    n)

  ;; an atom of the expression syntax: operation name with its decorations
  ;; or a capture / predicate operand
  (define (decode-atom s)
    ;; NAME[?|N?][!][^][:FLAGS][@CAP]   or   @[@]CAP
    (define m (regexp-match #px"^([A-Za-z_][A-Za-z0-9_]*)?(\\?)?(!)?(\\^)?(?::([A-Za-z0-9_]+))?(?:@(@)?([A-Za-z0-9_]+))?$" s))
    (unless m (error 'genmatch "cannot decode ~s" s))
    (define-values (_all name q bang hat flags vm cap) (apply values m))
    (values name q bang hat flags vm cap))

  ;; parse_operation: (values id opt-grp)
  (define (parse-operation name q)
    (define-values (base grp)
      (cond
        [(not q) (values name 0)]
        [(regexp-match? #px"[0-9]$" name)
         (define g (+ 1 (- (char->integer (string-ref name (sub1 (string-length name)))) 48)))
         (values (substring name 0 (sub1 (string-length name))) g)]
        [else (values name 1)]))
    (define op (get-operator base))
    (unless op (error 'genmatch "unknown operator ~a" base))
    (when (and (user-id? op) (user-id-oper-list? op))
      (if (null? active-fors)
          (unless (memq op oper-lists) (set! oper-lists (append oper-lists (list op))))
          (error 'genmatch "operator-list ~a cannot be expanded inside 'for'" base)))
    (values op grp))

  ;; parse_expr over (HEAD-ATOM operand ...)
  (define (parse-expr lst)
    (define head (symbol->string (car lst)))
    (define-values (name q bang hat flags vm cap) (decode-atom head))
    (define-values (op grp) (parse-operation name q))
    (define force-leaf (and bang (not parsing-match?) #t))
    (define commutative #f) (define single-use #f) (define force-capture #f) (define type #f)
    (when flags
      (cond
        [(not parsing-match?) (set! type flags)]
        [else
         (for ([c (in-string flags)])
           (case c
             [(#\c)
              (cond
                [v12?
                 (define (ok? o) (or (member (operator-id-code o) commutative-codes) (comparison? o)))
                 (cond
                   [(operator-id? op) (unless (ok? op) (error 'genmatch "operation is not commutative"))]
                   [(user-id? op) (for ([q (in-list (user-id-substitutes op))] #:when (operator-id? q))
                                    (unless (ok? q) (error 'genmatch "operation ~a is not commutative" (operator-id-id q))))])
                 (set! commutative #t)]
                [(>= (commutative-op op #t) 0) (set! commutative #t)]
                [else (error 'genmatch "~a is not known commutative" name)])]
             [(#\C) (set! commutative #t)]
             [(#\s) (set! single-use #t) (set! force-capture #t)]
             [else (error 'genmatch "flag ~a not recognized" c)]))]))
    (define e0 (expr op '() #f grp single-use type force-leaf (and hat #t) #f))
    ;; the capture of the expression comes before its operands
    (define cap-num (cond [cap (capture-number! cap #f)] [force-capture (internal-capture-id!)] [else #f]))
    (define cap-vm (and cap vm #t))
    (define ops (for/list ([o (in-list (cdr lst))]) (parse-op o)))
    (define nargs (id-nargs op))
    (unless (or (= nargs -1) (= nargs (length ops)))
      (error 'genmatch "'~a' expects ~a operands, not ~a" (id-name op) nargs (length ops)))
    (define comm? (and commutative
                       (or (= (length ops) 2) (>= (commutative-op op) 0)
                           (error 'genmatch "only binary operators can be marked commutative"))))
    (when (and (not (= grp 0)) (not (= (length ops) 1))) (error 'genmatch "only unary operations can be conditional"))
    (define e (expr-copy e0 #:ops ops #:commutative? (and comm? #t)))
    (if cap-num (capture cap-num e cap-vm) e))

  ;; parse_op
  (define (parse-op d)
    (cond
      [(pair? d) (parse-expr d)]
      [(cxx? d) (c-expr (cxx-text d) 'brace '())]
      [(symbol? d)
       (define-values (name q bang hat flags vm cap) (decode-atom (symbol->string d)))
       (define base
         (cond
           [(not name) #f]
           [else
            (define opr (get-operator name))
            (unless opr (error 'genmatch "expected predicate name ~a" name))
            (cond
              [(and (operator-id? opr) (= 0 (operator-id-nargs opr))) (mk-expr opr)]
              [(and (user-id? opr) (eqv? 0 (user-id-nargs opr))) (mk-expr opr)]
              [(predicate-id? opr) (predicate opr)]
              [(operator-id? opr) (error 'genmatch "using an operator with operands as predicate: ~a" name)]
              [else (error 'genmatch "using an unsupported operator as predicate: ~a" name)])]))
       (cond
         [cap (capture (capture-number! cap (not parsing-match?)) base (and vm #t))]
         [else base])]
      [(number? d) (error 'genmatch "unexpected number ~a" d)]
      [else (error 'genmatch "unexpected operand ~s" d)]))

  ;; parse_result: D is a datum
  (define (parse-result d result matcher)
    (cond
      [(not (pair? d)) (parse-op d)]
      [(eq? (car d) 'if)
       (define c (c-expr (cexpr-text (cadr d)) 'paren '()))
       (define rest (cddr d))
       (define-values (t f)
         (cond
           [(null? rest)
            (unless matcher (error 'genmatch "manual transform not implemented"))
            (values result #f)]
           [else
            (define t (if (pair? (car rest)) (parse-result (car rest) result matcher) (parse-op (car rest))))
            (define f (and (pair? (cdr rest)) (if (pair? (cadr rest)) (parse-result (cadr rest) result matcher) (parse-op (cadr rest)))))
            (values t f)]))
       (if-expr c t f)]
      [(eq? (car d) 'with)
       (with-expr (c-expr (cxx-text (cadr d)) 'brace '()) (parse-result (caddr d) result matcher))]
      [(eq? (car d) 'switch)
       ;; (switch (if C R) ... [default]) -> nested if-exprs
       (let loop ([clauses (cdr d)])
         (define cl (car clauses))
         (cond
           [(and (pair? cl) (eq? (car cl) 'if))
            (define c (c-expr (cexpr-text (cadr cl)) 'paren '()))
            (define t (let ([r (caddr cl)]) (if (pair? r) (parse-result r result matcher) (parse-op r))))
            (if-expr c t (if (null? (cdr clauses)) #f (loop (cdr clauses))))]
           [else (if (pair? cl) (parse-result cl result matcher) (parse-op cl))]))]
      [else (if matcher result (parse-expr d))]))

  ;; finish_match_operand: @@ value matches
  (define (finish-match-operand op)
    (define cpts (make-hasheqv))                  ; where -> captures in walk order
    (let walk ([o op])
      (cond
        [(capture? o) (hash-update! cpts (capture-where o) (lambda (l) (append l (list o))) '()) (walk (capture-what o))]
        [(expr? o) (for-each walk (expr-ops o))]
        [else (void)]))
    ;; rewrite: captures are immutable, so rebuild with a substitution table
    (define rewrite (make-hasheq))                ; capture -> new capture
    (for ([i (in-range (hash-count capture-ids))])
      (define cs (hash-ref cpts i '()))
      (define vm (filter capture-value-match cs))
      (when (> (length vm) 1) (error 'genmatch "duplicate @@"))
      (when (and (= 1 (length cs)) (pair? vm)) (error 'genmatch "@@ without a matching capture"))
      (when (pair? vm)
        (define newid (internal-capture-id!))
        (for ([c (in-list cs)])
          (hash-set! rewrite c
                     (if (eq? c (car vm))
                         (capture newid (capture (capture-where c) (capture-what c) #f) #t)
                         (capture newid (capture-what c) #t))))))
    (let rw ([o op])
      (cond
        [(capture? o)
         (define r (hash-ref rewrite o #f))
         (define what (and (capture-what o) (rw (capture-what o))))
         (cond
           [(not r) (capture (capture-where o) what (capture-value-match o))]
           [(capture? (capture-what r)) (capture (capture-where r) (capture (capture-where (capture-what r)) what #f) #t)]
           [else (capture (capture-where r) what #t)])]
        [(expr? o) (expr-copy o #:ops (map rw (expr-ops o)))]
        [else o])))

  (define (push-simplify! kind match result target)
    (define fors (reverse active-fors))           ; outermost first
    (define fv (if (pair? oper-lists) (append fors (list oper-lists)) fors))
    (define s (simplify kind last-id match result fv capture-ids '()))
    (set! last-id (add1 last-id))
    (if (eq? target 'main)
        (set! simplifiers (cons s simplifiers))
        (set-predicate-id-matchers! target (append (predicate-id-matchers target) (list s)))))

  ;; parse_simplify: ITEMS are the datums after the keyword
  (define (parse-simplify! kind items matcher result)
    (unless capture-ids (set! capture-ids (make-hash)))
    (set! oper-lists '())
    (set! parsing-match? #t)
    (define match (finish-match-operand (parse-op (car items))))
    (set! parsing-match? #f)
    (when (and (capture? match) (not matcher)) (error 'genmatch "outermost expression cannot be captured"))
    ;; active_ifs spliced onto the result
    (define (wrap-ifs inner)
      (for/fold ([r inner]) ([c (in-list active-ifs)])    ; innermost first
        (if-expr c r #f)))
    (cond
      [(null? (cdr items))
       (unless matcher (error 'genmatch "expected transform expression"))
       (push-simplify! kind match (if (pair? active-ifs) (wrap-ifs result) result) (or matcher 'main))]
      [else
       (define tem (parse-result (cadr items) result matcher))
       (push-simplify! kind match (if (pair? active-ifs) (wrap-ifs tem) tem) (or matcher 'main))]))

  ;; parse_pattern
  (define (parse-pattern! d)
    (unless (pair? d) (error 'genmatch "expected a pattern, got ~s" d))
    (define kw (car d))
    (case kw
      [(simplify) (parse-simplify! 'simplify (cdr d) #f #f) (set! capture-ids #f)]
      [(match)
       (define spec (cadr d))
       (define with-args (pair? spec))
       (define name (symbol->string (if with-args (car spec) spec)))
       (define id1 (get-operator name))
       (define p
         (cond
           [(not id1)
            (define p (predicate-id name -1 '()))
            (hash-set! operators name p)
            (set! predicates (cons p predicates))
            p]
           [(predicate-id? id1) id1]
           [else (error 'genmatch "cannot add a match to a non-predicate ID ~a" name)]))
       (define e
         (and with-args
              (begin
                (set! capture-ids (make-hash))
                (expr-copy (mk-expr p) #:ops (for/list ([a (in-list (cdr spec))])
                                               (define-values (_n _q _b _h _f vm cap) (decode-atom (symbol->string a)))
                                               (capture (capture-number! cap #f) #f #f))))))
       (define n (if e (length (expr-ops e)) 0))
       (unless (or (= -1 (predicate-id-nargs p)) (= n (predicate-id-nargs p))) (error 'genmatch "non-matching number of match operands"))
       (set-predicate-id-nargs! p n)
       (parse-simplify! 'match (cddr d) p e)
       (set! capture-ids #f)]
      [(for)
       (define-values (ids rest)
         (let loop ([xs (cdr d)] [ids '()])
           (cond
             [(and (pair? xs) (symbol? (car xs)) (pair? (cdr xs)) (list? (cadr xs)) (andmap symbol? (cadr xs)))
              (define name (symbol->string (car xs)))
              (when (get-operator name #t) (error 'genmatch "operator already defined ~a" name))
              (define subs
                (append* (for/list ([o (in-list (cadr xs))])
                           (define idb (get-operator (symbol->string o) #t))
                           (unless idb (error 'genmatch "no such operator '~a'" o))
                           (cond
                             [(user-id? idb) (if (user-id-oper-list? idb) (user-id-substitutes idb) (error 'genmatch "iterator cannot be used as operator-list"))]
                             [else (list idb)]))))
              (define arity (for/fold ([a -1]) ([s (in-list subs)])
                              (define n (if (eq? s null-id) -1 (id-nargs s)))
                              (cond [(= a -1) n] [else a])))
              (define u (user-id name subs arity #f))
              (hash-set! operators name u)
              (loop (cddr xs) (cons u ids))]
             [else (values (reverse ids) xs)])))
       (set! active-fors (cons ids active-fors))
       (for ([p (in-list rest)]) (parse-pattern! p))
       (set! active-fors (cdr active-fors))
       (for ([u (in-list ids)]) (hash-remove! operators (user-id-id u)))]
      [(if)
       (set! active-ifs (cons (c-expr (cexpr-text (cadr d)) 'paren '()) active-ifs))
       (for ([p (in-list (cddr d))]) (parse-pattern! p))
       (set! active-ifs (cdr active-ifs))]
      [(define_predicates)
       (for ([n (in-list (cdr d))])
         (define name (symbol->string n))
         (when (hash-ref operators name #f) (error 'genmatch "duplicate id definition ~a" name))
         (hash-set! operators name (predicate-id name -1 '())))]
      [(define_operator_list)
       (define name (symbol->string (cadr d)))
       (when (get-operator name #t) (error 'genmatch "operator ~a already defined" name))
       (define subs
         (append* (for/list ([o (in-list (cddr d))])
                    (define idb (get-operator (symbol->string o) #t))
                    (unless idb (error 'genmatch "no such operator '~a'" o))
                    (if (user-id? idb) (user-id-substitutes idb) (list idb)))))
       (define arity (for/fold ([a -1]) ([s (in-list subs)]) (if (= a -1) (if (eq? s null-id) -1 (id-nargs s)) a)))
       (hash-set! operators name (user-id name subs arity #t))]
      [(missing-include) (error 'genmatch "missing include ~a" (cadr d))]
      [else (error 'genmatch "expected a pattern keyword, got ~a" kw)]))

  (for ([t (in-list (read-match-pd path #:mode mode))]) (parse-pattern! (top-datum t)))

  ;; ---- lowering -----------------------------------------------------------
  (define (lower ss)
    (define a (append* (map lower-opt ss)))
    (define b (append* (map lower-commutative a)))
    (define c (append* (map lower-for b)))
    (if gimple? (append* (map lower-cond c)) c))

  ;; lower_opt
  (define (has-opt? o grp)
    (cond [(capture? o) (and (capture-what o) (has-opt? (capture-what o) grp))]
          [(expr? o) (or (= (expr-opt-grp o) grp) (ormap (lambda (x) (has-opt? x grp)) (expr-ops o)))]
          [else #f]))
  (define (strip-opt o grp strip?)
    (cond
      [(capture? o) (if (capture-what o) (capture (capture-where o) (strip-opt (capture-what o) grp strip?) (capture-value-match o)) o)]
      [(expr? o)
       (cond
         [(= (expr-opt-grp o) grp)
          (if strip?
              (strip-opt (car (expr-ops o)) grp strip?)
              (expr-copy o #:opt-grp 0 #:ops (list (strip-opt (car (expr-ops o)) grp strip?))))]
         [else (expr-copy o #:ops (map (lambda (x) (strip-opt x grp strip?)) (expr-ops o)))])]
      [else o]))
  (define (lower-opt s)
    (define ms
      (for/fold ([v1 (list (simplify-match s))]) ([i (in-range 1 11)])
        (define v2 (append* (for/list ([o (in-list v1)] #:when (has-opt? o i)) (list (strip-opt o i #f) (strip-opt o i #t)))))
        (if (null? v2) v1 v2)))
    (for/list ([m (in-list ms)]) (struct-copy simplify s [match m])))

  ;; lower_commutative
  (define (cartesian lists)
    (if (null? lists) '(()) (for*/list ([x (in-list (car lists))] [r (in-list (cartesian (cdr lists)))]) (cons x r))))
  (define (swap-comparison op)
    (cond
      [(and (operator-id? op) (comparison? op)) (hash-ref operators (hash-ref comparison-swap (operator-id-code op)))]
      [else op]))
  (define (commutate o for-vec-box)
    (cond
      [(capture? o)
       (if (not (capture-what o))
           (list o)
           (for/list ([w (in-list (commutate (capture-what o) for-vec-box))]) (capture (capture-where o) w (capture-value-match o))))]
      [(or (not (expr? o)) (null? (expr-ops o))) (list o)]
      [else
       (define result (cartesian (for/list ([x (in-list (expr-ops o))]) (commutate x for-vec-box))))
       (define plain (for/list ([r (in-list result)]) (expr-copy o #:commutative? #f #:ops r)))
       (cond
         [(not (expr-commutative? o)) plain]
         [else
          (define natural (commutative-op (expr-operation o)))
          (define opno (if (>= natural 0) natural 0))
          (define swapped
            (for/list ([r (in-list result)])
              (define op (expr-operation o))
              (define nop
                (cond
                  [(operator-id? op) (swap-comparison op)]
                  [(and (user-id? op)
                        (for/or ([q (in-list (user-id-substitutes op))])
                          (and (operator-id? q) (comparison? q) (not (eq? (swap-comparison q) q)))))
                   (define u (user-id "<internal>" (map swap-comparison (user-id-substitutes op)) (user-id-nargs op) #f))
                   ;; push next to OP in the for vector
                   (set-box! for-vec-box
                             (let ([done #f])
                               (for/list ([lvl (in-list (unbox for-vec-box))])
                                 (if (and (not done) (memq op lvl)) (begin (set! done #t) (append lvl (list u))) lvl))))
                   u]
                  [else op]))
              (define v (list->vector r))
              (define ops (for/list ([j (in-range (vector-length v))])
                            (vector-ref v (cond [(= j opno) (add1 opno)] [(= j (add1 opno)) opno] [else j]))))
              (expr-copy o #:op nop #:commutative? #f #:ops ops)))
          (append plain swapped)])]))
  (define (lower-commutative s)
    (define b (box (simplify-for-vec s)))
    (define ms (commutate (simplify-match s) b))
    (for/list ([m (in-list ms)]) (struct-copy simplify s [match m] [for-vec (unbox b)])))

  ;; lower_for
  (define (binary-ok? op)
    (member (operator-id-code op)
            '("BIT_AND_EXPR" "BIT_IOR_EXPR" "BIT_XOR_EXPR" "PLUS_EXPR" "MINUS_EXPR" "MULT_EXPR" "MIN_EXPR" "MAX_EXPR")))
  (define (contains-id? o id)
    (cond
      [(capture? o) (and (capture-what o) (contains-id? (capture-what o) id))]
      [(expr? o) (or (eq? (expr-operation o) id) (ormap (lambda (x) (contains-id? x id)) (expr-ops o)))]
      [(with-expr? o) (or (contains-id? (with-expr-with o) id) (contains-id? (with-expr-sub o) id))]
      [(if-expr? o) (or (contains-id? (if-expr-cond o) id) (contains-id? (if-expr-true o) id)
                        (and (if-expr-false o) (contains-id? (if-expr-false o) id)))]
      [(c-expr? o) (regexp-match? (pregexp (string-append "\\b" (regexp-quote (user-id-id id)) "\\b")) (c-expr-code o))]
      [else #f]))
  (define (replace-id o id with)
    (cond
      [(capture? o) (if (capture-what o) (capture (capture-where o) (replace-id (capture-what o) id with) (capture-value-match o)) o)]
      [(expr? o) (expr-copy o #:op (if (eq? (expr-operation o) id) with (expr-operation o))
                            #:ops (map (lambda (x) (replace-id x id with)) (expr-ops o)))]
      [(with-expr? o) (with-expr (replace-id (with-expr-with o) id with) (replace-id (with-expr-sub o) id with))]
      [(if-expr? o) (if-expr (replace-id (if-expr-cond o) id with) (replace-id (if-expr-true o) id with)
                             (and (if-expr-false o) (replace-id (if-expr-false o) id with)))]
      [(c-expr? o) (struct-copy c-expr o [ids (append (c-expr-ids o) (list (cons (user-id-id id) with)))])]
      [else o]))
  (define (lower-for sin)
    (define for-vec (simplify-for-vec sin))
    (let loop ([fi (sub1 (length for-vec))] [work (list sin)])
      (cond
        [(< fi 0) work]
        [else
         (define ids (list-ref for-vec fi))
         (define max-n (apply max (map (lambda (u) (length (user-id-substitutes u))) ids)))
         ;; 12.5 starts from (kind == SIMPLIFY)
         (define can-delay
           (for/fold ([ok (or (not v12?) (eq? (simplify-kind sin) 'simplify))]) ([u (in-list ids)])
            (and ok (let ()
             (define subs (user-id-substitutes u))
             (define k0 (car subs))
             (for/and ([s (in-list subs)])
               (cond
                 [(not (eq? (kind-of s) (kind-of k0))) #f]
                 [(operator-id? s)
                  (define t (operator-id-tcc s)) (define t0 (operator-id-tcc k0))
                  (or (and (equal? t "tcc_comparison") (equal? t0 "tcc_comparison"))
                      (and (equal? t "tcc_binary") (equal? t0 "tcc_binary") (binary-ok? s) (binary-ok? k0))
                      (and (shift-or-rotate? s) (shift-or-rotate? k0)))]
                 [(fn-id? s) #t]
                 [else #f]))))))
         (cond
           [(and (not v12?) (eq? (simplify-kind sin) 'match) can-delay) (loop (sub1 fi) work)]
           [else
            (loop (sub1 fi)
                  (append*
                   (for/list ([s (in-list work)])
                     (for*/list ([j (in-range max-n)]
                                 [ns (in-value
                                      (let/ec skip
                                        (for/fold ([m (simplify-match s)] [r (simplify-result s)] [subst '()]
                                                   #:result (struct-copy simplify s [match m] [result r]
                                                                         [for-subst (append (simplify-for-subst s)
                                                                                            (if (and r can-delay) (reverse subst) '()))]))
                                                  ([u (in-list ids)])
                                          (define oper (list-ref (user-id-substitutes u) (remainder j (length (user-id-substitutes u)))))
                                          (when (and (eq? oper null-id) (or (contains-id? m u) (and r (contains-id? r u)))) (skip #f))
                                          (values (if (or v12? (eq? (simplify-kind sin) 'simplify) (not can-delay)) (replace-id m u oper) m)
                                                  (if (and r (not can-delay)) (replace-id r u oper) r)
                                                  (cons (cons u oper) subst)))))]
                                 #:when ns)
                       ns))))])])))
  (define (kind-of s) (cond [(operator-id? s) 'op] [(fn-id? s) 'fn] [(user-id? s) 'user] [(predicate-id? s) 'pred] [else 'null]))
  (define (shift-or-rotate? s) (regexp-match? #rx"^.(SHIFT|ROTATE)_EXPR$" (operator-id-code s)))

  ;; lower_cond
  (define (cond-variants o)
    (cond
      [(and (capture? o) (capture-what o))
       (for/list ([w (in-list (cond-variants (capture-what o)))]) (capture (capture-where o) w (capture-value-match o)))]
      [(or (not (expr? o)) (null? (expr-ops o))) (list o)]
      [else
       (define result (cartesian (map cond-variants (expr-ops o))))
       (append*
        (for/list ([r (in-list result)])
          (define ne (expr-copy o #:ops r))
          (define op0 (car (expr-ops o)))
          (define cond? (and (operator-id? (expr-operation o)) (equal? (operator-id-code (expr-operation o)) "COND_EXPR")))
          (cond
            [(and cond?
                  (or (and (capture? op0) (capture-what op0) (expr? (capture-what op0)) (= 2 (length (expr-ops (capture-what op0)))))
                      (and (expr? op0) (= 2 (length (expr-ops op0))))))
             (define r0 (car r))
             (define gen0
               (if (capture? r0)
                   (capture (capture-where r0) (expr-copy (capture-what r0) #:generic? #t) (capture-value-match r0))
                   (expr-copy r0 #:generic? #t)))
             (list ne (expr-copy o #:ops (cons gen0 (cdr r))))]
            [else (list ne)])))]))
  (define (lower-cond s)
    (for/list ([m (in-list (cond-variants (simplify-match s)))]) (struct-copy simplify s [match m])))

  (define preds (reverse predicates))
  (for ([p (in-list preds)]) (set-predicate-id-matchers! p (lower (predicate-id-matchers p))))
  (front preds (lower (reverse simplifiers)) commutative-op))

;; ---- print_operand / print_matches ----------------------------------------
(define (print-operand o)
  (cond
    [(capture? o) (string-append (if (capture-what o) (print-operand (capture-what o)) "") (format "@~a" (capture-where o)))]
    [(predicate? o) (predicate-id-id (predicate-p o))]
    [(c-expr? o) "c_expr"]
    [(expr? o)
     (if (null? (expr-ops o))
         (id-name (expr-operation o))
         (string-append "(" (id-name (expr-operation o))
                        (string-append* (for/list ([x (in-list (expr-ops o))]) (string-append " " (print-operand x))))
                        ")"))]
    [else (error 'print-operand "~s" o)]))
(define (front-listing f)
  (append
   (append* (for/list ([p (in-list (front-predicates f))])
              (for/list ([s (in-list (predicate-id-matchers p))]) (string-append "for expression: " (print-operand (simplify-match s))))))
   (for/list ([s (in-list (front-simplifiers f))]) (string-append "for expression: " (print-operand (simplify-match s))))))

;; ---- the decision tree (decision_tree::insert / insert_operand / print) ----
;; type: 'node 'operand 'true 'match 'simplify
(struct dt (type op match-dop pos value-match for-id level parent kids
               s pattern-no indexes uid) #:mutable)
(define dt-counter 0)
(define (new-dt type op match-dop parent pos for-id #:s [s #f] #:pattern-no [pn #f] #:indexes [ix #f])
  (set! dt-counter (add1 dt-counter))
  (dt type op match-dop pos #f for-id 0 parent '() s pn ix dt-counter))

;; cmp_operand
(define (cmp-operand o1 o2)
  (cond
    [(or (not o1) (not o2)) #f]
    [(and (predicate? o1) (predicate? o2)) (eq? (predicate-p o1) (predicate-p o2))]
    [(and (expr? o1) (expr? o2))
     (and (eq? (expr-operation o1) (expr-operation o2))
          (eq? (expr-generic? o1) (expr-generic? o2))
          (eq? (expr-match-phi? o1) (expr-match-phi? o2))
          (or (not (fn-id? (expr-operation o1))) (= (length (expr-ops o1)) (length (expr-ops o2)))))]
    [else #f]))
;; cmp_node
(define (cmp-node n1 n2)
  (cond
    [(or (not n1) (not n2) (not (eq? (dt-type n1) (dt-type n2)))) #f]
    [(eq? n1 n2) #t]
    [(eq? (dt-type n1) 'true) #f]
    [(eq? (dt-type n1) 'operand) (cmp-operand (dt-op n1) (dt-op n2))]
    [(eq? (dt-type n1) 'match) (and (eq? (dt-match-dop n1) (dt-match-dop n2)) (eq? (dt-value-match n1) (dt-value-match n2)))]
    [else #f]))
;; find_node (CURRENT is current_id)
(define (find-node kids p current)
  (cond
    [(and (eq? (dt-type p) 'true) (pair? kids) (eq? (dt-type (last kids)) 'true)) (last kids)]
    [else
     (let loop ([ks (reverse kids)] [true-node #f])
       (cond
         [(null? ks) #f]
         [else
          (define k (car ks))
          (define tn (if (and (eq? (dt-type k) 'true) (or (not true-node) (> (dt-for-id k) (dt-for-id true-node)))) k true-node))
          (cond
            [(cmp-node k p)
             (if (and tn (not (= (dt-for-id tn) current)) (> (dt-for-id tn) (dt-for-id k))) #f k)]
            [else (loop (cdr ks) tn)])]))]))
(define (append-node! parent n current)
  (or (find-node (dt-kids parent) n current)
      (begin (set-dt-kids! parent (append (dt-kids parent) (list n)))
             (set-dt-level! n (add1 (dt-level parent)))
             n)))

;; decision_tree::insert for the simplifiers SS (pattern_no = index) -> root
(define (build-decision-tree ss)
  (define root (new-dt 'node #f #f #f 0 0))
  (for ([s (in-list ss)] [pattern-no (in-naturals)])
    (define current (simplify-id s))
    (define indexes (make-vector (hash-count (simplify-capture-ids s)) #f))
    (define (insert-operand p o pos parent)
      (cond
        [(capture? o)
         (define ci (capture-where o))
         (cond
           [(not (vector-ref indexes ci))
            (define-values (q elm)
              (cond
                [(capture-what o)
                 (define q (insert-operand p (capture-what o) pos parent))
                 ;; the last capture of a capture chain
                 (define c (let loop ([c o]) (if (and (capture-what c) (capture? (capture-what c))) (loop (capture-what c)) c)))
                 (define elm
                   (cond
                     [(not (capture-what c))
                      (or (find-node (dt-kids p) (new-dt 'true #f #f #f 0 current) current)
                          (let ([m (new-dt 'match #f (vector-ref indexes (capture-where c)) #f 0 current)])
                            (set-dt-value-match! m (capture-value-match c))
                            (find-node (dt-kids p) m current)))]
                     [else (find-node (dt-kids p) (new-dt 'operand (capture-what c) #f #f 0 current) current)]))
                 (values q elm)]
                [else
                 (define n (append-node! p (new-dt 'true o #f parent pos current) current))
                 (values n n)]))
            (vector-set! indexes ci elm)
            q]
           [else
            (define m (new-dt 'match o (vector-ref indexes ci) parent pos current))
            (set-dt-value-match! m (capture-value-match o))
            (define p2 (append-node! p m current))
            (set-dt-value-match! p2 (capture-value-match o))
            (if (capture-what o) (insert-operand p2 (capture-what o) 0 p2) p2)])]
        [else
         (define p2 (append-node! p (new-dt 'operand o #f parent pos current) current))
         (if (expr? o)
             (for/fold ([q p2]) ([x (in-list (expr-ops o))] [i (in-naturals)]) (insert-operand q x i p2))
             p2)]))
    (define p (insert-operand root (simplify-match s) 0 #f))
    (append-node! p (new-dt 'simplify #f #f #f 0 current #:s s #:pattern-no pattern-no #:indexes indexes) current))
  root)

;; print_operand with FLATTENED
(define (print-operand-flat o)
  (cond
    [(capture? o) (format "@~a" (capture-where o))]
    [(predicate? o) (predicate-id-id (predicate-p o))]
    [(c-expr? o) "c_expr"]
    [(expr? o) (if (null? (expr-ops o)) (id-name (expr-operation o)) (string-append "(" (id-name (expr-operation o)) ")"))]
    [else "?"]))
;; decision_tree::print_node, addresses as 0x<uid>
(define (dt-lines root)
  (define (addr n) (if n (format "0x~x" (dt-uid n)) "0x0"))
  (let loop ([p root] [indent 0])
    (define head
      (case (dt-type p)
        [(node) "root"]
        [else
         (string-append
          "|" (make-string indent #\-)
          (case (dt-type p)
            [(operand) (print-operand-flat (dt-op p))]
            [(true) "true"]
            [(match) (format "match (~a)" (addr (dt-match-dop p)))]
            [(simplify) (string-append (format "simplify_~a { " (dt-pattern-no p))
                                       (string-append* (for/list ([x (in-vector (dt-indexes p))]) (format "~a, " (addr x))))
                                       " } ")])
          (if (memq (dt-type p) '(operand true match)) (format " [~a]" (dt-for-id p)) ""))]))
    (cons (format "~a (~a, ~a), ~a, ~a" head (addr p) (addr (dt-parent p)) (dt-level p) (length (dt-kids p)))
          (append* (for/list ([k (in-list (dt-kids p))]) (loop k (+ indent 2)))))))

;; the -vv output: per user predicate its lowered matchers and tree, then
;; the main simplifiers and tree
(define (front-vv f)
  (define (section ss)
    (append (for/list ([s (in-list ss)]) (string-append "for expression: " (print-operand (simplify-match s))))
            (dt-lines (build-decision-tree ss))))
  (append (append* (for/list ([p (in-list (front-predicates f))]) (section (predicate-id-matchers p))))
          (section (front-simplifiers f))))
;; -vv text normalized for comparison: only the listing and tree lines,
;; addresses renumbered by first appearance (0x0 kept)
(define (normalize-vv lines)
  (define ids (make-hash))
  (for/list ([l (in-list lines)] #:when (regexp-match? #rx"^(for expression|root|[|])" l))
    (regexp-replace* #px"0x[0-9a-f]+" l
                     (lambda (a) (if (equal? a "0x0") a (format "#~a" (hash-ref! ids a (lambda () (hash-count ids)))))))))

;; the lowered patterns and the decision trees equal genmatch -vv's from the
;; same tag (oracle/vv-*.txt, normalized)
(module+ test
  (require rackunit racket/runtime-path)
  (define-runtime-path here ".")
  (for* ([v '("12.5.0" "15.2.0")] [mode '(gimple generic)])
    (define expected (file->lines (build-path here "oracle" (format "vv-~a-~a.txt" v mode))))
    (define got (normalize-vv (front-vv (genmatch-front (build-path here "vendor" v "match.pd") #:mode mode))))
    (check-equal? (length got) (length expected) (format "~a ~a count" v mode))
    (check-equal? (for/first ([a (in-list got)] [b (in-list expected)] [i (in-naturals 1)] #:unless (equal? a b)) (list i a b)) #f
                  (format "~a ~a first difference" v mode))))
