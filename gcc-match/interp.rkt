#lang racket/base
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; An interpreter of genmatch's GIMPLE decision tree: it walks the tree
;; built from the vendored match.pd (genmatch.rkt) in the order of the code
;; genmatch generates (dt_node::gen_kids / gen_kids_1, dt_operand::gen,
;; dt_simplify::gen / gen_1, expr::gen_transform of genmatch.cc 15.2.0; the
;; 12.5.0 generator orders the kids the same way) and evaluates the C
;; fragments with cparse.rkt over the names of capi.rkt.
;;
;; (gimple-match host code type ops) -> (list code op0 op1 op2) | 'unknown | #f
;;   HOST: hasheq of
;;     'st            the GIMPLE state
;;     'valueize      x -> x (do_valueize)
;;     'get-def       ssa -> defining statement or #f (get_def)
;;     'single-use?   x -> bool
;;     'build         (type code ops lseq?) -> value or #f: a nested result
;;                    resimplified and pushed to the sequence (gimple_match_op
;;                    tem_op; resimplify; maybe_push_res_to_seq); LSEQ? #f is
;;                    the NULL sequence
;;     'seq?          whether the caller has a sequence
;;     'force-leaf    (type code ops) -> (list code ...) or #f: the result
;;                    resimplified without a sequence, kept when a value
;;   The result is the first pattern in genmatch's order that applies.  When
;;   the walk reaches a pattern whose C is not translated, or a construct
;;   not modelled here, before any pattern applied, the answer is 'unknown:
;;   the caller falls back to its own rules.  #f: no pattern applies.

(require racket/list racket/match racket/runtime-path racket/string
         "genmatch.rkt" "cparse.rkt" "capi.rkt"
         "../src/kernel/ir/gimple/types.rkt"
         "../src/component/gimple/state.rkt"
         "../src/component/gimple/tree.rkt"
         (only-in "../src/component/gimple/gimplify.rkt" tree-swap-operands-p)
         (only-in "../src/component/gimple/gimple-fold.rkt" is-gimple-min-invariant))
(provide gimple-match generic-match matcher-stats leaf-translated? leaf-missing load-matcher (struct-out matcher))

(define-runtime-path vendor-dir "vendor")

;; ---- loading ----------------------------------------------------------------
(struct matcher (version root pred-roots pred-by-name commutative-op leaf-cache))
(define matchers (make-hash))
(define (load-matcher version [mode 'gimple])
  (hash-ref! matchers (cons version mode)
             (lambda ()
               (define fr (genmatch-front (build-path vendor-dir version "match.pd") #:mode mode))
               (matcher version
                        (build-decision-tree (front-simplifiers fr))
                        (for/hasheq ([p (in-list (front-predicates fr))])
                          (values p (build-decision-tree (predicate-id-matchers p))))
                        (for/hash ([p (in-list (front-predicates fr))]) (values (predicate-id-id p) p))
                        (front-commutative-op fr)
                        (make-hasheq)))))

;; ---- statistics ---------------------------------------------------------------
(define stats (make-hash))                 ; key -> count
(define (stat! k) (hash-update! stats (cons (car k) (cons (let ([m (current-matcher)]) (and m (matcher-version m))) (cdr k))) add1 0))
(define (matcher-stats) (for/list ([(k v) (in-hash stats)]) (cons k v)))

;; ---- operators -------------------------------------------------------------------
(define (op-code-symbol id)                ; operator-id -> tree code symbol
  (tree-code-name->symbol (operator-id-code id)))
(define (first-subst id) (if (user-id? id) (car (user-id-substitutes id)) id))
;; CASE_CONVERT labels
(define (conversion-id? id) (and (operator-id? id) (member (operator-id-code id) '("CONVERT_EXPR" "NOP_EXPR")) #t))
;; is_conversion (genmatch.cc)
(define (is-conversion? id)
  (and (operator-id? id) (member (operator-id-code id) '("CONVERT_EXPR" "NOP_EXPR" "FLOAT_EXPR" "FIX_TRUNC_EXPR" "VIEW_CONVERT_EXPR")) #t))
(define (convert-id? id) (and (operator-id? id) (equal? (operator-id-code id) "CONVERT_EXPR")))
;; the code a result operation builds (CONVERT_EXPR prints as NOP_EXPR)
(define (result-code id) (if (convert-id? id) 'nop_expr (op-code-symbol id)))
;; does tree code CODE select kid operation ID (case labels of the switch)
(define (code-matches? id code)
  (cond
    [(user-id? id) (for/or ([s (in-list (user-id-substitutes id))]) (code-matches? s code))]
    [(conversion-id? id) (memq code '(nop_expr convert_expr))]
    [(operator-id? id) (eq? code (op-code-symbol id))]
    [else #f]))

;; does combined function CFN (a "CFN_..." name) select kid operation ID
(define (fn-matches? id cfn)
  (cond
    [(user-id? id) (for/or ([s (in-list (user-id-substitutes id))]) (fn-matches? s cfn))]
    [(fn-id? id) (equal? (fn-id-id id) cfn)]
    [else #f]))

;; ---- the walk -------------------------------------------------------------------
(struct succeed (value))                   ; raised to the enclosing function
(struct unknown (why))                     ; raised to gimple-match

(define current-matcher (make-parameter #f))
;; generic_simplify: the GENERIC decision tree over trees (operands are
;; TREE_OPERANDs; no SSA definition is followed, no valueization, no
;; commutative canonicalization of matched operands); HOST's 'build gives
;; folded trees (fold_build*)
(define (generic-match host code type ops)
  (parameterize ([generic-mode? #t]) (gimple-match host code type ops)))
(define (gimple-match host code type ops)
  (define st (hash-ref host 'st))
  (define version (GS-version st))
  (define mt (load-matcher version (if (generic-mode?) 'generic 'gimple)))
  (parameterize ([current-st st] [current-host host] [current-matcher mt]
                 [current-predicate
                  (lambda (name x)
                    (define p (hash-ref (matcher-pred-by-name mt) name (lambda () (raise (unknown (format "predicate ~a" name))))))
                    (call-predicate mt host p x))])
    (with-handlers ([unknown? (lambda (u) (stat! (list 'unknown (unknown-why u))) 'unknown)]
                    [c-unknown-exn? (lambda (u) (stat! (list 'unknown (c-unknown-exn-what u))) 'unknown)])
      (define top
        (for/first ([k (in-list (dt-kids (matcher-root mt)))]
                    #:when (let ([e (dt-op k)])
                             (and (expr? e)
                                  (= (length (expr-ops e)) (length ops))
                                  (if (string? code)
                                      (fn-matches? (expr-operation e) code)
                                      (and (operator-id? (expr-operation e)) (code-matches? (expr-operation e) code))))))
          k))
      (cond
        [(not top) #f]
        [else
         (define r (run-function mt host (lambda (env) (hash-set! (walk-env-ops env) top (list->vector ops)) (gen-kids mt host env top)) type))
         (and r (succeed-value r))]))))

;; the per-walk state: ops of expression nodes, the values of captures
(struct walk-env (ops type) #:mutable)
;; run BODY as one generated function: a succeed escapes to here
(define (run-function mt host body type)
  (define env (walk-env (make-hasheq) type))
  (let/ec k
    (with-handlers* ([succeed? k])
      (body env)
      #f)))

;; dt_operand::get_name: the operand value a node stands for
(define (node-value env n)
  (define p (dt-parent n))
  (cond
    [(not p) (hash-ref (walk-env-ops env) 't)]
    [(eq? (dt-type p) 'match) (node-value env p)]
    [else (vector-ref (hash-ref (walk-env-ops env) p) (dt-pos n))]))

(define (valueize host x)
  (if (and (Tree? x) (eq? (tree-code x) 'ssa_name)) (or ((hash-ref host 'valueize) x) x) x))

;; dt_node::gen_kids
(define (gen-kids mt host env node)
  (define gimple-exprs '()) (define generic-exprs '()) (define fns '()) (define preds '()) (define others '())
  (define (flush!)
    (gen-kids-1 mt host env (reverse gimple-exprs) (reverse generic-exprs) (reverse fns) (reverse preds) (reverse others))
    (set! gimple-exprs '()) (set! generic-exprs '()) (set! fns '()) (set! preds '()) (set! others '()))
  (for ([k (in-list (dt-kids node))])
    (case (dt-type k)
      [(operand)
       (define o (dt-op k))
       (cond
         [(expr? o)
          (define id (expr-operation o))
          (cond
            [(and (null? (expr-ops o)) (or (generic-mode?) (not (and (operator-id? id) (equal? (operator-id-code id) "CONSTRUCTOR")))))
             (set! generic-exprs (cons k generic-exprs))
             (when (and (not (generic-mode?)) (operator-id? id) (equal? (operator-id-code id) "ADDR_EXPR"))
               (set! gimple-exprs (cons k gimple-exprs)))]
            [(fn-id? id) (set! fns (cons k fns))]
            [(predicate-id? id) (set! preds (cons k preds))]
            [(and (user-id? id) (fn-id? (first-subst id))) (set! fns (cons k fns))]
            [(and (not (expr-generic? o)) (not (generic-mode?))) (set! gimple-exprs (cons k gimple-exprs))]
            [else (set! generic-exprs (cons k generic-exprs))])]
         [(predicate? o) (set! others (cons k others))]
         [else (error 'gen-kids "operand ~s" o)])]
      [(simplify) (set! others (cons k others))]
      [(match true) (flush!) (gen-node mt host env k #f)]
      [else (error 'gen-kids "node type ~a" (dt-type k))]))
  (flush!))

;; dt_node::gen_kids_1
(define (gen-kids-1 mt host env gimple-exprs generic-exprs fns preds others)
  (when (or (pair? gimple-exprs) (pair? fns) (pair? generic-exprs))
    (define first-kid (cond [(pair? gimple-exprs) (car gimple-exprs)] [(pair? fns) (car fns)] [else (car generic-exprs)]))
    (define x (node-value env first-kid))
    (define code (and (Tree? x) (tree-code x)))
    ;; generic_fns: a CALL_EXPR operand (get_call_combined_fn) is not modelled
    (when (and (generic-mode?) (pair? fns) (eq? code 'call_expr))
      (raise (unknown "a GENERIC call operand")))
    (cond
      [(generic-mode?)
       (for ([k (in-list generic-exprs)])
         (when (and code (code-matches? (expr-operation (dt-op k)) code))
           (gen-node mt host env k #f)))]
      [(and (eq? code 'ssa_name) (or (pair? gimple-exprs) (pair? fns)))
       (define d ((hash-ref host 'get-def) x))
       (when d
         (cond
           [(and (gassign? d) (pair? gimple-exprs))
            (define rc (gassign-code d))
            (define k (for/first ([k (in-list gimple-exprs)] #:when (code-matches? (expr-operation (dt-op k)) rc)) k))
            (when k (gen-node mt host env k d))]
           [(and (gphi? d) (pair? gimple-exprs)
                 (for/or ([k (in-list gimple-exprs)]) (let ([e (dt-op k)]) (and (expr-match-phi? e) (code-matches? (expr-operation e) 'cond_expr)))))
            (raise (unknown "COND_EXPR matched on a PHI"))]
           ;; gimple_call_combined_fn: a CFN name, #f for CFN_LAST
           [(and (gcall? d) (pair? fns))
            (define cfn ((hash-ref host 'combined-fn) d))
            (when (eq? cfn 'unknown) (raise (unknown "an internal function call")))
            (when cfn
              (define nargs (length ((hash-ref host 'call-args) d)))
              (for ([k (in-list fns)]
                    #:when (and (fn-matches? (expr-operation (dt-op k)) cfn) (= (length (expr-ops (dt-op k))) nargs)))
                (gen-node mt host env k d)))]
           [else (void)]))
       (for ([k (in-list generic-exprs)] #:when (code-matches? (expr-operation (dt-op k)) 'ssa_name))
         (gen-node mt host env k #f))]
      [else
       (for ([k (in-list generic-exprs)])
         (define id (expr-operation (dt-op k)))
         (when (and code (code-matches? id code)
                    (not (and (eq? code 'ssa_name) (or (pair? gimple-exprs) (pair? fns)))))
           (gen-node mt host env k #f)))]))
  (for ([k (in-list preds)])
    (define p (expr-operation (dt-op k)))
    (define x (node-value env k))
    (define res (call-predicate mt host p x))
    (when res
      (hash-set! (walk-env-ops env) k (list->vector res))
      (gen-kids mt host env k)))
  (for ([k (in-list others)]) (gen-node mt host env k #f)))

;; dt_operand::gen (DEF: the defining statement selected by the switch)
(define (gen-node mt host env n def)
  (case (dt-type n)
    [(true) (gen-kids mt host env n)]
    [(match)
     (define a (node-value env n))
     (define b (node-value env (dt-match-dop n)))
     (when (or (and (equal? a b) (not (and (Tree? a) (tree-side-effects a))))
               (and (operand-equal? a b)
                    (or (dt-value-match n) (types-compatible-p (current-st) (tree-type a) (tree-type b)))))
       (gen-kids mt host env n))]
    [(operand)
     (define o (dt-op n))
     (cond
       [(predicate? o)
        (define x (node-value env n))
        (when (call-simple-predicate mt host (predicate-p o) x)
          (gen-kids mt host env n))]
       [else
        (define ops (gimple-expr-ops mt host env n o def))
        (when ops
          (hash-set! (walk-env-ops env) n ops)
          (gen-kids mt host env n))])]
    [(simplify) (gen-simplify mt host env n)]
    [else (error 'gen-node "~a" (dt-type n))]))

;; dt_operand::gen_gimple_expr: the operands of the matched expression, or #f
(define (gimple-expr-ops mt host env n e def)
  (define id (first-subst (expr-operation e)))
  (define nops (length (expr-ops e)))
  (define code (if (operator-id? id) (operator-id-code id) "CALL"))
  (define tree-ops?
    (or (expr-generic? e) (member code '("REALPART_EXPR" "IMAGPART_EXPR" "BIT_FIELD_REF" "VIEW_CONVERT_EXPR"))))
  (define ops
    (let/ec fail
      (for/vector ([i (in-range nops)])
        (cond
          ;; gen_generic_expr: TREE_OPERAND, as it is
          [(generic-mode?) (tree-operand (node-value env n) i)]
          [tree-ops?
           (define base (if (expr-generic? e) (node-value env n) (gassign-rhs1 def)))
           (define c (tree-operand base i))
           (unless (and (Tree? c) (or (eq? (tree-code c) 'ssa_name) (is-gimple-min-invariant (current-st) c)))
             (fail #f))
           (valueize host c)]
          [(gcall? def) (valueize host (list-ref ((hash-ref host 'call-args) def) i))]
          [else (valueize host (case i [(0) (gassign-rhs1 def)] [(1) (gassign-rhs2 def)] [else (gassign-rhs3 def)]))]))))
  (when (and ops (not (generic-mode?)))
    (define opno ((matcher-commutative-op mt) id))
    (when (and (>= opno 0) (> nops (add1 opno))
               (tree-swap-operands-p (current-st) (vector-ref ops opno) (vector-ref ops (add1 opno))))
      (define t (vector-ref ops opno))
      (vector-set! ops opno (vector-ref ops (add1 opno)))
      (vector-set! ops (add1 opno) t)))
  ops)

(define (operand-equal? a b) ((hash-ref (current-host) 'operand-equal?) a b))

;; ---- predicates -------------------------------------------------------------------
;; a predicate operand (OP_PREDICATE): a match.pd predicate without
;; arguments, or a C predicate of define_predicates
(define (call-simple-predicate mt host p x)
  (cond
    [(pair? (predicate-id-matchers p)) (and (call-predicate mt host p x) #t)]
    [else
     (define f (capi-ref (predicate-id-id p)))
     (unless (procedure? f) (raise (unknown (format "predicate ~a" (predicate-id-id p)))))
     (c-true? (f x))]))
;; gimple_<p> (t, res_ops, valueize): #f or the list of res_ops
(define (call-predicate mt host p x)
  (define root (hash-ref (matcher-pred-roots mt) p))
  (define r (run-function mt host
                          (lambda (env)
                            (hash-set! (walk-env-ops env) 't x)
                            (gen-kids mt host env root))
                          (and (Tree? x) (tree-type x))))
  (and r (succeed-value r)))

;; ---- leaves -------------------------------------------------------------------------
;; C fragments of a simplify (result side), in order
(define (result-c-exprs s)
  (define acc '())
  (let walk ([o (simplify-result s)])
    (cond
      [(c-expr? o) (set! acc (cons o acc))]
      [(capture? o) (when (capture-what o) (walk (capture-what o)))]
      [(expr? o) (for-each walk (expr-ops o))]
      [(if-expr? o) (walk (if-expr-cond o)) (walk (if-expr-true o)) (when (if-expr-false o) (walk (if-expr-false o)))]
      [(with-expr? o) (walk (with-expr-with o)) (walk (with-expr-sub o))]
      [else (void)]))
  (reverse acc))
(define tree-code-names
  (let ([h (make-hash)])
    (lambda (version)
      (hash-ref! h version
                 (lambda ()
                   (define src (file->string* (build-path vendor-dir version "tree.def")))
                   (for/hash ([m (in-list (regexp-match* #px"DEFTREECODE\\s*\\(\\s*([A-Z_0-9]+)" src #:match-select cadr))])
                     (values m #t)))))))
(define (file->string* p) (call-with-input-file p (lambda (in) (let loop ([acc '()]) (define s (read-string 65536 in)) (if (eof-object? s) (apply string-append (reverse acc)) (loop (cons s acc)))))))

;; leaf info: (cons translated? parsed) where parsed: c-expr -> ast
(define (leaf-info mt s)
  (hash-ref! (matcher-leaf-cache mt) s
             (lambda ()
               (define macros (make-hash))
               (define parsed (make-hasheq))
               (define ok
                 (let/ec no
                   (for ([c (in-list (result-c-exprs s))])
                     (define a
                       (with-handlers ([c-parse-error? (lambda (e) (no '("<parse error>")))])
                         (if (eq? (c-expr-kind c) 'paren)
                             (parse-c-expr (c-expr-code c) #:macros macros)
                             (cons 'stmts (parse-c-block (c-expr-code c) #:macros macros)))))
                     (hash-set! parsed c a))
                   (define bound (append (if (eq? (simplify-kind s) 'match) '("type" "t") '("type"))
                                         (for/list ([p (in-list (simplify-for-subst s))]) (user-id-id (car p)))
                                         (append* (for/list ([c (in-list (result-c-exprs s))]) (map car (c-expr-ids c))))))
                   (define-values (names members) (c-free-names (hash-values parsed) bound))
                   (define codes (tree-code-names (matcher-version mt)))
                   (append (for/list ([nm (in-list names)] #:unless (or (capi-ref nm) (hash-ref codes nm #f))) nm)
                           (for/list ([m (in-list members)] #:unless (capi-member-ref (string-append "." m))) (string-append "." m))
                           (if (result-supported? (simplify-result s)) '() '("<result operation>")))))
               (cons ok parsed))))
;; the names a leaf lacks ('() when translated)
(define (leaf-missing mt s) (car (leaf-info mt s)))
(define (leaf-translated? mt s) (null? (leaf-missing mt s)))
;; result operations this interpreter builds: tree codes only
;; result operations: tree codes, predicates and functions
(define (result-supported? o [top? #t])
  (cond
    [(not o) #t]
    [(capture? o) (result-supported? (capture-what o) #f)]
    [(expr? o) (and (let ([id (first-subst (expr-operation o))]) (or (operator-id? id) (predicate-id? id) (fn-id? id)))
                    (andmap (lambda (x) (result-supported? x #f)) (expr-ops o)))]
    [(if-expr? o) (and (result-supported? (if-expr-true o) top?) (result-supported? (if-expr-false o) top?))]
    [(with-expr? o) (result-supported? (with-expr-sub o) top?)]
    [else #t]))

;; capture_info for GIMPLE: captures whose expression is :s (force_single_use)
(define (force-single-use-captures s)
  (define acc '())
  (let walk ([o (simplify-match s)] [outer #f])
    (cond
      [(capture? o)
       (define w (capture-where o))
       (define c (let loop ([c o]) (if (and (capture-what c) (capture? (capture-what c))) (loop (capture-what c)) c)))
       (when (capture-what o) (walk (capture-what o) w))
       (when (and (expr? (capture-what c)) (expr-single-use? (capture-what c))) (set! acc (cons w acc)))]
      [(expr? o) (for ([x (in-list (expr-ops o))]) (walk x #f))]
      [else (void)]))
  (remove-duplicates acc))

;; dt_simplify::gen
(define (gen-simplify mt host env n)
  (define s (dt-s n))
  (define info (leaf-info mt s))
;; names outside capi.rkt raise unknown when evaluated: C's && / ?: / if
  ;; skip the same code GCC skips, so the answer is GCC's either way
  (define blocking (filter (lambda (n) (member n '("<parse error>" "<result operation>"))) (car info)))
  (unless (null? blocking) (raise (unknown (cons (simplify-id s) blocking))))
  (stat! (list 'reached (simplify-id s)))
  (define indexes (dt-indexes n))
  (define captures
    (let ([v (make-vector (vector-length indexes) #f)])
      (let loop ([i 0])
        (when (and (< i (vector-length indexes)) (vector-ref indexes i))
          (vector-set! v i (node-value env (vector-ref indexes i)))
          (loop (add1 i))))
      v))
  (define cenv (c-env (make-hash) captures (simplify-capture-ids s)
                      (let ([h (for/hash ([p (in-list (simplify-for-subst s))]) (values (user-id-id (car p)) (oper-value (cdr p))))])
                        (if (eq? (simplify-kind s) 'match) (hash-set h "t" (hash-ref (walk-env-ops env) 't)) h))
                      (walk-env-type env) (cdr info)))
  (gen-1 mt host env s cenv indexes (simplify-result s)))

(define (oper-value o)
  (cond [(operator-id? o) (op-code-symbol o)]
        [(fn-id? o) (string->symbol (fn-id-id o))]
        [else (raise (unknown "an operator substitute"))]))

;; dt_simplify::gen_1
(define (gen-1 mt host env s cenv indexes result)
  (cond
    [(with-expr? result)
     (define cenv2 (c-env-child cenv))
     (c-eval-fragment cenv2 (with-expr-with result) #f)
     (gen-1 mt host env s cenv2 indexes (with-expr-sub result))]
    [(if-expr? result)
     (cond
       [(c-true? (c-eval-fragment cenv (if-expr-cond result) #t)) (gen-1 mt host env s cenv indexes (if-expr-true result))]
       [(if-expr-false result) (gen-1 mt host env s cenv indexes (if-expr-false result))]
       [else (void)])]
    [else
     (let/ec fail
       (define lseq?
         (and (hash-ref host 'seq?)
              (for/and ([w (in-list (force-single-use-captures s))])
                ((hash-ref host 'single-use?) (vector-ref (c-env-captures cenv) w)))))
       (define type (walk-env-type env))
       (cond
         [(not result)                          ; a predicate without operands
          (raise (succeed '()))]
         [(and (expr? result) (predicate-id? (expr-operation result)))
          (raise (succeed (for/list ([o (in-list (expr-ops result))])
                            (transform mt host cenv indexes o type lseq? fail 0))))]
         [(eq? (simplify-kind s) 'match) (raise (unknown "a match result"))]
         [else
          (define r (if (and (expr? result) (let ([op (first-subst (expr-operation result))])
                                                (and (operator-id? op) (equal? (operator-id-code op) "NON_LVALUE_EXPR"))))
                        (car (expr-ops result))
                        result))
          (define res (transform-top mt host cenv indexes r type lseq? fail))
          (stat! (list 'applied (simplify-id s)))
          (raise (succeed res))]))]))

;; the top-level result: (list code op0 op1 op2) in simplify-step's format
(define (transform-top mt host cenv indexes r type lseq? fail)
  (cond
    ;; a call result: (list 'cfn "CFN_..." op ...), for the host to build
    [(and (expr? r) (fn-id? (first-subst (expr-operation r))))
     (when (expr-force-leaf? r) (raise (unknown "a forced-leaf call result")))
     (define name (let ([op (expr-operation r)])
                    (if (user-id? op)
                        (let ([v (hash-ref (c-env-iters cenv) (user-id-id op) #f)]) (and (symbol? v) (symbol->string v)))
                        (fn-id-id op))))
     (unless name (raise (unknown "an unbound function operator")))
     (define ops (for/list ([o (in-list (expr-ops r))]) (transform mt host cenv indexes o type lseq? fail 2)))
     (list* 'cfn name ops)]
    [(expr? r)
     (define opr (first-subst (expr-operation r)))
     (define ops (transform-operands mt host cenv indexes r opr type lseq? fail))
     (when (> (length ops) 3) (raise (unknown "a result with more than 3 operands")))
     (define code (result-operation-code cenv r))
     (cond
       [(expr-force-leaf? r)
        (define v ((hash-ref host 'force-leaf) type code ops))
        (when (eq? v 'unknown) (raise (unknown "a forced leaf the host cannot build")))
        (or v (fail #f))]
       [else (append (list code) ops (make-list (- 3 (length ops)) #f))])]
    [else
     (define v (transform mt host cenv indexes r type lseq? fail 0))
     (list (tree-code v) v #f #f)]))

;; the code a result expression builds: a user id (delayed for
;; substitution) names its for_subst_vec binding, as in the generated code
(define (result-operation-code cenv e)
  (define op (expr-operation e))
  (cond
    [(user-id? op)
     (define v (hash-ref (c-env-iters cenv) (user-id-id op) (lambda () (raise (unknown (format "unbound operator ~a" (user-id-id op)))))))
     (unless (symbol? v) (raise (unknown "a function operator")))
     v]
    [else (result-code op)]))

(define (expr-type-of cenv e)
  (define t (expr-type e))
  (and t (type-of (c-lookup cenv t))))

;; the operands of result expression E (operation OPR) in order; IN-TYPE:
;; the in_type of get_operand_type (a uid or #f)
(define (transform-operands mt host cenv indexes e opr in-type lseq? fail)
  (define etype (expr-type-of cenv e))
  (define cond? (and (operator-id? opr) (equal? (operator-id-code opr) "COND_EXPR")))
  (define ops (make-vector (length (expr-ops e)) #f))
  (for ([x (in-list (expr-ops e))] [i (in-naturals)])
    (define t (operand-type opr i in-type etype
                            (and (> i 0) (let ([v (vector-ref ops 0)]) (and (Tree? v) (tree-type v))))))
    (vector-set! ops i (transform mt host cenv indexes x t lseq? fail (if (and cond? (= i 0)) 1 2))))
  (vector->list ops))

;; get_operand_type: IN-TYPE / EXPR-TYPE / OTHER are uids or #f
(define (operand-type opr pos in-type expr-type other)
  (cond
    [(is-conversion? opr) other]
    [(and (operator-id? opr) (member (operator-id-code opr) '("REALPART_EXPR" "IMAGPART_EXPR"))) other]
    [(and (operator-id? opr) (equal? (operator-id-tcc opr) "tcc_comparison")) other]
    [(and (operator-id? opr) (equal? (operator-id-code opr) "COND_EXPR") (= pos 0)) (boolean-type (current-st))]
    [(and (fn-id? opr) (regexp-match? #rx"^CFN_COND_" (fn-id-id opr))) (raise (unknown "an IFN_COND_* result"))]
    [expr-type expr-type]
    [in-type in-type]
    [else other]))

;; operand::gen_transform -> a value; FAIL escapes the pattern (next_after_fail)
(define (transform mt host cenv indexes o in-type lseq? fail cond-handling)
  (cond
    [(capture? o)
     (define w (capture-where o))
     (when (and (capture-what o) (expr? (capture-what o)) (not (vector-ref indexes w)))
       (vector-set! (c-env-captures cenv) w (transform mt host cenv indexes (capture-what o) in-type lseq? fail 0)))
     (define v (vector-ref (c-env-captures cenv) w))
     (when (and (Tree? v) (comparison-class-p (current-st) v) (> cond-handling 0))
       (raise (unknown "a GENERIC comparison capture")))
     v]
    [(c-expr? o) (c-eval-fragment cenv o #f)]
    [(expr? o)
     (define opr (first-subst (expr-operation o)))
     (cond
       [(fn-id? opr) (transform-call mt host cenv indexes o in-type lseq? fail)]
       [else (transform-op mt host cenv indexes o opr in-type lseq? fail)])]
    [else (raise (unknown (format "result operand ~s" o)))]))

;; a nested call (expr::gen_transform for a function): its value from the
;; host, which builds the call into the sequence; #f (no sequence, or the
;; call cannot be built) fails the pattern
(define (transform-call mt host cenv indexes o in-type lseq? fail)
  (define op (expr-operation o))
  (define name (if (user-id? op)
                   (let ([v (hash-ref (c-env-iters cenv) (user-id-id op) #f)]) (and (symbol? v) (symbol->string v)))
                   (fn-id-id op)))
  (unless name (raise (unknown "an unbound function operator")))
  (when (expr-force-leaf? o) (raise (unknown "a forced-leaf call")))
  (define opr (first-subst op))
  (define ops (transform-operands mt host cenv indexes o opr in-type lseq? fail))
  (define type (or (expr-type-of cenv o) (let ([v (car ops)]) (and (Tree? v) (tree-type v)))))
  (unless type (raise (unknown "cannot determine the type of a call")))
  (define v ((hash-ref host 'build) type name ops lseq?))
  (when (eq? v 'unknown) (raise (unknown "a nested call the host cannot build")))
  (or v (fail #f)))

(define (transform-op mt host cenv indexes o opr in-type lseq? fail)
  (let ()
     (define code (operator-id-code opr))
     (define comparison? (equal? (operator-id-tcc opr) "tcc_comparison"))
     (define ops (transform-operands mt host cenv indexes o opr (and (not comparison?) in-type) lseq? fail))
     (define (op-type i) (let ([v (list-ref ops i)]) (and (Tree? v) (tree-type v))))
     ;; expr::gen_transform: the type of the built expression
     (define type
       (cond
         [(expr-type-of cenv o) => values]
         [(is-conversion? opr) in-type]
         [(member code '("REALPART_EXPR" "IMAGPART_EXPR")) (type-type (current-st) (op-type 0))]
         [comparison? (or in-type (boolean-type (current-st)))]
         [(member code '("COND_EXPR" "VEC_COND_EXPR")) (op-type 1)]
         [else (op-type 0)]))
     (unless type (raise (unknown "cannot determine the type of a result operand")))
     (cond
       [(and (convert-id? opr)
             (let ([v (car ops)]) (or (eqv? type (tree-type v)) (useless-type-conversion-p (current-st) type (tree-type v)))))
        (car ops)]
       [else
        (define v ((hash-ref host 'build) type (result-operation-code cenv o) ops (and lseq? (not (expr-force-leaf? o)))))
        (when (eq? v 'unknown) (raise (unknown "a nested result the host cannot build")))
        (or v (fail #f))])))

;; ---- the C evaluator --------------------------------------------------------------
;; scopes: list of mutable hashes name -> box (innermost first)
(struct c-env (scopes captures capture-ids iters type parsed) #:mutable)
(define (c-env-child e) (struct-copy c-env e [scopes (cons (make-hash) (c-env-scopes* e))]))
(define (c-env-scopes* e) (let ([s (c-env-scopes e)]) (if (list? s) s (list s))))

(define (c-lookup env name)
  (define b (c-lookup-box env name))
  (cond
    [b (unbox b)]
    [(hash-has-key? (c-env-iters env) name) (hash-ref (c-env-iters env) name)]
    [(equal? name "type") (let ([t (c-env-type env)]) (and t (ty t)))]
    [else
     (define e (capi-ref name))
     (cond
       [(box? e) (unbox e)]
       [(lazy? e) ((lazy-thunk e))]
       [e e]
       [(hash-ref (tree-code-names (matcher-version (current-matcher))) name #f) (tree-code-name->symbol name)]
       [else (raise (unknown (format "name ~a" name)))])]))
(define (c-lookup-box env name)
  (for/first ([sc (in-list (c-env-scopes* env))] #:when (hash-ref sc name #f)) (hash-ref sc name)))

(define (c-eval-fragment env c paren?)
  (define ast (hash-ref (c-env-parsed env) c))
  (define iters (for/fold ([h (c-env-iters env)]) ([p (in-list (c-expr-ids c))]) (hash-set h (car p) (oper-value (cdr p)))))
  (define env* (struct-copy c-env env [iters iters]))
  (cond
    [(and (pair? ast) (eq? (car ast) 'stmts))
     ;; declarations go to ENV's innermost scope (a with block); the value
     ;; is the last statement's (a result block)
     (let loop ([ss (cdr ast)] [v (void)])
       (cond
         [(null? ss) v]
         [else
          (define s1 (car ss))
          (define v1 (match s1 [(list 'expr e) (c-eval env* e)] [_ (c-exec env* s1) (void)]))
          (loop (cdr ss) v1)]))]
    [else (c-eval env* ast)]))

(define (wrap-int-type tstr v)
  (define (wrap bits signed?)
    (define m (bitwise-and v (sub1 (arithmetic-shift 1 bits))))
    (if (and signed? (bitwise-bit-set? m (sub1 bits))) (- m (arithmetic-shift 1 bits)) m))
  (cond
    [(not (exact-integer? v)) v]
    [(member tstr '("int" "signed" "signed int")) (wrap 32 #t)]
    [(member tstr '("unsigned" "unsigned int")) (wrap 32 #f)]
    [(member tstr '("HOST_WIDE_INT" "long" "long int" "int64_t")) (wrap 64 #t)]
    [(member tstr '("unsigned HOST_WIDE_INT" "unsigned long" "uint64_t")) (wrap 64 #f)]
    [else v]))
(define (coerce tstr v)
  (cond
    [(equal? tstr "bool") (c-true? v)]
    [(member tstr '("int" "signed" "signed int" "unsigned" "unsigned int" "HOST_WIDE_INT" "unsigned HOST_WIDE_INT"
                    "long" "unsigned long" "int64_t" "uint64_t"))
     (wrap-int-type tstr (if (boolean? v) (if v 1 0) v))]
    [else v]))

(struct break-exn ()) (struct continue-exn ())

(define (c-exec env s)
  (match s
    [(list 'decl t ds)
     (define sc (car (c-env-scopes* env)))
     (for ([d (in-list ds)])
       (define name (car d)) (define init (cadr d))
       (when (regexp-match? #px"^[*&]" name) (raise (unknown "a pointer declaration")))
       (define v
         (match init
           [#f (or (capi-default-value t) (if (member t '("wide_int" "widest_int" "tree")) #f 0))]
           ;; copy construction from one value (format_helper fmt (F))
           [(list 'ctor (list a)) (coerce t (c-eval env a))]
           [(list 'ctor _) (raise (unknown "a constructor declaration"))]
           [(list 'array _ _) (raise (unknown "an array declaration"))]
           [e (coerce t (c-eval env e))]))
       (hash-set! sc name (box v))
       (hash-set! sc (string-append "\0type:" name) (box t)))]
    [(list 'expr e) (c-eval env e)]
    [(list 'if c th el)
     (cond [(c-true? (c-cond env c)) (c-exec env th)]
           [el (c-exec env el)])]
    [(list 'block ss)
     (define env2 (c-env-child env))
     (for ([s (in-list ss)]) (c-exec env2 s))]
    [(list 'empty) (void)]
    [(list 'for init c step body)
     (define env2 (c-env-child env))
     (when init (if (eq? (car init) 'decl) (c-exec env2 init) (c-eval env2 init)))
     (let/ec done
       (let loop ()
         (when (or (not c) (c-true? (c-eval env2 c)))
           (let/ec next
             (with-handlers* ([break-exn? (lambda (_) (done (void)))] [continue-exn? (lambda (_) (next (void)))])
               (c-exec env2 body)))
           (when step (c-eval env2 step))
           (loop))))]
    [(list 'while c body)
     (let/ec done
       (let loop ()
         (when (c-true? (c-eval env c))
           (let/ec next
             (with-handlers* ([break-exn? (lambda (_) (done (void)))] [continue-exn? (lambda (_) (next (void)))])
               (c-exec env body)))
           (loop))))]
    [(list 'switch e (list 'block ss))
     (define v (c-eval env e))
     (define env2 (c-env-child env))
     ;; the first statement after the matching label (or default)
     (define start
       (or (for/first ([s (in-list ss)] [i (in-naturals)]
                       #:when (match s [(list 'case ce) (c-equal? v (c-eval env ce))] [_ #f]))
             i)
           (for/first ([s (in-list ss)] [i (in-naturals)] #:when (equal? s '(default))) i)))
     (when start
       (let/ec done
         (with-handlers* ([break-exn? (lambda (_) (done (void)))])
           (for ([s (in-list (drop ss start))])
             (match s
               [(list (or 'case 'default) _ ...) (void)]
               [(list 'label _) (raise (unknown "a case macro label"))]
               [_ (c-exec env2 s)])))))]
    [(list 'break) (raise (break-exn))]
    [(list 'continue) (raise (continue-exn))]
    [_ (raise (unknown (format "statement ~a" (car s))))]))
(define (c-cond env c)
  (if (and (pair? c) (eq? (car c) 'decl))
      (begin (c-exec env c) (c-lookup env (car (car (caddr c)))))
      (c-eval env c)))

(define (int-or-bool v) (if (boolean? v) (if v 1 0) v))
(define (arith op a b)
  (cond
    [(or (wi? a) (wi? b))
     (define p (if (wi? a) (wi-prec a) (wi-prec b)))
     (define (val x) (cond [(wi? x) (if p (wi-val x) (wi-val x))] [else (int-or-bool x)]))
     (define (signed x) (if (wi? x) (wi-signed* x) (int-or-bool x)))
     (define r
       (case op
         [("+") (+ (val a) (val b))] [("-") (- (val a) (val b))] [("*") (* (val a) (val b))]
         [("&") (bitwise-and (val a) (val b))] [("|") (bitwise-ior (val a) (val b))] [("^") (bitwise-xor (val a) (val b))]
         [("<<") (arithmetic-shift (val a) (int-or-bool b))]
         [("==") (c-equal? a b)] [("!=") (not (c-equal? a b))]
         [("<") (< (signed a) (signed b))] [(">") (> (signed a) (signed b))]
         [("<=") (<= (signed a) (signed b))] [(">=") (>= (signed a) (signed b))]
         [else (raise (unknown (format "wide int operator ~a" op)))]))
     (if (boolean? r) r (if p (wi (bitwise-and r (sub1 (arithmetic-shift 1 p))) p) (wi r #f)))]
    [else
     (define x (int-or-bool a)) (define y (int-or-bool b))
     (case op
       [("==") (c-equal? a b)] [("!=") (not (c-equal? a b))]
       [else
        (unless (and (exact-integer? x) (exact-integer? y)) (raise (unknown (format "operator ~a on ~s ~s" op a b))))
        (case op
          [("+") (+ x y)] [("-") (- x y)] [("*") (* x y)]
          [("/") (when (zero? y) (raise (unknown "division by zero"))) (quotient x y)]
          [("%") (when (zero? y) (raise (unknown "division by zero"))) (remainder x y)]
          [("<<") (arithmetic-shift x y)] [(">>") (arithmetic-shift x (- y))]
          [("&") (bitwise-and x y)] [("|") (bitwise-ior x y)] [("^") (bitwise-xor x y)]
          [("<") (< x y)] [(">") (> x y)] [("<=") (<= x y)] [(">=") (>= x y)]
          [else (raise (unknown (format "operator ~a" op)))])])]))
(define (wi-signed* w)
  (define p (wi-prec w)) (define v (wi-val w))
  (if (and p (bitwise-bit-set? v (sub1 p))) (- v (arithmetic-shift 1 p)) v))

(define (c-eval env e)
  (match e
    [(list 'id n) (c-lookup env n)]
    [(list 'cap n)
     (define i (hash-ref (c-env-capture-ids env) n (lambda () (raise (unknown (format "capture ~a" n))))))
     (vector-ref (c-env-captures env) i)]
    ;; a string literal (diagnostic messages): its text
    [(list 'str s) s]
    [(list 'num s)
     (define t (regexp-replace #px"[uUlL]+$" s ""))
     (define v (cond [(regexp-match? #px"^0[xX]" t) (string->number (substring t 2) 16)]
                     [(regexp-match? #px"^0[0-7]+$" t) (string->number (substring t 1) 8)]
                     [else (string->number t 10)]))
     (unless (exact-integer? v) (raise (unknown (format "number ~a" s))))
     v]
    [(list 'lit 'true) #t] [(list 'lit 'false) #f] [(list 'lit 'nullptr) #f]
    [(list 'bin "&&" a b) (and (c-true? (c-eval env a)) (c-true? (c-eval env b)))]
    [(list 'bin "||" a b) (or (c-true? (c-eval env a)) (c-true? (c-eval env b)))]
    [(list 'bin op a b) (arith op (c-eval env a) (c-eval env b))]
    [(list 'un "!" a) (not (c-true? (c-eval env a)))]
    [(list 'un "-" a)
     (define v (c-eval env a))
     (cond [(wi? v) (arith "-" (wi 0 (wi-prec v)) v)] [else (- (int-or-bool v))])]
    [(list 'un "~" a)
     (define v (c-eval env a))
     (cond [(wi? v) (if (wi-prec v) (wi (bitwise-and (bitwise-not (wi-val v)) (sub1 (arithmetic-shift 1 (wi-prec v)))) (wi-prec v))
                        (wi (bitwise-not (wi-val v)) #f))]
           [else (bitwise-not (int-or-bool v))])]
    [(list 'un "+" a) (c-eval env a)]
    [(list '?: c a b) (if (c-true? (c-eval env c)) (c-eval env a) (c-eval env b))]
    [(list 'assign op (list 'id n) rhs)
     (define b (or (c-lookup-box env n) (raise (unknown (format "assignment to ~a" n)))))
     (define tb (c-lookup-box env (string-append "\0type:" n)))
     (define v (c-eval env rhs))
     (define nv (if (equal? op "=") v (arith (substring op 0 (sub1 (string-length op))) (unbox b) v)))
     (set-box! b (if tb (coerce (unbox tb) nv) nv))
     (unbox b)]
    [(list 'call (list 'id f) args)
     (define fv (c-lookup env f))
     (cond
       [(refproc? fv)
        (apply (refproc-proc fv)
               (for/list ([a (in-list args)] [i (in-naturals)])
                 (if (memv i (refproc-positions fv))
                     (match a
                       [(list 'id n) (or (c-lookup-box env n) (raise (unknown (format "reference to ~a" n))))]
                       [_ (raise (unknown "a reference argument that is not a variable"))])
                     (c-eval env a))))]
       [(procedure? fv)
        (define vs (map (lambda (a) (c-eval env a)) args))
        ;; an overload of F the table does not have
        (unless (procedure-arity-includes? fv (length vs)) (raise (unknown (format "~a with ~a arguments" f (length vs)))))
        (apply fv vs)]
       [else (raise (unknown (format "call of ~a" f)))])]
    ;; &VAR: the variable's box (an output); &EXPR of another value: the
    ;; value itself (a read-only pointer)
    [(list 'un "&" (list 'id n)) (or (c-lookup-box env n) (c-lookup env n))]
    [(list 'un "&" x) (c-eval env x)]
    [(list 'un "*" x) (let ([v (c-eval env x)]) (if (box? v) (unbox v) v))]
    ;; a field: the member table's accessor
    [(list (or 'dot 'arrow) obj m)
     (define f (or (capi-member-ref (string-append "." m)) (raise (unknown (format "field ~a" m)))))
     (f (c-eval env obj))]
    [(list 'call (list (or 'dot 'arrow) obj m) args)
     (define f (or (capi-member-ref (string-append "." m)) (raise (unknown (format "method ~a" m)))))
     (apply f (c-eval env obj) (map (lambda (a) (c-eval env a)) args))]
    [(list 'comma a b) (c-eval env a) (c-eval env b)]
    [(list 'cast t a)
     (define v (c-eval env a))
     (coerce t v)]
    [_ (raise (unknown (format "expression ~a" (car e))))]))

;; the share of source patterns whose every lowered leaf is translated does
;; not fall below the counts of the commit that added the interpreter
(module+ test
  (require rackunit)
  (for ([v '("12.5.0" "15.2.0")] [floor '(599 798)])
    (define mt (load-matcher v))
    (define fr (genmatch-front (build-path vendor-dir v "match.pd") #:mode 'gimple))
    (define ss (append (front-simplifiers fr) (append-map predicate-id-matchers (front-predicates fr))))
    (define by-id (for/fold ([h (hasheqv)]) ([s (in-list ss)]) (hash-update h (simplify-id s) (lambda (l) (cons s l)) '())))
    (define full (for/sum ([(id l) (in-hash by-id)]) (if (andmap (lambda (s) (leaf-translated? mt s)) l) 1 0)))
    (check-true (>= full floor) (format "~a: ~a fully translated source patterns" v full))))
