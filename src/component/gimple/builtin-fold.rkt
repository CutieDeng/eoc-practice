#lang racket/base

;; ============================================================
;; Builtin folding at lowering (gcc/gimple-low.cc lower_stmt: "We delay
;; folding of built calls from gimplification to here"): fold_stmt on a
;; builtin call reaches gimple_fold_builtin (gimple-fold.cc).  Ported,
;; same in 12.5 and 15.2:
;;
;; - gimple_fold_builtin_fprintf (BUILT_IN_FPRINTF, 2 or 3 arguments):
;;   a constant format without `%' and no further argument becomes
;;   fputs (fmt, fp), "" a GIMPLE_NOP; "%s" with a pointer argument
;;   fputs (arg, fp); "%c" with an int argument fputc (arg, fp).
;; - gimple_fold_builtin_printf (BUILT_IN_PRINTF, 1 or 2 arguments):
;;   the string (the format without `%', or the constant argument of
;;   "%s") "" becomes a GIMPLE_NOP, one character putchar (c), "...\n"
;;   puts (&"..."[0]) with a new string literal (build_string_literal);
;;   "%s\n" puts (arg); "%c" putchar (arg).
;; - gimple_fold_builtin_fputs (BUILT_IN_FPUTS): with a constant string
;;   of length 0 the call becomes a GIMPLE_NOP, 1 fputc (c, fp), longer
;;   fwrite (s, 1, len, fp) unless the function is optimized for size
;;   (here: a cold function).
;;
;; A call whose value is used is never folded.  The replacement keeps the
;; location (and BLOCK) of the call and is folded again
;; (replace_call_with_call_and_fold).  The replacement functions are the
;; implicit builtin declarations `__builtin_fputs' etc., one per code and
;; state (cached in the state globals).
;;
;; Not ported: the other builtins (memcpy, strcpy, ...), the _unlocked
;; and _chk variants, vfprintf / vprintf, and folding the same calls in
;; later fold_stmt calls (a format that becomes constant only after
;; propagation).
;;
;; (fold-builtin-call st fndecl g) -> (values (or #f (listof gimple)) st)
;; ============================================================

(require racket/list
         "../../kernel/data/data.rkt"
         "../../kernel/ir/gimple/types.rkt"
         "state.rkt"
         "tree.rkt"
         "gimple.rkt"
         (only-in "gimple-fold.rkt" array-ref-low-bound array-ref-element-size fold-build-mem-ref is-gimple-reg-type)
         (only-in "object-size.rkt" compute-builtin-object-size M64))

(provide strlen-tree-fails? fold-builtin-call fold-snprintf-chk fold-sprintf-to-copy c-getstr string-arg
         addr-object-size fold-object-size-call object-size-value fold-memcpy fold-memcpy-chk fold-memory-chk fold-memset
         plain-int-type char-array-type range-bounds-hook builtin-decl/types)

(define (builtin-code d)
  (define b (and d (tree-attr d 'built-in #f)))
  (and (string? b) (regexp-match? #rx"^BUILT_IN_" b) b))

;; c_getstr: the bytes of a constant string argument up to its NUL, or #f
;; (`"abc"' is ADDR_EXPR <STRING_CST>, `&"abc"[i]' ADDR_EXPR <ARRAY_REF>)
(define (string-arg t)
  (and t (eq? (tree-code t) 'addr_expr)
       (let ([op (tree-operand t 0)])
         (case (tree-code op)
           [(string_cst) (cons op 0)]
           [(array_ref)
            (define s (tree-operand op 0))
            (define i (tree-operand op 1))
            (and (eq? (tree-code s) 'string_cst) (eq? (tree-code i) 'integer_cst)
                 (cons s (tree-attr i 'value)))]
           [else #f]))))
(define (c-getstr t)
  (define p (string-arg t))
  (and p
       (let* ([b (string-cst-bytes (car p))] [off (cdr p)])
         (and (<= 0 off (bytes-length b))
              (let ([nul (for/first ([i (in-range off (bytes-length b))] #:when (zero? (bytes-ref b i))) i)])
                (and nul (subbytes b off nul)))))))

;; ssizetype: the unit's, else a new signed 64-bit type
(define (ssizetype st)
  (define found
    (for/first ([p (in-list (intmap->literal-datum (GS-types st)))]
                #:when (and (eq? (tree-code (cdr p)) 'integer_type) (equal? (type-name-string st (car p)) "ssizetype")))
      (car p)))
  (cond
    [found (values found st)]
    [else
     (let*-values ([(uid st) (fresh-type-uid st)])
       (add-type st (make-tree 'integer_type
                               #:attrs (list (cons 'uid uid) (cons 'quals 0) (cons 'mode "DI") (cons 'precision 64) (cons 'unsigned #f)
                                             (cons 'align 64)
                                             (cons 'name (make-tree 'identifier_node #:attrs (list (cons 'id "ssizetype"))))))))]))

;; a host `char' value (signed on aarch64-apple-darwin)
(define (char-value b) (if (> b 127) (- b 256) b))

;; builtin_decl_implicit: the `__builtin_NAME' FUNCTION_DECL
(define builtin-protos
  ;; code -> (name ret args attributes); types as keys
  (hash "BUILT_IN_FPUTC"   '("fputc" int (int ptr) ("nonnull"))
        "BUILT_IN_FPUTS"   '("fputs" int (ptr ptr) ("nonnull"))
        "BUILT_IN_FWRITE"  '("fwrite" size (ptr size size ptr) ("nonnull"))
        "BUILT_IN_PUTCHAR" '("putchar" int (int) ())
        "BUILT_IN_PUTS"    '("puts" int (ptr) ("nonnull"))
        "BUILT_IN_STRCPY"  '("strcpy" ptr (ptr ptr) ("nothrow" "leaf" "nonnull"))
        "BUILT_IN_STPCPY"  '("stpcpy" ptr (ptr ptr) ("nothrow" "leaf" "nonnull"))
        "BUILT_IN_STRNCPY" '("strncpy" ptr (ptr ptr size) ("nothrow" "leaf" "nonnull"))
        "BUILT_IN_STPNCPY" '("stpncpy" ptr (ptr ptr size) ("nothrow" "leaf" "nonnull"))
        "BUILT_IN_STRCPY_CHK"  '("__strcpy_chk" ptr (ptr ptr size) ("nothrow" "leaf" "nonnull"))
        "BUILT_IN_STRNCPY_CHK" '("__strncpy_chk" ptr (ptr ptr size size) ("nothrow" "leaf" "nonnull"))
        "BUILT_IN_MEMCPY_CHK"  '("__memcpy_chk" ptr (ptr ptr size size) ("nothrow" "leaf" "nonnull"))
        "BUILT_IN_MEMCPY"  '("memcpy" ptr (ptr ptr size) ("nothrow" "leaf" "nonnull"))
        "BUILT_IN_MEMMOVE" '("memmove" ptr (ptr ptr size) ("nothrow" "leaf" "nonnull"))
        "BUILT_IN_MEMSET"  '("memset" ptr (ptr int size) ("nothrow" "leaf" "nonnull"))
        ;; variadic: the named arguments only
        "BUILT_IN_SNPRINTF" '("snprintf" int (ptr size ptr) ("nothrow" "format") variadic)))
;; LATE?: the call is introduced after the call graph was built (a fold in
;; an optimizer pass): the first pass that asks for its node creates it
;; ("Introduced new external node"); the node's numbers are the
;; end-of-unit ones the plugin recorded for the name
(define (builtin-decl st code #:late? [late? #f])
  (define key (string->symbol code))
  (cond
    [(hash-ref (GS-globals st) key #f) => (lambda (d) (values d st))]
    [else
     (define proto (hash-ref builtin-protos code))
     (define (ty k) (case k [(int) (integer-type st)] [(size) (size-type st)] [(ptr) (ptr-type st)]))
     (let*-values ([(fnty st) (function-type st (ty (second proto)) (map ty (third proto))
                                             #:variadic? (and (> (length proto) 4) (eq? (fifth proto) 'variadic)))]
                   [(uid st) (fresh-uid st)])
       (define d (make-tree 'function_decl #:type fnty
                            #:attrs (list (cons 'uid uid) (cons 'name (string-append "__builtin_" (first proto)))
                                          (cons 'built-in code) (cons 'public #t) (cons 'external #t)
                                          (cons 'artificial #t) (cons 'ignored #f) (cons 'static #f) (cons 'used #t)
                                          (cons 'addressable #f) (cons 'readonly #f) (cons 'register #f) (cons 'volatile #f)
                                          (cons 'result #f) (cons 'arguments (pvector-empty)) (cons 'size #f) (cons 'size-unit #f)
                                          (cons 'attributes (fourth proto))
                                          (cons 'late-node late?))))
       (define nums (hash-ref (hash-ref (GS-globals st) 'symbols (hash)) (string-append "__builtin_" (first proto)) #f))
       (define d* (if nums
                      (tree-set-attr (tree-set-attr d 'symbol-order (first nums)) 'cgraph-uid (second nums))
                      d))
       (values d* (gs-set-globals st (hash-set (GS-globals st) key d*))))]))

;; builtin_decl_implicit (CODE) for a call a match.pd result builds: the
;; unit's own declaration when a body refers to it, one made before, or a
;; new one of return type RET and argument types ARGS (a late node)
(define (builtin-decl/types st code name ret args attrs)
  (define key (string->symbol code))
  (cond
    [(hash-ref (hash-ref (GS-globals st) 'tu-builtin-fns (hash)) code #f) => (lambda (a) (values (tree-operand a 0) st))]
    [(hash-ref (GS-globals st) key #f) => (lambda (d) (values d st))]
    [else
     (let*-values ([(fnty st) (function-type st ret args)]
                   [(uid st) (fresh-uid st)])
       (define d (make-tree 'function_decl #:type fnty
                            #:attrs (list (cons 'uid uid) (cons 'name name)
                                          (cons 'built-in code) (cons 'public #t) (cons 'external #t)
                                          (cons 'artificial #f) (cons 'ignored #f) (cons 'static #f) (cons 'used #f)
                                          (cons 'addressable #f) (cons 'readonly #t) (cons 'register #f) (cons 'volatile #f)
                                          (cons 'result #f) (cons 'arguments (pvector-empty)) (cons 'size #f) (cons 'size-unit #f)
                                          (cons 'attributes attrs)
                                          (cons 'late-node #t))))
       (define nums (hash-ref (hash-ref (GS-globals st) 'symbols (hash)) name #f))
       (define d* (if nums
                      (tree-set-attr (tree-set-attr d 'symbol-order (first nums)) 'cgraph-uid (second nums))
                      d))
       (values d* (gs-set-globals st (hash-set (GS-globals st) key d*))))]))

;; gimple_build_call (fn, args) taking G's location (replace_call_with_call_and_fold)
(define (build-builtin-call st g code args #:late? [late? #f])
  (let*-values ([(d st) (builtin-decl st code #:late? late?)]
                [(fnptr st) (pointer-to st (tree-type d))])
    (values (gcall (gcall-loc g) (gcall-flags g) #f
                   (make-tree 'addr_expr #:type fnptr #:ops (list d) #:attrs (list (cons 'constant #t)))
                   (list->pvector args) (tree-type d) #f 0)
            st)))

;; build_string_literal (LEN, STR): &"STR"[0], the array of const char
;; [0, LEN - 1] (STR plus its NUL); TEMPLATE a string literal of the
;; unit, giving the char type
(define (build-string-literal st str template)
  (define arr (type-ref st (tree-type template)))
  (define char-t (tree-type arr))
  (define len (add1 (bytes-length str)))
  (let*-values ([(cchar st) (const-variant st char-t)]
                [(dom-uid st) (fresh-type-uid st)]
                [(dom st) (add-type st (make-tree 'integer_type #:type (sizetype st)
                                                  #:attrs (list (cons 'uid dom-uid) (cons 'name #f) (cons 'quals 0)
                                                                (cons 'mode "DI") (cons 'precision 64) (cons 'unsigned #f) (cons 'align 64)
                                                                (cons 'min (build-int-cst st (sizetype st) 0))
                                                                (cons 'max (build-int-cst st (sizetype st) (sub1 len))))))]
                [(at-uid st) (fresh-type-uid st)]
                [(at st) (add-type st (make-tree 'array_type #:type cchar
                                                 #:attrs (list (cons 'uid at-uid) (cons 'name #f) (cons 'quals 0) (cons 'mode "BLK")
                                                               (cons 'align 8) (cons 'domain dom) (cons 'string-flag #f)
                                                               (cons 'size (build-int-cst st (sizetype st) (* 8 len)))
                                                               (cons 'size-unit (build-int-cst st (sizetype st) len)))))]
                [(pt st) (pointer-to st cchar)])
    (define s (make-tree 'string_cst #:type at
                         #:attrs (list (cons 'bytes (bytes-append str #"\0")) (cons 'constant #t))))
    (values (make-tree 'addr_expr #:type pt
                       #:ops (list (make-tree 'array_ref #:type cchar #:ops (list s (build-int-cst st (integer-type st) 0) #f #f)))
                       #:attrs (list (cons 'constant #t)))
            st)))

;; build_type_variant (T, const): an existing const variant of T, else a new one
(define (const-variant st t)
  (define found
    (for/first ([p (in-list (intmap->literal-datum (GS-types st)))]
                #:when (let ([x (cdr p)])
                         (and (eqv? (tree-attr x 'main-variant #f) t) (= (type-quals x) 1))))
      (car p)))
  (cond
    [found (values found st)]
    [else
     (let*-values ([(uid st) (fresh-type-uid st)])
       (define base (type-ref st t))
       (add-type st (make-tree (tree-code base) #:type (tree-type base)
                               #:attrs (hash-set* (Tree-attrs base) 'uid uid 'quals 1 'main-variant t))))]))

(define (has-percent? s) (and (memv (char->integer #\%) (bytes->list s)) #t))

;; optimize_function_for_size_p: a cold function (NODE_FREQUENCY_UNLIKELY_EXECUTED)
(define (optimize-for-size? fndecl)
  (define a (tree-attr fndecl 'attributes #f))
  (and (list? a) (member "cold" a) #t))

;; -> (values (or #f (listof gimple)) st)
(define (fold-builtin-call st fndecl g)
  (define code (builtin-code (gcall-fndecl g)))
  (define args (pvector->list (gcall-args g)))
  (define n (length args))
  ;; replace_call_with_call_and_fold
  (define (repl st code args)
    (let*-values ([(c st) (build-builtin-call st g code args)]
                  [(r st) (fold-builtin-call st fndecl c)])
      (values (or r (list c)) st)))
  (define (nop) (values (list (gimple-build-nop)) st))
  (define (no) (values #f st))
  (define (int-arg? a) (and a (useless-type-conversion-p st (integer-type st) (tree-type a))))
  (define (ptr-arg? a) (and a (pointer-type-p st (tree-type a))))
  (cond
    [(equal? code "BUILT_IN_MEMCPY") (fold-memcpy st g)]
    [(equal? code "BUILT_IN_MEMSET") (fold-memset st g)]
    [(hash-ref memory-chk-targets (or code "") #f) (fold-memory-chk st g)]
    [(and (member code '("BUILT_IN_STRCPY_CHK" "BUILT_IN_STPCPY_CHK")) (= n 3)) (fold-stxcpy-chk st fndecl g code)]
    [(and (member code '("BUILT_IN_STRNCPY_CHK" "BUILT_IN_STPNCPY_CHK")) (= n 4)) (fold-stxncpy-chk st fndecl g code)]
    [(and (equal? code "BUILT_IN_STRCPY") (= n 2)) (fold-strcpy st fndecl g)]
    [(and (equal? code "BUILT_IN_STRNCPY") (= n 3)) (fold-strncpy st fndecl g)]
    ;; gimple_fold_builtin_bzero: memset (DEST, 0, LEN), folded in turn
    [(and (equal? code "BUILT_IN_BZERO") (= n 2))
     (repl/lhs st fndecl g "BUILT_IN_MEMSET" (list (first args) (build-int-cst st (integer-type st) 0) (second args)))]
    ;; gimple_fold_builtin_snprintf_chk has no lhs condition
    [(equal? code "BUILT_IN_SNPRINTF_CHK")
     (define-values (r st1) (fold-snprintf-chk st g #:late? #f))
     (if r (values (list r) st1) (no))]
    [(gcall-lhs g) (no)]
    [(and (equal? code "BUILT_IN_FPRINTF") (memv n '(2 3)))
     (define fp (first args)) (define fmt (second args)) (define arg (and (= n 3) (third args)))
     (define s (c-getstr fmt))
     (cond
       [(not s) (no)]
       [(not (has-percent? s))
        (cond [arg (no)] [(zero? (bytes-length s)) (nop)] [else (repl st "BUILT_IN_FPUTS" (list fmt fp))])]
       [(equal? s #"%s") (if (ptr-arg? arg) (repl st "BUILT_IN_FPUTS" (list arg fp)) (no))]
       [(equal? s #"%c") (if (int-arg? arg) (repl st "BUILT_IN_FPUTC" (list arg fp)) (no))]
       [else (no)])]
    [(and (equal? code "BUILT_IN_PRINTF") (memv n '(1 2)))
     (define fmt (first args)) (define arg (and (= n 2) (second args)))
     (define s (c-getstr fmt))
     (cond
       [(not s) (no)]
       [(or (equal? s #"%s") (not (has-percent? s)))
        (define str (if (equal? s #"%s") (and (ptr-arg? arg) (c-getstr arg)) (and (not arg) s)))
        (define len (and str (bytes-length str)))
        (cond
          [(not str) (no)]
          [(zero? len) (nop)]
          [(= len 1) (repl st "BUILT_IN_PUTCHAR" (list (build-int-cst st (integer-type st) (char-value (bytes-ref str 0)))))]
          [(= (bytes-ref str (sub1 len)) 10)
           (define-values (lit st1) (build-string-literal st (subbytes str 0 (sub1 len)) (car (string-arg fmt))))
           (repl st1 "BUILT_IN_PUTS" (list lit))]
          [else (no)])]
       [(equal? s #"%s\n") (if (ptr-arg? arg) (repl st "BUILT_IN_PUTS" (list arg)) (no))]
       [(equal? s #"%c") (if (int-arg? arg) (repl st "BUILT_IN_PUTCHAR" (list arg)) (no))]
       [else (no)])]
    [(and (equal? code "BUILT_IN_FPUTS") (= n 2))
     (define s (c-getstr (first args)))
     (cond
       [(not s) (no)]
       [(zero? (bytes-length s)) (nop)]
       [(= (bytes-length s) 1)
        (repl st "BUILT_IN_FPUTC" (list (build-int-cst st (integer-type st) (char-value (bytes-ref s 0))) (second args)))]
       [(optimize-for-size? fndecl) (no)]
       [else
        ;; the length: c_strlen's ssizetype, converted to size_t from GCC 13 on
        (define-values (len-t st1) (if (>= (gcc-major-version st) 15) (values (size-type st) st) (ssizetype st)))
        (repl st1 "BUILT_IN_FWRITE" (list (first args) (build-int-cst st1 (sizetype st1) 1)
                                          (build-int-cst st1 len-t (bytes-length s)) (second args)))])]
    [else (no)]))

;; ------------------------------------------------------------
;; strcpy / strncpy and their _chk forms (gimple-fold.cc, 12.5 and 15.2:
;; GCC 15's bail-outs for a call without a VDEF apply only in SSA form, and
;; these folds run in lowering).  c_strlen / get_maxval_strlen see constant
;; strings only (no SSA definitions yet) and known_lower constants only.
;; The replacement keeps the lhs (replace_call_with_call_and_fold) and is
;; folded in turn; replace_call_with_value gives `lhs = DEST' or nothing.
;; ------------------------------------------------------------
(define m64 (sub1 (expt 2 64)))
(define (repl/lhs st fndecl g code args)
  (let*-values ([(c st) (build-builtin-call st g code args)])
    (define c* (gcall (gcall-loc c) (gcall-flags c) (gcall-lhs g) (gcall-fn c) (gcall-args c) (gcall-fntype c) #f 0))
    (let-values ([(r st) (fold-builtin-call st fndecl c*)])
      (values (or r (list c*)) st))))
(define (repl-value st g v)
  (values (list (if (gcall-lhs g) (gassign (gcall-loc g) (gcall-flags g) (gcall-lhs g) (tree-code v) v #f #f) (gimple-build-nop))) st))
(define (size-all-ones? t) (let ([v (int-value t)]) (and v (= (bitwise-and v m64) m64))))
(define (cst-u t) (let ([v (int-value t)]) (and v (bitwise-and v m64))))

;; gimple_fold_builtin_stxcpy_chk: __st{r,p}cpy_chk (DEST, SRC, SIZE)
(define (fold-stxcpy-chk st fndecl g code)
  (define args (pvector->list (gcall-args g)))
  (define dest (first args)) (define src (second args)) (define size (third args))
  (define ignore? (not (gcall-lhs g)))
  (define stp? (equal? code "BUILT_IN_STPCPY_CHK"))
  (cond
    [(and (not stp?) (equal? src dest)) (repl-value st g dest)]
    [else
     (define s (c-getstr src))
     (define len (and s (bytes-length s)))
     (define sz (cst-u size))
     (cond
       ;; known_lower (strict) of c_strlen or the maximal length
       [(and (not (size-all-ones? size)) (not (and len sz (< len sz))))
        (cond
          [stp? (if ignore? (repl/lhs st fndecl g "BUILT_IN_STRCPY_CHK" (list dest src size)) (values #f st))]
          [(not len) (values #f st)]
          ;; a length not provably below SIZE: __memcpy_chk (DEST, SRC, LEN + 1, SIZE)
          [else (repl/lhs st fndecl g "BUILT_IN_MEMCPY_CHK" (list dest src (build-int-cst st (size-type st) (add1 len)) size))])]
       [else (repl/lhs st fndecl g (if (and stp? (not ignore?)) "BUILT_IN_STPCPY" "BUILT_IN_STRCPY") (list dest src))])]))

;; gimple_fold_builtin_stxncpy_chk: __st{r,p}ncpy_chk (DEST, SRC, LEN, SIZE)
(define (fold-stxncpy-chk st fndecl g code)
  (define args (pvector->list (gcall-args g)))
  (define dest (first args)) (define src (second args)) (define len (third args)) (define size (fourth args))
  (define ignore? (not (gcall-lhs g)))
  (define stp? (equal? code "BUILT_IN_STPNCPY_CHK"))
  (define lv (cst-u len)) (define sz (cst-u size))
  (cond
    ;; known_lower (not strict) of LEN (get_maxval_strlen SRK_INT_VALUE: LEN itself)
    [(and (not (size-all-ones? size)) (not (and lv sz (<= lv sz))))
     (if (and stp? ignore?) (repl/lhs st fndecl g "BUILT_IN_STRNCPY_CHK" (list dest src len size)) (values #f st))]
    [else (repl/lhs st fndecl g (if (and stp? (not ignore?)) "BUILT_IN_STPNCPY" "BUILT_IN_STRNCPY") (list dest src len))]))

;; gimple_fold_builtin_strcpy: SRC equal to DEST gives DEST; a constant
;; string of length L becomes memcpy (DEST, SRC, L + 1) unless the function
;; is optimized for size
(define (fold-strcpy st fndecl g)
  (define args (pvector->list (gcall-args g)))
  (define dest (first args)) (define src (second args))
  (cond
    [(equal? src dest) (repl-value st g dest)]
    [(optimize-for-size? fndecl) (values #f st)]
    [else
     (define s (c-getstr src))
     (if s
         (repl/lhs st fndecl g "BUILT_IN_MEMCPY" (list dest src (build-int-cst st (size-type st) (add1 (bytes-length s)))))
         (values #f st))]))

;; gimple_fold_builtin_strncpy: a zero LEN gives DEST; a constant LEN at most
;; the constant string's size (with its NUL) becomes memcpy (DEST, SRC, LEN)
(define (fold-strncpy st fndecl g)
  (define args (pvector->list (gcall-args g)))
  (define dest (first args)) (define src (second args)) (define len (third args))
  (define lv (int-value len))
  (cond
    [(and lv (zero? lv)) (repl-value st g dest)]
    [(not lv) (values #f st)]
    [else
     (define s (c-getstr src))
     (cond
       [(not s) (values #f st)]
       [(< (add1 (bytes-length s)) lv) (values #f st)]
       [else (repl/lhs st fndecl g "BUILT_IN_MEMCPY" (list dest src (build-int-cst st (size-type st) lv)))])]))

;; gimple_fold_builtin_snprintf_chk (fold_stmt, 12.5 and 15.2):
;; __builtin___snprintf_chk (dest, len, flag, size, fmt, ...) becomes
;; __builtin_snprintf (dest, len, fmt, ...) when size is -1 or len <= size
;; (constants; get_maxval_strlen's ranges are not ported) and flag is 0
;; or the format has no `%' other than "%s".  The statement keeps its lhs,
;; location and virtual operands.  -> (values (or #f gcall) st)
(define (fold-snprintf-chk st g #:late? [late? #t])
  (define d (and (gcall? g) (gcall-fndecl g)))
  (define args (and d (pvector->list (gcall-args g))))
  (define (icst-v t) (and t (eq? (tree-code t) 'integer_cst) (tree-attr t 'value)))
  (cond
    [(and d (equal? (builtin-code d) "BUILT_IN_SNPRINTF_CHK") (>= (length args) 5))
     (define dest (first args)) (define len (second args)) (define flag (third args))
     (define size (fourth args)) (define fmt (fifth args))
     (define lv (icst-v len)) (define sv (icst-v size))
     (define size-ok? (or (eqv? sv -1) (and sv (type-unsigned? st size) (= sv (sub1 (expt 2 64))))
                          (and lv sv (<= lv sv))))
     (define flag-ok?
       (or (eqv? (icst-v flag) 0)
           (let ([s (c-getstr fmt)]) (and s (or (not (has-percent? s)) (equal? s #"%s"))))))
     (cond
       [(and size-ok? flag-ok?)
        (let*-values ([(fd st) (builtin-decl st "BUILT_IN_SNPRINTF" #:late? late?)]
                      [(fnptr st) (pointer-to st (tree-type fd))])
          (values (gcall (gcall-loc g) (gcall-flags g) (gcall-lhs g)
                         (make-tree 'addr_expr #:type fnptr #:ops (list fd) #:attrs (list (cons 'constant #t)))
                         (list->pvector (append (list dest len fmt) (list-tail args 5)))
                         (tree-type fd) #f (gcall-ecf g))
                  st))]
       [else (values #f st)])]
    [else (values #f st)]))
(define (type-unsigned? st t) (and (tree-type t) (type-attr st (tree-type t) 'unsigned #f)))

;; gimple_fold_builtin_snprintf / gimple_fold_builtin_sprintf, the case of
;; a format without `%' (try_simplify_call after the printf pass): the
;; call becomes strcpy (dest, fmt) -- for snprintf only when strlen (fmt)
;; < the constant size and there is no further argument -- plus
;; `lhs = strlen (fmt)' when the value is used; strcpy of a constant
;; string then folds to memcpy (dest, fmt, len + 1)
;; (gimple_fold_builtin_strcpy).  The copy takes the call's location and
;; virtual operands (gsi_replace_with_seq_vops).  Not ported: the "%s"
;; cases.  -> (values (or #f (listof gimple)) st)
(define (fold-sprintf-to-copy st fndecl g)
  (define code (builtin-code (gcall-fndecl g)))
  (define args (pvector->list (gcall-args g)))
  (define snprintf? (equal? code "BUILT_IN_SNPRINTF"))
  (define-values (dest size fmt rest)
    (cond
      [(and snprintf? (>= (length args) 3)) (values (first args) (second args) (third args) (list-tail args 3))]
      [(and (equal? code "BUILT_IN_SPRINTF") (>= (length args) 2)) (values (first args) #f (second args) (list-tail args 2))]
      [else (values #f #f #f #f)]))
  (define s (and fmt (c-getstr fmt)))
  (define len (and s (bytes-length s)))
  (cond
    [(or (not s) (has-percent? s) (pair? rest)) (values #f st)]
    [(and snprintf? (not (and (eq? (tree-code size) 'integer_cst) (< len (tree-attr size 'value))))) (values #f st)]
    [(optimize-for-size? fndecl) (values #f st)]
    [else
     (define lhs (gcall-lhs g))
     (let*-values ([(d st) (builtin-decl st "BUILT_IN_MEMCPY" #:late? #t)]
                   [(fnptr st) (pointer-to st (tree-type d))])
       (define copy (gcall (gcall-loc g) (gcall-flags g) #f
                           (make-tree 'addr_expr #:type fnptr #:ops (list d) #:attrs (list (cons 'constant #t)))
                           (list->pvector (list dest fmt (build-int-cst st (size-type st) (add1 len))))
                           (tree-type d) #f 0))
       ;; replace_call_with_call_and_fold: the memcpy is folded in turn
       (define-values (folded st1) (fold-memcpy st copy))
       (define copies (or folded (list copy)))
       (values (if lhs
                   (append copies (list (gassign (gcall-loc g) (hasheq) lhs 'integer_cst (build-int-cst st1 (tree-type lhs) len) #f #f)))
                   copies)
               st1))]))

;; ------------------------------------------------------------
;; __builtin_object_size (PTR, OST) of an ADDR_EXPR (object-size.rkt:
;; addr_object_size), the unknown size as -1 (types 0, 1) or 0 (2, 3)
;; ------------------------------------------------------------
(define (int-value t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst) (integer-cst-value t)))

(define (addr-object-size st ptr ost)
  (define-values (_ok s) (compute-builtin-object-size st ptr ost))
  (if (= s M64) -1 s))

;; fold_stmt on a call of __builtin_object_size /
;; __builtin_dynamic_object_size (gimple_fold_builtin's default case:
;; fold_call_stmt -> fold_builtin_object_size, 12.5 and 15.2): an
;; ADDR_EXPR argument (one propagated into the call) with a constant
;; type 0..3 folds to its size, unknown sizes included
;; (replace_call_with_value: `lhs = size', a GIMPLE_NOP without lhs).
;; An SSA pointer is left for the objsz pass.  -> gimple or #f
(define (fold-object-size-call st g)
  (define c (object-size-value st g values))
  (and c (if (gcall-lhs g)
             (gassign (gcall-loc g) (gcall-flags g) (gcall-lhs g) 'integer_cst c #f #f)
             (gimple-build-nop))))

;; the same fold on the arguments valueized (gimple_fold_stmt_to_constant_1's
;; GIMPLE_CALL case: fold_builtin_call_array): integer_cst or #f
(define (object-size-value st g valueize)
  (define d (and (gcall? g) (gcall-fndecl g)))
  (define args (and d (gcall-args g)))
  (define (v t) (if (and (Tree? t) (eq? (tree-code t) 'ssa_name)) (or (valueize t) t) t))
  (and d (member (tree-attr d 'built-in #f) '("BUILT_IN_OBJECT_SIZE" "BUILT_IN_DYNAMIC_OBJECT_SIZE"))
       (= (pvector-length args) 2)
       (let ([p (v (pvector-ref args 0))] [o (v (pvector-ref args 1))])
         (and (Tree? p) (eq? (tree-code p) 'addr_expr)
              (Tree? o) (eq? (tree-code o) 'integer_cst) (<= 0 (integer-cst-value o) 3)
              (build-int-cst st (let ([l (gcall-lhs g)]) (if l (tree-type l) (type-type st (gcall-fntype g)))) (addr-object-size st p (integer-cst-value o)))))))

;; ------------------------------------------------------------
;; gimple_fold_builtin_memory_op for BUILT_IN_MEMCPY with a constant
;; length (12.5 and 15.2), the aggregate copy path: the pointee types of
;; DEST and SRC (an array whose size is not LEN stands for its element
;; type); the access type is the destination's when DEST is the address
;; of a declaration component of that size and alignment, else the
;; source's under the same conditions; the copy is then
;;   MEM <unsigned char[LEN]> [(char * {ref-all})DEST]
;;     = MEM <unsigned char[LEN]> [(char * {ref-all})SRC];
;; with the call's virtual operands, followed by `lhs = DEST' when the
;; result is used.  get_pointer_alignment: a STRING_CST as in CCP
;; (aarch64 constant_alignment), a declaration its type's alignment
;; (DECL_ALIGN is not in the dump), anything else BITS_PER_UNIT.
;; Not ported (the call stays): a zero or variable length, SRC equal to
;; DEST, the inline load/store of a power-of-two length up to MOVE_MAX
;; (16) when SRC is not a string of known length, GCC 15's
;; optimize_memcpy_to_memset, float / boolean / enumeral access types,
;; under-aligned sides, an access type that is a register type (the
;; scalar copy), the alloca string case, check_bounds_or_overlap.
;; -> (values (or #f (listof gimple)) st)
;; ------------------------------------------------------------
(define MOVE-MAX 16)                      ; aarch64.h: UNITS_PER_WORD * 2

(define (find-type* st pred)
  (for/first ([p (in-list (intmap->literal-datum (GS-types st)))] #:when (pred (car p) (cdr p))) (car p)))

(define (plain-int-type st name prec uns)
  (define found
    (find-type* st (lambda (u t) (and (eq? (tree-code t) 'integer_type)
                                      (equal? (type-name-string* st t) name)
                                      (eqv? (tree-attr t 'precision #f) prec)
                                      (zero? (tree-attr t 'quals 0)) (not (tree-attr t 'main-variant #f))))))
  (cond
    [found (values found st)]
    [else
     (let/st st ([uid (fresh-type-uid st)])
       (add-type st (make-tree 'integer_type
                               #:attrs (list (cons 'uid uid) (cons 'canonical-uid uid)
                                             (cons 'name (make-tree 'identifier_node #:attrs (list (cons 'id name))))
                                             (cons 'quals 0) (cons 'align prec) (cons 'mode "QI")
                                             (cons 'precision prec) (cons 'unsigned uns)
                                             (cons 'size (build-int-cst st (sizetype st) prec))
                                             (cons 'size-unit (build-int-cst st (sizetype st) (quotient prec 8)))))))]))
(define (type-name-string* st t)
  (define n (tree-attr t 'name #f))
  (cond
    [(not n) #f]
    [(eq? (tree-code n) 'identifier_node) (tree-attr n 'id #f)]
    [(eq? (tree-code n) 'type_decl) (let ([i (tree-attr n 'name #f)]) (and i (Tree? i) (tree-attr i 'id #f)))]
    [else #f]))

;; build_pointer_type_for_mode (char_type_node, ptr_mode, true)
(define (ref-all-char-pointer st)
  (let/st st ([ch (plain-int-type st "char" 8 #f)])
    (define found (find-type* st (lambda (u t) (and (eq? (tree-code t) 'pointer_type) (eqv? (tree-type t) ch)
                                                    (tree-attr t 'ref-all #f)))))
    (cond
      [found (values found st)]
      [else
       (let/st st ([uid (fresh-type-uid st)])
         (add-type st (make-tree 'pointer_type #:type ch
                                 #:attrs (list (cons 'uid uid) (cons 'canonical-uid uid) (cons 'name #f) (cons 'quals 0)
                                               (cons 'align 64) (cons 'mode "DI") (cons 'ref-all #t)
                                               (cons 'size (build-int-cst st (sizetype st) 64))
                                               (cons 'size-unit (build-int-cst st (sizetype st) 8))))))])))

;; build_array_type_nelts (unsigned_char_type_node, N)
(define (uchar-array-type st n) (byte-array-type st "unsigned char" #t n))
;; build_array_type_nelts (char_type_node, N)
(define (char-array-type st n) (byte-array-type st "char" #f n))
(define (byte-array-type st name uns n)
  (let/st st ([uc (plain-int-type st name 8 uns)])
    (define found
      (find-type* st (lambda (u t) (and (eq? (tree-code t) 'array_type) (eqv? (tree-type t) uc)
                                        (zero? (tree-attr t 'quals 0)) (not (tree-attr t 'main-variant #f))
                                        (eqv? (int-value (tree-attr t 'size-unit #f)) n)))))
    (cond
      [found (values found st)]
      [else
       (let*-values ([(duid st) (fresh-type-uid st)]
                     [(sz) (sizetype st)]
                     [(_d st) (add-type st (make-tree 'integer_type #:type sz
                                                      #:attrs (list (cons 'uid duid) (cons 'canonical-uid duid) (cons 'name #f)
                                                                    (cons 'quals 0) (cons 'align 64) (cons 'mode "DI")
                                                                    (cons 'precision 64) (cons 'unsigned #t)
                                                                    (cons 'min (build-int-cst st sz 0))
                                                                    (cons 'max (build-int-cst st sz (sub1 n)))
                                                                    (cons 'size (build-int-cst st sz 64))
                                                                    (cons 'size-unit (build-int-cst st sz 8)))))]
                     [(uid st) (fresh-type-uid st)])
         (add-type st (make-tree 'array_type #:type uc
                                 #:attrs (list (cons 'uid uid) (cons 'canonical-uid uid) (cons 'name #f) (cons 'quals 0)
                                               (cons 'align 8) (cons 'addressable #f) (cons 'string-flag #f)
                                               (cons 'mode (case n [(1) "QI"] [(2) "HI"] [(4) "SI"] [(8) "DI"] [(16) "TI"] [else "BLK"]))
                                               (cons 'size (build-int-cst st sz (* 8 n)))
                                               (cons 'size-unit (build-int-cst st sz n))
                                               (cons 'domain duid)))))])))

(define (pointer-align-bits st p)
  (cond
    [(eq? (tree-code p) 'addr_expr)
     (define o (tree-operand p 0))
     (cond
       [(eq? (tree-code o) 'string_cst) (max (or (type-attr st (tree-type o) 'align #f) 8) 64)]
       [(decl-p st o) (or (type-attr st (tree-type o) 'align #f) 8)]
       [else 8])]
    [else 8]))

;; var_decl_component_p
(define (var-decl-component? st t)
  (define inner (let loop ([x t]) (if (handled-component-p x) (loop (tree-operand x 0)) x)))
  (or (decl-p st inner)
      (and (eq? (tree-code inner) 'mem_ref) (eq? (tree-code (tree-operand inner 0)) 'addr_expr))))

(define (fold-memcpy st g)
  (define args (gcall-args g))
  (define n (pvector-length args))
  (define dest (and (= n 3) (pvector-ref args 0)))
  (define src (and (= n 3) (pvector-ref args 1)))
  (define len (and (= n 3) (int-value (pvector-ref args 2))))
  (define (pointee t) (and (pointer-type-p st (tree-type t)) (type-type st (tree-type t))))
  (define (size-unit ty) (and ty (int-value (type-attr st ty 'size-unit #f))))
  (define (align ty) (or (type-attr st ty 'align #f) 8))
  (define (narrow ty) (if (and ty (eq? (type-code st ty) 'array_type) (not (eqv? (size-unit ty) len))) (type-type st ty) ty))
  (define (pow2? k) (and (> k 0) (zero? (bitwise-and k (sub1 k)))))
  (define srcstr (and src (c-getstr src)))
  (cond
    [(not (and len (> len 0) (pointee src) (pointee dest))) (values #f st)]
    [(and (eq? (tree-code src) (tree-code dest)) (equal? src dest)) (values #f st)]
    [(and (<= len MOVE-MAX) (not srcstr) (pow2? len)) (values #f st)]
    [(and (>= (gcc-major-version st) 15) (eq? (tree-code src) 'addr_expr) (eq? (tree-code dest) 'addr_expr)
          (let ([p (string-arg src)])
            (and p (let ([b (string-cst-bytes (car p))])
                     (and (<= (+ (cdr p) len) (bytes-length b))
                          (for/and ([i (in-range (cdr p) (+ (cdr p) len))]) (zero? (bytes-ref b i))))))))
     (values #f st)]
    [else
     (define srctype (narrow (pointee src)))
     (define desttype (narrow (pointee dest)))
     (define (odd-type? ty) (memq (type-code st ty) '(real_type boolean_type enumeral_type)))
     (cond
       [(or (type-attr st srctype 'addressable #f) (type-attr st desttype 'addressable #f)
            (odd-type? srctype) (odd-type? desttype))
        (values #f st)]
       [else
        (define src-align (pointer-align-bits st src))
        (define dest-align (pointer-align-bits st dest))
        (define dest-ok
          (and (eq? (tree-code dest) 'addr_expr) (var-decl-component? st (tree-operand dest 0))
               (eqv? (size-unit desttype) len) (>= dest-align (align desttype))
               (or (is-gimple-reg-type st desttype) (>= src-align (align desttype)))))
        (define src-ok
          (and (not dest-ok) (eq? (tree-code src) 'addr_expr) (var-decl-component? st (tree-operand src 0))
               (eqv? (size-unit srctype) len) (>= src-align (align srctype))
               (or (is-gimple-reg-type st srctype) (>= dest-align (align srctype)))))
        (define access (cond [dest-ok desttype] [src-ok srctype] [else #f]))
        (cond
          [(not access) (values #f st)]
          [(and dest-ok (< src-align (align desttype))) (values #f st)]
          [(and src-ok (< dest-align (align srctype))) (values #f st)]
          [(is-gimple-reg-type st access) (values #f st)]
          [else
           (let*-values ([(arr st) (uchar-array-type st len)]
                         [(rp st) (ref-all-char-pointer st)])
             (define off0 (build-int-cst st rp 0))
             (define srcvar (fold-build-mem-ref st arr src off0))
             (define destvar (fold-build-mem-ref st arr dest off0))
             (define copy (gassign (gcall-loc g) (gcall-flags g) destvar 'mem_ref srcvar #f #f))
             (define lhs (gcall-lhs g))
             (values (if lhs
                         (list copy (gassign (gcall-loc g) (hasheq) lhs (tree-code dest) dest #f #f))
                         (list copy))
                     st))])])]))

;; gimple_fold_builtin_memory_chk (12.5 and 15.2; 15.2's missing-VDEF
;; bail-out is not modelled) for BUILT_IN_MEMCPY_CHK, BUILT_IN_MEMMOVE_CHK
;; and BUILT_IN_MEMSET_CHK: when SIZE is all ones or the constant LEN is at
;; most the constant SIZE (known_lower on constants), the call becomes
;; memcpy / memmove / memset (DEST, SRC, LEN) with the same lhs, folded in
;; turn (replace_call_with_call_and_fold: memcpy's aggregate copy, memset's
;; store; memmove is not folded further).  The replacement folded at once
;; never becomes a call: its declaration (and cgraph node) is created only
;; when the call stays.  LATE?: the fold runs in an optimizer pass.  Not
;; ported: SRC equal to DEST, __mempcpy_chk, ranges of SSA lengths,
;; get_maxval_strlen.
(define memory-chk-targets
  (hash "BUILT_IN_MEMCPY_CHK" "BUILT_IN_MEMCPY" "BUILT_IN_MEMMOVE_CHK" "BUILT_IN_MEMMOVE"
        "BUILT_IN_MEMSET_CHK" "BUILT_IN_MEMSET"))
(define (fold-memory-chk st g #:late? [late? #f])
  (define args (gcall-args g))
  (define m64 (sub1 (expt 2 64)))
  (define target (hash-ref memory-chk-targets (or (builtin-code (gcall-fndecl g)) "") #f))
  (cond
    [(not (and target (= (pvector-length args) 4))) (values #f st)]
    [else
     (define dest (pvector-ref args 0)) (define src (pvector-ref args 1))
     (define len (int-value (pvector-ref args 2)))
     (define sz (let ([v (int-value (pvector-ref args 3))]) (and v (bitwise-and v m64))))
     (cond
       [(and (not (equal? target "BUILT_IN_MEMSET")) (equal? dest src)) (values #f st)]
       ;; integer_all_onesp (SIZE) or known_lower (LEN, SIZE)
       ;; (get_maxval_strlen SRK_INT_VALUE of LEN is not ported)
       [(or (eqv? sz m64) (known-lower? st (pvector-ref args 2) (pvector-ref args 3)))
        (define probe (gcall (gcall-loc g) (gcall-flags g) (gcall-lhs g) (gcall-fn g)
                             (list->pvector (list dest src (pvector-ref args 2))) (gcall-fntype g) #f 0))
        (define-values (r st1)
          (case target
            [("BUILT_IN_MEMCPY") (fold-memcpy st probe)]
            [("BUILT_IN_MEMSET") (fold-memset st probe)]
            [else (values #f st)]))
        (cond
          [r (values r st1)]
          [else
           (let*-values ([(c st) (build-builtin-call st g target (list dest src (pvector-ref args 2)) #:late? late?)])
             (values (list (gcall (gcall-loc c) (gcall-flags c) (gcall-lhs g) (gcall-fn c) (gcall-args c) (gcall-fntype c) #f 0))
                     st))])]
       [else (values #f st)])]))
(define (fold-memcpy-chk st g) (fold-memory-chk st g))

;; get_range's bounds of an SSA name: (st fndecl name) -> (cons lo hi) or
;; #f; opt/range-info.rkt installs it (gimple_range_global as a VR_RANGE)
(define range-bounds-hook (box #f))

;; known_lower (gimple-fold.cc): LEN's upper bound at most SIZE's lower
;; bound (unsigned), each from get_range (tree-ssa-strlen.cc): a constant,
;; or an SSA name's global range (get_range_query without a ranger:
;; SSA_NAME_RANGE_INFO) when it is a VR_RANGE (get_legacy_range: not
;; varying, undefined or an anti-range)
(define (known-lower? st len size)
  (define (bounds t)
    (cond
      [(int-value t) => (lambda (v) (cons v v))]
      [(and (Tree? t) (eq? (tree-code t) 'ssa_name) (GS-fndecl st) (integral-type-p st (tree-type t)) (unbox range-bounds-hook))
       ((unbox range-bounds-hook) st (GS-fndecl st) t)]
      [else #f]))
  (define (u v t) (let ([p (or (and (Tree? t) (type-attr st (tree-type t) 'precision #f)) 64)]) (bitwise-and v (sub1 (expt 2 p)))))
  (define lb (and len (bounds len)))
  (define sb (and size (bounds size)))
  (and lb sb (<= (u (cdr lb) len) (u (car sb) size))))

;; gimple_fold_builtin_memset (12.5 and 15.2; 15.2's missing-VDEF bail-out
;; is not modelled): a zero LEN gives DEST; a constant byte C stored over
;; the whole of a declaration component of integral or pointer element
;; type, LEN equal to that type's size (at most 8) and to the destination's
;; alignment in bytes, becomes MEM <T> [(void *)DEST] = C replicated, with
;; the call's virtual operands (then lhs = DEST when the result is used).
;; A type without its mode's precision (_Bool) stores through the unsigned
;; integer type of its mode.  -> (values (or #f (listof gimple)) st)
(define (fold-memset st g)
  (define args (gcall-args g))
  (define dest (and (= (pvector-length args) 3) (pvector-ref args 0)))
  (define c (and dest (pvector-ref args 1)))
  (define len (and dest (int-value (pvector-ref args 2))))
  (define lhs (gcall-lhs g))
  (cond
    [(not len) (values #f st)]
    [(zero? len)
     (values (list (if lhs (gassign (gcall-loc g) (gcall-flags g) lhs (tree-code dest) dest #f #f) (gimple-build-nop))) st)]
    [(not (eq? (tree-code c) 'integer_cst)) (values #f st)]
    [(not (eq? (tree-code dest) 'addr_expr)) (values #f st)]
    [else
     (define var (tree-operand dest 0))
     (define et0 (let ([t (tree-type var)]) (if (eq? (type-code st t) 'array_type) (type-type st t) t)))
     (define (int-or-ptr? t) (memq (type-code st t) '(integer_type enumeral_type boolean_type pointer_type reference_type)))
     (define size (int-value (type-attr st et0 'size-unit #f)))
     (cond
       [(or (tree-this-volatile var) (not (int-or-ptr? et0)) (not (var-decl-component? st var))
            (not (eqv? size len)) (< (quotient (pointer-align-bits st dest) 8) len) (> len 8))
        (values #f st)]
       [else
        (define prec (type-attr st et0 'precision #f))
        (let*-values ([(et st) (cond
                                 [(or (not prec) (= prec (* 8 size))) (values et0 st)]
                                 [(= size 1) (plain-int-type st "unsigned char" 8 #t)]
                                 [else (values #f st)])])
          (cond
            [(not et) (values #f st)]
            [else
             (define b (bitwise-and (integer-cst-value c) #xff))
             (define cval (for/fold ([v 0]) ([_ (in-range len)]) (bitwise-ior (arithmetic-shift v 8) b)))
             (define ref (fold-build-mem-ref st et dest (build-int-cst st (ptr-type st) 0)))
             (define store (gassign (gcall-loc g) (gcall-flags g) ref 'integer_cst (build-int-cst st et cval) #f #f))
             (values (if lhs (list store (gassign (gcall-loc g) (hasheq) lhs (tree-code dest) dest #f #f)) (list store)) st)]))])]))

;; get_range_strlen_tree failing on a non-SSA operand T (pointer-valued
;; loads only; the other forms are taken as not failing)
(define (strlen-tree-fails? st t)
  (define (array-type? ty) (eq? (type-code st ty) 'array_type))
  (case (tree-code t)
    [(mem_ref)
     (not (and (array-type? (tree-type t))
               (eq? (type-code st (type-type st (tree-type t))) 'integer_type)
               (eq? (tree-code (tree-operand t 0)) 'addr_expr)))]
    [(component_ref) (not (array-type? (tree-type (tree-operand t 1))))]
    [(array_ref)
     (define ot (let loop ([ty (tree-type (tree-operand t 0))])
                  (if (and (array-type? ty) (array-type? (type-type st ty))) (loop (type-type st ty)) ty)))
     (not (and (array-type? ot) (integral-type-p st (type-type st ot))))]
    [(var_decl parm_decl) (not (array-type? (tree-type t)))]
    [else #f]))
