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
         (only-in "gimple-fold.rkt" array-ref-low-bound array-ref-element-size))

(provide fold-builtin-call fold-snprintf-chk fold-sprintf-to-copy c-getstr string-arg
         addr-object-size fold-object-size-call object-size-value)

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
        "BUILT_IN_MEMCPY"  '("memcpy" ptr (ptr ptr size) ("nothrow" "leaf" "nonnull"))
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

;; gimple_build_call (fn, args) taking G's location (replace_call_with_call_and_fold)
(define (build-builtin-call st g code args)
  (let*-values ([(d st) (builtin-decl st code)]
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
    [(equal? code "BUILT_IN_SNPRINTF_CHK")
     (define-values (r st1) (fold-snprintf-chk st g #:late? #f))
     (if r (values (list r) st1) (no))]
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
       (values (if lhs
                   (list copy (gassign (gcall-loc g) (hasheq) lhs 'integer_cst (build-int-cst st (tree-type lhs) len) #f #f))
                   (list copy))
               st))]))

;; ------------------------------------------------------------
;; compute_builtin_object_size on an ADDR_EXPR (addr_object_size,
;; tree-object-size.cc, same in 12.5 and 15.2): the value of
;; __builtin_object_size (ptr, ost), size_unknown (-1 for types 0 and 1,
;; 0 for 2 and 3) when it cannot be determined.  The base is a decl
;; (DECL_SIZE_UNIT), a STRING_CST (its type's size) or a MEM_REF of an
;; ADDR_EXPR (the inner address's size for the type without the subobject
;; bit, less the offset); the subobject types (ost & 1) narrow to the
;; innermost COMPONENT_REF / BIT_FIELD_REF / ARRAY_REF operand whose type
;; size is known and not larger than the base.  The offset of the
;; address within that object is compute_object_offset (constant
;; indices), the size size_for_offset.  Not ported: decl_init_size (the
;; initializer size of a struct with a flexible array member), the
;; flexible array member walk for a subobject of a MEM_REF base (the base
;; is used), dynamic sizes (OST_DYNAMIC: constant sizes only).
;; ------------------------------------------------------------
(define offset-limit (sub1 (expt 2 63)))         ; init_offset_limit: SIZE_MAX / 2

(define (size-unknown ost) (if (< (bitwise-and ost 3) 2) -1 0))

;; size_for_offset without WHOLESIZE: the offset is a sizetype value
(define (size-for-offset sz off)
  (cond
    [(zero? off) sz]
    [(or (< off 0) (> off offset-limit)) 0]
    [else (- (max sz off) off)]))

(define (int-value t) (and t (Tree? t) (eq? (tree-code t) 'integer_cst) (integer-cst-value t)))

;; compute_object_offset: the byte offset of EXPR within VAR, or #f
(define (compute-object-offset st expr var)
  (cond
    [(eq? expr var) 0]
    [else
     (define (base) (compute-object-offset st (tree-operand expr 0) var))
     (case (tree-code expr)
       [(component_ref)
        (define b (base))
        (define f (tree-operand expr 1))
        (define fo (int-value (tree-attr f 'offset #f)))
        (define bo (int-value (tree-attr f 'bit-offset #f)))
        (and b fo bo (+ b fo (quotient bo 8)))]
       [(realpart_expr nop_expr convert_expr view_convert_expr non_lvalue_expr) (base)]
       [(imagpart_expr)
        (define b (base))
        (define u (int-value (type-attr st (tree-type expr) 'size-unit #f)))
        (and b u (+ b u))]
       [(array_ref)
        (define b (base))
        (define idx (int-value (tree-operand expr 1)))
        (define low (int-value (array-ref-low-bound st expr)))
        (define unit (int-value (array-ref-element-size st expr)))
        (and b idx low unit (+ b (* (- idx low) unit)))]
       [(mem_ref) (int-value (tree-operand expr 1))]
       [else #f])]))

(define (addr-object-size st ptr ost)
  (define ref (tree-operand ptr 0))
  (define pt-var (let loop ([v ref]) (if (handled-component-p v) (loop (tree-operand v 0)) v)))
  (define unknown (size-unknown ost))
  (define (valid? n) (and n (not (= n unknown))))
  (define pt-var-size
    (case (tree-code pt-var)
      [(mem_ref)
       (define a (tree-operand pt-var 0))
       (define sz (and (eq? (tree-code a) 'addr_expr) (addr-object-size st a (bitwise-and ost (bitwise-not 1)))))
       (define sz1 (and (valid? sz) (size-for-offset sz (int-value (tree-operand pt-var 1)))))
       (and (valid? sz1) (< sz1 offset-limit) sz1)]
      [(string_cst) (int-value (type-attr st (tree-type pt-var) 'size-unit #f))]
      [else (and (decl-p st pt-var) (int-value (tree-attr pt-var 'size-unit #f)))]))
  (define bytes
    (cond
      [(and pt-var-size (>= pt-var-size offset-limit)) #f]
      [(not (eq? pt-var ref))
       (define var
         (cond
           [(odd? ost)
            (define v0
              (let loop ([v ref])
                (if (or (eq? v pt-var)
                        (memq (tree-code v) '(bit_field_ref component_ref array_ref array_range_ref realpart_expr imagpart_expr)))
                    v
                    (loop (tree-operand v 0)))))
            (define v1 (if (and (not (eq? v0 pt-var)) (eq? (tree-code v0) 'array_ref)) (tree-operand v0 0) v0))
            (define vsz (int-value (type-attr st (tree-type v1) 'size-unit #f)))
            (cond
              [(or (not vsz) (and pt-var-size (< pt-var-size vsz))) pt-var]
              [(and (not (eq? v1 pt-var)) (eq? (tree-code pt-var) 'mem_ref)) pt-var]
              [else v1])]
           [else pt-var]))
       (define var-size (if (eq? var pt-var) pt-var-size (int-value (type-attr st (tree-type var) 'size-unit #f))))
       (define off (and var-size (compute-object-offset st ref var)))
       (and off (size-for-offset var-size off))]
      [else pt-var-size]))
  (if (valid? bytes) bytes unknown))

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
