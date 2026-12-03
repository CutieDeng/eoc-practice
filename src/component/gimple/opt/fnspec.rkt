#lang racket/base

;; ============================================================
;; opt: "fn spec" strings of calls (gcc/attr-fnspec.h, builtins.cc
;; builtin_fnspec, gimple.cc gimple_call_fnspec) and
;; builtin_safe_for_const_function_p (ipa-pure-const.cc)
;; ============================================================
;;
;; (call-fnspec st g) -> string, "" when unknown.  gimple_call_fnspec: an
;; internal call's internal_fn_fnspec (the port has none), the "fn spec"
;; attribute of the call's function type (the math built-ins' ".C" /
;; ".P" under -fmath-errno, from builtin-attrs.def ATTR_ERRNOCONST /
;; ATTR_ERRNOPURE; the import gives attribute names and printed values),
;; then builtin_fnspec
;; for a BUILT_IN_NORMAL callee (gimple_call_builtin_p; the argument
;; types are taken as compatible).  The C++ operator new / delete cases
;; are not reachable from C.
;;
;; builtin_fnspec is the same in 12.5 and 15.2 except that 15.2 adds
;; BUILT_IN_GOMP_REALLOC, BUILT_IN_OMP_GET_MAPPED_PTR, and "1cX " for
;; BUILT_IN_EXPECT / BUILT_IN_EXPECT_WITH_PROBABILITY.  The
;; transactional-memory builtins (-fgnu-tm) are not listed.
;;
;; The attr_fnspec queries take the string and an argument index; the
;; EAF bits are those of tree-core.h (GCC 12 and later).
;; ============================================================

(require "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "ssa-ops.rkt")

(provide builtin-code call-builtin-code builtin-fnspec call-fnspec
         fnspec-known? fnspec-arg-specified? fnspec-arg-used? fnspec-arg-direct?
         fnspec-arg-readonly? fnspec-arg-maybe-read? fnspec-arg-maybe-written?
         fnspec-arg-max-size-arg fnspec-arg-size-by-type? fnspec-arg-copied-to
         fnspec-arg-noescape? fnspec-returns-arg fnspec-returns-noalias?
         fnspec-global-memory-read? fnspec-global-memory-written? fnspec-errno-maybe-written?
         fnspec-arg-eaf-flags builtin-safe-for-const)

;; DECL_FUNCTION_CODE of a BUILT_IN_NORMAL decl ("BUILT_IN_FREE"), else #f
(define (builtin-code d)
  (define b (and d (tree-attr d 'built-in #f)))
  (and (string? b) (regexp-match? #rx"^BUILT_IN_" b) b))

(define alloca-codes '("BUILT_IN_ALLOCA" "BUILT_IN_ALLOCA_WITH_ALIGN" "BUILT_IN_ALLOCA_WITH_ALIGN_AND_MAX"))

(define (builtin-fnspec st code)
  (define major (gcc-major-version st))
  (define (in? . codes) (member code codes))
  (cond
    [(in? "BUILT_IN_STRCAT" "BUILT_IN_STRCAT_CHK") "1cW 1 "]
    [(in? "BUILT_IN_STRNCAT" "BUILT_IN_STRNCAT_CHK") "1cW 13"]
    [(in? "BUILT_IN_STRCPY" "BUILT_IN_STRCPY_CHK") "1cO 1 "]
    [(in? "BUILT_IN_STPCPY" "BUILT_IN_STPCPY_CHK") ".cO 1 "]
    [(in? "BUILT_IN_STRNCPY" "BUILT_IN_MEMCPY" "BUILT_IN_MEMMOVE" "BUILT_IN_TM_MEMCPY" "BUILT_IN_TM_MEMMOVE"
          "BUILT_IN_STRNCPY_CHK" "BUILT_IN_MEMCPY_CHK" "BUILT_IN_MEMMOVE_CHK")
     "1cO313"]
    [(in? "BUILT_IN_MEMPCPY" "BUILT_IN_MEMPCPY_CHK") ".cO313"]
    [(in? "BUILT_IN_STPNCPY" "BUILT_IN_STPNCPY_CHK") ".cO313"]
    [(in? "BUILT_IN_BCOPY") ".c23O3"]
    [(in? "BUILT_IN_BZERO") ".cO2"]
    [(in? "BUILT_IN_MEMCMP" "BUILT_IN_MEMCMP_EQ" "BUILT_IN_BCMP" "BUILT_IN_STRNCMP" "BUILT_IN_STRNCMP_EQ"
          "BUILT_IN_STRNCASECMP")
     ".cR3R3"]
    [(in? "BUILT_IN_INDEX" "BUILT_IN_RINDEX" "BUILT_IN_STRCHR" "BUILT_IN_STRLEN" "BUILT_IN_STRRCHR") ".cR "]
    [(in? "BUILT_IN_STRNLEN") ".cR2"]
    [(in? "BUILT_IN_STRDUP") "mCR "]
    [(in? "BUILT_IN_STRNDUP") "mCR2"]
    [(in? "BUILT_IN_MALLOC" "BUILT_IN_ALIGNED_ALLOC" "BUILT_IN_CALLOC" "BUILT_IN_GOMP_ALLOC") "mC"]
    [(member code alloca-codes) "mc"]
    [(in? "BUILT_IN_MEMCHR") ".cR3"]
    [(in? "BUILT_IN_STRSTR" "BUILT_IN_STRPBRK" "BUILT_IN_STRCASECMP" "BUILT_IN_STRCSPN" "BUILT_IN_STRSPN"
          "BUILT_IN_STRCMP" "BUILT_IN_STRCMP_EQ")
     ".cR R "]
    [(in? "BUILT_IN_STACK_RESTORE" "BUILT_IN_FREE" "BUILT_IN_GOMP_FREE") ".co "]
    [(in? "BUILT_IN_VA_END") ".cO "]
    [(in? "BUILT_IN_REALLOC") ".Cw "]
    [(and (>= major 15) (in? "BUILT_IN_GOMP_REALLOC")) ".Cw "]
    [(in? "BUILT_IN_GAMMA_R" "BUILT_IN_GAMMAF_R" "BUILT_IN_GAMMAL_R" "BUILT_IN_LGAMMA_R" "BUILT_IN_LGAMMAF_R"
          "BUILT_IN_LGAMMAL_R")
     ".C. Ot"]
    [(in? "BUILT_IN_FREXP" "BUILT_IN_FREXPF" "BUILT_IN_FREXPL" "BUILT_IN_MODF" "BUILT_IN_MODFF" "BUILT_IN_MODFL")
     ".c. Ot"]
    [(in? "BUILT_IN_REMQUO" "BUILT_IN_REMQUOF" "BUILT_IN_REMQUOL") ".c. . Ot"]
    [(in? "BUILT_IN_SINCOS" "BUILT_IN_SINCOSF" "BUILT_IN_SINCOSL") ".c. OtOt"]
    [(in? "BUILT_IN_MEMSET" "BUILT_IN_MEMSET_CHK" "BUILT_IN_TM_MEMSET") "1cO3"]
    [(in? "BUILT_IN_STACK_SAVE" "BUILT_IN_RETURN" "BUILT_IN_EH_POINTER" "BUILT_IN_EH_FILTER"
          "BUILT_IN_UNWIND_RESUME" "BUILT_IN_CXA_END_CLEANUP" "BUILT_IN_EH_COPY_VALUES" "BUILT_IN_FRAME_ADDRESS"
          "BUILT_IN_APPLY_ARGS" "BUILT_IN_ASAN_BEFORE_DYNAMIC_INIT" "BUILT_IN_ASAN_AFTER_DYNAMIC_INIT"
          "BUILT_IN_PREFETCH" "BUILT_IN_DWARF_CFA" "BUILT_IN_RETURN_ADDRESS")
     ".c"]
    [(in? "BUILT_IN_ASSUME_ALIGNED") "1cX "]
    [(and (>= major 15) (in? "BUILT_IN_EXPECT" "BUILT_IN_EXPECT_WITH_PROBABILITY")) "1cX "]
    [(in? "BUILT_IN_POSIX_MEMALIGN") ".cOt"]
    [(and (>= major 15) (in? "BUILT_IN_OMP_GET_MAPPED_PTR")) ". R "]
    [else ""]))

;; gimple_call_builtin_p (STMT, BUILT_IN_NORMAL): the callee's code when
;; the call passes gimple_builtin_call_types_compatible_p.  The explicit
;; builtin's type is not in the dump; the declaration's type stands for it.
;; GCC 12's fputs -> fwrite fold passes the length as ssizetype, so that
;; call is not a builtin call (15.2 converts it to size_t)
(define (call-builtin-code st g)
  (define d (call-fndecl g))
  (define code (builtin-code d))
  (and code (call-types-compatible? st g d) code))
(define (call-types-compatible? st g d)
  (define fty (tree-type d))
  (define lhs (gcall-lhs g))
  (and (or (not lhs) (useless-type-conversion-p st (tree-type lhs) (type-type st fty)))
       (let loop ([targs (type-attr st fty 'arg-types #f)] [args (pvector->list (gcall-args g))])
         (cond
           [(null? args) (or (not targs) (void-type-p st (tree-attr targs 'value)))]
           [(not targs) #t]                                  ; variadic arguments follow
           [(useless-type-conversion-p st (tree-attr targs 'value) (tree-type (car args)))
            (loop (tree-attr targs 'chain #f) (cdr args))]
           [else #f]))))

;; gimple_call_fnspec
(define (call-fnspec st g)
  (cond
    [(gcall-internal? g) ""]
    [(type-fnspec st (gcall-fntype g)) => values]
    [else
     (define code (call-builtin-code st g))
     (if code (builtin-fnspec st code) "")]))
;; the "fn spec" attribute of a function type: its string argument (the
;; import gives the printed value, "\".C\"")
(define (type-fnspec st ft)
  (define names (let ([a (and ft (type-attr st ft 'attributes #f))]) (if (list? a) a '())))
  (define vals (let ([v (and ft (type-attr st ft 'attribute-values #f))]) (if (list? v) v '())))
  (for/or ([n (in-list names)] [i (in-naturals)])
    (and (equal? n "fn spec") (< i (length vals)) (string? (list-ref vals i))
         (let ([v (list-ref vals i)])
           (if (and (>= (string-length v) 2) (char=? (string-ref v 0) #\") (char=? (string-ref v (sub1 (string-length v))) #\"))
               (substring v 1 (sub1 (string-length v)))
               v)))))

;; ---- attr_fnspec
(define (ch s i) (if (< i (string-length s)) (string-ref s i) #\nul))
(define (arg-idx i) (+ 2 (* 2 i)))
(define (digit? c) (and (char>=? c #\1) (char<=? c #\9)))
(define (fnspec-known? s) (positive? (string-length s)))
(define (fnspec-arg-specified? s i) (>= (string-length s) (arg-idx (add1 i))))
(define (fnspec-arg-direct? s i) (let ([c (ch s (arg-idx i))]) (or (memv c '(#\R #\O #\W)) (digit? c))))
(define (fnspec-arg-used? s i) (not (memv (ch s (arg-idx i)) '(#\x #\X))))
(define (fnspec-arg-readonly? s i) (let ([c (ch s (arg-idx i))]) (or (memv c '(#\r #\R)) (digit? c))))
(define (fnspec-arg-maybe-read? s i) (not (memv (ch s (arg-idx i)) '(#\o #\O #\x #\X))))
(define (fnspec-arg-maybe-written? s i)
  (let ([c (ch s (arg-idx i))]) (not (or (memv c '(#\r #\R #\x #\X)) (digit? c)))))
;; arg_max_access_size_given_by_arg_p: the 0-based argument or #f
(define (fnspec-arg-max-size-arg s i)
  (let ([c (ch s (add1 (arg-idx i)))]) (and (digit? c) (- (char->integer c) (char->integer #\1)))))
(define (fnspec-arg-size-by-type? s i) (char=? (ch s (add1 (arg-idx i))) #\t))
(define (fnspec-arg-copied-to s i)
  (let ([c (ch s (arg-idx i))]) (and (digit? c) (- (char->integer c) (char->integer #\1)))))
(define (fnspec-arg-noescape? s i) (and (memv (ch s (arg-idx i)) '(#\w #\W #\r #\R #\o #\O)) #t))
;; returns_arg: the 0-based argument or #f
(define (fnspec-returns-arg s)
  (let ([c (ch s 0)]) (and (char>=? c #\1) (char<=? c #\4) (- (char->integer c) (char->integer #\1)))))
(define (fnspec-returns-noalias? s) (char=? (ch s 0) #\m))
(define (fnspec-global-memory-read? s) (not (memv (ch s 1) '(#\c #\C))))
(define (fnspec-global-memory-written? s) (not (memv (ch s 1) '(#\c #\C #\p #\P))))
(define (fnspec-errno-maybe-written? s) (and (memv (ch s 1) '(#\C #\P)) #t))

(define EAF-UNUSED 2) (define EAF-NDC 4) (define EAF-NIC 8) (define EAF-NDE 16) (define EAF-NIE 32)
(define EAF-NRI 128) (define EAF-NIR 512)
(define (fnspec-arg-eaf-flags s i)
  (cond
    [(not (fnspec-arg-specified? s i)) 0]
    [(not (fnspec-arg-used? s i)) EAF-UNUSED]
    [else
     (bitwise-ior (if (fnspec-arg-direct? s i) (bitwise-ior EAF-NIR EAF-NIE EAF-NRI EAF-NIC) 0)
                  (if (fnspec-arg-noescape? s i) (bitwise-ior EAF-NDE EAF-NIE) 0)
                  (if (fnspec-arg-readonly? s i) (bitwise-ior EAF-NDC EAF-NIC) 0))]))

;; builtin_safe_for_const_function_p (the same in 12.5 and 15.2):
;; 'nonlooping / 'looping for the listed BUILT_IN_NORMAL callees, else #f
(define (builtin-safe-for-const d)
  (define code (builtin-code d))
  (cond
    [(not code) #f]
    [(or (member code alloca-codes)
         (member code '("BUILT_IN_RETURN" "BUILT_IN_UNREACHABLE" "BUILT_IN_STACK_SAVE" "BUILT_IN_STACK_RESTORE"
                        "BUILT_IN_EH_POINTER" "BUILT_IN_EH_FILTER" "BUILT_IN_UNWIND_RESUME"
                        "BUILT_IN_CXA_END_CLEANUP" "BUILT_IN_EH_COPY_VALUES" "BUILT_IN_FRAME_ADDRESS"
                        "BUILT_IN_APPLY_ARGS" "BUILT_IN_ASAN_BEFORE_DYNAMIC_INIT"
                        "BUILT_IN_ASAN_AFTER_DYNAMIC_INIT" "BUILT_IN_DWARF_CFA" "BUILT_IN_RETURN_ADDRESS")))
     'nonlooping]
    [(equal? code "BUILT_IN_PREFETCH") 'looping]
    [else #f]))
