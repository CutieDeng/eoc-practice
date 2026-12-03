#lang racket/base

;; ============================================================
;; opt: the pow / powi expansion of tree-ssa-math-opts.cc
;; (pass_expand_pow in GCC 15, inside pass_cse_sincos in GCC 12; the code
;; is the same)
;; ============================================================
;;
;; (expand-pow st fndecl cfg) -> (values cfg st)
;;   Every call with a lhs, block by block from after the labels:
;;   CASE_CFN_POW: gimple_expand_builtin_pow; at -O1 without
;;   -funsafe-math-optimizations only an exponent REAL_CST equal to an
;;   integer N in [-1, 2] expands (powi_as_mults); the sqrt / cbrt forms
;;   need unsafe math or no signed zeros.
;;   CASE_CFN_POWI: a REAL_CST -1.0 base becomes powi_cond = N & 1,
;;   powi = powi_cond ? -1.0 : 1.0; a constant exponent fitting a
;;   HOST_WIDE_INT expands when N is in [-1, 2] or the function is
;;   optimized for speed and powi_cost (N) <= POWI_MAX_MULTS.
;;   powi_as_mults builds the multiplications of powi_table (names
;;   "powmult" allocated outermost first, statements inserted innermost
;;   first), a negative exponent a final 1.0 / result.  The call becomes
;;   LHS = RESULT; its virtual definition is unlinked and released.
;; #:sincos? (pass_cse_sincos; in GCC 12 the same walk does the pow
;; expansion, #:pow?): a call with a lhs to sin / cos / cexpi whose
;; argument NAME is an SSA name runs execute_cse_sincos_1 (NAME): the
;; calls with a lhs among NAME's immediate uses that maybe_record_sincos
;; keeps (dominated by the block TOP_BB dominating the recorded ones, or
;; dominating it) and whose built-in type is compatible; with more than
;; one kind, sincostmp = __builtin_cexpi (NAME) of complex (TYPE) goes
;; after NAME's definition when that is a statement in TOP_BB, else after
;; TOP_BB's labels, and the calls become cos: REALPART_EXPR <sincostmp>,
;; sin: IMAGPART_EXPR <sincostmp>, cexpi: sincostmp.
;; First execute_cse_conv_1 (NAME): when NAME is defined by a cast
;; (gimple_assign_cast_p: NOP / CONVERT / FIX_TRUNC; an int to float
;; FLOAT_EXPR is not one) of an SSA name SRC, the other casts of SRC to a
;; compatible type are walked in FOR_EACH_IMM_USE_STMT order and NAME
;; moves to one that dominates the current one (an earlier statement of
;; the same block, or a dominating block); a second walk removes each such
;; cast in NAME's block or a dominated one (replace_uses_by, fold_stmt
;; without following SSA edges; gsi_remove; release_defs) and the CSE
;; continues on the prevailing name.
;; ============================================================

(require "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         (only-in "../ssa.rkt" stmt-vdef)
         "ssa-ops.rkt"
         "mfn.rkt"
         (only-in "fnspec.rkt" call-builtin-code)
         (only-in "hotness.rkt" optimize-function-for-size?)
         (only-in "../builtin-fold.rkt" builtin-decl/types)
         (only-in "simplify.rkt" fold-stmt follow-ssa-edges? simplify-state-box)
         (only-in "../../../driver/dominance/dom.rkt" dom-dominates? dom-index)
         (only-in "real-value.rkt" real-cst-rv rv-cl rv-sign rv-val rv-compare rv-of-rational rv->flonum))
(provide expand-pow powi-cost)

(define POWI-TABLE-SIZE 256)
(define POWI-WINDOW-SIZE 3)
(define POWI-MAX-MULTS (- (* 2 64) 2))
(define powi-table
  (vector
   0   1   1   2   2   3   3   4     4   6   5   6   6  10   7   9
   8  16   9  16  10  12  11  13    12  17  13  18  14  24  15  26
   16  17  17  19  18  33  19  26    20  25  21  40  22  27  23  44
   24  32  25  34  26  29  27  44    28  31  29  34  30  60  31  36
   32  64  33  34  34  46  35  37    36  65  37  50  38  48  39  69
   40  49  41  43  42  51  43  58    44  64  45  47  46  59  47  76
   48  65  49  66  50  67  51  66    52  70  53  74  54 104  55  74
   56  64  57  69  58  78  59  68    60  61  61  80  62  75  63  68
   64  65  65 128  66 129  67  90    68  73  69 131  70  94  71  88
   72 128  73  98  74 132  75 121    76 102  77 124  78 132  79 106
   80  97  81 160  82  99  83 134    84  86  85  95  86 160  87 100
   88 113  89  98  90 107  91 122    92 111  93 102  94 126  95 150
   96 128  97 130  98 133  99 195   100 128 101 123 102 164 103 138
   104 145 105 146 106 109 107 149   108 200 109 146 110 170 111 157
   112 128 113 130 114 182 115 132   116 200 117 132 118 158 119 206
   120 240 121 162 122 147 123 152   124 166 125 214 126 138 127 153))

;; powi_lookup_cost / powi_cost
(define (powi-cost n)
  (cond
    [(zero? n) 0]
    [else
     (define cache (make-vector POWI-TABLE-SIZE #f))
     (vector-set! cache 1 #t)
     (define (lookup k)
       (cond [(vector-ref cache k) 0]
             [else (vector-set! cache k #t)
                   (+ (lookup (- k (vector-ref powi-table k))) (lookup (vector-ref powi-table k)) 1)]))
     (let loop ([val (abs n)] [result 0])
       (cond
         [(< val POWI-TABLE-SIZE) (+ result (lookup val))]
         [(odd? val)
          (define digit (bitwise-and val (sub1 (arithmetic-shift 1 POWI-WINDOW-SIZE))))
          (loop (arithmetic-shift val (- POWI-WINDOW-SIZE)) (+ result (lookup digit) POWI-WINDOW-SIZE 1))]
         [else (loop (arithmetic-shift val -1) (add1 result))]))]))

(define (build-real-of type x) (make-tree 'real_cst #:type type #:attrs (list (cons 'real (rv->flonum x)) (cons 'constant #t))))

(define (expand-pow st0 fndecl cfg0 #:pow? [pow? #t] #:sincos? [sincos? #f])
  (define stb (box (gs-set-fndecl st0 fndecl)))
  (define (S) (unbox stb))
  (define m (gcfg->mfn cfg0))
  (define speed? (not (optimize-function-for-size? (S) fndecl cfg0)))
  (define (new-name type name)
    (define-values (n s) (make-ssa-name (S) type #:name name))
    (set-box! stb s)
    n)
  ;; powi_as_mults: the result tree, statements inserted before ID
  (define (powi-as-mults id loc arg0 n)
    (define type (tree-type arg0))
    (cond
      [(zero? n) (build-real-of type (rv-of-rational 1))]
      [else
       (define cache (make-vector POWI-TABLE-SIZE #f))
       (vector-set! cache 1 arg0)
       (define (mult! target a b) (mfn-insert-before! m id (gassign loc (hasheq) target 'mult_expr a b #f)))
       (define (rec k)
         (cond
           [(and (< k POWI-TABLE-SIZE) (vector-ref cache k)) => values]
           [else
            (define target (new-name type "powmult"))
            (define-values (op0 op1)
              (cond
                [(< k POWI-TABLE-SIZE)
                 (vector-set! cache k target)
                 (let* ([a (rec (- k (vector-ref powi-table k)))] [b (rec (vector-ref powi-table k))]) (values a b))]
                [(odd? k)
                 (define digit (bitwise-and k (sub1 (arithmetic-shift 1 POWI-WINDOW-SIZE))))
                 (let* ([a (rec (- k digit))] [b (rec digit)]) (values a b))]
                [else (let ([a (rec (arithmetic-shift k -1))]) (values a a))]))
            (mult! target op0 op1)
            target]))
       (define result (rec (abs n)))
       (cond
         [(>= n 0) result]
         [else
          (define target (new-name type "powmult"))
          (mfn-insert-before! m id (gassign loc (hasheq) target 'rdiv_expr (build-real-of type (rv-of-rational 1)) result #f))
          target])]))
  ;; gimple_expand_builtin_powi
  (define (expand-powi id loc arg0 n)
    (and (or (<= -1 n 2) (and speed? (<= (powi-cost n) POWI-MAX-MULTS)))
         (powi-as-mults id loc arg0 n)))
  ;; gimple_expand_builtin_pow at -O1 (no unsafe math, signed zeros honoured)
  (define (expand-pow-call id loc arg0 arg1)
    (define c (and (eq? (tree-code arg1) 'real_cst) (real-cst-rv arg1)))
    (and c
         (memq (rv-cl c) '(zero normal))
         ;; real_to_integer and real_identical with real_from_integer: an
         ;; integer value, +0.0 but not -0.0
         (let* ([v (if (eq? (rv-cl c) 'zero) 0 (if (rv-sign c) (- (rv-val c)) (rv-val c)))]
                [n (truncate v)])
           (and (integer? v) (not (and (eq? (rv-cl c) 'zero) (rv-sign c)))
                (<= -1 n 2)
                (expand-powi id loc arg0 n)))))
  (define (replace! id g result)
    (define loc (gcall-loc g))
    (define vdef (stmt-vdef g))
    (mfn-unlink-vdef! m id)
    (mfn-replace! m id (gassign loc (hasheq) (gcall-lhs g) (if (ssa-name? result) 'ssa_name (tree-code result)) result #f #f))
    (when vdef (log-ssa-release! (ssa-name-version vdef))))
  ;; ---- execute_cse_sincos_1 ----
  (define dom (and sincos? (cfg-dom cfg0)))
  (define (dominated-by? a b) (dom-dominates? dom (dom-index dom b) (dom-index dom a)))
  (define (sincos-kind g)
    (and (gcall? g) (gcall-lhs g) (not (gcall-internal? g))
         (let ([code (call-builtin-code (S) g)])
           (cond
             [(not code) #f]
             [(member code '("BUILT_IN_COS" "BUILT_IN_COSF" "BUILT_IN_COSL")) 'cos]
             [(member code '("BUILT_IN_SIN" "BUILT_IN_SINF" "BUILT_IN_SINL")) 'sin]
             [(member code '("BUILT_IN_CEXPI" "BUILT_IN_CEXPIF" "BUILT_IN_CEXPIL")) 'cexpi]
             [else #f]))))
  ;; mathfn_built_in_type: the scalar type of the call's built-in, with
  ;; the suffix naming the cexpi variant
  (define (builtin-type g)
    (define code (call-builtin-code (S) g))
    (define t (tree-type (gcall-lhs g)))
    (values (if (complex-type-p (S) t) (type-type (S) t) t)
            (cond [(regexp-match? #rx"F$" code) "F"] [(regexp-match? #rx"L$" code) "L"] [else ""])))
  ;; ---- execute_cse_conv_1 ----
  (define (cast-assign? g) (and (gassign? g) (memq (gassign-code g) '(nop_expr convert_expr fix_trunc_expr)) #t))
  (define (cse-conv! name0)
    (define def0 (and (not (ssa-default-def? name0)) (mfn-def m name0)))
    (define g0 (and def0 (mfn-stmt m def0)))
    (define src (and g0 (cast-assign? g0) (gassign-rhs1 g0)))
    (cond
      [(not (and src (ssa-name? src))) name0]
      [else
       (define (candidate? id def-id name)
         (define g (mfn-stmt m id))
         (and (not (= id def-id)) (cast-assign? g)
              (ssa-name? (gassign-rhs1 g)) (ssa-name=? (gassign-rhs1 g) src)
              (types-compatible-p (S) (tree-type name) (tree-type (gassign-lhs g)))))
       ;; the earliest dominating definition
       (define-values (name def-id)
         (for/fold ([name name0] [def-id def0]) ([id (in-list (mfn-imm-uses m src))])
           (cond
             [(not (candidate? id def-id name)) (values name def-id)]
             [else
              (define ubb (mfn-bb m id)) (define dbb (mfn-bb m def-id))
              (define use-dominates
                (cond
                  [(= ubb dbb) (let loop ([x (mfn-next m id)]) (cond [(not x) #f] [(= x def-id) #t] [else (loop (mfn-next m x))]))]
                  [(dominated-by? ubb dbb) #f]
                  [(dominated-by? dbb ubb) #t]
                  [else 'skip]))
              (if (eq? use-dominates #t)
                  (values (gassign-lhs (mfn-stmt m id)) id)
                  (values name def-id))])))
       ;; the dominated equivalent conversions
       (for ([id (in-list (mfn-imm-uses m src))])
         (when (and (mfn-live? m id) (candidate? id def-id name))
           (define ubb (mfn-bb m id))
           (when (or (= ubb (mfn-bb m def-id)) (dominated-by? ubb (mfn-bb m def-id)))
             (define lhs (gassign-lhs (mfn-stmt m id)))
             ;; replace_uses_by (LHS, NAME)
             (for ([uid (in-list (mfn-imm-uses m lhs))])
               (define ug (mfn-stmt m uid))
               (define (f t) (if (and (Tree? t) (ssa-name? t) (ssa-name=? t lhs)) name t))
               (cond
                 [(gphi? ug) (mfn-replace! m uid (phi-set-args ug (for/pvector ([a (in-pvector (gphi-args ug))]) (cons (car a) (f (cdr a))))))]
                 [else
                  (mfn-replace! m uid (stmt-map-uses (S) ug f))
                  (parameterize ([follow-ssa-edges? #f] [simplify-state-box stb]) (fold-stmt (S) m uid values))]))
             (mfn-remove! m id)
             (log-ssa-release! (ssa-name-version lhs)))))
       name]))
  (define (cse-sincos! name0)
    (define name (cse-conv! name0))
    (define-values (stmts top-bb type suffix seen ok?)
      (for/fold ([stmts '()] [top #f] [type #f] [suffix #f] [seen '()] [ok? #t])
                ([id (in-list (mfn-imm-uses m name))])
        (define g (mfn-stmt m id))
        (define kind (and ok? (sincos-kind g)))
        (cond
          [(not kind) (values stmts top type suffix seen ok?)]
          [else
           (define bb (mfn-bb m id))
           ;; maybe_record_sincos
           (define-values (stmts* top* recorded?)
             (cond
               [(and top (or (= top bb) (dominated-by? bb top))) (values (cons id stmts) top #t)]
               [(or (not top) (dominated-by? top bb)) (values (cons id stmts) bb #t)]
               [else (values stmts top #f)]))
           (define-values (t sfx) (builtin-type g))
           (define type* (or type t))
           (define cmp (if type t (tree-type name)))
           (values stmts* top* type* (or suffix sfx) (if (and recorded? (not (memq kind seen))) (cons kind seen) seen)
                   (or (eqv? type* cmp) (types-compatible-p (S) type* cmp)))])))
    (when (and ok? (> (length seen) 1))
      (define-values (ctype st1) (complex-type-of (S) type))
      (define-values (d st2) (builtin-decl/types st1 (string-append "BUILT_IN_CEXPI" suffix)
                                                 (string-append "__builtin_cexpi" (string-downcase suffix))
                                                 ctype (list type) '("nothrow" "leaf" "const")))
      (define-values (fnptr st3) (pointer-to st2 (tree-type d)))
      (set-box! stb st3)
      (define res (new-name ctype "sincostmp"))
      (define call (gcall #f (hasheq) res (make-tree 'addr_expr #:type fnptr #:ops (list d) #:attrs (list (cons 'constant #t)))
                          (pvector name) (tree-type d) #f 1089))
      (define def-id (and (not (ssa-default-def? name)) (mfn-def m name)))
      (cond
        [(and def-id (not (mfn-phi? m def-id)) (= (mfn-bb m def-id) top-bb)) (mfn-insert-after! m def-id call)]
        [else
         (define first (for/first ([id (in-list (mfn-stmts m top-bb))] #:unless (glabel? (mfn-stmt m id))) id))
         (if first (mfn-insert-before! m first call) (mfn-append! m top-bb call))])
      (for ([id (in-list (reverse stmts))])
        (define g (mfn-stmt m id))
        (define rhs (case (sincos-kind g)
                      [(cos) (make-tree 'realpart_expr #:type type #:ops (list res))]
                      [(sin) (make-tree 'imagpart_expr #:type type #:ops (list res))]
                      [else res]))
        (define vdef (stmt-vdef g))
        (when vdef (mfn-unlink-vdef! m id))
        (mfn-replace! m id (gassign (gcall-loc g) (hasheq) (gcall-lhs g) (if (ssa-name? rhs) 'ssa_name (tree-code rhs)) rhs #f #f))
        (when vdef (log-ssa-release! (ssa-name-version vdef))))))
  (define (fits-shwi? t) (and (eq? (tree-code t) 'integer_cst) (<= (- (expt 2 63)) (integer-cst-value t) (sub1 (expt 2 63)))))
  (for ([bb (in-pvector (cfg-bbs cfg0))])
    ;; the live statement list: a statement inserted after the current one is visited
    (let walk ([id (mfn-first m bb)])
     (when id
      (define g (mfn-stmt m id))
      (when (and (gcall? g) (gcall-lhs g) (not (gcall-internal? g)))
        (define code (call-builtin-code (S) g))
        (define args (gcall-args g))
        (define loc (gcall-loc g))
        (cond
          [(and sincos? (sincos-kind g))
           (define arg (pvector-ref args 0))
           (when (ssa-name? arg) (cse-sincos! arg))]
          [(not pow?) (void)]
          [(and code (member code '("BUILT_IN_POW" "BUILT_IN_POWF" "BUILT_IN_POWL")) (= 2 (pvector-length args)))
           (define r (expand-pow-call id loc (pvector-ref args 0) (pvector-ref args 1)))
           (when r (replace! id g r))]
          [(and code (member code '("BUILT_IN_POWI" "BUILT_IN_POWIF" "BUILT_IN_POWIL")) (= 2 (pvector-length args)))
           (define arg0 (pvector-ref args 0)) (define arg1 (pvector-ref args 1))
           (define r
             (cond
               ;; real_minus_onep (arg0): (-1)^n by the parity of n
               [(and (eq? (tree-code arg0) 'real_cst) (real-cst-rv arg0)
                     (rv-compare 'eq_expr (real-cst-rv arg0) (rv-of-rational -1)))
                (define t0 (tree-type arg0)) (define t1 (tree-type arg1))
                (define cnd (new-name t1 "powi_cond"))
                (mfn-insert-before! m id (gassign loc (hasheq) cnd 'bit_and_expr arg1 (build-int-cst (S) t1 1) #f))
                (define res (new-name t0 "powi"))
                (mfn-insert-before! m id (gassign loc (hasheq) res 'cond_expr cnd
                                                  (build-real-of t0 (rv-of-rational -1)) (build-real-of t0 (rv-of-rational 1))))
                res]
               [(fits-shwi? arg1) (expand-powi id loc arg0 (integer-cst-value arg1))]
               [else #f]))
           (when r (replace! id g r))]
          [else (void)]))
      (walk (mfn-next m id)))))
  (values (mfn->gcfg m) (S)))
