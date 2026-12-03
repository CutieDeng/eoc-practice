#lang racket/base

;; ============================================================
;; opt: pass_strip_predict_hints (early) + pass_release_ssa_names,
;; dump "release_ssa"
;; ============================================================
;;
;; strip_predict_hints (12.5 and 15.2 alike): the early instance removes
;; the GIMPLE_PREDICTs of PRED_TREE_EARLY_RETURN (strip_predictor_early);
;; the late one (strip-predict-hints-late, at the start of
;; pass_all_optimizations) every GIMPLE_PREDICT, and turns a
;; __builtin_expect (two arguments) / __builtin_expect_with_probability
;; (three) call into a copy of its first argument, removed without a lhs
;; (IFN_BUILTIN_EXPECT is not modelled).  TODO_cleanup_cfg when anything
;; went.  Neither has a dump file ("*strip_predict_hints").
;; release_free_names_and_compact_live_names: the SSA version space is
;; compacted keeping the relative order ("Released N names, P%, removed
;; H holes": N = the free list, P = N / the compacted count, H = the
;; empty slots).  GCC reuses released versions for later names
;; (make_ssa_name_fn pops the free list); the port's versions are never
;; reused, so N and H are the created-minus-live difference.
;; ============================================================

(require racket/list
         "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "../ssa.rkt"
         "../print.rkt"
         "ssa-ops.rkt")

(provide release-ssa strip-predict-hints-late)

(define (expect-call? g)
  (define d (and (gcall? g) (not (gcall-internal? g)) (gcall-fndecl g)))
  (define n (pvector-length (if (gcall? g) (gcall-args g) (pvector-empty))))
  (and d (let ([name (tree-attr d 'name #f)])
           (or (and (equal? name "__builtin_expect") (= n 2))
               (and (equal? name "__builtin_expect_with_probability") (= n 3))))))

(define (strip-predict-hints st cfg [early? #t])
  (define changed #f)
  (define cfg1
    (for/fold ([c cfg]) ([bb (in-pvector (cfg-bbs cfg))])
      (define b (cfg-block c bb))
      (define-values (stmts ch?)
        (for/fold ([out (pvector-empty)] [ch? #f]) ([g (in-pvector (GBlock-stmts b))])
          (cond
            [(and (gpredict? g) (or (not early?) (eq? (gpredict-predictor g) 'PRED_TREE_EARLY_RETURN)))
             (values out #t)]
            [(and (not early?) (expect-call? g))
             (define lhs (gcall-lhs g))
             (define a0 (pvector-ref (gcall-args g) 0))
             (values (if lhs (pvector-cons-right out (gassign (gcall-loc g) (hasheq) lhs (tree-code a0) a0 #f #f)) out) #t)]
            [else (values (pvector-cons-right out g) ch?)])))
      (when ch? (set! changed #t))
      (if ch? (set-block c (block-set-stmts b stmts)) c)))
  (if changed (cleanup-tree-cfg st cfg1 print-cond-rhs) (values cfg1 st)))

;; pass_strip_predict_hints (early_p = false): no dump file, so its CFG
;; cleanup messages are dropped
(define (strip-predict-hints-late st fndecl cfg0)
  (define-values (cfg1 st1) (strip-predict-hints (gs-set-fndecl st fndecl) cfg0 #f))
  (values (cfg-clear-messages cfg1) st1))

(define (release-ssa st fndecl cfg0)
  (define st0 (gs-set-fndecl st fndecl))
  (define-values (cfg1 st1) (strip-predict-hints st0 cfg0))
  (define cfg (cfg-clear-messages cfg1))
  ;; default definitions stay allocated after their last use
  (define live
    (let* ([in-fn (ssa-names-in-version-order cfg)]
           [seen (for/fold ([s intmap-empty]) ([n (in-pvector in-fn)]) (intmap-set s (ssa-name-version n) n))]
           [all (for/fold ([s seen]) ([p (in-list (decl-flag st1 fndecl 'default-defs '()))])
                  (if (intmap-ref s (ssa-name-version (cdr p)) #f) s (intmap-set s (ssa-name-version (cdr p)) (cdr p))))])
      (for/pvector ([p (in-list (intmap->literal-datum all))]) (cdr p))))
  (define n-live (pvector-length live))
  (define created (GS-ssa-version st1))
  (define holes (- created n-live))
  (define pct (/ (* holes 100) (add1 n-live)))
  (define remap
    (for/fold ([m intmap-empty]) ([name (in-pvector live)] [j (in-naturals 1)])
      (intmap-set m (ssa-name-version name) j)))
  (define (rename-tree t)
    (cond
      [(not t) #f]
      [(eq? (tree-code t) 'ssa_name) (tree-set-attr t 'version (intmap-ref remap (ssa-name-version t)))]
      [(pvector-empty? (tree-ops t)) t]
      [else (tree-set-ops t (for/pvector ([o (in-pvector (tree-ops t))]) (rename-tree o)))]))
  ;; the kept immediate-use positions ('use-stamps) are keyed by version
  (define (remap-use-stamps g)
    (define us (stmt-flag g 'use-stamps #f))
    (if us
        (stmt-set-flag g 'use-stamps
                       (cons (car us) (for*/hasheqv ([(v p) (in-hash (cdr us))] [j (in-value (intmap-ref remap v #f))] #:when j)
                                        (values j p))))
        g))
  (define cfg2
    (for/fold ([c cfg]) ([bb (in-pvector (cfg-bbs cfg))])
      (define b (cfg-block c bb))
      (set-block c (block-set-stmts
                    (block-set-phis b (for/pvector ([ph (in-pvector (GBlock-phis b))])
                                        (gphi (gphi-loc ph) (gphi-flags ph) (gphi-var ph) (rename-tree (gphi-result ph))
                                              (for/pvector ([a (in-pvector (gphi-args ph))]) (cons (car a) (rename-tree (cdr a)))))))
                    (for/pvector ([g (in-pvector (GBlock-stmts b))]) (remap-use-stamps (map-stmt-trees g rename-tree)))))))
  (define dd (for/list ([p (in-list (decl-flag st1 fndecl 'default-defs '()))])
               (cons (car p) (rename-tree (cdr p)))))
  ;; range and non-null information stays with the names (SSA_NAME_RANGE_INFO
  ;; / SSA_NAME_PTR_INFO); a released name's goes with it
  (define (remap-table st key)
    (define tab (decl-flag st fndecl key #f))
    (if tab
        (set-decl-flag st fndecl key
                       (for*/hasheqv ([(v r) (in-hash tab)] [j (in-value (intmap-ref remap v #f))] #:when j) (values j r)))
        st))
  (define st2 (gs-set-ssa-version (remap-table (remap-table (remap-table (set-decl-flag st1 fndecl 'default-defs dd) 'range-info) 'frange-info) 'ptr-nonnull) n-live))
  (values (cfg-add-message cfg2 (format "Released ~a names, ~a%, removed ~a holes" holes (real->decimal-string pct 2) holes)) st2))
