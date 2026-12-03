#lang racket/base

;; ============================================================
;; opt: SSA_NAME_RANGE_INFO (gcc/tree-ssanames.cc set_range_info,
;; duplicate_ssa_name_range_info; gcc/value-query.cc
;; gimple_range_global)
;; ============================================================
;;
;; The global range of an integral SSA name survives between passes:
;; CCP (nonzero_p) and the ranger's export_global_ranges store it,
;; duplicate_ssa_name copies it, later range queries start from it.
;; The table is the 'range-info flag of the function declaration: an
;; immutable hash SSA version -> irange.  The non-null bit of a pointer's
;; SSA_NAME_PTR_INFO (pt.null clear) is the 'ptr-nonnull flag: SSA
;; version -> #t.  PTA keeps it (find_what_p_points_to sets pt.null and
;; re-applies a non-null global range), reset_flow_sensitive_info and
;; the release of the name clear it, duplicate_ssa_name copies it.
;;
;;   (range-info st fndecl name)             -> irange or #f
;;   (set-range-info st fndecl name r)       -> (values st line-or-#f)
;;       set_range_info: R intersected into the stored range (VARYING
;;       when none); nothing happens for an undefined / varying R or
;;       when the intersection does not change the stored range.  The
;;       line is the dump text "Global Exported: NAME = RANGE" (GCC
;;       prints it whenever dump_file is set; the caller decides).
;;       A pointer name only gets the non-null bit of its points-to
;;       information (set_ptr_nonnull): GCC 12's evrp_range_analyzer
;;       sets it for any range without zero and prints nothing; GCC
;;       >= 13's set_range_info for a nonzero_p range ([1, +INF]) of a
;;       name not yet non-null, printed as "[prange] TYPE [1, +INF]"
;;       (GCC >= 15).
;;   (copy-range-info st fndecl from to)     -> st
;;   (gimple-range-global st fndecl name)    -> irange
;; Floating point names (GCC >= 13) keep an frange (frange.rkt) in the
;; 'frange-info flag, apart from the integer table so the integer users
;; never see one:
;;   (frange-info st fndecl name)            -> frange or #f
;;   (set-frange-info st fndecl name r)      -> (values st line-or-#f)
;;   (gimple-frange-global st fndecl name)   -> frange
;; ============================================================

(require "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         (only-in "../print.rkt" print-expr print-type)
         "ssa-ops.rkt"
         "irange.rkt"
         "frange.rkt"
         (only-in "../builtin-fold.rkt" range-bounds-hook))

(provide range-info set-range-info copy-range-info reset-range-info gimple-range-global range-type? ptr-nonnull?
         frange-info set-frange-info gimple-frange-global)

(define (table st fndecl) (decl-flag st fndecl 'range-info (hasheqv)))

;; value_range::supports_type_p for irange: integral types (pointers are prange)
(define (range-type? st ty) (and ty (integral-type-p st ty)))

(define (range-info st fndecl name)
  (hash-ref (table st fndecl) (ssa-name-version name) #f))

(define (nn-table st fndecl) (decl-flag st fndecl 'ptr-nonnull (hasheqv)))
;; get_ptr_nonnull
(define (ptr-nonnull? st fndecl name)
  (hash-ref (nn-table st fndecl) (ssa-name-version name) #f))
;; set_ptr_nonnull
(define (set-ptr-nonnull st fndecl name)
  (set-decl-flag st fndecl 'ptr-nonnull (hash-set (nn-table st fndecl) (ssa-name-version name) #t)))
;; prange::nonzero_p / irange's [1, +INF] of an unsigned type
(define (exact-nonzero? r)
  (define t (irange-ti r))
  (and (ir-range? r) (= 1 (ir-num-pairs r)) (= 1 (ir-lower r)) (= (ti-max t) (ir-upper r))))

(define (set-range-info st fndecl name r)
  (define ty (tree-type name))
  (cond
    [(or (ir-undefined? r) (ir-varying? r)) (values st #f)]
    [(pointer-type-p st ty)
     (cond
       [(< (gcc-major-version st) 13)
        ;; evrp_range_analyzer::set_ssa_range_info: range_includes_zero_p == 0
        (values (if (ir-contains? r 0) st (set-ptr-nonnull st fndecl name)) #f)]
       [(and (exact-nonzero? r) (not (ptr-nonnull? st fndecl name)))
        (values (set-ptr-nonnull st fndecl name)
                (format "Global Exported: ~a = [~a] ~a [1, +INF]" (print-expr st name)
                        (if (>= (gcc-major-version st) 15) "prange" "irange") (print-type st ty)))]
       [else (values st #f)])]
    [(not (range-type? st ty)) (values st #f)]
    [else
     (define t (tinfo st ty))
     (define old (or (range-info st fndecl name) (ir-varying t)))
     (define-values (new changed?) (ir-intersect old r))
     (cond
       [(or (not changed?) (ir-undefined? new)) (values st #f)]
       [else
        (define st1 (set-decl-flag st fndecl 'range-info (hash-set (table st fndecl) (ssa-name-version name) new)))
        (values st1 (format "Global Exported: ~a = ~a" (print-expr st name) (ir->string st (gimple-range-global st1 fndecl name))))])]))

(define (copy-range-info st fndecl from to)
  (define r (range-info st fndecl from))
  (define fr (frange-info st fndecl from))
  (define st0 (if fr (set-decl-flag st fndecl 'frange-info (hash-set (ftable st fndecl) (ssa-name-version to) fr)) st))
  (define st1 (if r (set-decl-flag st0 fndecl 'range-info (hash-set (table st0 fndecl) (ssa-name-version to) r)) st0))
  ;; duplicate_ssa_name_ptr_info
  (if (ptr-nonnull? st1 fndecl from) (set-ptr-nonnull st1 fndecl to) st1))

;; reset_flow_sensitive_info: the name loses its range information
(define (reset-range-info st fndecl name)
  (define tab (table st fndecl))
  (define nn (nn-table st fndecl))
  (define v (ssa-name-version name))
  (define ft (ftable st fndecl))
  (define st0 (if (hash-has-key? ft v) (set-decl-flag st fndecl 'frange-info (hash-remove ft v)) st))
  (define st1 (if (hash-has-key? tab v) (set-decl-flag st0 fndecl 'range-info (hash-remove tab v)) st0))
  ;; a pointer's pt.null is set again
  (if (hash-has-key? nn v) (set-decl-flag st1 fndecl 'ptr-nonnull (hash-remove nn v)) st1))

;; gimple_range_global: the stored range, a parameter's default
;; definition from its range info, an uninitialized local UNDEFINED
(define (gimple-range-global st fndecl name)
  (define ty (tree-type name))
  (define t (tinfo st ty))
  (cond
    [(ssa-default-def? name)
     (define sym (ssa-name-var name))
     (cond
       ;; (the nonnull attribute of a pointer parameter is not ported)
       [(and sym (eq? (tree-code sym) 'parm_decl) (pointer-type-p st ty))
        (if (ptr-nonnull? st fndecl name) (ir-nonzero t) (ir-varying t))]
       [(and sym (eq? (tree-code sym) 'parm_decl))
        (define r (range-info st fndecl name))
        (if (and r (not (ir-undefined? r))) r (ir-varying t))]
       [(and sym (eq? (tree-code sym) 'result_decl)) (ir-varying t)]
       [else (ir-undefined t)])]
    [(pointer-type-p st ty) (if (ptr-nonnull? st fndecl name) (ir-nonzero t) (ir-varying t))]
    [else
     (define r (range-info st fndecl name))
     (if (and r (not (ir-undefined? r))) r (ir-varying t))]))

;; ------------------------------------------------------------
;; franges
;; ------------------------------------------------------------

(define (ftable st fndecl) (decl-flag st fndecl 'frange-info (hasheqv)))
(define (frange-info st fndecl name)
  (hash-ref (ftable st fndecl) (ssa-name-version name) #f))

;; set_range_info for an frange: intersected into the stored range
(define (set-frange-info st fndecl name r)
  (cond
    [(or (fr-undefined? r) (fr-varying? r)) (values st #f)]
    [else
     (define old (frange-info st fndecl name))
     (define-values (new changed?) (if old (fr-intersect old r) (values r #t)))
     (cond
       [(or (not changed?) (fr-undefined? new)) (values st #f)]
       [else
        (define st1 (set-decl-flag st fndecl 'frange-info (hash-set (ftable st fndecl) (ssa-name-version name) new)))
        (values st1 (format "Global Exported: ~a = ~a" (print-expr st name) (fr->string st (gimple-frange-global st1 fndecl name))))])]))

;; gimple_range_global for a float name
(define (gimple-frange-global st fndecl name)
  (define ty (tree-type name))
  (define (stored) (let ([r (frange-info st fndecl name)]) (if (and r (not (fr-undefined? r))) r (fr-varying ty))))
  (cond
    [(ssa-default-def? name)
     (define sym (ssa-name-var name))
     (cond
       [(and sym (eq? (tree-code sym) 'parm_decl)) (stored)]
       [(and sym (eq? (tree-code sym) 'result_decl)) (fr-varying ty)]
       [else (fr-undefined)])]
    [else (stored)]))

;; get_range (tree-ssa-strlen.cc) through the global range query, for
;; known_lower in builtin-fold.rkt: the bounds of NAME's global range when
;; get_legacy_range calls it a VR_RANGE (not undefined, varying or an
;; anti-range: several pairs reaching both ends of the type)
(set-box! range-bounds-hook
          (lambda (st fndecl name)
            (define r (gimple-range-global st fndecl name))
            (define t (irange-ti r))
            (cond
              [(or (ir-undefined? r) (ir-varying? r)) #f]
              [(and (> (ir-num-pairs r) 1) (= (ir-lower r) (ti-min t)) (= (ir-upper r) (ti-max t))) #f]
              [else (cons (ir-lower r) (ir-upper r))])))
