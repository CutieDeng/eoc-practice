#lang racket/base

;; ============================================================
;; opt: pass_stdarg (gcc/tree-stdarg.cc, 12.5 and 15.2 alike)
;; ============================================================
;;
;; (stdarg-pass st fndecl cfg) -> (values cfg st)
;;
;; The gate is fun->stdarg: stdarg_p of the function type (a prototype
;; whose TYPE_ARG_TYPES chain does not end in void).  Ported:
;; optimize_va_list_gpr_fpr_size for a function without a
;; __builtin_va_start call (va_start_count == 0: nothing to save), whose
;; dump line is "NAME: va_list escapes 0, needs to save 0 GPR units and 0
;; FPR units.".  Not ported: functions that call va_start (the va_list
;; escape analysis, the sizes, expand_ifn_va_arg); they get no line.
;; ============================================================

(require "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt")

(provide stdarg-pass stdarg-p)

;; stdarg_p: the last TYPE_ARG_TYPES entry exists and is not void
(define (stdarg-p st fntype)
  (let loop ([l (and fntype (type-attr st fntype 'arg-types #f))] [last #f])
    (cond
      [(and l (Tree? l)) (loop (tree-attr l 'chain #f) (tree-attr l 'value #f))]
      [else (and last (not (void-type-p st last)))])))

(define (stdarg-pass st fndecl cfg0)
  (define cfg (cfg-clear-messages cfg0))
  (define va-start?
    (for*/or ([bb (in-pvector (cfg-bbs cfg))] [g (in-pvector (GBlock-stmts (cfg-block cfg bb)))])
      (and (gcall? g) (gcall-fndecl g)
           (member (tree-attr (gcall-fndecl g) 'built-in #f) '("BUILT_IN_VA_START")) #t)))
  (cond
    [(and (stdarg-p st (tree-type fndecl)) (not va-start?))
     (values (cfg-add-message cfg (format "~a: va_list escapes 0, needs to save 0 GPR units and 0 FPR units."
                                          (decl-name fndecl)))
             st)]
    [else (values cfg st)]))
