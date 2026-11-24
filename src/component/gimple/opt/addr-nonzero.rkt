#lang racket/base

;; ============================================================
;; opt: is the address &X known nonzero (fold-const.cc
;; tree_single_nonzero_warnv_p's ADDR_EXPR case, maybe_nonzero_address,
;; symtab.cc symtab_node::nonzero_address; 12.5 and 15.2 alike), shared
;; by the folder (simplify.rkt) and the ranger (ranger.rkt)
;; ============================================================

(require "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt")

(provide address-nonzero? maybe-nonzero-address)

;; tree_single_nonzero_warnv_p of an ADDR_EXPR (12.5 and 15.2): the base
;; object (get_base_address), maybe_nonzero_address, else a constant
(define (address-nonzero? st t)
  (define op (tree-operand t 0))
  (define base
    (let loop ([x op])
      (cond
        [(handled-component-p x) (loop (tree-operand x 0))]
        [(and (eq? (tree-code x) 'mem_ref) (eq? (tree-code (tree-operand x 0)) 'addr_expr)) (loop (tree-operand (tree-operand x 0) 0))]
        [else x])))
  (define nz (maybe-nonzero-address st base))
  (cond
    [(>= nz 0) (= nz 1)]
    [else (constant-class-p st base)]))

;; maybe_nonzero_address: a symbol (a function, a static or external
;; variable; the referenced ones have a symtab node by now) asks
;; symtab_node::nonzero_address under -fdelete-null-pointer-checks: true
;; unless DECL_WEAK without DECL_COMDAT, then a definition in this unit;
;; a function-local automatic object is nonzero; otherwise unknown (-1)
(define (maybe-nonzero-address st d)
  (define code (tree-code d))
  (define attrs (let ([a (tree-attr d 'attributes #f)]) (if (list? a) a '())))
  (cond
    [(or (eq? code 'function_decl)
         (and (eq? code 'var_decl) (or (decl-flag st d 'static #f) (decl-flag st d 'external #f))))
     (when (member "weakref" attrs) (error 'maybe-nonzero-address "weakref aliases are not ported"))
     (cond
       [(or (not (tree-attr d 'weak #f)) (tree-attr d 'comdat #f)) 1]
       [(and (not (decl-flag st d 'external #f))
             (if (eq? code 'function_decl) (and (tree-attr d 'end-locus #f) #t) (decl-flag st d 'static #f)))
        1]
       [else 0])]
    [(memq code '(var_decl parm_decl result_decl)) 1]
    [else -1]))

