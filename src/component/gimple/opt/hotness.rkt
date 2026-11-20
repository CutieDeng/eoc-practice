#lang racket/base

;; ============================================================
;; opt: optimize_bb_for_speed_p (predict.cc, 12.5 and 15.2 alike) with a
;; guessed profile: optimize_bb_for_size at -O1 is OPTIMIZE_SIZE_NO
;; unless the block's count is zero (OPTIMIZE_SIZE_MAX) or
;; maybe_hot_bb_p fails (OPTIMIZE_SIZE_BALANCED).  maybe_hot_count_p
;; without a read profile: the node frequency (compute_function_frequency:
;; cold / hot attributes, ECF_NORETURN and main are executed once) decides
;; first, then an executed-once function's block below 2/3 of the entry
;; count and any block below 1/param_hot_bb_frequency_fraction of it are
;; not hot.  An uninitialized count is hot.
;; ============================================================

(require "../../../kernel/ir/gimple/types.rkt"
         "../state.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt")

(provide optimize-bb-for-speed? optimize-function-for-size? node-frequency)

;; optimize_function_for_size_p at -O1 (cgraph_node::optimize_for_size_p):
;; a zero node count or an unlikely-executed node
(define (optimize-function-for-size? st fndecl cfg)
  (or (prof-count-zero? cfg ENTRY) (eq? (node-frequency st fndecl) 'unlikely)))

(define PARAM-HOT-BB-FREQUENCY-FRACTION 1000)

;; cgraph_node::frequency: 'unlikely, 'hot, 'once or 'normal
(define (node-frequency st fndecl)
  (define attrs (let ([a (tree-attr fndecl 'attributes #f)]) (if (list? a) a '())))
  (cond
    [(member "cold" attrs) 'unlikely]
    [(member "hot" attrs) 'hot]
    [(not (zero? (bitwise-and (decl-ecf-flags st fndecl) ECF-NORETURN))) 'once]
    [(equal? (tree-attr fndecl 'name #f) "main") 'once]
    [else 'normal]))

(define (optimize-bb-for-speed? st fndecl cfg bb)
  (define frequency (node-frequency st fndecl))
  (define count (prof-count cfg bb))
  (define entry-count (prof-count cfg ENTRY))
  (define (maybe-hot?)
    (cond
      [(not count) #t]
      [(prof-count-zero? cfg bb) #f]
      [(eq? frequency 'unlikely) #f]
      [(eq? frequency 'hot) #t]
      [(and (eq? frequency 'once) entry-count (< count (quotient (+ (* entry-count 2) 1) 3))) #f]
      [(and entry-count (< (* count PARAM-HOT-BB-FREQUENCY-FRACTION) entry-count)) #f]
      [else #t]))
  (and (not (eq? frequency 'unlikely)) (not (prof-count-zero? cfg bb)) (maybe-hot?)))
