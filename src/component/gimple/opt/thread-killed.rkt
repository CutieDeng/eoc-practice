#lang racket/base

;; ============================================================
;; opt: estimate_threading_killed_stmts (tree-ssa-threadupdate.cc, 12.5
;; and 15.2 alike) over a mutable function: the number of statements and
;; PHIs of BB that die when BB is duplicated for a jump thread (the
;; control statement, the definitions only it uses, and with two
;; predecessors every non-virtual PHI).  Used by DOM's statement limit
;; (record_temporary_equivalences_from_stmts_at_dest) and by
;; mark_threaded_blocks when optimizing for size.  MSG! receives the
;; "threading bb N kills K stmts" dump line.
;; ============================================================

(require "../../../kernel/data/data.rkt"
         "../../../kernel/ir/gimple/types.rkt"
         "../tree.rkt"
         "../gimple.rkt"
         "../cfg.rkt"
         "ssa-ops.rkt"
         "mfn.rkt")

(provide estimate-threading-killed)

(define (estimate-threading-killed st m bb npreds msg!)
  (define (ver t) (ssa-name-version t))
  (define (count-uses g t) (for/sum ([u (in-list (stmt-use-names g))]) (if (ssa-name=? u t) 1 0)))
  (define (uses-in-bb t)
    (define-values (uses outside)
      (for/fold ([u 0] [o #f]) ([uid (in-list (mfn-use-ids m t))])
        (if (= (mfn-bb m uid) bb) (values (+ u (count-uses (mfn-stmt m uid) t)) o) (values u #t))))
    (cond [(and outside (> uses 1)) -2] [outside -1] [else uses]))
  (define drop-all-phis (= 2 npreds))
  (define killed0
    (if drop-all-phis (for/sum ([pid (in-list (mfn-phis m bb))]) (if (ssa-virtual? (gphi-result (mfn-stmt m pid))) 0 1)) 0))
  (define g (let ([id (mfn-last m bb)]) (and id (mfn-stmt m id))))
  ;; the dump line only after the control-statement walk: a block that
  ;; does not end in a COND / GOTO / SWITCH returns before it
  (cond
    [(not (and g (or (gcond? g) (ggoto? g) (gswitch? g)))) killed0]
    [else
     (define remaining (make-hasheqv))
     (define killed
       (let loop ([work (list g)] [k (add1 killed0)])
         (cond
           [(null? work) k]
           [else
            (define s (car work))
            (define-values (k* work*)
              (for/fold ([k k] [w (cdr work)]) ([t (in-list (stmt-real-uses s))])
                (define did (mfn-def m t))
                (define def (and did (mfn-stmt m did)))
                (cond
                  [(and def (= (mfn-bb m did) bb) (or (not (gphi? def)) (not drop-all-phis)) (not (stmt-has-side-effects? st def)))
                   (define usesp (hash-ref remaining (ver t) #f))
                   (define uses0 (or usesp (uses-in-bb t)))
                   (when (and (not usesp) (or (< uses0 -1) (> uses0 1))) (hash-set! remaining (ver t) uses0))
                   (cond
                     [(< uses0 0) (values k w)]
                     [else
                      (define uses (sub1 uses0))
                      (when (hash-ref remaining (ver t) #f) (hash-set! remaining (ver t) uses))
                      (cond
                        [(= uses 0)
                         (hash-remove! remaining (ver t))
                         (values (add1 k) (if (gphi? def) w (append w (list def))))]
                        [else (values k w)])])]
                  [else (values k w)])))
            (loop work* k*)])))
     (msg! (format "threading bb ~a kills ~a stmts" bb killed))
     killed]))
