#lang racket/base

;; ============================================================
;; lower-eh: pass_lower_eh (gcc/tree-eh.cc), C subset
;; ============================================================
;;
;; C without -fexceptions has no statement that can throw, so no EH
;; region is ever created: the pass reduces to lowering the
;; GIMPLE_TRY_FINALLYs of gimplify_bind_expr (clobbers of addressable
;; locals, __attribute__((cleanup)) calls).  12.5 and 15.2 alike:
;;   - collect_finally_tree / outside_finally_tree: the try-finally each
;;     label lies in;
;;   - lower_eh_constructs_1/2: a GIMPLE_COND, GIMPLE_GOTO or GIMPLE_RETURN
;;     leaving the innermost try-finally is recorded in its goto queue
;;     (maybe_record_in_goto_queue, destinations in first-seen order);
;;   - lower_try_finally: no destination (the cleanup is dropped), a
;;     cleanup that does not fall through (lower_try_finally_nofallthru),
;;     one destination (lower_try_finally_onedest), several
;;     (decide_copy_try_finally, lower_try_finally_copy); the redirections
;;     (do_goto_redirection, do_return_redirection), replace_goto_queue,
;;     lower_try_finally_fallthru_label, lower_try_finally_dup_block
;;     (copy_gimple_seq_and_replace_locals: labels defined in the copy get
;;     fresh labels).
;; Not ported: lower_try_finally_switch (only for a large cleanup: an
;; error), GIMPLE_TRY_CATCH and the EH statements, optimize_function_for_
;; size_p in decide_copy_try_finally (taken as false).
;;
;; The goto queue keys statements by identity (eq?), as GCC keys them by
;; pointer; the pass state is mutable and local to one call.
;;
;; (lower-eh st fndecl body) -> (values body st)
;; ============================================================

(require racket/list
         "../../kernel/data/data.rkt"
         "../../kernel/ir/gimple/types.rkt"
         "state.rkt"
         "tree.rkt"
         "gimple.rkt"
         (only-in "opt/ipa.rkt" estimate-num-insns))

(provide lower-eh)

;; struct leh_tf_state: TRY the GIMPLE_TRY_FINALLY, OUTER the enclosing
;; one (or #f), QUEUE the goto queue (qn, in recording order), DESTS the
;; labels reached (dest_array)
(struct tf (try outer [queue #:mutable] [dests #:mutable] [may-fallthru #:mutable] [may-return #:mutable]
                [fallthru-label #:mutable] [top-seq #:mutable]))

;; struct goto_queue_node: STMT the goto / return / cond, CLAUSE #f or
;; 'true / 'false for a GIMPLE_COND label, INDEX into DESTS (-1: return)
(struct qn (stmt clause index label? loc [repl #:mutable] [cont #:mutable]))

(define (lower-eh st0 fndecl body)
  (define stb (box (gs-set-fndecl st0 fndecl)))
  (define (luid l) (tree-attr l 'uid #f))
  (define (label? t) (and t (Tree? t) (eq? (tree-code t) 'label_decl)))
  (define (new-label! loc)
    (define-values (l st1) (create-artificial-label (unbox stb) (loc-spot loc)))
    (set-box! stb st1)
    l)

  ;; ---- finally tree ----
  (define label-parent (make-hash))       ; label uid -> gtry or #f
  (define try-parent (make-hasheq))       ; gtry -> gtry or #f
  (define (record-in-finally-tree! l region) (hash-set! label-parent (luid l) region))
  (define (collect! seq region)
    (for ([g (in-pvector seq)])
      (cond
        [(glabel? g) (record-in-finally-tree! (glabel-label g) region)]
        [(and (gtry? g) (eq? (gtry-kind g) 'finally))
         (hash-set! try-parent g region)
         (collect! (gtry-eval g) g)
         (collect! (gtry-cleanup g) region)]
        [(gtry? g) (collect! (gtry-eval g) region) (collect! (gtry-cleanup g) region)]
        [else (void)])))
  ;; outside_finally_tree: is LABEL outside the try-finally TARGET?
  (define (outside? label target)
    (let loop ([known? (hash-has-key? label-parent (luid label))] [parent (hash-ref label-parent (luid label) #f)])
      (cond
        [(not known?) #t]
        [(eq? parent target) #f]
        [else (loop (and parent (hash-has-key? try-parent parent)) (and parent (hash-ref try-parent parent #f)))])))

  ;; ---- goto queue ----
  (define (record! t stmt clause index lbl? loc)
    (set-tf-queue! t (append (tf-queue t) (list (qn stmt clause index lbl? loc #f #f)))))
  ;; record_in_goto_queue_label
  (define (record-label! t stmt clause label loc)
    (when (and (label? label) (outside? label (tf-try t)))
      (define ds (tf-dests t))
      (define index
        (or (index-where ds (lambda (d) (equal? (luid d) (luid label))))
            (begin (set-tf-dests! t (append ds (list label))) (length ds))))
      (record! t stmt clause index #t loc)))
  ;; maybe_record_in_goto_queue; T is the innermost try-finally or #f
  (define (maybe-record! t g)
    (when t
      (cond
        ;; EXPR_LOCATION of a LABEL_DECL operand is UNKNOWN_LOCATION
        [(gcond? g)
         (record-label! t g 'true (gcond-true-label g) #f)
         (record-label! t g 'false (gcond-false-label g) #f)]
        [(ggoto? g) (record-label! t g #f (ggoto-dest g) (stmt-loc g))]
        [(greturn? g)
         (set-tf-may-return! t #t)
         (record! t g #f -1 #f (stmt-loc g))])))

  ;; do_goto_redirection / do_return_redirection
  (define (goto-redirect! t q finlab)
    (set-qn-cont! q (gimple-build-goto (list-ref (tf-dests t) (qn-index q))))
    (set-qn-repl! q (list (gimple-build-goto finlab (qn-loc q)))))
  (define (return-redirect! q finlab)
    (set-qn-cont! q (qn-stmt q))
    (set-qn-repl! q (list (gimple-build-goto finlab (qn-loc q)))))
  (define (redirect! t q finlab)
    (if (< (qn-index q) 0) (return-redirect! q finlab) (goto-redirect! t q finlab)))

  ;; gimple_seq_copy of one statement
  (define (copy-stmt g) (stmt-set-loc g (stmt-loc g)))
  (define (find-repl t stmt clause)
    (for/first ([q (in-list (tf-queue t))] #:when (and (eq? (qn-stmt q) stmt) (eq? (qn-clause q) clause)))
      (qn-repl q)))
  (define (set-cond-label c clause l)
    (if (eq? clause 'true)
        (gcond (stmt-loc c) (stmt-flags c) (gcond-code c) (gcond-lhs c) (gcond-rhs c) l (gcond-false-label c))
        (gcond (stmt-loc c) (stmt-flags c) (gcond-code c) (gcond-lhs c) (gcond-rhs c) (gcond-true-label c) l)))
  ;; replace_goto_queue_1 over a sequence
  (define (replace-seq t seq)
    (for/fold ([out (pvector-empty)]) ([g (in-pvector seq)])
      (cond
        [(or (ggoto? g) (greturn? g))
         (define r (find-repl t g #f))
         (if r
             (for/fold ([out out]) ([x (in-list r)]) (pvector-cons-right out (stmt-set-loc x (stmt-loc g))))
             (pvector-cons-right out g))]
        [(gcond? g)
         ;; replace_goto_queue_cond_clause, true label first; a single goto
         ;; retargets the label, anything else goes behind a new label
         (define-values (c extra)
           (for/fold ([c g] [extra '()]) ([clause (in-list '(true false))])
             (define r (find-repl t g clause))
             (cond
               [(not r) (values c extra)]
               [(and (= (length r) 1) (ggoto? (car r))) (values (set-cond-label c clause (ggoto-dest (car r))) extra)]
               [else
                (define lab (new-label! (stmt-loc g)))
                (values (set-cond-label c clause lab)
                        (append extra (list (gimple-build-label lab)) (map copy-stmt r)))])))
         (for/fold ([out (pvector-cons-right out c)]) ([x (in-list extra)]) (pvector-cons-right out x))]
        [(gtry? g)
         (pvector-cons-right out (gtry (stmt-loc g) (stmt-flags g) (replace-seq t (gtry-eval g)) (replace-seq t (gtry-cleanup g))
                                       (gtry-kind g)))]
        [else (pvector-cons-right out g)])))
  (define (replace! t)
    (unless (null? (tf-queue t))
      (set-tf-top-seq! t (replace-seq t (tf-top-seq t)))))

  ;; an UNKNOWN_LOCATION locus becomes LOC, the statement's block kept
  (define (with-locus g loc)
    (if (loc-has-location? (stmt-loc g))
        g
        (stmt-set-loc g (set-block-loc loc (let ([l (stmt-loc g)]) (and l (gloc-block l)))))))

  ;; lower_try_finally_fallthru_label
  (define (fallthru-label! t)
    (or (tf-fallthru-label t)
        (let ([l (new-label! (stmt-loc (tf-try t)))])
          (set-tf-fallthru-label! t l)
          (when (tf-outer t) (record-in-finally-tree! l (tf-try (tf-outer t))))
          l)))

  ;; copy_gimple_seq_and_replace_locals: a copy in which the labels defined
  ;; in SEQ are fresh copies (copy_decl_no_change: a new uid)
  (define (copy-label! l)
    (define st (unbox stb))
    (define-values (uid st1) (fresh-uid st))
    (define nl (tree-set-attr l 'uid uid))
    (define over (intmap-ref (GS-decl-flags st1) (luid l) #f))
    (set-box! stb (if over (for/fold ([s st1]) ([(k v) (in-hash over)]) (set-decl-flag s nl k v)) st1))
    nl)
  (define (copy-seq-replace-labels seq)
    (define m (make-hash))
    (let mark ([s seq])
      (for ([g (in-pvector s)])
        (cond
          [(glabel? g) (hash-set! m (luid (glabel-label g)) (copy-label! (glabel-label g)))]
          [(gtry? g) (mark (gtry-eval g)) (mark (gtry-cleanup g))]
          [else (void)])))
    (define (rl l) (if (label? l) (hash-ref m (luid l) l) l))
    (let copy ([s seq])
      (for/fold ([o (pvector-empty)]) ([g (in-pvector s)])
        (pvector-cons-right
         o
         (cond
           [(glabel? g) (glabel (stmt-loc g) (stmt-flags g) (rl (glabel-label g)))]
           [(ggoto? g) (ggoto (stmt-loc g) (stmt-flags g) (rl (ggoto-dest g)))]
           [(gcond? g) (gcond (stmt-loc g) (stmt-flags g) (gcond-code g) (gcond-lhs g) (gcond-rhs g)
                              (rl (gcond-true-label g)) (rl (gcond-false-label g)))]
           [(gswitch? g)
            (define (case-rl c) (tree-set-operand c 2 (rl (tree-operand c 2))))
            (gswitch (stmt-loc g) (stmt-flags g) (gswitch-index g) (case-rl (gswitch-default-case g))
                     (for/fold ([v (pvector-empty)]) ([c (in-pvector (gswitch-cases g))]) (pvector-cons-right v (case-rl c))))]
           [(gtry? g) (gtry (stmt-loc g) (stmt-flags g) (copy (gtry-eval g)) (copy (gtry-cleanup g)) (gtry-kind g))]
           [else (copy-stmt g)])))))
  ;; lower_try_finally_dup_block
  (define (dup-block seq outer loc)
    (define new (for/fold ([o (pvector-empty)]) ([g (in-pvector (copy-seq-replace-labels seq))])
                  (pvector-cons-right o (with-locus g loc))))
    (collect! new (and outer (tf-try outer)))
    new)

  ;; ---- the try-finally cases ----
  ;; lower_try_finally_nofallthru
  (define (nofallthru! outer t eval1)
    (define tp (tf-try t))
    (define lab (new-label! (stmt-loc tp)))
    (set-tf-top-seq! t (pvector-cons-right eval1 (gimple-build-label lab)))
    (for ([q (in-list (tf-queue t))]) (redirect! t q lab))
    (replace! t)
    (set-tf-top-seq! t (pvector-append (tf-top-seq t) (lower-seq outer (gtry-cleanup tp)))))

  ;; lower_try_finally_onedest
  (define (onedest! outer t eval1)
    (define tp (tf-try t))
    (define tloc (stmt-loc tp))
    (set-tf-top-seq! t eval1)
    (define finally (for/fold ([o (pvector-empty)]) ([g (in-pvector (lower-seq outer (gtry-cleanup tp)))])
                      (pvector-cons-right o (with-locus g tloc))))
    (cond
      ;; only reachable through the fallthru edge: the blocks run together
      [(tf-may-fallthru t) (set-tf-top-seq! t (pvector-append eval1 finally))]
      [else
       (define finlab (new-label! tloc))
       (set-tf-top-seq! t (pvector-append (pvector-cons-right eval1 (gimple-build-label finlab)) finally))
       (define done?
         (cond
           [(tf-may-return t)
            (for ([q (in-list (tf-queue t))]) (return-redirect! q finlab))
            (replace! t)
            #f]
           [else
            (for ([q (in-list (tf-queue t))]) (goto-redirect! t q finlab))
            (replace! t)
            (cond
              [(and (tf-fallthru-label t) (equal? (luid (car (tf-dests t))) (luid (tf-fallthru-label t))))
               (set-tf-fallthru-label! t #f)
               #t]
              [else #f])]))
       ;; the original goto / return right after the finally block
       (unless done?
         (define x (qn-cont (car (tf-queue t))))
         (set-tf-top-seq! t (pvector-cons-right (tf-top-seq t) x))
         (maybe-record! outer x))]))

  ;; lower_try_finally_copy
  (define (copy! outer t eval1)
    (define tp (tf-try t))
    (define tloc (stmt-loc tp))
    (define finally (gtry-cleanup tp))
    (set-tf-top-seq! t eval1)
    (define new-stmts (pvector-empty))
    (define (emit! g) (set! new-stmts (pvector-cons-right new-stmts g)))
    (define (emit-seq! s) (set! new-stmts (pvector-append new-stmts s)))
    (when (tf-may-fallthru t)
      (emit-seq! (lower-seq outer (dup-block finally outer tloc)))
      (emit! (gimple-build-goto (fallthru-label! t) tloc)))
    (define queue (tf-queue t))
    (unless (null? queue)
      (define return-index (length (tf-dests t)))
      (define (slot q) (if (< (qn-index q) 0) return-index (qn-index q)))
      (define firsts (make-vector (add1 return-index) #f))
      (define labels (make-vector (add1 return-index) #f))
      (for ([q (in-list queue)]) (unless (vector-ref firsts (slot q)) (vector-set! firsts (slot q) q)))
      ;; one copy of the finally block per destination, in index order
      ;; (the return last)
      (for ([i (in-range (add1 return-index))])
        (define q (vector-ref firsts i))
        (when q
          (define lab (new-label! tloc))
          (vector-set! labels i lab)
          (redirect! t q lab)
          (emit! (gimple-build-label lab))
          (emit-seq! (lower-seq outer (dup-block finally outer (qn-loc q))))
          (emit! (qn-cont q))
          (maybe-record! outer (qn-cont q))))
      (for ([q (in-list queue)])
        (unless (eq? (vector-ref firsts (slot q)) q)
          (redirect! t q (vector-ref labels (slot q)))))
      (replace! t))
    ;; linked after replace_goto_queue, so the new gotos are not replaced
    (set-tf-top-seq! t (pvector-append (tf-top-seq t) new-stmts)))

  ;; estimate_num_insns_seq (eni_size_weights), a GIMPLE_TRY counted as
  ;; its two sequences
  (define (estimate-seq seq)
    (for/sum ([g (in-pvector seq)])
      (if (gtry? g)
          (+ (estimate-seq (gtry-eval g)) (estimate-seq (gtry-cleanup g)))
          (estimate-num-insns (unbox stb) g))))
  (define (stack-restore-call? g)
    (and (gcall? g)
         (let ([d (gcall-fndecl g)]) (and d (equal? (tree-attr d 'name #f) "__builtin_stack_restore")))))
  ;; decide_copy_try_finally (no EH_ELSE in C)
  (define (decide-copy? ndests finally)
    (define st (unbox stb))
    (cond
      [(not (optimize? st))
       (for/and ([g (in-pvector finally)])
         (or (and (gassign? g) (tree-clobber-p (gassign-rhs1 g))) (stack-restore-call? g)))]
      [else
       (define f-estimate (* (add1 (estimate-seq finally)) ndests))
       (define sw-estimate (+ 10 (* 2 ndests)))
       (if (> (GS-optimize st) 1)
           (or (< f-estimate 100) (< f-estimate (* sw-estimate 2)))
           (or (< f-estimate 40) (< (* f-estimate 2) (* sw-estimate 3))))]))

  ;; lower_try_finally -> the replacement sequence
  (define (lower-try-finally outer tp)
    (define t (tf tp outer '() '() #f #f #f (pvector-empty)))
    (define eval1 (lower-seq t (gtry-eval tp)))
    (set-tf-may-fallthru! t (gimple-seq-may-fallthru eval1))
    (define ndests (+ (length (tf-dests t)) (if (tf-may-fallthru t) 1 0) (if (tf-may-return t) 1 0)))
    (cond
      ;; the finally block is not reachable
      [(zero? ndests) (set-tf-top-seq! t eval1)]
      [(not (gimple-seq-may-fallthru (gtry-cleanup tp))) (nofallthru! outer t eval1)]
      [(= ndests 1) (onedest! outer t eval1)]
      [(decide-copy? ndests (gtry-cleanup tp)) (copy! outer t eval1)]
      [else (error 'lower-eh "lower_try_finally_switch is not ported (~a destinations)" ndests)])
    (if (tf-fallthru-label t)
        (pvector-cons-right (tf-top-seq t) (gimple-build-label (tf-fallthru-label t)))
        (tf-top-seq t)))

  ;; lower_eh_constructs_1 / _2; T the innermost try-finally or #f
  (define (lower-seq t seq)
    (for/fold ([out (pvector-empty)]) ([g (in-pvector seq)])
      (cond
        [(or (gcond? g) (ggoto? g) (greturn? g)) (maybe-record! t g) (pvector-cons-right out g)]
        [(gtry? g)
         (unless (eq? (gtry-kind g) 'finally) (error 'lower-eh "GIMPLE_TRY_CATCH is not ported"))
         (pvector-append out (lower-try-finally t g))]
        [else (pvector-cons-right out g)])))

  (collect! body #f)
  (define out (lower-seq #f body))
  (values out (unbox stb)))
