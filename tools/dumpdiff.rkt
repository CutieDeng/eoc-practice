#lang racket/base
;; racket tools/dumpdiff.rkt [--fx DIR] [--ver V] [--fn F] [--max N] NAME
;;
;; Per-function divergence analysis of our -O1 stage dumps against GCC's,
;; modulo numbering (src/component/gimple/dump-canon.rkt).  For each GCC
;; version and function:
;;   - the first stage whose canonical dump differs, with its hunks by
;;     region (messages / decls / body) and kind (changed / order only);
;;   - the stages before it that differ only in numbering (id-only), as a
;;     count and the first of them.
;; NAME is a registered fixture (test/integration/gccast) or, with --fx, a
;; probe whose NAME.VER.O1.* files are in DIR.  Later stages are not shown:
;; a difference usually cascades.
(require racket/cmdline racket/file racket/list racket/string racket/runtime-path)
(define-runtime-path here ".")
(define repo (simplify-path (build-path here 'up)))
(define fxdir (build-path repo "test/integration/gccast"))
(define vers '("15.2.0" "12.5.0"))
(define only-fn #f)
(define mx 12)
(define name
  (command-line
   #:once-each
   [("--fx") d "directory with NAME.VER.O1.* files" (set! fxdir (path->complete-path d))]
   [("--ver") v "one GCC version" (set! vers (list v))]
   [("--fn") f "one function" (set! only-fn f)]
   [("--max") n "lines shown per hunk side" (set! mx (string->number n))]
   #:args (name) name))
(define mod (build-path repo "src/component/gimple/o1-test.rkt"))
(dynamic-require mod #f)
(define ns (module->namespace mod))
(define (get s) (eval s ns))
(define split (get 'split-functions))
(define-values (canon-diff format-hunks)
  (values (dynamic-require (build-path repo "src/component/gimple/dump-canon.rkt") 'canon-diff)
          (dynamic-require (build-path repo "src/component/gimple/dump-canon.rkt") 'format-hunks)))
(for ([ver vers])
  (define tu ((get 'read-gccast-file) (build-path fxdir (format "~a.~a.O1.dat" name ver))))
  (define texts
    (with-handlers ([exn:fail? (lambda (e) (printf "~a ~a: ERROR ~a\n" name ver (exn-message e)) #f)])
      ((get 'stage-texts-for) name tu)))
  (when texts
    (define t1 ((get 'import-tu) tu #:optimize 1))
    (define stages (filter (lambda (s) (and (not ((get 'stage-excluded?) ver s))
                                            (file-exists? (build-path fxdir (format "~a.~a.O1.~a" name ver s)))))
                           (append (get 'lowering-stages) (map (get 'pass-name) ((get 'o1-passes) t1))
                                   (map (get 'pass-name) ((get 'late-passes) t1)))))
    ;; function -> (list first-stage hunks) ; function -> id-only stages
    (define first-div (make-hash)) (define id-only (make-hash))
    (for ([stage stages])
      (define raw-o (hash-ref texts stage ""))
      (define raw-g (file->string (build-path fxdir (format "~a.~a.O1.~a" name ver stage))))
      (define co (split raw-o #:canon? #t)) (define cg (split raw-g #:canon? #t))
      (define so (split raw-o #:canon? #f)) (define sg (split raw-g #:canon? #f))
      (for ([(fname g) (in-hash cg)]
            #:when (or (not only-fn) (equal? fname only-fn))
            #:unless (hash-ref first-div fname #f))
        (define o (hash-ref co fname #f))
        (cond
          [(not o) (hash-set! first-div fname (list stage (list (list 'body 'changed '("<function missing>") '()))))]
          [(not (string=? o g)) (hash-set! first-div fname (list stage (canon-diff o g)))]
          [(not (equal? (hash-ref so fname #f) (hash-ref sg fname #f)))
           (hash-update! id-only fname (lambda (l) (cons stage l)) '())])))
    (define fns (sort (remove-duplicates (append (hash-keys first-div) (hash-keys id-only))) string<?))
    (printf "~a ~a: ~a stages; ~a functions diverge modulo numbering, ~a differ only in numbering somewhere\n"
            name ver (length stages) (hash-count first-div) (length (filter (lambda (f) (hash-ref id-only f #f)) fns)))
    (for ([f fns])
      (define ids (reverse (hash-ref id-only f '())))
      (define fb (hash-ref first-div f #f))
      (printf "  ~a:~a~a\n" f
              (if (null? ids) "" (format " id-only in ~a stage(s) from ~a;" (length ids) (car ids)))
              (if fb (format " first divergence at ~a" (car fb)) " no divergence"))
      (when fb (printf "~a\n" (format-hunks (cadr fb) #:max mx))))))
