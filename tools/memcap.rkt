#lang racket/base
;; Run a Racket program or a raco command under a memory cap.
;;
;;   racket tools/memcap.rkt [--gb N] [--log FILE] -- raco <command> <args> ...
;;   racket tools/memcap.rkt [--gb N] [--log FILE] -- <file.rkt> <args> ...
;;
;; A guard thread reads (current-memory-use), the memory of the whole
;; Racket process, every half second.  Over the cap (default 16 GB) it
;; appends one line (time, memory, cap, command) to the log (default
;; /tmp/memcap.log), prints it to stderr and exits the process with
;; status 137.  The program's own exit (exit n) ends the process as usual.
;; Subprocesses the program starts are not covered.
;;
;; custodian-limit-memory is not used: it does not charge data reachable
;; only from module-level variables (verified 2026-11-18: a program
;; holding its allocations in a module variable grew past 200 GB under a
;; 1 GB custodian limit).

(require racket/cmdline racket/date)

(define gb 16)
(define log-file "/tmp/memcap.log")
(define cmd
  (command-line
   #:once-each
   [("--gb") n "memory cap in GB (default 16)" (set! gb (string->number n))]
   [("--log") f "log file (default /tmp/memcap.log)" (set! log-file f)]
   #:args rest rest))
(when (null? cmd) (raise-user-error 'memcap "missing command"))

(define limit (* gb 1024 1024 1024))
(define (run!)
  (cond
    [(equal? (car cmd) "raco")
     (parameterize ([current-command-line-arguments (list->vector (cdr cmd))])
       (dynamic-require 'raco/main #f))]
    [else
     (define path (path->complete-path (car cmd)))
     (parameterize ([current-command-line-arguments (list->vector (cdr cmd))])
       (dynamic-require `(file ,(path->string path)) #f)
       (define main `(submod (file ,(path->string path)) main))
       (when (module-declared? main #t) (dynamic-require main #f)))]))

(define real-exit (exit-handler))
(define (stop! used)
  (define line (format "~a memcap: ~a MB over the ~a GB cap, stopped: ~a"
                       (date->string (current-date) #t) (quotient used (* 1024 1024)) gb
                       (apply string-append (for/list ([s cmd]) (string-append s " ")))))
  (with-handlers ([exn:fail? void])
    (call-with-output-file log-file (lambda (o) (displayln line o)) #:exists 'append))
  (eprintf "~a\n" line)
  (real-exit 137))
;; the guard: sampling is its job (it does not wait for the program)
(void (thread (lambda ()
                (let guard ()
                  (define used (current-memory-use))
                  (when (> used limit) (stop! used))
                  (sleep 0.5)
                  (guard)))))
(run!)
