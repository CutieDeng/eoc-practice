#lang racket/base
;; gcc-match/vendor.rkt: the GCC source files vendored as generator input,
;; with their provenance in MANIFEST.rktd.
;;
;;   racket gcc-match/vendor.rkt fetch  --gcc-git DIR [--tag TAG ...]
;;       copy the source files (gcc/match.pd, gcc/tree.def) of each tag
;;       (default: the manifest's tags) out of a local GCC clone (git show
;;       TAG:PATH) into vendor/<version>/ and rewrite MANIFEST.rktd
;;   racket gcc-match/vendor.rkt import-generated --gcc-git DIR --tag TAG --file F --generator TEXT [--dest REL]
;;       copy a file GCC's build generates from TAG's sources (cfn-operators.pd:
;;       gencfn-macros -o) into vendor/<version>/ and record it, with the
;;       generator command, as a 'generated entry (no git blob); --dest REL
;;       stores it elsewhere in this directory (the oracle/ listings)
;;   racket gcc-match/vendor.rkt forget --path REL
;;       drop REL's manifest entry and delete the file
;;   racket gcc-match/vendor.rkt verify [--gcc-git DIR] [--remote]
;;       always: each vendored file's sha256 and git blob id match the
;;       manifest; with --gcc-git: the tag still names the recorded tag
;;       object and commit and TAG:PATH is the recorded blob; with --remote:
;;       the upstream repository (git ls-remote, network) has the same tag
;;       object and commit
;;
;; The test submodule runs the local check (no clone, no network).
(require racket/port racket/system racket/list racket/string racket/file racket/date racket/path)
(provide manifest-path read-manifest verify-local)

(define here (let-values ([(d _n _x) (split-path (path->complete-path (syntax-source #'here)))]) d))
(define manifest-path (build-path here "MANIFEST.rktd"))
(define upstream "https://gcc.gnu.org/git/gcc.git")
(define default-tags '("releases/gcc-12.5.0" "releases/gcc-15.2.0"))
(define source-paths '("gcc/match.pd" "gcc/tree.def"))

(define (read-manifest) (call-with-input-file manifest-path read))
(define (field e k) (cdr (assq k e)))

(define (hex bs) (string-append* (for/list ([b (in-bytes bs)]) (string-append (if (< b 16) "0" "") (number->string b 16)))))
(define (sha256-hex bs) (hex (sha256-bytes bs)))
;; git hash-object: sha1 of "blob <length>\0" followed by the content
(define (git-blob-id bs) (hex (sha1-bytes (bytes-append (string->bytes/utf-8 (format "blob ~a" (bytes-length bs))) #"\0" bs))))

(define (git dir . args)
  (define out (open-output-bytes)) (define err (open-output-bytes))
  (define ok (parameterize ([current-output-port out] [current-error-port err])
               (apply system* (find-executable-path "git") "-C" dir args)))
  (unless ok (error 'vendor "git ~a failed: ~a" (string-join args) (get-output-string err)))
  (get-output-bytes out))
(define (git-line dir . args) (string-trim (bytes->string/utf-8 (apply git dir args))))

(define (version-of tag) (cadr (regexp-match #rx"^releases/gcc-(.*)$" tag)))
(define (vendored-path tag sp) (format "vendor/~a/~a" (version-of tag) (path->string (file-name-from-path sp))))

(define (fetch dir tags)
  (define entries
    (for*/list ([tag (in-list tags)] [source-path (in-list source-paths)])
      (define bs (git dir "show" (format "~a:~a" tag source-path)))
      (define rel (vendored-path tag source-path))
      (make-directory* (path-only (build-path here rel)))
      (call-with-output-file (build-path here rel) (lambda (o) (write-bytes bs o)) #:exists 'truncate)
      (list (cons 'path rel)
            (cons 'source-path source-path)
            (cons 'tag tag)
            (cons 'tag-object (git-line dir "rev-parse" tag))
            (cons 'commit (git-line dir "rev-parse" (format "~a^{commit}" tag)))
            (cons 'commit-date (git-line dir "log" "-1" "--format=%cI" (format "~a^{commit}" tag)))
            (cons 'blob (git-line dir "rev-parse" (format "~a:~a" tag source-path)))
            (cons 'sha256 (sha256-hex bs))
            (cons 'bytes (bytes-length bs))
            (cons 'license "GPL-3.0-or-later")
            (cons 'fetched (today)))))
  (define kept (if (file-exists? manifest-path)
                   (filter (lambda (e) (assq 'generator e)) (field (read-manifest) 'files))
                   '()))
  (write-manifest! (append entries kept))
  (printf "fetched ~a file(s)\n" (length entries)))
(define (write-manifest! entries)
  (call-with-output-file manifest-path #:exists 'truncate
    (lambda (o)
      (displayln ";; gcc-match/MANIFEST.rktd: provenance of the vendored GCC files (written by vendor.rkt)" o)
      (write (list (cons 'upstream upstream) (cons 'files entries)) o)
      (newline o))))
(define (today) (parameterize ([date-display-format 'iso-8601]) (date->string (seconds->date (current-seconds) #f))))
;; a generated file: copied, recorded with the tag's commit and the generator
(define (import-generated dir tag file generator [dest #f])
  (define bs (file->bytes file))
  (define rel (or dest (format "vendor/~a/~a" (version-of tag) (path->string (file-name-from-path file)))))
  (make-directory* (path-only (build-path here rel)))
  (call-with-output-file (build-path here rel) (lambda (o) (write-bytes bs o)) #:exists 'truncate)
  (define e (list (cons 'path rel)
                  (cons 'tag tag)
                  (cons 'tag-object (git-line dir "rev-parse" tag))
                  (cons 'commit (git-line dir "rev-parse" (format "~a^{commit}" tag)))
                  (cons 'generator generator)
                  (cons 'sha256 (sha256-hex bs))
                  (cons 'bytes (bytes-length bs))
                  (cons 'license "GPL-3.0-or-later")
                  (cons 'fetched (today))))
  (define old (filter (lambda (x) (not (equal? (field x 'path) rel))) (field (read-manifest) 'files)))
  (write-manifest! (append old (list e)))
  (printf "imported ~a\n" rel))

;; -> list of problem strings (empty when everything matches)
(define (verify-local [m (read-manifest)])
  (append*
   (for/list ([e (in-list (field m 'files))])
     (define p (build-path here (field e 'path)))
     (cond
       [(not (file-exists? p)) (list (format "~a: missing" (field e 'path)))]
       [else
        (define bs (file->bytes p))
        (filter values
                (list (and (not (equal? (sha256-hex bs) (field e 'sha256))) (format "~a: sha256 mismatch" (field e 'path)))
                      (and (assq 'blob e) (not (equal? (git-blob-id bs) (field e 'blob))) (format "~a: git blob mismatch" (field e 'path)))
                      (and (not (= (bytes-length bs) (field e 'bytes))) (format "~a: size mismatch" (field e 'path)))))]))))

(define (verify-clone dir m)
  (append*
   (for/list ([e (in-list (field m 'files))])
     (define tag (field e 'tag))
     (filter values
             (list (and (not (equal? (git-line dir "rev-parse" tag) (field e 'tag-object))) (format "~a: tag object differs in ~a" tag dir))
                   (and (not (equal? (git-line dir "rev-parse" (format "~a^{commit}" tag)) (field e 'commit))) (format "~a: commit differs in ~a" tag dir))
                   (and (assq 'blob e)
                        (not (equal? (git-line dir "rev-parse" (format "~a:~a" tag (field e 'source-path))) (field e 'blob)))
                        (format "~a: blob differs in ~a" tag dir)))))))

;; git ls-remote UPSTREAM refs/tags/TAG refs/tags/TAG^{}: the tag object and
;; the peeled commit
(define (verify-remote m)
  (define url (field m 'upstream))
  (append*
   (for/list ([e (in-list (field m 'files))])
     (define tag (field e 'tag))
     (define lines (string-split (git-line (current-directory) "ls-remote" url (format "refs/tags/~a" tag) (format "refs/tags/~a^{}" tag)) "\n"))
     (define refs (for/hash ([l (in-list lines)]) (let ([w (string-split l)]) (values (cadr w) (car w)))))
     (filter values
             (list (and (not (equal? (hash-ref refs (format "refs/tags/~a" tag) #f) (field e 'tag-object))) (format "~a: upstream tag object differs" tag))
                   (and (not (equal? (hash-ref refs (format "refs/tags/~a^{}" tag) #f) (field e 'commit))) (format "~a: upstream commit differs" tag)))))))

(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (define (opt name) (let ([t (member name args)]) (and t (pair? (cdr t)) (cadr t))))
  (define (opts name) (let loop ([a args]) (cond [(null? a) '()] [(and (equal? (car a) name) (pair? (cdr a))) (cons (cadr a) (loop (cddr a)))] [else (loop (cdr a))])))
  (case (and (pair? args) (car args))
    [("fetch")
     (define dir (or (opt "--gcc-git") (error 'vendor "fetch needs --gcc-git DIR")))
     (define tags (let ([t (opts "--tag")]) (if (pair? t) t (if (file-exists? manifest-path) (remove-duplicates (map (lambda (e) (field e 'tag)) (field (read-manifest) 'files))) default-tags))))
     (fetch dir tags)]
    [("import-generated")
     (import-generated (or (opt "--gcc-git") (error 'vendor "needs --gcc-git"))
                       (or (opt "--tag") (error 'vendor "needs --tag"))
                       (or (opt "--file") (error 'vendor "needs --file"))
                       (or (opt "--generator") (error 'vendor "needs --generator"))
                       (opt "--dest"))]
    [("forget")
     (define rel (or (opt "--path") (error 'vendor "needs --path")))
     (define m (read-manifest))
     (write-manifest! (filter (lambda (e) (not (equal? (field e 'path) rel))) (field m 'files)))
     (when (file-exists? (build-path here rel)) (delete-file (build-path here rel)))
     (printf "forgot ~a\n" rel)]
    [("verify")
     (define m (read-manifest))
     (define problems (append (verify-local m)
                              (let ([d (opt "--gcc-git")]) (if d (verify-clone d m) '()))
                              (if (member "--remote" args) (verify-remote m) '())))
     (for ([p (in-list problems)]) (eprintf "~a\n" p))
     (printf "~a file(s), ~a problem(s)\n" (length (field m 'files)) (length problems))
     (exit (if (null? problems) 0 1))]
    [else (eprintf "usage: vendor.rkt fetch --gcc-git DIR [--tag TAG ...] | verify [--gcc-git DIR] [--remote]\n") (exit 2)]))

(module+ test
  (require rackunit)
  (check-equal? (verify-local) '()))
