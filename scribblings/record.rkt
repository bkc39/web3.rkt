#lang racket/base

(require (only-in racket/cmdline command-line)
         (only-in racket/file file->string)
         (only-in racket/path path-has-extension?)
         ;; whole-module: define-runtime-path needs bindings only-in strips
         racket/runtime-path
         (only-in web3/anvil current-anvil-path)
         (only-in "logged-eval.rkt" current-logs-directory))

(provide anvil-chapters
         record-chapter
         record-chapters)

(define-runtime-path scribblings-dir ".")
(define-runtime-module-path-index logged-eval "logged-eval.rkt")

(define chapter-use #px"\\(make-anvil-eval \"([^\"]+)\"[\\s)]")

(define (anvil-chapters [dir scribblings-dir])
  (for*/hash ([path (in-directory dir)]
              #:when (and (path-has-extension? path #".scrbl") (file-exists? path))
              [name (in-list (regexp-match* chapter-use (file->string path) #:match-select cadr))])
    (values name (simplify-path path))))

(define (record-chapters [names '()] #:into [dir (current-logs-directory)])
  (unless (current-anvil-path)
    (raise-user-error 'record "anvil not found; put it on PATH or set WEB3_ANVIL"))
  (define chapters (anvil-chapters))
  (define known (sort (hash-keys chapters) string<?))
  (define scrbls
    (for/list ([name (in-list (if (null? names) known names))])
      (hash-ref chapters
                name
                (lambda ()
                  (raise-user-error 'record
                                    "no chapter records ~s; the chapters are ~s"
                                    name
                                    known)))))
  (for ([scrbl (in-list scrbls)])
    (record-chapter scrbl dir)))

(define (record-chapter scrbl dir)
  (define custodian (make-custodian))
  (define environment (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! environment #"WEB3_DOCS" #"record")
  (define here (variable-reference->namespace (#%variable-reference)))
  (dynamic-wind
   void
   (lambda ()
     (parameterize ([current-custodian custodian]
                    [current-environment-variables environment]
                    [current-logs-directory dir]
                    [current-namespace (make-base-namespace)])
       ;; The chapter must see this current-logs-directory, not a fresh instance's.
       (namespace-attach-module here (module-path-index-resolve logged-eval))
       (dynamic-require scrbl 'doc)))
   (lambda ()
     (custodian-shutdown-all custodian)
     (for ([path (in-list (if (directory-exists? dir) (directory-list dir #:build? #t) '()))]
           #:when (path-has-extension? path #".recording"))
       (delete-file path)))))

(module+ main
  (define names
    (command-line #:usage-help
                  "Runs the named chapters' examples (all when none is named) against anvil"
                  "and writes what it answered to scribblings/logs/."
                  #:args names
                  names))
  (record-chapters names))
