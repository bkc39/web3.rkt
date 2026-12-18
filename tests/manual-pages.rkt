#lang racket/base

(module+ test
  (require (only-in racket/file file->lines file->string)
           (only-in racket/list dropf remove-duplicates second)
           racket/match
           (only-in racket/path path-has-extension?)
           (only-in racket/string string-contains? string-prefix? string-split)
           rackunit
           (only-in "helpers/manual.rkt" manual-evaluator-files))

  (define scribblings (collection-file-path "scribblings" "web3"))

  (define (files-in dir extension)
    (for/list ([path (in-directory dir)]
               #:when (path-has-extension? path extension))
      path))

  (define (pages part)
    (files-in (build-path scribblings part) #".scrbl"))

  (define guide-tags
    (for*/list ([page (in-list (pages "guide"))]
                [tag (in-list (regexp-match* #px"#:tag \"([^\"]+)\"" (file->string page)
                                             #:match-select second))])
      tag))

  (define (evaluators-read-by-tests)
    (remove-duplicates
     (for*/list ([file (in-list (files-in (collection-file-path "tests" "web3") #".rkt"))]
                 [name (in-list (regexp-match* #px"\\(check-manual-examples\\s+'([a-z-]+)"
                                               (file->string file)
                                               #:match-select second))])
       (string->symbol name))))

  (define (from-line prefix lines)
    (memf (lambda (line) (string-prefix? line prefix)) lines))

  (define (opening-line page)
    (define lines (file->lines page))
    (match-define (cons _ after) (or (from-line "@defmodule[" lines) (from-line "@title[" lines)))
    (match-define (cons line _) (dropf after (lambda (line) (equal? line ""))))
    line)

  (define guide-requires '("racket/list" "racket/match" "web3"))

  (define (racketmodname module)
    (format "@racketmodname[~a]" module))

  (test-case "each evaluator a test reads belongs to one page"
    (define evaluators (evaluators-read-by-tests))
    (check-true (> (length evaluators) 10) (format "~a" evaluators))
    (for ([evaluator (in-list evaluators)])
      (check-equal? (length (manual-evaluator-files evaluator)) 1
                    (format "~a is read by ~a" evaluator (manual-evaluator-files evaluator)))))

  (test-case "the Guide names every library its examples require"
    (define concepts (file->string (build-path scribblings "guide" "concepts.scrbl")))
    (for ([module (in-list guide-requires)])
      (check-true (string-contains? concepts (racketmodname module)) module))
    (for* ([page (in-list (pages "guide"))]
           [text (in-value (file->string page))]
           [required (in-list (regexp-match* #px"make-base-eval '\\(require ([^)]*)\\)" text
                                             #:match-select second))]
           [module (in-list (string-split required))]
           #:unless (member module guide-requires))
      (check-true (string-contains? text (racketmodname module))
                  (format "~a requires ~a" page module))))

  (test-case "every Reference page opens with a link to the Guide section that introduces it"
    (for ([page (in-list (pages "reference"))])
      (define line (opening-line page))
      (match (regexp-match #px"^@guide-introduction\\[\"([^\"]+)\"\\]$" line)
        [(list _ tag)
         (check-not-false (member tag guide-tags)
                          (format "~a links to ~a, which no Guide page defines" page tag))]
        [#f (fail (format "~a opens with ~s" page line))]))))
