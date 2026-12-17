#lang racket/base

(module+ test
  (require (only-in racket/file file->lines file->string)
           (only-in racket/list dropf)
           (only-in racket/match match-define)
           (only-in racket/path path-has-extension?)
           (only-in racket/string string-prefix?)
           rackunit
           (only-in "helpers/manual.rkt" manual-evaluator-files))

  (define scribblings (collection-file-path "scribblings" "web3"))

  (define (pages part)
    (for/list ([path (in-list (directory-list (build-path scribblings part) #:build? #t))]
               #:when (path-has-extension? path #".scrbl"))
      path))

  (define guide-tags
    (for*/list ([page (in-list (pages "guide"))]
                [tag (in-list (regexp-match* #px"#:tag \"([^\"]+)\"" (file->string page)
                                             #:match-select cadr))])
      tag))

  (define (opening-line page)
    (define lines (file->lines page))
    (define head
      (or (memf (lambda (line) (string-prefix? line "@defmodule[")) lines)
          (memf (lambda (line) (string-prefix? line "@title[")) lines)))
    (car (dropf (cdr head) (lambda (line) (equal? line "")))))

  (test-case "each evaluator a test reads is used by one Reference page"
    (for ([owner (in-list '([account-eval "account"]
                            [contract-eval "contract"]
                            [description-eval "abi"]
                            [event-eval "event"]
                            [event-type-eval "abi"]
                            [instance-eval "contract"]
                            [rlp-eval "rlp"]
                            [send-eval "send"]
                            [signer-eval "signer"]
                            [transaction-eval "transaction"]))])
      (match-define (list evaluator page) owner)
      (check-equal? (manual-evaluator-files evaluator)
                    (list (format "reference/~a.scrbl" page))
                    (symbol->string evaluator))))

  (test-case "every Reference page opens with a link to the Guide section that introduces it"
    (for ([page (in-list (pages "reference"))])
      (define line (opening-line page))
      (define tag (regexp-match #px"^@guide-introduction\\[\"([^\"]+)\"\\]$" line))
      (check-not-false tag (format "~a opens with ~s" page line))
      (when tag
        (check-not-false (member (cadr tag) guide-tags)
                         (format "~a links to ~a, which no Guide page defines" page (cadr tag)))))))
