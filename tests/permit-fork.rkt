#lang racket/base

;; The Guide's program that has USDC accept a permit, on a fork of the mainnet node that
;; WEB3_FORK_URL names.  Skipped without the variable or without anvil.

(module+ test
  (require (only-in racket/file file->string)
           racket/match
           rackunit
           (only-in web3 current-anvil-path)
           (only-in "helpers/guide-program.rkt" guide-program-output)
           (only-in "helpers/manual.rkt" manual-page-forms))

  (define page (collection-file-path "permit.scrbl" "web3" "scribblings" "guide"))

  (define (permit-types-definition)
    (findf (match-lambda
             [`(define permit-types ,_) #t]
             [_ #f])
           (manual-page-forms page "examples")))

  (define (shown-output)
    (match (regexp-match* #px"@verbatim\\[#:indent 2\\]\\{\n(.*?)\\}" (file->string page)
                          #:match-select cadr)
      [(list output) output]))

  (define fork-url
    (match (getenv "WEB3_FORK_URL")
      [(or #f "") #f]
      [url url]))

  (cond
    [(not fork-url)
     (displayln "skipping the permit on a mainnet fork: WEB3_FORK_URL is not set")]
    [(not (current-anvil-path))
     (displayln "skipping the permit on a mainnet fork: anvil not found")]
    [else
     (test-case "USDC accepts a permit signed here: the Guide's program prints what the Guide shows"
       (define output
         (guide-program-output (cons (permit-types-definition)
                                     (manual-page-forms page "racketblock"))
                               fork-url))
       (display output)
       (check-equal? output (shown-output)))]))
