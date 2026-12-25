#lang racket/base

;; The Guide's program that has USDC accept a permit, on a fork of the mainnet node that
;; WEB3_FORK_URL names.  The run is skipped without the variable or without anvil.

(module+ test
  (require (only-in racket/file file->string)
           racket/match
           rackunit
           (only-in web3 current-anvil-path eth-chain-id http-provider-url url->http-provider)
           (only-in "canned-node.rkt" call-with-canned-node error-body result-body)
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

  ;; A fork keeps mainnet's chain id unless anvil is given another.
  (define (program-chain-id)
    (match (manual-page-forms page "racketblock")
      [(list _ ... `(with-anvil (#:args (list ,_ ... "--chain-id" ,id)) ,_ ...)) id]
      [_ "1"]))

  (define (fork-problem url)
    (define id
      (with-handlers ([exn:fail? (lambda (_) #f)])
        (eth-chain-id #:provider (url->http-provider url))))
    (match id
      [1 #f]
      [#f "the node that WEB3_FORK_URL names gave no chain id"]
      [_ (format "the node that WEB3_FORK_URL names is on chain ~a, not mainnet" id)]))

  (define (problem-of-node reply)
    (call-with-canned-node (list reply)
                           (lambda (node _seen) (fork-problem (http-provider-url node)))))

  (test-case "the Guide's program does not keep mainnet's chain id, and the Guide shows its own"
    (check-not-equal? (program-chain-id) "1")
    (check-regexp-match (format "^chain ~a," (program-chain-id)) (shown-output)))

  (test-case "a node that is not mainnet's is refused by its chain id, and its URL is not shown"
    (define (answers id)
      (lambda (request) (result-body (hash-ref request 'id) id)))
    (check-false (problem-of-node (answers "0x1")))
    (check-equal? (problem-of-node (answers "0x7a69"))
                  "the node that WEB3_FORK_URL names is on chain 31337, not mainnet")
    (check-equal? (problem-of-node
                   (lambda (request) (error-body (hash-ref request 'id) -32601 "no such method")))
                  "the node that WEB3_FORK_URL names gave no chain id"))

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
       (define problem (fork-problem fork-url))
       (when problem
         (fail problem))
       (check-equal? (guide-program-output (cons (permit-types-definition)
                                                 (manual-page-forms page "racketblock"))
                                           fork-url)
                     (shown-output)))]))
