#lang racket/base

;; The Guide's programs that run on a copy of mainnet: a permit USDC accepts and a swap on Uniswap.
;; Each runs on a fork of the mainnet node that WEB3_FORK_URL names, and is skipped without the
;; variable or without anvil.

(module+ test
  (require (only-in racket/file file->string)
           racket/match
           rackunit
           (only-in web3 current-anvil-path eth-chain-id http-provider-url url->http-provider)
           (only-in "canned-node.rkt" call-with-canned-node error-body result-body)
           (only-in "helpers/guide-program.rkt" guide-program-output)
           (only-in "helpers/manual.rkt" manual-page-forms))

  (define (guide-page name)
    (collection-file-path name "web3" "scribblings" "guide"))
  (define permit-page (guide-page "permit.scrbl"))
  (define uniswap-page (guide-page "uniswap.scrbl"))

  (define (permit-types-definition)
    (findf (match-lambda
             [`(define permit-types ,_) #t]
             [_ #f])
           (manual-page-forms permit-page "examples")))

  ;; The chapter's bindings and addresses, without the forms that read from the node.
  (define (uniswap-definitions)
    (filter (match-lambda
              [(or `(define-contract ,_ ...) `(define ,_ ,(? string?))) #t]
              [_ #f])
            (manual-page-forms uniswap-page "examples")))

  (define (shown-output)
    (match (regexp-match* #px"@verbatim\\[#:indent 2\\]\\{\n(.*?)\\}" (file->string permit-page)
                          #:match-select cadr)
      [(list output) output]))

  (define (anvil-arguments page)
    (match (manual-page-forms page "racketblock")
      [(list _ ... `(with-anvil (#:args ,arguments) ,_ ...)) arguments]))

  (define (typed-data-domains form)
    (match form
      [`(typed-data ,_types ,_primary-type ,domain ,_message) (list domain)]
      [(cons head tail) (append (typed-data-domains head) (typed-data-domains tail))]
      [_ '()]))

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

  (test-case "the Guide's copies of mainnet keep its chain id, and the permit's output shows it"
    (for ([page (in-list (list permit-page uniswap-page))])
      (check-equal? (anvil-arguments page) '(list "--fork-url" mainnet)))
    (check-regexp-match #rx"^chain 1," (shown-output)))

  (test-case "the program reads the name, version and chain id of the permit's domain"
    (check-match (typed-data-domains (manual-page-forms permit-page "racketblock"))
                 (list `(hash 'name (,_ ...)
                              'version (,_ ...)
                              'chainId (,_ ...)
                              'verifyingContract usdc))))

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

  (define (fork-output forms)
    (define problem (fork-problem fork-url))
    (when problem
      (fail problem))
    (guide-program-output forms fork-url))

  (cond
    [(not fork-url)
     (displayln "skipping the programs on a mainnet fork: WEB3_FORK_URL is not set")]
    [(not (current-anvil-path))
     (displayln "skipping the programs on a mainnet fork: anvil not found")]
    [else
     (test-case "USDC accepts the permit and its spender moves the tokens, as the Guide shows"
       (check-equal? (fork-output (cons (permit-types-definition)
                                        (manual-page-forms permit-page "racketblock")))
                     (shown-output)))
     (test-case "the Uniswap chapter's swap buys USDC on a fork"
       (define output
         (fork-output (append (uniswap-definitions)
                              (manual-page-forms uniswap-page "racketblock"))))
       (check-regexp-match #px"^\"[0-9]+(\\.[0-9]+)?\"\n$" output)
       (check-regexp-match #px"[1-9]" output))]))
