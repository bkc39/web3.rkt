#lang racket/base

;; The Guide's programs that run on a copy of mainnet: a permit USDC accepts and a swap on Uniswap.
;; Each runs on a fork of the mainnet node that WEB3_FORK_URL names, and is skipped without the
;; variable or without anvil.

(module+ test
  (require (only-in racket/file file->string)
           (only-in racket/list append-map filter-map last)
           racket/match
           rackunit
           web3
           (only-in "canned-node.rkt"
                    call-with-canned-node echo-id error-body requests-of result-body)
           (only-in "helpers/guide-program.rkt" guide-program-output substitute)
           (only-in "helpers/manual.rkt" manual-page-forms)
           (only-in "util.rkt" anvil-alice))

  (define (guide-page name)
    (collection-file-path name "web3" "scribblings" "guide"))
  (define permit-page (guide-page "permit.scrbl"))
  (define uniswap-page (guide-page "uniswap.scrbl"))

  (define (permit-types-definition)
    (findf (match-lambda
             [`(define permit-types ,_) #t]
             [_ #f])
           (manual-page-forms permit-page "examples")))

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

  (define (subforms form)
    (match form
      [(list parts ...) (cons form (append-map subforms parts))]
      [_ '()]))

  (define (page-subforms page)
    (subforms (manual-page-forms page "racketblock")))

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
    (check-equal? (filter-map (match-lambda
                                [`(typed-data ,_types ,_primary-type ,domain ,_message) domain]
                                [_ #f])
                              (page-subforms permit-page))
                  '((hash 'name (usdc-token-name usdc)
                          'version (usdc-token-version usdc)
                          'chainId (eth-chain-id)
                          'verifyingContract usdc))))

  (define (router-send? form)
    (match form
      [(cons (? symbol? name) _) (regexp-match? #rx"^router-swap-" (symbol->string name))]
      [_ #f]))

  (test-case "each program sends to the router once, and gives neither gas nor a margin"
    (for ([page (in-list (list permit-page uniswap-page))])
      (match (filter router-send? (page-subforms page))
        [(list send)
         (check-false (memq '#:gas send))
         (check-false (memq '#:gas-margin send))]
        [sends (fail (format "~a sends to the router" (length sends)))])))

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
    (guide-program-output forms fork-url))

  (define-contract pair
    (event Sync ([reserve0 uint112] [reserve1 uint112])))
  (define-contract token
    "function balanceOf(address) view returns (uint256)")
  (define usdc/weth "0xB4e16d0168e52d35CaCD2c6185b44281Ec28C9Dc")
  (define usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")

  ;; A public node may answer the second read from a backend a few blocks behind the first one's.
  (define (latest-trade-block node)
    (define to (- (eth-block-number #:provider node) 5))
    (define from (- to 99))
    (match (contract-logs usdc/weth pair-sync-event
                          #:from-block from #:to-block to #:provider node)
      ['() (error 'latest-trade-block
                  "the pair logged nothing in the 100 blocks from ~a to ~a: run the test again"
                  from to)]
      [trades (log-block-number (last trades))]))

  (test-case "a range in which the pair logged nothing is an error, and ends before the head"
    (call-with-canned-node
     (list (echo-id "0x3e8") (echo-id '()))
     (lambda (node seen)
       (check-exn #rx"logged nothing in the 100 blocks from 896 to 995: run the test again"
                  (lambda () (latest-trade-block node)))
       (check-match (requests-of seen "eth_getLogs")
                    (list (list (hash-table ('fromBlock "0x380") ('toBlock "0x3e3") _ ...)))))))

  (test-case "replacing a form that the page does not have is an error that shows the form"
    (check-equal? (substitute '((f (g 1)) (g 1)) '(g 1) '(h (g 1))) '((f (h (g 1))) (h (g 1))))
    (check-exn #rx"the page no longer has \\(g 2\\)"
               (lambda () (substitute '((f (g 1))) '(g 2) '(h)))))

  ;; anvil estimates at its clock's time, which starts at the forked block's and runs on.  Set back
  ;; once the program has read the block, it is nearly always still at the time of the pair's trade
  ;; when the swap is estimated, and an estimate made then is enough only with the margin.
  (define (started-at block forms)
    (substitute (substitute forms
                            '(list "--fork-url" mainnet)
                            `(list "--fork-url" mainnet
                                   "--fork-block-number" ,(number->string block)))
                '(eth-get-block-by-number "latest")
                '(let ([latest (eth-get-block-by-number "latest")])
                   (rpc-call "evm_setTime" (list (block-timestamp latest)))
                   latest)))

  (cond
    [(not fork-url)
     (displayln "skipping the programs on a mainnet fork: WEB3_FORK_URL is not set")]
    [(not (current-anvil-path))
     (displayln "skipping the programs on a mainnet fork: anvil not found")]
    [(fork-problem fork-url) => fail]
    [else
     (define node (url->http-provider fork-url))
     (define permit-program
       (cons (permit-types-definition) (manual-page-forms permit-page "racketblock")))
     (define swap-program
       (append (uniswap-definitions) (manual-page-forms uniswap-page "racketblock")))

     (define (check-swap-buys program block)
       (define held (token-balance-of usdc anvil-alice #:block block #:provider node))
       (define holds (read (open-input-string (fork-output program))))
       (check > (units->wei holds 6) held))

     (test-case "USDC accepts the permit and its spender moves the tokens, as the Guide shows"
       (check-equal? (fork-output permit-program) (shown-output)))
     (test-case "the permit's program prints the same from a block in which the pair traded"
       (check-equal? (fork-output (started-at (latest-trade-block node) permit-program))
                     (shown-output)))
     (test-case "the permit's program prints the same when the buyer's code refuses ether"
       (define refuse-ether "0x5f5ffd")
       (check-equal? (fork-output (substitute permit-program
                                              '(eth-accounts)
                                              `(let ([accounts (eth-accounts)])
                                                 (anvil-set-code (first accounts) ,refuse-ether)
                                                 accounts)))
                     (shown-output)))
     (test-case "USDC answers a permit for a wrong domain with invalid signature"
       (check-exn #rx"invalid signature"
                  (lambda ()
                    (fork-output (substitute permit-program '(usdc-token-version usdc) "1")))))
     (test-case "the Uniswap chapter's swap buys USDC on a fork"
       (check-swap-buys swap-program "latest"))
     (test-case "the Uniswap chapter's swap buys USDC from a block in which the pair traded"
       (define block (latest-trade-block node))
       (check-swap-buys (started-at block swap-program) block))]))
