#lang racket/base

(module+ test
  (require (only-in racket/list make-list)
           racket/match
           racket/runtime-path
           rackunit
           (only-in web3 http-provider-url)
           (only-in "../canned-node.rkt" call-with-canned-node error-body result-body)
           (only-in "../helpers/examples.rkt" example-lines example-tests))

  (define-runtime-path recorded "17-mainnet.rktd")

  (define answers
    (for/hash ([entry (in-list (call-with-input-file recorded read))])
      (match-define (list method params result) entry)
      (values (list method params) result)))

  (define (recorded-answer request)
    (match-define (hash-table ('id id) ('method method) ('params params)) request)
    (match (hash-ref answers (list method params) #f)
      [#f (error-body id -32601 (format "not recorded: ~a ~s" method params))]
      [result (result-body id result)]))

  (define expected
    '("chain 1, block 26641957"
      "in the pool: 7550569.230692 USDC and 5569.007340708001398292 ether"
      "1 ether buys 1351.510171 USDC"
      "what the pool gained in each swap since block 26641858"
      "  -169626.141957 USDC, 128.260098967183244273 ether"
      "  18434.816194 USDC, -14.139748113375273028 ether"
      "  137684.355018 USDC, -103.424741140601410414 ether"
      "  856.996032 USDC, -0.63192506228807811 ether"))

  (example-tests "17-mainnet"
    (test-case "X1: the chain, the pool, a quote and its swaps, from answers recorded on mainnet"
      (call-with-canned-node
       (make-list (hash-count answers) recorded-answer)
       (lambda (node _seen)
         (parameterize ([current-environment-variables
                         (environment-variables-copy (current-environment-variables))])
           (putenv "ETH_RPC_URL" (http-provider-url node))
           (check-equal? (example-lines "17-mainnet") expected)))))))
