#lang racket/base

(module+ test
  (require rackunit
           (only-in "../helpers/examples.rkt" example-lines example-tests)
           (only-in "../helpers/recorded-node.rkt" call-with-recorded-node))

  (define expected
    '("chain 1, block 26641957"
      "in the pair: 7550569.230692 USDC and 5569.007340708001398292 WETH"
      "1 WETH buys 1351.510171 USDC"
      "what the pair gained in each swap since block 26641858"
      "  -169626.141957 USDC, 128.260098967183244273 WETH"
      "  18434.816194 USDC, -14.139748113375273028 WETH"
      "  137684.355018 USDC, -103.424741140601410414 WETH"
      "  856.996032 USDC, -0.63192506228807811 WETH"))

  (example-tests "17-mainnet"
    (test-case "X1: the chain, the pair, a quote and its swaps, from answers recorded on mainnet"
      (call-with-recorded-node
       (lambda (url)
         (parameterize ([current-environment-variables
                         (environment-variables-copy (current-environment-variables))])
           (putenv "ETH_RPC_URL" url)
           (check-equal? (example-lines "17-mainnet") expected)))))))
