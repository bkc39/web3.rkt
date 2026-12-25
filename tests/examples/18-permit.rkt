#lang racket/base

(module+ test
  (require (only-in racket/string string-split)
           rackunit
           (only-in web3/rpc hex-string->bytes)
           (only-in "../helpers/examples.rkt" example-output example-tests)
           (only-in "../helpers/secrets.rkt" check-no-leak))

  (define key
    (hex-string->bytes "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))

  (define expected
    '("domain separator is the token's: #t"
      "signed by 0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266, nonce 0"
      "bob may spend 250, nonce 1"
      "bob holds 250, alice 750"
      "transactions alice has sent, with the deployment: 1"
      "the same permit again: WrongSigner"))

  (example-tests "18-permit" #:anvil
    (define output (example-output "18-permit"))

    (test-case "X1: bob submits alice's permit, moves her tokens, and cannot submit it again"
      (check-equal? (string-split output "\n") expected))

    (test-case "X2: the output shows no part of the key"
      (check-no-leak output #:secret key))))
