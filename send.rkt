#lang racket/base

(require racket/contract/base
         (only-in "eth/receipt.rkt" receipt?)
         (only-in "private/argument.rkt" closed-call/c)
         (only-in "private/contracts.rkt" from/c sender/c)
         (only-in "private/eth-params.rkt" block-param/c block-param->string)
         "private/exn.rkt"
         (only-in "private/opaque.rkt" opaque-> opaque/c)
         (only-in "private/send.rkt"
                  call-order
                  call-transaction
                  current-gas-price-strategy
                  define/filling
                  fill-transaction
                  filling->
                  node-gas-estimate
                  rpc-gas-price-strategy
                  send-signed-transaction
                  send-signed-transaction/receipt
                  send-transaction
                  send-transaction/receipt
                  sending->)
         (only-in (submod "signer.rkt" internal) signer/c)
         (only-in "rpc.rkt" rpc-call)
         (only-in "transaction.rkt" transaction? uint256/c)
         (only-in (submod "transaction.rkt" internal) transaction-hash/c))

(provide (struct-out exn:break:web3:sent)
         (struct-out exn:fail:web3:fill)
         (struct-out exn:fail:web3:sent)
         (contract-out
          [call-transaction (filling-> from/c [#:block block-param/c] bytes?)]
          [current-gas-price-strategy (parameter/c (or/c #f gas-price-strategy/c))]
          [estimate-transaction
           (filling-> from/c [#:block block-param/c] exact-nonnegative-integer?)]
          [fill-transaction (sending-> sender/c transaction?)]
          [rpc-gas-price-strategy (opaque-> hash? uint256/c)]
          [send-signed-transaction (sending-> signer/c transaction-hash/c)]
          [send-signed-transaction/receipt (sending-> signer/c receipt?)]
          [send-transaction (sending-> sender/c transaction-hash/c)]
          [send-transaction/receipt (sending-> sender/c receipt?)]))

(define strategy-procedure/c
  (opaque/c 'procedure? "a procedure of one argument"
            (lambda (v) (and (procedure? v) (procedure-arity-includes? v 1)))))
(define strategy-price/c
  (opaque/c '(or/c #f uint256/c) "#f or an integer in [0, 2^256)" (or/c #f uint256/c)))
(define gas-price-strategy/c
  (and/c strategy-procedure/c
         (closed-call/c (-> (opaque/c 'hash? "a hash table" hash?) strategy-price/c))))

(define/filling (estimate-transaction who from to order #:block [block "latest"])
  (define (request tx provider)
    (rpc-call "eth_estimateGas" (list tx (block-param->string block)) #:provider provider))
  (node-gas-estimate who (call-order who from to order request)))
