#lang racket/base

(require racket/contract/base
         (only-in racket/contract contract-first-order get/build-late-neg-projection make-contract)
         (only-in "eth/receipt.rkt" receipt?)
         (only-in "private/argument.rkt" closed-call/c)
         (only-in "private/contracts.rkt" from/c sender/c)
         (only-in "private/eth-params.rkt" block-param/c block-param->string)
         "private/exn.rkt"
         (only-in "private/fill-keywords.rkt" define/filling filling-> sending->)
         (only-in "private/fill.rkt"
                  current-gas-price-strategy
                  fill-transaction
                  node-gas-estimate
                  rpc-gas-price-strategy)
         (only-in "private/opaque.rkt" opaque-> opaque/c)
         (only-in "private/send.rkt"
                  call-order
                  call-transaction
                  send-signed-transaction
                  send-signed-transaction/receipt
                  send-transaction
                  send-transaction/receipt)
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
(define fresh-strategy/c
  (and/c strategy-procedure/c
         (closed-call/c (-> (opaque/c 'hash? "a hash table" hash?) strategy-price/c))))

;; A table rather than an impersonator property, which a procedure impersonating a wrapped strategy
;; would have too, though it may give any price.
(define wrapped-strategies (make-weak-hasheq))
(define gas-price-strategy/c
  (make-contract
   #:name (contract-name fresh-strategy/c)
   #:first-order (contract-first-order fresh-strategy/c)
   #:late-neg-projection
   (lambda (blame)
     (define project ((get/build-late-neg-projection fresh-strategy/c) blame))
     (lambda (strategy neg)
       (cond
         [(hash-ref wrapped-strategies strategy #f) strategy]
         [else
          (define wrapped (project strategy neg))
          (hash-set! wrapped-strategies wrapped #t)
          wrapped])))))

(define/filling (estimate-transaction who from to order #:block [block "latest"])
  (define (request tx provider)
    (rpc-call "eth_estimateGas" (list tx (block-param->string block)) #:provider provider))
  (node-gas-estimate who (call-order who from to order request)))
