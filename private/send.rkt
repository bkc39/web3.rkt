#lang racket/base

(require (only-in racket/match match)
         "../abi.rkt"
         (only-in "../address.rkt" address->checksum-string)
         (only-in "../eth.rkt" eth-call)
         (only-in (submod "../eth.rkt" internal) wait-for-receipt/who)
         (only-in "../eth/receipt.rkt" receipt-block-number receipt-contract-address receipt-status)
         (only-in (submod "../eth/receipt.rkt" internal) jsexpr->receipt-of)
         (only-in "../halt.rkt" exn->halt)
         "../rpc.rkt"
         (only-in (submod "../signer.rkt" internal) raise-signer signer-sign-transaction/who)
         "../transaction.rkt"
         "exn.rkt"
         "fill-keywords.rkt"
         "fill.rkt"
         "node.rkt"
         "sent.rkt"
         (only-in "signer.rkt" signer?))

(provide call-order
         call-transaction
         call-transaction/who
         receipt-timeout
         send-signed-transaction
         send-signed-transaction/who
         send-signed-transaction/receipt
         send-signed-transaction/receipt/who
         send-transaction
         send-transaction/receipt
         submit)

(define receipt-timeout (make-parameter 30.0))

(define (of-transaction what tx-hash)
  (format "~a of transaction ~a" what tx-hash))

(define (unread-receipt _who raw _tx-hash)
  raw)

(define (outcome who tx-hash provider creates?)
  (define raw (wait-for-receipt/who 'wait-for-receipt tx-hash unread-receipt
                                    #:timeout (receipt-timeout) #:provider provider))
  (define receipt (jsexpr->receipt-of who raw tx-hash (of-transaction "" tx-hash)))
  (cond
    [(not (receipt-status receipt))
     (raise-node-missing who (of-transaction "receipt status" tx-hash))]
    [(and creates? (eqv? (receipt-status receipt) 1) (not (receipt-contract-address receipt)))
     (raise-node-missing who (of-transaction "receipt contract address" tx-hash))]
    [else receipt]))

;; `stx` is the transaction signed here, or #f.  A receipt of a contract
;; creation, `creates?`, has the contract's address.
(define (settle who tx-hash stx tx errors provider creates?)
  (define ->sent (sent-transaction who tx-hash stx))
  (define receipt
    (call-after-sending ->sent (lambda () (outcome who tx-hash provider creates?))))
  (match (receipt-status receipt)
    [1 receipt]
    [0
     (define block (receipt-block-number receipt))
     (define-values (revert halt tail)
       (call-replaying ->sent (lambda () (replay tx block errors provider))))
     (raise (exn:fail:web3:transaction
             (format "~a: transaction ~a failed in block ~a: ~a" who tx-hash block tail)
             (current-continuation-marks)
             receipt
             revert
             halt))]))

(define (rpc-replay-outcome e errors)
  (define revert (rpc-exn->revert e #:errors errors))
  (cond
    [revert (values revert #f (format "reverted with ~a" (abi-revert->string revert)))]
    [else (values #f (exn->halt e) (exn:fail:web3:rpc-rpc-message e))]))

(define (replay tx block errors provider)
  (with-handlers ([exn:fail:web3:rpc? (lambda (e) (rpc-replay-outcome e errors))]
                  [exn:fail?
                   (lambda (e) (values #f #f (format "replaying it raised: ~a" (exn-message e))))])
    (eth-call tx block #:provider provider)
    (values #f #f "replaying it did not fail")))

;;;; sending

(define (signed-for who signer tx address provider)
  (define stx
    (parameterize ([current-provider provider])
      (signer-sign-transaction/who who signer tx)))
  (define sender (signed-transaction-sender stx))
  (if (equal? sender address)
      stx
      (raise-signer who 'wrong-signer
                    "the transaction's sender is ~a, not the address it was filled for ~a"
                    sender address)))

(define (send-raw who signer to order margin)
  (define provider (fill-order-provider order))
  (define-values (address tx) (fill who signer to order margin))
  (define stx (signed-for who signer tx address provider))
  (define tx-hash (signed-transaction-hash stx))
  (define raw (bytes->hex-string (signed-transaction->bytes stx)))
  (define answer
    (call-raising-reverts
     (fill-order-errors order)
     (lambda ()
       (call-sending (sent-transaction who tx-hash stx) provider "eth_sendRawTransaction"
                     (lambda ()
                       (rpc-call "eth_sendRawTransaction" (list raw) #:provider provider))))))
  (if (and (string? answer) (string=? (string-downcase answer) tx-hash))
      stx
      (raise (sent-answer who tx-hash stx answer))))

(define (replay-object stx)
  (define tx (signed-transaction-transaction stx))
  (call-object #:from (signed-transaction-sender stx) #:to (transaction-to tx)
               #:data (transaction-data tx) #:value (transaction-value tx)
               #:gas (transaction-gas-limit tx)
               #:access-list (and (positive? (transaction-type tx)) (transaction-access-list tx))))

(define (send-raw/receipt who signer to order margin #:creates? [creates? #f])
  (define stx (send-raw who signer to order margin))
  (define tx-hash (signed-transaction-hash stx))
  (values tx-hash
          (settle who tx-hash stx (replay-object stx) (fill-order-errors order)
                  (fill-order-provider order) creates?)))

(define/sending (send-signed-transaction who signer to order margin)
  (signed-transaction-hash (send-raw who signer to order margin)))

(define/sending (send-signed-transaction/receipt who signer to order margin)
  (define-values (_tx-hash receipt) (send-raw/receipt who signer to order margin))
  receipt)

;;;; contract paths

(define (check-width who kw v bits)
  (when (>= v (expt 2 bits))
    (raise-conflict who "~a is more than a transaction's ~a bits hold" kw bits)))

(define (submit who sender #:to to #:data data #:value value #:gas gas #:gas-margin margin
                #:errors errors #:provider provider)
  (check-width who '#:value value 256)
  (check-width who '#:gas (or gas 0) 64)
  (define order
    (fill-order #:value value #:data data #:gas-limit gas #:errors errors #:provider provider))
  (if (signer? sender)
      (send-raw/receipt who sender to order margin #:creates? (not to))
      (send-from-node/receipt who sender to order margin #:creates? (not to))))

;;;; signed by the node

(define (send-from-node who address to given margin)
  (define provider (fill-order-provider given))
  (check-order who given)
  (when (fill-order-chain-id given)
    (node-chain-id who given provider))
  (define order (order/strategy address to given))
  (define fees (node-fees who order))
  (define gas
    (filled-gas-limit who order margin (order->call-object order address to #f) provider))
  (define tx (apply order-object address to order 'gas-limit gas fees))
  (define tx-hash
    (call-raising-reverts
     (fill-order-errors order)
     (lambda ()
       (call-sending (sent-from who (address->checksum-string address)) provider "eth_sendTransaction"
                     (lambda ()
                       (node-hash->string who "transaction hash"
                                          (rpc-call "eth_sendTransaction" (list tx)
                                                    #:provider provider)))))))
  (values tx-hash gas))

(define (send-from-node/receipt who address to order margin #:creates? [creates? #f])
  (define-values (tx-hash gas) (send-from-node who address to order margin))
  (values tx-hash
          (settle who tx-hash #f (order->call-object order address to gas)
                  (fill-order-errors order) (fill-order-provider order) creates?)))

(define/sending (send-transaction who sender to order margin)
  (define-values (tx-hash _gas)
    (if (signer? sender)
        (values (signed-transaction-hash (send-raw who sender to order margin)) #f)
        (send-from-node who sender to order margin)))
  tx-hash)

(define/sending (send-transaction/receipt who sender to order margin)
  (define-values (_tx-hash receipt)
    (if (signer? sender)
        (send-raw/receipt who sender to order margin)
        (send-from-node/receipt who sender to order margin)))
  receipt)

;;;; calls

(define (call-order who from to order request)
  (define provider (fill-order-provider order))
  (check-order who order)
  (define address (and from (sender-address who from)))
  (when (fill-order-chain-id order)
    (node-chain-id who order provider))
  (define tx (given-object address to order))
  (call-raising-reverts (fill-order-errors order) (lambda () (request tx provider))))

(define/filling (call-transaction who from to order #:block [block "latest"])
  (define (request tx provider) (eth-call tx block #:provider provider))
  (call-order who from to order request))
