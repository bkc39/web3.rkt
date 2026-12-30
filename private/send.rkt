#lang racket/base

(require (only-in racket/match match)
         (only-in "../abi.rkt" abi-revert->string rpc-exn->revert)
         (only-in "../address.rkt" address->checksum-string)
         (only-in "../eth.rkt" eth-call)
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
         (only-in "receipt-wait.rkt" await-receipt)
         (only-in "replacement.rkt" raise-replaced signed-transaction->intent)
         "sent.rkt"
         (only-in "signer.rkt" signer?))

(provide call-order
         call-transaction
         estimate-order
         send-from
         send-signed-transaction
         send-signed-transaction/receipt
         send-transaction
         send-transaction/receipt
         submit)

(define (of-transaction what tx-hash)
  (format "~a of transaction ~a" what tx-hash))

(define (outcome who tx-hash stx wait provider creates?)
  (define-values (receipt reason)
    (await-receipt 'wait-for-receipt tx-hash
                   (lambda (_ raw hash)
                     (jsexpr->receipt-of who raw hash (of-transaction "" hash)))
                   wait provider #:intent (and stx (signed-transaction->intent stx))))
  (cond
    [reason (values receipt reason)]
    [(not (receipt-status receipt))
     (raise-node-missing who (of-transaction "receipt status" tx-hash))]
    [(and creates? (eqv? (receipt-status receipt) 1) (not (receipt-contract-address receipt)))
     (raise-node-missing who (of-transaction "receipt contract address" tx-hash))]
    [else (values receipt #f)]))

;; `stx` is the transaction signed here, or #f.  A receipt of a contract
;; creation, `creates?`, has the contract's address.
(define (settle who tx-hash stx tx wait errors provider creates?)
  (define ->sent (sent-transaction who tx-hash stx))
  (define-values (receipt reason)
    (call-after-sending ->sent (lambda () (outcome who tx-hash stx wait provider creates?))))
  (when reason
    (raise-replaced who tx-hash reason receipt))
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
  (call-with-filled who signer to order margin
                    (lambda (address tx refuse-as!)
                      (send-filled who signer address tx order refuse-as!))))

(define (send-filled who signer address tx order refuse-as!)
  (define provider (fill-order-provider order))
  (define stx (signed-for who signer tx address provider))
  (define tx-hash (signed-transaction-hash stx))
  (define raw (bytes->hex-string (signed-transaction->bytes stx)))
  (define ->sent (sent-transaction who tx-hash stx))
  (define (hand-over)
    (refuse-as! ->sent)
    (rpc-call "eth_sendRawTransaction" (list raw) #:provider provider))
  (define answer
    (call-raising-reverts
     (fill-order-errors order)
     (lambda () (call-sending ->sent provider "eth_sendRawTransaction" hand-over))))
  (if (and (string? answer) (string=? (string-downcase answer) tx-hash))
      stx
      (raise (sent-answer who tx-hash stx answer))))

(define (replay-object stx)
  (define tx (signed-transaction-transaction stx))
  (call-object #:from (signed-transaction-sender stx) #:to (transaction-to tx)
               #:data (transaction-data tx) #:value (transaction-value tx)
               #:gas (transaction-gas-limit tx)
               #:access-list (and (positive? (transaction-type tx)) (transaction-access-list tx))))

(define (send-raw/receipt who signer to order margin wait #:creates? [creates? #f])
  (define stx (send-raw who signer to order margin))
  (define tx-hash (signed-transaction-hash stx))
  (values tx-hash
          (settle who tx-hash stx (replay-object stx) wait (fill-order-errors order)
                  (fill-order-provider order) creates?)))

(define/sending (send-signed-transaction who (signer to) order margin)
  (signed-transaction-hash (send-raw who signer to order margin)))

(define/sending/receipt (send-signed-transaction/receipt who (signer to) order margin wait)
  (define-values (_tx-hash receipt) (send-raw/receipt who signer to order margin wait))
  receipt)

;;;; contract paths

(define (submit who sender to order margin wait)
  (if (signer? sender)
      (send-raw/receipt who sender to order margin wait #:creates? (not to))
      (send-from-node/receipt who sender to order margin wait #:creates? (not to))))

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

(define (send-from-node/receipt who address to order margin wait #:creates? [creates? #f])
  (define-values (tx-hash gas) (send-from-node who address to order margin))
  (values tx-hash
          (settle who tx-hash #f (order->call-object order address to gas) wait
                  (fill-order-errors order) (fill-order-provider order) creates?)))

(define (send-from who sender to order margin)
  (cond
    [(signer? sender) (signed-transaction-hash (send-raw who sender to order margin))]
    [else
     (define-values (tx-hash _gas) (send-from-node who sender to order margin))
     tx-hash]))

(define/sending (send-transaction who (sender to) order margin)
  (send-from who sender to order margin))

(define/sending/receipt (send-transaction/receipt who (sender to) order margin wait)
  (define-values (_tx-hash receipt)
    (if (signer? sender)
        (send-raw/receipt who sender to order margin wait)
        (send-from-node/receipt who sender to order margin wait)))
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

(define (estimate-order who from to order block)
  (define (request tx provider) (node-gas-estimate who tx block provider))
  (call-order who from to order request))

(define/filling (call-transaction who (from to) order #:block [block "latest"])
  (define (request tx provider) (eth-call tx block #:provider provider))
  (call-order who from to order request))
