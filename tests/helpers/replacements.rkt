#lang racket/base

;; Shared by the tests of replacements (#43): transactions as a node gives them while they are pending
;; and once they are mined, and what web3.py sent in place of some.

(require (only-in racket/list filter-map)
         racket/match
         (only-in racket/port port->list)
         racket/runtime-path
         web3
         (only-in "../util.rkt" anvil-bob filled-hash)
         (only-in "mock.rkt" filling raw-answer)
         (only-in "signers.rkt" signer0))

(provide gwei
         info-json
         pool
         raw->hash
         replacement-vectors
         signed)

(define gwei (expt 10 9))

(define-runtime-path vectors-path "../vectors/replacements.rktd")

(define vectors (call-with-input-file vectors-path (lambda (in) (port->list read in))))

(define (replacement-vectors kind)
  (filter-map (match-lambda
                [(cons (== kind) row) row]
                [_ #f])
              vectors))

;; The hash of a transaction sent raw.
(define (raw->hash raw)
  (raw-answer (list raw)))

;; A transaction of signer0's to Bob, signed: legacy with a #:price, and otherwise of type 2.  A legacy
;; one with no #:chain-id is of the time before EIP-155.
(define (signed #:from [signer signer0]
                #:chain-id [chain-id 31337]
                #:nonce [nonce 7]
                #:to [to anvil-bob]
                #:value [value 5]
                #:data [data #"\1\2"]
                #:gas-limit [gas-limit 60000]
                #:price [price #f]
                #:listed [listed #f]
                #:cap [cap (* 10 gwei)]
                #:priority [priority gwei])
  (signer-sign-transaction
   signer
   (cond
     [(and price listed)
      (eip2930-transaction #:chain-id chain-id #:nonce nonce #:gas-price price #:gas-limit gas-limit
                           #:to to #:value value #:data data #:access-list listed)]
     [price
      (legacy-transaction #:chain-id chain-id #:nonce nonce #:gas-price price #:gas-limit gas-limit
                          #:to to #:value value #:data data)]
     [else
      (eip1559-transaction #:chain-id chain-id #:nonce nonce #:max-priority-fee-per-gas priority
                           #:max-fee-per-gas cap #:gas-limit gas-limit #:to to #:value value
                           #:data data #:access-list (or listed '()))])))

;; `stx` as go-ethereum gives it: pending, or in block `number`.  A pending transaction's gasPrice is
;; its fee cap.
(define (info-json stx #:in [number #f])
  (define tx (signed-transaction-transaction stx))
  (define type (transaction-type tx))
  (define signature (signed-transaction-signature stx))
  (define parity (signature-y-parity signature))
  (define sent (transaction->jsexpr tx #:from (signed-transaction-sender stx)))
  (define price (if (= type 2) (transaction-max-fee-per-gas tx) (transaction-gas-price tx)))
  (define legacy-v
    (match (transaction-chain-id tx)
      [#f (+ 27 parity)]
      [chain-id (+ 35 (* 2 chain-id) parity)]))
  (define fields
    (hash-set* (hash-remove (hash-remove sent 'data) 'accessList)
               'hash (signed-transaction-hash stx)
               'from (string-downcase (signed-transaction-sender stx))
               'to (match (transaction-to tx) [#f 'null] [to (string-downcase to)])
               'input (bytes->hex-string (transaction-data tx))
               'type (number->hex-string type)
               'gasPrice (number->hex-string price)
               'blockHash (if number (filled-hash #\b) 'null)
               'blockNumber (if number (number->hex-string number) 'null)
               'transactionIndex (if number "0x0" 'null)
               'v (number->hex-string (if (zero? type) legacy-v parity))
               'r (number->hex-string (signature-r signature))
               's (number->hex-string (signature-s signature))))
  (if (zero? type)
      fields
      (hash-set* fields
                 'accessList (map (match-lambda
                                    [(cons address keys)
                                     (hasheq 'address address
                                             'storageKeys (map bytes->hex-string keys))])
                                  (transaction-access-list tx))
                 'yParity (number->hex-string parity))))

;; The answers of a node that has the transaction `json` and no other, or none with #f; it signs for
;; an account, and takes whatever it is sent.
(define (pool json #:sent [sent (filled-hash #\c)] . overrides)
  (define (transaction params)
    (match params
      [(list hash) (if (and json (equal? hash (hash-ref json 'hash))) json 'null)]))
  (define base
    (hash-set* (filling) "eth_getTransactionByHash" transaction "eth_sendTransaction" sent))
  (apply hash-set* base overrides))
