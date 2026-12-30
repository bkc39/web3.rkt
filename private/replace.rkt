#lang racket/base

(require (only-in racket/match match)
         (only-in (submod "../eth/transaction-info.rkt" internal)
                  fee-caps-of
                  gas-price-of
                  transaction-info->signed-transaction/who)
         "../eth/transaction-info.rkt"
         "fill-keywords.rkt"
         "fill.rkt"
         (only-in "node.rkt" raise-node-malformed)
         (only-in "replacement.rkt" read-transaction-info)
         (only-in "send.rkt" send-from submit)
         (only-in "signer.rkt" signer?))

(provide modify-transaction
         modify-transaction/receipt
         replace-transaction
         replace-transaction/receipt)

;;;; the old transaction

(define (read-pending who tx-hash address order)
  (define old
    (or (read-transaction-info who tx-hash (fill-order-provider order))
        (raise-fill who 'unknown "the node has no transaction ~a" tx-hash)))
  (define block (transaction-info-block-number old))
  (define from (transaction-info-from old))
  (define nonce (transaction-info-nonce old))
  (define given (or (fill-order-nonce order) nonce))
  (cond
    [block (raise-fill who 'mined "transaction ~a is in block ~a" tx-hash block)]
    [(not (string=? from address))
     (raise-fill who 'sender "transaction ~a is from ~a, not ~a" tx-hash from address)]
    [(not (= given nonce))
     (raise-fill who 'nonce "#:nonce is ~a, but transaction ~a has nonce ~a" given tx-hash nonce)]
    [else old]))

(define (fee-capped? old)
  (and (transaction-info-max-fee-per-gas old) #t))

(define (old-type old)
  (or (transaction-info-type old)
      (if (fee-capped? old) 2 0)))

;; The priority fee and the fee cap: a gas price is both.
(define (old-fees who old)
  (cond
    [(fee-capped? old)
     (match (fee-caps-of who old)
       [(hash-table ('max-priority-fee-per-gas priority) ('max-fee-per-gas cap))
        (values priority cap)])]
    [else
     (define price (gas-price-of who old))
     (values price price)]))

;;;; fees

;; web3.py's: more than the tenth nodes ask for.
(define (raised-fee who fee)
  (define raised (ceiling (* 9/8 fee)))
  (if (< raised (expt 2 256)) raised (raise-node-malformed who "fee of the old transaction" fee)))

(define (order/gas-price-raised who address to order old-price)
  (define given (fill-order-gas-price order))
  (cond
    [(not given)
     (define price-now (or (fill-order-gas-price (order/strategy address to order)) 0))
     (fill-order-set order #:gas-price (max price-now (raised-fee who old-price)))]
    [(> given old-price) order]
    [else
     (raise-fill who 'gas-price "#:gas-price is ~a wei, not above the old transaction's ~a wei"
                 given old-price)]))

(define (order/fee-caps-raised who order old-priority old-cap)
  (define provider (fill-order-provider order))
  (define priority
    (or (fill-order-max-priority-fee-per-gas order)
        (max (priority-fee-now who provider) (raised-fee who old-priority))))
  (define cap
    (or (fill-order-max-fee-per-gas order)
        (max (or (fee-cap-now who priority provider) priority) (raised-fee who old-cap))))
  (when (< cap priority)
    (raise-fill who 'fee-cap "#:max-fee-per-gas is ~a wei, below the priority fee of ~a wei"
                cap priority))
  (fill-order-set order #:type 2 #:max-priority-fee-per-gas priority #:max-fee-per-gas cap))

(define (order/in-place who old address to given)
  (define order (fill-order-set given #:nonce (transaction-info-nonce old)))
  (define-values (old-priority old-cap) (old-fees who old))
  (match (or (fixed-type order) (and (fee-capped? old) 2))
    [2 (order/fee-caps-raised who order old-priority old-cap)]
    [_
     (define old-price old-cap)
     (order/gas-price-raised who address to order old-price)]))

;;;; replacing

(define (replacement-order who tx-hash sender to order)
  (check-order who order)
  (define address (sender-address who sender))
  (order/in-place who (read-pending who tx-hash address order) address to order))

(define/sending (replace-transaction who (tx-hash from to) order margin)
  (send-from who from to (replacement-order who tx-hash from to order) margin))

(define/sending/receipt (replace-transaction/receipt who (tx-hash from to) order margin wait)
  (define-values (_tx-hash receipt)
    (submit who from to (replacement-order who tx-hash from to order) margin wait))
  receipt)

;;;; modifying

(define (old-fields who tx-hash old)
  (define type (old-type old))
  (unless (memv type '(0 1 2))
    (raise-fill who 'type "transaction ~a is type ~a, which cannot be modified" tx-hash type))
  (hasheq 'type type
          'to (transaction-info-to old)
          'value (transaction-info-value old)
          'data (transaction-info-data old)
          'gas-limit (transaction-info-gas-limit old)
          'access-list (match (transaction-info-access-list old)
                         ['() #f]
                         [entries entries])))

;; Two values: the recipient, and the order.
(define (modification-order who tx-hash sender given options)
  (define order-given (fields->fill-order given options))
  (check-order who order-given)
  (define address (sender-address who sender))
  (define old (read-pending who tx-hash address order-given))
  (define kept (old-fields who tx-hash old))
  ;; What a signer signs is what the node says the old transaction is, so its hash and signature must
  ;; hold for that.  A node that signs for an address signs what it likes.
  (when (signer? sender)
    (transaction-info->signed-transaction/who who old))
  (define fields
    (for/fold ([fields kept]) ([(name value) (in-hash given)])
      (hash-set fields name value)))
  (define order (fields->fill-order fields options))
  (define conflict (order-conflict order))
  (when conflict
    (raise-fill who 'type "transaction ~a is type ~a: ~a" tx-hash (old-type old) conflict))
  (define to (hash-ref fields 'to))
  (values to (order/in-place who old address to order)))

;; The gas limit is the old one or the one given, so there is no estimate to add a margin to.
(define no-margin 0)

(define/changing (modify-transaction who (tx-hash from) given options)
  (define-values (to order) (modification-order who tx-hash from given options))
  (send-from who from to order no-margin))

(define/changing/receipt (modify-transaction/receipt who (tx-hash from) given options wait)
  (define-values (to order) (modification-order who tx-hash from given options))
  (define-values (_tx-hash receipt) (submit who from to order no-margin wait))
  receipt)
