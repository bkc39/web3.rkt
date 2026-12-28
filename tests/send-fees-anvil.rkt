#lang racket/base

(module+ test
  (require racket/list
           racket/match
           rackunit
           web3
           (only-in "helpers/accounts.rkt" anvil-keys)
           "helpers/fees.rkt"
           (only-in "util.rkt" anvil-alice anvil-bob))

  (define alice (local-signer (hex-string->secret-key (first anvil-keys))))

  ;; The current provider, as a node without eth_maxPriorityFeePerGas.
  (define (hiding-method)
    (define node (current-provider))
    (mock-provider
     (lambda (method params)
       (if (equal? method "eth_maxPriorityFeePerGas")
           (rpc-call "eth_noSuchMethod" params #:provider node)
           (rpc-call method params #:provider node)))))

  (define (mine-transfer tip)
    (send-transaction/receipt anvil-bob anvil-alice #:gas-limit 21000
                              #:max-priority-fee-per-gas tip #:max-fee-per-gas (gwei->wei 5)))

  (define (mined-info receipt)
    (eth-get-transaction-by-hash (receipt-transaction-hash receipt)))

  (define (base-fee-of receipt)
    (block-base-fee-per-gas (eth-get-block-by-number (receipt-block-number receipt))))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping fee anvil tests: anvil not found")]
    [else
     (test-case "N1: on the same chain, a fill has the fees web3.py gives it from the fee history"
       (define rows (fee-vectors 'anvil))
       (check-equal? (length rows) 3)
       (for ([row (in-list rows)])
         (match-define (list tips rewards fees) row)
         (with-anvil ()
           (for-each mine-transfer tips)
           (check-equal? (map first (fee-history-reward (eth-fee-history 10 "pending" '(5.0))))
                         rewards)
           (check-equal? (fee-fields (fill-transaction alice anvil-bob #:provider (hiding-method)))
                         fees))))

     (with-anvil ()
       (test-case "N2: a send on a node without the method is mined, and pays the history's fee"
         (mine-transfer (gwei->wei "1.2"))
         (define receipt (send-transaction/receipt alice anvil-bob #:provider (hiding-method)))
         (check-true (receipt-succeeded? receipt))
         (check-equal? (transaction-info-type (mined-info receipt)) 2)
         (check-equal? (receipt-effective-gas-price receipt)
                       (+ (base-fee-of receipt) (gwei->wei "1.2"))))

       (test-case "N3: with a strategy, a send from an address or a signer pays its price"
         (define price (gwei->wei 7))
         (parameterize ([current-gas-price-strategy (lambda (_tx) price)])
           (for ([from (list anvil-alice alice)])
             (define receipt (send-transaction/receipt from anvil-bob))
             (check-equal? (transaction-info-type (mined-info receipt)) 0)
             (check-equal? (receipt-effective-gas-price receipt) price)
             (define-values (_address deployed)
               (deploy-contract/receipt #"\x60\x00\x60\x00\xf3" #:from from))
             (check-equal? (receipt-effective-gas-price deployed) price)
             (define listed
               (send-transaction/receipt from anvil-bob #:access-list (list (list anvil-bob))))
             (check-equal? (transaction-info-type (mined-info listed)) 1)
             (check-equal? (receipt-effective-gas-price listed) price))))

       (test-case "N4: a price below the block's base fee is refused by the node"
         (parameterize ([current-gas-price-strategy (lambda (_tx) 1)])
           (for ([from (list anvil-alice alice)])
             (check-exn exn:fail:web3:rpc? (lambda () (send-transaction from anvil-bob)))))))]))
