#lang racket/base

(module+ test
  (require (only-in racket/list first last)
           rackunit
           web3
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "util.rkt" anvil-alice anvil-bob raised word))

  (define alice (local-signer (hex-string->secret-key (first anvil-keys))))

  ;; Writes 1 to slot 0 (PUSH1 1 PUSH1 0 SSTORE STOP), which costs more when the slot holds
  ;; another value.
  (define writes-one (hex-string->bytes "0x600160005500"))
  (define contract (integer->address #xacc1))

  ;; Answers as `node` does, and runs `after` once it has answered an estimate.
  (struct moving (node after)
    #:methods gen:provider
    [(define (provider-request p method params)
       (begin0 (rpc-call method params #:provider (moving-node p))
               (when (equal? method "eth_estimateGas")
                 ((moving-after p)))))])

  (define (hold! value)
    (anvil-set-storage-at contract 0 (word value)))

  (define (send-as-the-chain-moves from . margin)
    (hold! 1)
    (define node (current-provider))
    (define racing (moving node (lambda () (parameterize ([current-provider node]) (hold! 2)))))
    (keyword-apply send-transaction/receipt
                   (if (null? margin) '(#:provider) '(#:gas-margin #:provider))
                   (append margin (list racing))
                   (list from contract)))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping gas margin anvil tests: anvil not found")]
    [else
     (with-anvil ()
       (anvil-set-code contract writes-one)

       (test-case "A1: a send whose cost rises after its estimate succeeds, from an address or a signer"
         (hold! 1)
         (define estimate (estimate-transaction anvil-alice contract))
         (for ([from (list anvil-alice alice)])
           (define receipt (send-as-the-chain-moves from))
           (check-true (receipt-succeeded? receipt))
           (check-true (> (receipt-gas-used receipt) estimate))
           (check-equal? (transaction-info-gas-limit
                          (eth-get-transaction-by-hash (receipt-transaction-hash receipt)))
                         (+ estimate 100000))))

       (test-case "A2: the same send with a margin of 0 is mined and runs out of gas"
         (for ([from (list anvil-alice alice)])
           (define e (raised (lambda () (send-as-the-chain-moves from 0))))
           (check-pred exn:fail:web3:transaction? e)
           (check-eq? (exn->halt e) 'out-of-gas)))

       (test-case "A3: gas not used is not paid for: a margin does not change what a transfer costs"
         (define (cost . fields)
           (define before (eth-get-balance anvil-alice))
           (define receipt
             (keyword-apply send-transaction/receipt '(#:gas-margin) fields
                            (list anvil-alice anvil-bob)))
           (check-equal? (- before (eth-get-balance anvil-alice))
                         (* 21000 (receipt-effective-gas-price receipt)))
           (receipt-gas-used receipt))
         (check-equal? (cost 0) 21000)
         (check-equal? (cost 100000) 21000))

       (test-case "A4: a send of all but the gas of a transfer needs a margin of 0"
         (define cap (gwei->wei 10))
         (define key (generate-secret-key))
         (define signer (local-signer key))
         (anvil-set-balance (signer-address signer) (ether->wei 1))
         (define (sweep margin)
           (send-transaction/receipt signer anvil-bob
                                     #:value (- (ether->wei 1) (* 21000 cap))
                                     #:max-fee-per-gas cap #:gas-margin margin))
         (define e (raised (lambda () (sweep 100000))))
         (check-pred exn:fail:web3:rpc? e)
         (check-regexp-match #rx"[Ii]nsufficient funds" (exn-message e))
         (check-equal? (eth-get-transaction-count (signer-address signer)) 0)
         (check-true (receipt-succeeded? (sweep 0)))))

     (with-anvil (#:args '("--gas-limit" "100000"))
       (test-case "A5: a limit above the block's is refused by the node, and a margin of 0 is sent"
         (define count (eth-get-transaction-count anvil-alice))
         (for ([from (list anvil-alice alice)])
           (define e (raised (lambda () (send-transaction/receipt from anvil-bob))))
           (check-pred exn:fail:web3:rpc? e))
         (check-equal? (eth-get-transaction-count anvil-alice) count)
         (check-true (receipt-succeeded?
                      (send-transaction/receipt anvil-alice anvil-bob #:gas-margin 0)))))]))
