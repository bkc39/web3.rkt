#lang racket/base

(module+ test
  (require (only-in racket/list first last)
           rackunit
           web3
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "helpers/mock.rkt" call-with-fields)
           (only-in "util.rkt" anvil-alice anvil-bob raised word))

  (define alice (local-signer (hex-string->secret-key (first anvil-keys))))

  ;; Writes 1 to slot 0 (PUSH1 1 PUSH1 0 SSTORE STOP), which costs more when the slot holds
  ;; another value.
  (define writes-one (hex-string->bytes "0x600160005500"))
  (define contract (integer->address #xacc1))

  ;; Writes 0 to slot 0 (PUSH1 0 PUSH1 0 SSTORE STOP), which refunds gas when the slot holds
  ;; another value.
  (define writes-zero (hex-string->bytes "0x600060005500"))
  (define clearing (integer->address #xacc2))

  ;; INVALID, and a call of it with all the gas a call may pass on, whose failure is ignored
  ;; (PUSH1 0 five times, PUSH2 its address, GAS, CALL, STOP).
  (define halts (hex-string->bytes "0xfe"))
  (define halting (integer->address #xbad1))
  (define catches (hex-string->bytes "0x6000600060006000600061bad15af100"))
  (define catching (integer->address #xacc3))

  (struct moving (node after)
    #:methods gen:provider
    [(define (provider-request p method params)
       (begin0 (rpc-call method params #:provider (moving-node p))
               (when (equal? method "eth_estimateGas")
                 ((moving-after p)))))])

  (define (hold! value)
    (anvil-set-storage-at contract 0 (word value)))

  (define (send-as-the-chain-moves from . fields)
    (hold! 1)
    (define node (current-provider))
    (define racing (moving node (lambda () (parameterize ([current-provider node]) (hold! 2)))))
    (call-with-fields send-transaction/receipt (list* '#:provider racing fields) from contract))

  (define (sent-limit receipt)
    (transaction-info-gas-limit (eth-get-transaction-by-hash (receipt-transaction-hash receipt))))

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
           (check-equal? (sent-limit receipt) (+ estimate 100000))))

       (test-case "A2: the same send with a margin of 0 is mined and runs out of gas"
         (for ([from (list anvil-alice alice)])
           (define e (raised (lambda () (send-as-the-chain-moves from '#:gas-margin 0))))
           (check-pred exn:fail:web3:transaction? e)
           (check-eq? (exn->halt e) 'out-of-gas)))

       (test-case "A3: gas not used is not paid for: a margin does not change what a transfer costs"
         (define (gas-used margin)
           (define before (eth-get-balance anvil-alice))
           (define receipt
             (send-transaction/receipt anvil-alice anvil-bob #:gas-margin margin))
           (check-equal? (sent-limit receipt) (+ 21000 margin))
           (check-equal? (- before (eth-get-balance anvil-alice))
                         (* 21000 (receipt-effective-gas-price receipt)))
           (receipt-gas-used receipt))
         (check-equal? (gas-used 0) 21000)
         (check-equal? (gas-used 100000) 21000))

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
         (check-true (receipt-succeeded? (sweep 0))))

       (test-case "A6: an estimate can be more than the gas the same send uses with a margin of 0"
         (anvil-set-code clearing writes-zero)
         (anvil-set-storage-at clearing 0 (word 1))
         (define estimate (estimate-transaction anvil-alice clearing))
         (define receipt (send-transaction/receipt anvil-alice clearing #:gas-margin 0))
         (check-true (receipt-succeeded? receipt))
         (check-equal? (sent-limit receipt) estimate)
         (check-true (> estimate (receipt-gas-used receipt))))

       (test-case "A7: a send that catches the halt of a call it makes spends the margin too"
         (anvil-set-code halting halts)
         (anvil-set-code catching catches)
         (define bare (send-transaction/receipt anvil-alice catching #:gas-margin 0))
         (define margined (send-transaction/receipt anvil-alice catching))
         (check-true (receipt-succeeded? bare))
         (check-true (receipt-succeeded? margined))
         (check-true (> (receipt-gas-used margined) (+ (receipt-gas-used bare) 90000)))))

     (with-anvil (#:args '("--gas-limit" "100000"))
       (test-case "A5: a limit above the block's is refused by the node; a smaller margin, or 0, is sent"
         (define count (eth-get-transaction-count anvil-alice))
         (for ([from (list anvil-alice alice)])
           (define e (raised (lambda () (send-transaction/receipt from anvil-bob))))
           (check-pred exn:fail:web3:rpc? e))
         (check-equal? (eth-get-transaction-count anvil-alice) count)
         (for ([margin (list 79000 0)])
           (check-true (receipt-succeeded?
                        (send-transaction/receipt anvil-alice anvil-bob #:gas-margin margin))))))]))
