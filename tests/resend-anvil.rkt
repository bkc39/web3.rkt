#lang racket/base

;; A signed transaction sent again (#129), and why a mined one failed (#108), where anvil is the
;; oracle: its words for a transaction it has, and its traces.  Skipped when anvil is not available.

(module+ test
  (require racket/match
           rackunit
           web3
           (only-in "canned-node.rkt" within)
           (only-in "helpers/accounts.rkt" anvil-keys)
           "helpers/resends.rkt"
           (only-in "util.rkt" anvil-alice anvil-bob raised))

  ;; One account a test, so that none depends on another's nonces.
  (match-define (list _ _ key2 key3 key4 key5 key6 key7 key8 key9)
    (map (lambda (hex) (local-signer (hex-string->secret-key hex))) anvil-keys))

  (define (code-bytes code)
    (hex-string->bytes (string-append "0x" code)))

  ;; A provider that loses the answers to its first sends as `steps` say, sending again.
  (define (flaky . steps)
    (retry-provider (losing (current-provider) (box steps))))

  (define (tried thunk)
    (define-values (result _waits) (call-counting-waits thunk))
    result)

  (define (send from p #:nonce [nonce #f] #:value [value 1])
    (send-transaction from anvil-bob #:value value #:nonce nonce #:gas-limit 21000 #:provider p))

  (define (nonce-of from)
    (eth-get-transaction-count (signer-address from) "pending"))

  (define (refusal thunk)
    (exn:fail:web3:rpc-rpc-message (raised thunk)))

  (define (paid-once? from before)
    (= (nonce-of from) (add1 before)))

  (define (pending-cases)
    (test-case "N1: anvil's words for a transaction it has, and what a send makes of them"
      (define before (nonce-of key2))
      (define tx-hash (tried (lambda () (send key2 (flaky 'lost)))))
      (check-true (paid-once? key2 before))
      (define info (eth-get-transaction-by-hash tx-hash))
      (check-false (transaction-info-block-number info))
      (define raw (signed-transaction->bytes (transaction-info->signed-transaction info)))
      (check-equal? (refusal (lambda () (eth-send-raw-transaction raw))) "transaction already imported")
      (check-equal? (tried (lambda () (eth-send-raw-transaction raw #:provider (flaky busy)))) tx-hash))

    (test-case "N2: one that never arrived is sent by the second attempt"
      (define before (nonce-of key3))
      (define tx-hash (tried (lambda () (send key3 (flaky busy busy)))))
      (check-true (paid-once? key3 before))
      (check-equal? (transaction-info-nonce (eth-get-transaction-by-hash tx-hash)) before))

    (test-case "N3: one refused as underpriced after a lost answer, with another in its place, is :sent"
      (define nonce (nonce-of key4))
      (send-transaction key4 anvil-bob #:value 2 #:nonce nonce #:gas-limit 21000
                        #:max-priority-fee-per-gas (gwei->wei 50) #:max-fee-per-gas (gwei->wei 100))
      (define e (tried (lambda () (send key4 (flaky busy) #:nonce nonce))))
      (check-pred exn:fail:web3:sent? e)
      (check-equal? (exn:fail:web3:rpc-rpc-message (exn:fail:web3:sent-cause e))
                    "replacement transaction underpriced")
      (check-false (eth-get-transaction-by-hash (exn:fail:web3:sent-tx-hash e))))

    (test-case "N4: a manager's sends through lost answers have nonces in a row"
      (define manager (nonce-manager key5))
      (define before (nonce-of key5))
      (define p (flaky 'lost busy 'lost 'lost))
      (define nonces
        (for/list ([value (in-list '(1 2 3))])
          (transaction-info-nonce
           (eth-get-transaction-by-hash (tried (lambda () (send manager p #:value value)))))))
      (check-equal? nonces (list before (+ before 1) (+ before 2)))))

  (define (mining-cases)
    (test-case "N5: one mined before it is sent again is refused as nonce too low, and is the hash"
      (define before (nonce-of key6))
      (define tx-hash (tried (lambda () (send key6 (flaky 'mined)))))
      (define receipt (wait-for-receipt tx-hash))
      (check-true (receipt-succeeded? receipt))
      (check-true (paid-once? key6 before))
      (define raw
        (signed-transaction->bytes
         (transaction-info->signed-transaction (eth-get-transaction-by-hash tx-hash))))
      (check-equal? (refusal (lambda () (eth-send-raw-transaction raw))) "nonce too low"))

    (test-case "N6: where another was mined with its nonce, nonce too low leaves it :sent"
      (define nonce (nonce-of key7))
      (wait-for-receipt (send key7 (current-provider) #:value 2))
      (define e (tried (lambda () (send key7 (flaky busy) #:nonce nonce))))
      (check-pred exn:fail:web3:sent? e)
      (check-equal? (exn:fail:web3:rpc-rpc-message (exn:fail:web3:sent-cause e)) "nonce too low")))

  ;;;; why it failed

  (define (failed-creation code)
    (raised (lambda ()
              (send-transaction/receipt anvil-alice #f #:data (code-bytes code)
                                        #:gas-limit 1000000))))

  ;; ADDRESS PUSH1 0 MSTORE, PUSH1 32 PUSH1 0 REVERT: reverts with its own address.
  (define revert-with-address "3060005260206000fd")

  (define (failure-cases)
    (test-case "N7: a creation that depends on its address is explained at that address"
      (define at (create-address anvil-alice (eth-get-transaction-count anvil-alice "pending")))
      (define e (failed-creation revert-with-address))
      (check-equal? (integer->address
                     (bytes->natural (abi-revert-data (exn:fail:web3:transaction-revert e))))
                    at)))

  ;; Reverts while slot 0 is 0; a call with data sets it.
  (define gate "36601157600054600f5760006000fd5b005b600160005500")

  (define (one-block-case)
    (test-case "N8: a failure that a later transaction of its block would mend is still explained"
      (define address (integer->address #x9a7e))
      (anvil-set-code address (code-bytes gate))
      (define before (nonce-of key8))
      (define failure
        (thread/result
         (lambda ()
           (send-transaction/receipt key8 address #:gas-limit 100000
                                     #:max-priority-fee-per-gas (gwei->wei 9)
                                     #:max-fee-per-gas (gwei->wei 90)))))
      (until (lambda () (= (nonce-of key8) (add1 before))))
      (define opened
        (send-transaction key9 address #:data #"\1" #:gas-limit 100000
                          #:max-priority-fee-per-gas 1 #:max-fee-per-gas (gwei->wei 90)))
      (anvil-mine)
      (define e (failure))
      (check-pred exn:fail:web3:transaction? e)
      (define receipt (exn:fail:web3:transaction-receipt e))
      (check-equal? (receipt-block-number (wait-for-receipt opened)) (receipt-block-number receipt))
      (check-equal? (abi-revert-data (exn:fail:web3:transaction-revert e)) #"")
      (check-equal? (call-transaction key8 address #:block (receipt-block-number receipt)) #"")))

  (define (thread/result thunk)
    (define result #f)
    (define t (thread (lambda () (set! result (raised thunk)))))
    (lambda ()
      (check-not-false (sync/timeout 20 t))
      result))

  (define (until ready?)
    (within 20 (lambda ()
                 (let poll ()
                   (unless (ready?)
                     (sleep 0.01)
                     (poll))))))

  (cond
    [(not (current-anvil-path)) (displayln "skipping resend anvil tests: anvil not found")]
    [else
     (with-anvil (#:args '("--no-mining"))
       (pending-cases)
       (one-block-case))
     (with-anvil ()
       (mining-cases)
       (failure-cases))]))
