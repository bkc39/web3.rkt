#lang racket/base

(module+ test
  (require (only-in racket/list first last)
           rackunit
           web3
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "helpers/mock.rkt" call-with-fields)
           (only-in "util.rkt" anvil-alice anvil-bob raised))

  (define-contract token #:file "../examples/contracts/out/Token.sol/Token.json")
  (define-contract counter #:file "../examples/contracts/out/Counter.sol/Counter.json")

  (define key (hex-string->secret-key (first anvil-keys)))
  (define alice (local-signer key))
  (define poor "0x00000000000000000000000000000000000000aa")

  (define (send-raw tx)
    (eth-send-raw-transaction
     (signed-transaction->bytes (signer-sign-transaction alice tx))))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping contract fill anvil tests: anvil not found")]
    [else
     (with-anvil ()
       (define-values (at deployed)
         (deploy-contract/receipt (contract-abi-bytecode counter) #:from anvil-alice))
       (define count-block (receipt-block-number deployed))

       (test-case "V1: an estimate at a block runs on that block's state"
         (define fresh (counter-increment/estimate-gas at #:from anvil-alice))
         (define used (receipt-gas-used (counter-increment at #:from anvil-alice)))
         (define warm (counter-increment/estimate-gas at #:from anvil-alice))
         (check-true (<= used fresh))
         ;; the first increment writes a slot that held 0: 20000 gas, where the next writes for 2900
         (check-equal? (- fresh warm) 17100)
         (define instance (contract-instance counter at))
         (for ([block (in-list (list count-block (add1 count-block) "latest" #f))]
               [expected (in-list (list fresh warm warm warm))])
           (for ([estimate (in-list (list (lambda ()
                                            (counter-increment/estimate-gas at #:from anvil-alice
                                                                            #:block block))
                                          (lambda ()
                                            (contract-estimate-gas instance 'increment
                                                                   #:from alice #:block block))
                                          (lambda ()
                                            (contract-estimate-gas at "increment()"
                                                                   #:from anvil-alice
                                                                   #:block block))))])
             (check-equal? (estimate) expected (format "~a" block)))))

       (test-case "V2: a deploy's estimate is the gas the deploy uses, on the state of its block"
         (check-equal? (counter-deploy/estimate-gas #:from anvil-alice) (receipt-gas-used deployed))
         (check-equal? (deploy-contract/estimate-gas (contract-abi-bytecode counter) #:from alice)
                       (receipt-gas-used deployed))
         (define before (eth-block-number))
         (send-transaction/receipt anvil-alice poor #:value (ether->wei 2))
         (define (estimate [block #f])
           (call-with-fields deploy-contract/estimate-gas
                             (list '#:block block '#:from poor '#:value (ether->wei 1))
                             #""))
         (check-true (exact-positive-integer? (estimate)))
         (check-pred exn:fail:web3:rpc? (raised (lambda () (estimate before)))))

       (test-case "V3: a deploy filled, signed and sent raw is at create-address of its nonce"
         (for ([fill (in-list (list (lambda () (token-deploy/fill "Gold" "GLD" 1000 #:from alice))
                                    (lambda ()
                                      (deploy-contract/fill (contract-abi-bytecode token)
                                                            "constructor(string,string,uint256)"
                                                            "Gold" "GLD" 1000 #:from anvil-alice))))])
           (define tx (fill))
           (check-false (transaction-to tx))
           (define expected (create-address anvil-alice (transaction-nonce tx)))
           (check-equal? (eth-get-code expected) #"")
           (define receipt (wait-for-receipt (send-raw tx)))
           (check-true (receipt-succeeded? receipt))
           (check-equal? (receipt-contract-address receipt) expected)
           (check-equal? (token-balance-of expected anvil-alice) 1000)))

       (define gold (token-deploy "Gold" "GLD" 1000 #:from alice))

       (test-case "V4: a send filled changes nothing until it is signed and sent raw"
         (define instance (contract-instance token gold #:from alice))
         (for ([fill (in-list (list (lambda () (token-transfer/fill gold anvil-bob 250 #:from alice))
                                    (lambda () (contract-fill instance 'transfer anvil-bob 250))))]
               [balance (in-list '(250 500))])
           (define-values (block nonce)
             (values (eth-block-number) (eth-get-transaction-count anvil-alice "pending")))
           (define tx (fill))
           (check-equal? (fill) tx)
           (check-equal? (list (eth-block-number) (eth-get-transaction-count anvil-alice "pending"))
                         (list block nonce))
           (define receipt (wait-for-receipt (send-raw tx)))
           (check-equal? (receipt-transaction-hash receipt)
                         (signed-transaction-hash (signer-sign-transaction alice tx)))
           (check-true (receipt-succeeded? receipt))
           (check-equal? (token-balance-of gold anvil-bob) balance)
           (define mined (eth-get-transaction-by-hash (receipt-transaction-hash receipt)))
           (check-equal? (transaction-info-gas-limit mined) (transaction-gas-limit tx))
           (check-equal? (- (transaction-gas-limit tx)
                            (token-transfer/estimate-gas gold anvil-bob 250 #:from alice
                                                         #:block block))
                         100000)))

       (test-case "V5: a fill whose estimate reverts names the token's error, and nothing is sent"
         (define nonce (eth-get-transaction-count anvil-alice "pending"))
         (for ([use (in-list (list (lambda () (token-transfer/fill gold anvil-bob 5000 #:from alice))
                                   (lambda ()
                                     (token-transfer/estimate-gas gold anvil-bob 5000
                                                                  #:from alice))))])
           (define e (raised use))
           (check-pred exn:fail:web3:rpc:revert? e)
           (check-equal? (abi-revert-name (exn->abi-revert e)) "InsufficientBalance")
           (check-equal? (last (abi-revert-arguments (exn->abi-revert e))) 5000))
         (check-equal? (eth-get-transaction-count anvil-alice "pending") nonce))

       (test-case "V6: anvil refuses a second transaction with a nonce, or replaces a pending one if dearer"
         (define (refusal tx)
           (define e (raised (lambda () (send-raw tx))))
           (check-pred exn:fail:web3:rpc? e)
           (exn:fail:web3:rpc-rpc-message e))
         (rpc-call "evm_setAutomine" '(#f))
         (define draft (token-transfer/fill gold anvil-bob 250 #:from alice))
         (define dearer
           (token-transfer/fill gold anvil-bob 1 #:from alice
                                #:max-priority-fee-per-gas (gwei->wei 9)))
         (define pending (fill-transaction alice anvil-bob #:value 1))
         (define pending-hash (send-raw pending))
         (for ([field (in-list (list transaction-nonce transaction-max-fee-per-gas
                                     transaction-max-priority-fee-per-gas))])
           (check-equal? (field draft) (field pending)))
         (check-equal? (transaction-nonce dearer) (transaction-nonce pending))
         (check-regexp-match #rx"(?i:underpriced)" (refusal draft))
         (define dearer-hash (send-raw dearer))
         (anvil-mine)
         (check-false (eth-get-transaction-receipt pending-hash))
         (check-true (receipt-succeeded? (eth-get-transaction-receipt dearer-hash)))
         (rpc-call "evm_setAutomine" '(#t))
         (check-regexp-match #rx"(?i:nonce)" (refusal draft))))]))
