#lang racket/base

;; Waiting for confirmations against anvil (#43): the depth and the two tags at their boundaries, a
;; block reorged out during the wait, and cast's wait beside ours.

(module+ test
  (require (only-in racket/list first make-list)
           racket/match
           rackunit
           web3
           (only-in "canned-node.rkt" call-with-canned-node result-body)
           (only-in "cast.rkt" cast-path run-cast)
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "helpers/mock.rkt" call-with-fields)
           (only-in "util.rkt" anvil-alice anvil-bob raised))

  (define alice (local-signer (hex-string->secret-key (first anvil-keys))))
  ;; Its code reverts.
  (define failing (hex-string->bytes "0x60006000fd"))

  (define (mine-blocks n)
    (unless (zero? n)
      (rpc-call "anvil_mine" (list (number->hex-string n)))
      (void)))

  ;; anvil answers a send before it mines it, so blocks mined at once would not be on top of it.
  (define (mined-hash tx-hash)
    (receipt-transaction-hash (wait-for-receipt tx-hash)))

  (define (send)
    (mined-hash (send-transaction anvil-alice anvil-bob #:value 1)))

  ;; The hash of a mined transaction, and its bytes, to send them again.
  (define (send-raw)
    (define tx (signer-sign-transaction alice (fill-transaction alice anvil-bob #:value 1)))
    (define raw (bytes->hex-string (signed-transaction->bytes tx)))
    (values (mined-hash (rpc-call "eth_sendRawTransaction" (list raw))) raw))

  ;; Replaces the last `depth` blocks; each row of `kept` is a raw transaction and the index of the
  ;; new block that has it.
  (define (reorg depth [kept '()])
    (rpc-call "anvil_reorg" (list depth kept))
    (void))

  (define (look tx-hash confirmations)
    (wait-for-receipt tx-hash #:confirmations confirmations #:timeout 0))

  (define (check-ends-at tx-hash confirmations blocks)
    (mine-blocks (sub1 blocks))
    (define e (raised (lambda () (look tx-hash confirmations))))
    (check-pred exn:fail:web3:unconfirmed? e)
    (check-equal? (exn:fail:web3:unconfirmed-receipt e) (eth-get-transaction-receipt tx-hash))
    (mine-blocks 1)
    (check-equal? (look tx-hash confirmations) (eth-get-transaction-receipt tx-hash)))

  ;; Calls `change` once a wait in another thread has asked for the depth of the receipt's block, and
  ;; gives what the wait gave or raised.
  (define (wait-while tx-hash fields change)
    (match-define (list confirmations timeout) fields)
    (define asked (make-semaphore 0))
    (define node (current-provider))
    (define watched
      (mock-provider
       (lambda (method params)
         (define answer (rpc-call method params #:provider node))
         (when (equal? method "eth_blockNumber")
           (semaphore-post asked))
         answer)))
    (define result (make-channel))
    (thread (lambda ()
              (channel-put result
                           (with-handlers ([exn:fail? values])
                             (call-with-fields wait-for-receipt
                                               (list '#:confirmations confirmations
                                                     '#:timeout timeout
                                                     '#:interval 0.02
                                                     '#:provider watched)
                                               tx-hash)))))
    (check-not-false (sync/timeout 10 asked))
    (change)
    (sync/timeout 30 result))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping confirmation anvil tests: anvil not found")]
    [else
     (test-case "E1: n confirmations need n - 1 blocks on top; safe and finalized 32 and 64 on anvil"
       (for ([row (in-list '((2 1) (3 2) (12 11) ("safe" 32) ("finalized" 64)))])
         (match-define (list confirmations blocks) row)
         (with-anvil ()
           (check-ends-at (send) confirmations blocks))))

     (with-anvil ()
       (test-case "E2: a transaction reorged into a later block is waited for from that block"
         (define-values (tx-hash raw) (send-raw))
         (mine-blocks 2)
         (define before (eth-get-transaction-receipt tx-hash))
         (define after
           (wait-while tx-hash '(5 30)
                       (lambda ()
                         (reorg 3 (list (list raw 1)))
                         (mine-blocks 3))))
         (check-pred receipt? after)
         (when (receipt? after)
           (check-equal? (receipt-transaction-hash after) tx-hash)
           (check-equal? (receipt-block-number after) (add1 (receipt-block-number before)))
           (check-equal? after (eth-get-transaction-receipt tx-hash))
           (check-not-equal? (receipt-block-hash after) (receipt-block-hash before))))

       (test-case "E3: reorged out and in no block, it is waited for until it is mined again"
         (define-values (tx-hash raw) (send-raw))
         (mine-blocks 1)
         (define after
           (wait-while tx-hash '(4 30)
                       (lambda ()
                         (reorg 2)
                         (mine-blocks 9)
                         (define gone (raised (lambda () (look tx-hash 4))))
                         (check-regexp-match #rx"^wait-for-receipt: no receipt for " (exn-message gone))
                         (check-false (exn:fail:web3:unconfirmed-receipt gone))
                         (mined-hash (rpc-call "eth_sendRawTransaction" (list raw)))
                         (mine-blocks 3))))
         (check-equal? after (eth-get-transaction-receipt tx-hash))
         (check-equal? (receipt-block-number after) (- (eth-block-number) 3)))

       (test-case "E4: a failed deploy is raised once it is deep enough"
         (define node (current-provider))
         ;; mines a block each time the wait asks for the height
         (define mining
           (mock-provider
            (lambda (method params)
              (when (equal? method "eth_blockNumber")
                (mine-blocks 1))
              (rpc-call method params #:provider node))))
         (define (deploy confirmations)
           (raised (lambda ()
                     (deploy-contract failing #:from anvil-alice #:gas 100000
                                      #:confirmations confirmations #:interval 0
                                      #:provider mining))))
         (for ([confirmations (in-list '(1 4))])
           (define e (deploy confirmations))
           (check-pred exn:fail:web3:transaction? e)
           (check-equal? (- (eth-block-number)
                            (receipt-block-number (exn:fail:web3:transaction-receipt e)))
                         (sub1 confirmations)))))

     (with-anvil (#:args '("--block-time" "1"))
       (test-case "E5: on a chain of 1 second blocks a send returns once its block is deep enough"
         (define receipt
           (send-transaction/receipt anvil-alice anvil-bob #:value 1 #:confirmations 3))
         (check-true (>= (- (eth-block-number) (receipt-block-number receipt)) 2))
         (check-equal? receipt
                       (eth-get-transaction-receipt (receipt-transaction-hash receipt)))))

     ;; cast answers at once for a transaction already mined, whatever the depth asked for, so its
     ;; wait starts before the block.
     (when cast-path
       (with-anvil (#:args '("--no-mining"))
         (test-case "E6: cast receipt --confirmations 3 ends at the block our wait ends at"
           (define node (current-provider))
           (define tx-hash (send-transaction anvil-alice anvil-bob #:value 1))
           ;; cast asks for the receipt twice, and for the height once it waits
           (define waiting (make-semaphore 0))
           (define receipt-asked? #f)
           (define (forward request)
             (match-define (hash-table ('id id) ('method method) ('params params) _ ...) request)
             (define answer (rpc-call method params #:provider node))
             (match method
               ["eth_getTransactionReceipt" (set! receipt-asked? #t)]
               ["eth_blockNumber" #:when receipt-asked? (semaphore-post waiting)]
               [_ (void)])
             (result-body id answer))
           (define (check-cast-waits forwarder _seen)
             (define result (make-channel))
             (thread (lambda ()
                       (channel-put result
                                    (run-cast "receipt" tx-hash "blockHash" "--confirmations" "3"
                                              "--rpc-url" (http-provider-url forwarder)))))
             (check-not-false (sync/timeout 10 waiting))
             (mine-blocks 1)
             (check-false (sync/timeout 1 result))
             (mine-blocks 1)
             (check-false (sync/timeout 1 result))
             (check-pred exn:fail:web3:unconfirmed? (raised (lambda () (look tx-hash 3))))
             (mine-blocks 1)
             (check-equal? (sync/timeout 10 result) (receipt-block-hash (look tx-hash 3))))
           (call-with-canned-node (make-list 1000 forward) check-cast-waits))))]))
