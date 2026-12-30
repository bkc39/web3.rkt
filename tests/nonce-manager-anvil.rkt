#lang racket/base

;; Nonces against anvil: sends from a nonce manager, and the ways a count can part from the node's.

(module+ test
  (require (only-in racket/list append-map make-list range remove-duplicates)
           racket/match
           rackunit
           web3
           (only-in "canned-node.rkt" within)
           (only-in "helpers/accounts.rkt" anvil-addresses anvil-keys)
           (only-in "util.rkt" raised))

  (define-contract token #:file "../examples/contracts/out/Token.sol/Token.json")

  ;; One account a test, so that none depends on another's nonces.
  (match-define (list _ key1 key2 key3 key4 key5 key6 key7 key8 _)
    (map (lambda (hex) (local-signer (hex-string->secret-key hex))) anvil-keys))
  (match-define (list alice _ ...) anvil-addresses)

  (define (pending signer)
    (eth-get-transaction-count (signer-address signer) "pending"))

  (define (nonce-of tx-hash)
    (transaction-info-nonce (eth-get-transaction-by-hash tx-hash)))

  (define (send from value #:nonce [nonce #f] #:provider [provider (current-provider)])
    (send-transaction from alice #:value value #:nonce nonce #:gas-limit 21000 #:provider provider))

  (define (at-once threads each send!)
    (define results (make-vector (* threads each) #f))
    (define workers
      (for/list ([t (in-range threads)])
        (thread (lambda ()
                  (for ([i (in-range (* t each) (* (add1 t) each))])
                    (vector-set! results i
                                 (with-handlers ([exn:fail? values]) (send! i))))))))
    (within 60 (lambda () (for-each sync workers)))
    (vector->list results))

  (define (check-consecutive hashes first-nonce)
    (check-equal? (filter exn:fail? hashes) '())
    (check-equal? (sort (map nonce-of hashes) <)
                  (range first-nonce (+ first-nonce (length hashes)))))

  (define (all-mined? hashes)
    (andmap (lambda (tx-hash) (receipt-succeeded? (wait-for-receipt tx-hash))) hashes))

  (define (refusal thunk)
    (match (raised thunk)
      [(? exn:fail:web3:rpc? e) (exn:fail:web3:rpc-rpc-message e)]
      [other other]))

  (define (mining-cases)
    (test-case "A1: 8 threads sending 10 each from one key get 80 nonces in a row, all mined"
      (define manager (nonce-manager key1))
      (define first-nonce (pending key1))
      (define hashes (at-once 8 10 (lambda (i) (send manager (add1 i)))))
      (check-consecutive hashes first-nonce)
      (check-true (all-mined? hashes))
      (check-equal? (eth-get-transaction-count (signer-address key1)) (+ first-nonce 80)))

    (test-case "A2: equal sends at once are different transactions"
      (define manager (nonce-manager key2))
      (define hashes (at-once 4 5 (lambda (_) (send manager 7))))
      (check-equal? (length (remove-duplicates hashes)) 20)
      (check-true (all-mined? hashes)))

    (test-case "A3: a key used outside its manager has the next send refused, and the one after sent"
      (define manager (nonce-manager key3))
      (define first-nonce (nonce-of (send manager 1)))
      (check-true (all-mined? (list (send key3 2))))
      (check-equal? (refusal (lambda () (send manager 3))) "nonce too low")
      (check-equal? (nonce-of (send manager 4)) (+ first-nonce 2)))

    (test-case "A4: a refused send leaves no gap"
      (define manager (nonce-manager key4))
      (define first-nonce (nonce-of (send manager 1)))
      (check-regexp-match #rx"(?i:insufficient funds)"
                          (refusal (lambda () (send manager (ether->wei 1000000)))))
      (define tx-hash (send manager 3))
      (check-equal? (nonce-of tx-hash) (add1 first-nonce))
      (check-true (all-mined? (list tx-hash))))

    (test-case "A5: a node signer in a manager sends at once too"
      (define manager (nonce-manager (node-signer (signer-address key5))))
      (define first-nonce (pending key5))
      (define hashes (at-once 4 5 (lambda (i) (send manager (add1 i)))))
      (check-consecutive hashes first-nonce)
      (check-true (all-mined? hashes)))

    (test-case "A6: contracts are deployed and sent to at once from one manager"
      (define manager (nonce-manager key6))
      (parameterize ([current-account manager])
        (define gold (token-deploy "Gold" "GLD" 1000))
        (define receipts (at-once 5 4 (lambda (i) (token-transfer gold alice (add1 i)))))
        (check-equal? (filter exn:fail? receipts) '())
        (check-equal? (token-balance-of gold alice) (apply + (range 1 21)))
        (check-equal? (pending key6) 21)))

    (test-case "A7: after a chain is taken back, a reset manager reads the count again"
      (define manager (nonce-manager key7))
      (define first-nonce (nonce-of (send manager 1)))
      (define snapshot (evm-snapshot))
      (send manager 2)
      (send manager 3)
      (check-true (evm-revert snapshot))
      (nonce-manager-reset! manager)
      (define tx-hash (send manager 4))
      (check-equal? (nonce-of tx-hash) (add1 first-nonce))
      (check-true (all-mined? (list tx-hash))))

    (test-case "A8: after a lost answer the next send takes the lost nonce only if it is free"
      (define node (current-provider))
      (define lose (box #f))
      (define flaky
        (mock-provider
         (lambda (method params)
           (define losing (and (equal? method "eth_sendRawTransaction") (unbox lose)))
           (define answer
             (if (eq? losing 'before) "0x" (rpc-call method params #:provider node)))
           (when losing
             (set-box! lose #f)
             (error "lost"))
           answer)))
      (define manager (nonce-manager key8))
      (define (lost when value)
        (set-box! lose when)
        (match (raised (lambda () (send manager value #:provider flaky)))
          [(? exn:fail:web3:sent? e) (exn:fail:web3:sent-transaction e)]))
      (define (nonce stx) (transaction-nonce (signed-transaction-transaction stx)))
      (define arrived (lost 'after 1))
      (define next (send manager 2 #:provider flaky))
      (check-equal? (nonce-of next) (add1 (nonce arrived)))
      (define vanished (lost 'before 3))
      (define taking-its-place (send manager 4 #:provider flaky))
      (check-equal? (nonce-of taking-its-place) (nonce vanished))
      (check-true (all-mined? (list (signed-transaction-hash arrived) next taking-its-place)))
      (check-equal? (refusal (lambda ()
                               (eth-send-raw-transaction (signed-transaction->bytes vanished))))
                    "nonce too low")))

  ;; Answers no count until it has been asked for two.
  (struct meeting (node reads both-read)
    #:methods gen:provider
    [(define (provider-request p method params)
       (match-define (meeting node reads both-read) p)
       (define answer (rpc-call method params #:provider node))
       (when (equal? method "eth_getTransactionCount")
         (set-box! reads (add1 (unbox reads)))
         (when (= (unbox reads) 2)
           (for ([_ (in-range 2)]) (semaphore-post both-read)))
         (semaphore-wait both-read))
       answer)])

  (define (held-cases)
    (test-case "A9: with mining held back, nonces run on past the pending ones, and all are mined"
      (define manager (nonce-manager key1))
      (define hashes (at-once 8 10 (lambda (i) (send manager (add1 i)))))
      (check-consecutive hashes 0)
      (check-equal? (map eth-get-transaction-receipt hashes) (make-list 80 #f))
      (anvil-mine)
      (check-true (all-mined? hashes)))

    (test-case "A10: a pending transaction from outside the manager is not replaced by an equal fee"
      (define manager (nonce-manager key2))
      (send manager 1)
      (define outside (send key2 2))
      (check-equal? (refusal (lambda () (send manager 3))) "replacement transaction underpriced")
      (define after (send manager 4))
      (check-equal? (map nonce-of (list outside after)) '(1 2))
      (anvil-mine)
      (check-true (all-mined? (list outside after))))

    (test-case "A11, a guard: two threads that read one count before either sends get one nonce"
      (define slow (meeting (current-provider) (box 0) (make-semaphore)))
      (define results (at-once 2 1 (lambda (i) (send key3 (add1 i) #:provider slow))))
      (check-equal? (length (filter string? results)) 1)
      (check-equal? (append-map (match-lambda
                                  [(? exn:fail:web3:rpc? e) (list (exn:fail:web3:rpc-rpc-message e))]
                                  [_ '()])
                                results)
                    '("replacement transaction underpriced")))

    (test-case "A12, a guard: nonces counted by hand, as in web3.py's tutorials, go on working"
      (define nonce (eth-get-transaction-count (signer-address key4)))
      (define hashes
        (at-once 3 1 (lambda (i) (send key4 (add1 i) #:nonce (+ nonce i)))))
      (check-equal? (map nonce-of hashes) (range nonce (+ nonce 3)))
      (anvil-mine)
      (check-true (all-mined? hashes)))

    (test-case "A13: a payment at a nonce above the count is not replaced by a later send"
      (define manager (nonce-manager key5))
      (define payee (integer->address #xbeef))
      (define next (nonce-manager-nonce manager))
      (define above (send-transaction manager payee #:value 5 #:nonce (add1 next)))
      (define below (send manager 1))
      (define after
        (send-transaction manager alice #:value 2 #:max-priority-fee-per-gas (gwei->wei 5)
                          #:max-fee-per-gas (gwei->wei 50)))
      (check-equal? (map nonce-of (list below above after)) (range next (+ next 3)))
      (anvil-mine)
      (check-true (all-mined? (list above below after)))
      (check-equal? (eth-get-balance payee) 5)))

  (when (current-anvil-path)
    (with-anvil () (mining-cases))
    (with-anvil (#:args '("--no-mining")) (held-cases))))
