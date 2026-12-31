#lang racket/base

;; Replacements against anvil with mining held back (#43): what its pool takes and refuses, a cancel,
;; and a wait that sees each.  anvil takes a fee cap a wei above the old one and does not look at the
;; priority fee, so what go-ethereum asks for is held in replace-transaction.rkt.

(module+ test
  (require racket/async-channel
           racket/match
           (only-in racket/string string-contains?)
           rackunit
           web3
           (only-in "helpers/accounts.rkt" anvil-addresses anvil-keys)
           (only-in "helpers/manual.rkt" manual-page-forms)
           (only-in "helpers/mock.rkt" call-with-fields)
           (only-in "helpers/replacements.rkt" gwei)
           (only-in "util.rkt" alice raised))

  (define-contract counter #:file "../examples/contracts/out/Counter.sol/Counter.json")

  ;; One account a test, so that none depends on another's nonces.
  (match-define (list key0 key1 key2 key3 key4 key5 key6 key7 key8 _ ...)
    (map (lambda (hex) (local-signer (hex-string->secret-key hex))) anvil-keys))
  (define bob (list-ref anvil-addresses 9))
  (define-namespace-anchor anchor)

  (define (info tx-hash) (eth-get-transaction-by-hash tx-hash))
  (define (nonce-of tx-hash) (transaction-info-nonce (info tx-hash)))
  (define (hash-of receipt) (receipt-transaction-hash receipt))

  (define (check-refused who reason thunk)
    (define e (raised thunk))
    (check-pred exn:fail:web3:fill? e)
    (when (exn:fail:web3:fill? e)
      (check-equal? (exn:fail:web3:fill-reason e) reason)
      (check-true (string-contains? (exn-message e) (symbol->string who)))))

  ;; A channel for what `thunk` gives or raises in another thread.
  (define (start thunk)
    (define result (make-channel))
    (thread (lambda () (channel-put result (with-handlers ([exn:fail? values]) (thunk)))))
    result)

  ;; Calls `change` with the hash a wait in another thread is for, once it has checked for a
  ;; replacement, and gives what the wait gave or raised.
  (define (while-waiting wait change)
    (define node (current-provider))
    (define asked (make-async-channel))
    (define polled #f)
    (define watched
      (mock-provider
       (lambda (method params)
         (define answer (rpc-call method params #:provider node))
         (match* (method params)
           [("eth_getTransactionReceipt" (list tx-hash)) (set! polled tx-hash)]
           [("eth_getTransactionCount" (list _ "latest")) (async-channel-put asked polled)]
           [(_ _) (void)])
         answer)))
    (define result (start (lambda () (wait watched))))
    (define tx-hash (sync/timeout 10 asked))
    (check-not-false tx-hash)
    (change tx-hash)
    (sync/timeout 20 result))

  (define (watching tx-hash)
    (lambda (node)
      (wait-for-receipt tx-hash #:check-replacement? #t #:interval 0.05 #:timeout 15 #:provider node)))

  (define (check-replaced e tx-hash reason other)
    (check-pred exn:fail:web3:replaced? e)
    (when (exn:fail:web3:replaced? e)
      (check-equal? (exn:fail:web3:replaced-tx-hash e) tx-hash)
      (check-equal? (exn:fail:web3:replaced-reason e) reason)
      (check-equal? (exn:fail:web3:replaced-receipt e) (eth-get-transaction-receipt other))))

  ;; The send of a transaction that is stuck, and what the Guide does about it.
  (match-define (list _ ... (and guide-send `(define tx-hash ,_)) guide-speed-up guide-cancel
                      guide-wait _ ...)
    (manual-page-forms (collection-file-path "mainnet.scrbl" "web3" "scribblings" "guide")
                       "racketblock"))

  ;; Runs a form of the Guide, whose alice is `sender`.
  (define (guide-runner sender)
    (define ns (namespace-anchor->empty-namespace anchor))
    (parameterize ([current-namespace ns])
      (namespace-require 'racket/base)
      (namespace-require 'web3))
    (namespace-set-variable-value! 'alice sender #t ns)
    (namespace-set-variable-value! 'bob bob #t ns)
    (lambda (form) (eval form ns)))

  (define (cases)
    (test-case "P1: a faster transaction takes the place of a pending one, of each type"
      (for ([fields (in-list `(() (#:gas-price ,(* 10 gwei)) (#:type 1 #:gas-price ,(* 10 gwei))))]
            [value (in-naturals 1)]
            [nonce (in-naturals)])
        (define old
          (call-with-fields send-transaction (list* '#:value value fields) key0 bob))
        (define was (info old))
        (define new (modify-transaction old key0))
        (define is (info new))
        (check-false (info old))
        (check-equal? (transaction-info-nonce is) nonce)
        (check-equal? (transaction-info-type is) (transaction-info-type was))
        (check-equal? (transaction-info-to is) bob)
        (check-equal? (transaction-info-value is) value)
        (check-equal? (transaction-info-gas-limit is) (transaction-info-gas-limit was))
        (check-equal? (eth-get-transaction-count (signer-address key0) "pending") (add1 nonce))))

    (test-case "P2: from an address the node holds, replaced and modified"
      (define account (signer-address key1))
      (for ([price (in-list (list #f (* 10 gwei)))])
        (define old (send-transaction account bob #:value 1 #:gas-price price))
        (define new (modify-transaction old account #:value 2))
        (define newer (replace-transaction new account bob #:value 3))
        (check-equal? (map (lambda (h) (and (info h) #t)) (list old new newer)) '(#f #f #t))
        (check-equal? (nonce-of newer) (if price 1 0))
        (check-equal? (transaction-info-value (info newer)) 3)))

    (test-case "P3: one refused by the pool is the node's refusal, and the old one stays"
      (define old (send-transaction key2 bob #:value 1))
      (define e
        (raised (lambda ()
                  (modify-transaction old key2 #:value 2
                                      #:max-fee-per-gas (transaction-info-max-fee-per-gas (info old))))))
      (check-true (string-contains? (exn-message e) "replacement transaction underpriced"))
      (check-refused 'replace-transaction 'gas-price
                     (lambda () (replace-transaction old key2 bob #:gas-price 1)))
      (check-refused 'replace-transaction 'sender (lambda () (replace-transaction old key3 bob)))
      (check-pred transaction-info? (info old)))

    (test-case "P4: a cancel is mined in the old one's place, and the wait raises"
      (define old (send-transaction key3 alice #:value (* 5 gwei)))
      (define cancel #f)
      (define e
        (while-waiting (watching old)
                       (lambda (_)
                         (set! cancel (replace-transaction old key3 (signer-address key3)))
                         (anvil-mine))))
      (check-replaced e old 'cancelled cancel)
      (check-equal? (receipt-gas-used (eth-get-transaction-receipt cancel)) 21000)
      (check-equal? (eth-get-balance alice) 0)
      (check-refused 'modify-transaction 'mined (lambda () (modify-transaction cancel key3)))
      (check-refused 'modify-transaction 'unknown (lambda () (modify-transaction old key3))))

    (test-case "P5: a wait sees the faster one, and one that asks for something else"
      (for ([change (in-list (list (lambda (old) (modify-transaction old key4))
                                   (lambda (old) (replace-transaction old key4 bob #:value 7))))]
            [reason (in-list '(repriced replaced))])
        (define old (send-transaction key4 bob #:value 1))
        (define other #f)
        (define e
          (while-waiting (watching old)
                         (lambda (_)
                           (set! other (change old))
                           ;; found though its block is not the last
                           (for ([_ (in-range 5)]) (anvil-mine)))))
        (check-replaced e old reason other)))

    (test-case "P6: a contract's send sees it too, and one not replaced gives its receipt"
      (define old #f)
      (define (deploy node)
        (counter-deploy #:from key5 #:check-replacement? #t #:interval 0.05 #:timeout 15
                        #:provider node))
      (define e
        (while-waiting deploy
                       (lambda (tx-hash)
                         (set! old tx-hash)
                         (replace-transaction old key5 (signer-address key5))
                         (anvil-mine))))
      (check-pred exn:fail:web3:replaced? e)
      (when (exn:fail:web3:replaced? e)
        (check-equal? (exn:fail:web3:replaced-tx-hash e) old)
        (check-equal? (exn:fail:web3:replaced-reason e) 'cancelled)
        (check-regexp-match #rx"^counter-deploy: " (exn-message e)))
      (define plain (send-transaction key5 bob #:value 1))
      (define receipt (while-waiting (watching plain) (lambda (_) (anvil-mine))))
      (check-pred receipt? receipt)
      (check-equal? (hash-of receipt) plain))

    (test-case "P7: a replacement from a nonce manager leaves its next nonce"
      (define manager (nonce-manager key6))
      (match-define (list slow _ _)
        (for/list ([value (in-range 3)]) (send-transaction manager bob #:value value)))
      (define faster (modify-transaction slow manager))
      (define next (send-transaction manager bob #:value 4))
      (check-equal? (map nonce-of (list faster next)) '(0 3))
      (define receipt
        (while-waiting (lambda (node)
                         (modify-transaction/receipt faster manager #:check-replacement? #t
                                                     #:interval 0.05 #:timeout 15 #:provider node))
                       (lambda (_) (anvil-mine))))
      (check-pred receipt? receipt)
      (check-equal? (eth-get-transaction-count (signer-address key6)) 4))

    (test-case "P8: the Guide's programs speed up, cancel and wait, each on a stuck transaction of its own"
      (define run (guide-runner key7))
      (define (run-on-pending form)
        (run guide-send)
        (define new (run form))
        (check-false (info (run 'tx-hash)))
        (anvil-mine)
        (eth-get-transaction-receipt new))
      (check-equal? (receipt-to (run-on-pending guide-speed-up)) bob)
      (define cancelled (run-on-pending guide-cancel))
      (check-equal? (receipt-to cancelled) (signer-address key7))
      (check-equal? (transaction-info-gas-limit (info (hash-of cancelled))) 21000)
      (run guide-send)
      ;; another takes the nonce, and is mined, before the wait first polls
      (define node (current-provider))
      (define mined #f)
      (define overtaking
        (mock-provider
         (lambda (method params)
           (define answer (rpc-call method params #:provider node))
           (when (equal? method "eth_sendRawTransaction")
             (parameterize ([current-provider node])
               (set! mined (replace-transaction answer key7 bob #:value 7))
               (anvil-mine)))
           answer)))
      (define seen
        (sync/timeout 30 (start (lambda ()
                                  (parameterize ([current-provider overtaking])
                                    (run guide-wait))))))
      (check-pred receipt? seen)
      (when (receipt? seen)
        (check-equal? (hash-of seen) mined)))

    (test-case "P9: each of the Guide's programs is refused once the old transaction is mined"
      (define run (guide-runner key8))
      (define old (begin (run guide-send) (run 'tx-hash)))
      (anvil-mine)
      (for ([program (in-list (list guide-speed-up guide-cancel guide-wait))]
            [who (in-list '(modify-transaction replace-transaction modify-transaction/receipt))])
        (check-refused who 'mined (lambda () (run program))))
      (check-pred receipt? (eth-get-transaction-receipt old))
      (check-equal? (eth-get-transaction-count (signer-address key8) "pending") 1)))

  (if (current-anvil-path)
      (with-anvil (#:args '("--no-mining")) (cases))
      (displayln "skipping replacement anvil tests: anvil not found")))
