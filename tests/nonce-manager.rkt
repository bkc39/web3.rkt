#lang racket/base

;; Sends from a nonce manager, against providers in this process: what is asked of the node, the
;; nonces the transactions get, and what every way a send can end does to the count.

(module+ test
  (require (only-in racket/list first range remove-duplicates)
           racket/match
           rackunit
           web3
           (only-in (submod web3/private/nonce-manager internal) counted-providers)
           "helpers/entry-points.rkt"
           "helpers/mock.rkt"
           "helpers/nonces.rkt"
           (only-in "helpers/signers.rkt" key0 liar message-only secret-typed-data signer0)
           (only-in "modules.rkt" exported-names)
           (only-in "util.rkt" anvil-alice anvil-bob check-blames-here filled-hash raised))

  (define digest (make-bytes 32 7))
  (define manager-names
    '(nonce-manager nonce-manager-nonce nonce-manager-reset! nonce-manager?))

  (define last-nonce (sub1 (expt 2 64)))

  (define (asked p method)
    (params-of (mock-provider-calls p) method))

  (define (count-reads p)
    (count-requests (method-names (mock-provider-calls p))))

  (define (refuse message)
    (lambda (_params) (raise-rpc-error "eth_sendRawTransaction" -32003 message)))

  (define (in-turn . replies)
    (define left (box replies))
    (lambda (params)
      (match (unbox left)
        ['() (raw-answer params)]
        [(cons reply rest)
         (set-box! left rest)
         (reply params)])))

  (define (lose stage)
    (lambda (_params)
      (raise (exn:fail:web3:transport "lost" (current-continuation-marks)
                                      "eth_sendRawTransaction" "node" 8545 stage #f))))

  ;;;; the signer

  (test-case "M1: a manager is a signer for its signer's address, and prints as it"
    (define manager (nonce-manager signer0))
    (check-equal? (map (lambda (is?) (is? manager))
                       (list signer? nonce-manager? local-signer? node-signer?))
                  '(#t #t #f #f))
    (check-equal? (map nonce-manager? (list signer0 anvil-alice key0 #f)) '(#f #f #f #f))
    (check-equal? (signer-address manager) anvil-alice)
    (check-equal? (format "~a ~s" manager manager)
                  (format "#<nonce-manager ~a> #<nonce-manager ~a>" anvil-alice anvil-alice)))

  (test-case "M2: a manager signs what its signer signs, as it signs it"
    (define tx (fill-transaction signer0 anvil-bob #:provider (node)))
    (for ([(sign v) (in-hash (hash signer-sign-digest digest signer-sign-message "hello"
                                   signer-sign-transaction tx
                                   signer-sign-typed-data secret-typed-data))])
      (for ([manager (list (nonce-manager signer0) (nonce-manager (nonce-manager signer0)))])
        (check-equal? (sign manager v) (sign signer0 v) (format "~a" sign)))))

  (test-case "M3: what the signer cannot do its manager cannot, in the same words"
    (define (same-refusal signer sign v)
      (define message (exn-message (raised (lambda () (sign signer v)))))
      (define e (raised (lambda () (sign (nonce-manager signer) v))))
      (check-pred exn:fail:web3:signer? e)
      (check-equal? (exn-message e) message))
    (same-refusal (node-signer anvil-alice) signer-sign-digest digest)
    (same-refusal (message-only) signer-sign-digest digest)
    (same-refusal (message-only) signer-sign-typed-data secret-typed-data)
    (same-refusal (liar 0 key0) signer-sign-message "hello"))

  (test-case "M4: a node signer in a manager signs on the node, and the send is raw"
    (define p
      (node (hash "eth_signTransaction"
                  (match-lambda
                    [(list _)
                     (define tx (fill-transaction signer0 anvil-bob #:value 1 #:nonce 0
                                                  #:provider (node)))
                     (bytes->hex-string
                      (signed-transaction->bytes (signer-sign-transaction signer0 tx)))]))))
    (check-equal? (send (nonce-manager (node-signer anvil-alice)) p) (send signer0 (node)))
    (check-equal? (length (asked p "eth_signTransaction")) 1)
    (check-equal? (count-reads p) 1))

  (test-case "M5: a wrong argument is described and blames its caller"
    (check-blames-here (nonce-manager anvil-alice))
    (check-blames-here (nonce-manager key0))
    (check-blames-here (nonce-manager-nonce signer0))
    (check-blames-here (nonce-manager-nonce (nonce-manager signer0) #:provider 5))
    (check-blames-here (nonce-manager-reset! signer0))
    (define e (raised (lambda () (nonce-manager (secret-key->public-key key0)))))
    (check-regexp-match #rx"expected: \"?a signer\"?\n *given: \"?a public key" (exn-message e)))

  (test-case "M7: a signer whose address is not one makes no manager"
    (struct nowhere ()
      #:methods gen:signer
      [(define (signer-address _) "nowhere")])
    (define e (raised (lambda () (nonce-manager (nowhere)))))
    (check-pred exn:fail:web3:signer? e)
    (check-regexp-match #rx"^nonce-manager: malformed result: " (exn-message e)))

  (test-case "M6: web3/signer and web3 export the manager's four names"
    (define (managers module)
      (sort (for/list ([name (in-list (exported-names module))]
                       #:when (regexp-match? #rx"nonce-manager" (symbol->string name)))
              name)
            symbol<?))
    (check-equal? (managers 'web3/signer) manager-names)
    (check-equal? (managers 'web3) manager-names))

  ;;;; the count

  (test-case "C1: n sends make one count request, of the pending block, and take nonces in a row"
    (define p (node #:count (box 7)))
    (define manager (nonce-manager signer0))
    (for ([_ (in-range 5)]) (send manager p))
    (check-equal? (sent-nonces p) '(7 8 9 10 11))
    (check-equal? (asked p "eth_getTransactionCount")
                  `((,anvil-alice "pending"))))

  (define fee-rows
    '((() ("eth_getBlockByNumber" "eth_maxPriorityFeePerGas"))
      ((#:type 0) ("eth_gasPrice"))
      ((#:type 1) ("eth_gasPrice"))
      ((#:max-fee-per-gas 3000000000 #:max-priority-fee-per-gas 1) ())))

  (test-case "C2: a managed send asks what an unmanaged one does, the count last and only if needed"
    (for ([row (in-list fee-rows)])
      (match-define (list fields fees) row)
      (define p (node))
      (define manager (nonce-manager signer0))
      (define (requests)
        (define before (length (mock-provider-calls p)))
        (call-with-fields send-transaction (list* '#:provider p fields) manager anvil-bob)
        (list-tail (method-names (mock-provider-calls p)) before))
      (define filled `("eth_chainId" "eth_estimateGas" ,@fees))
      (check-equal? (requests)
                    `(,@filled "eth_getTransactionCount" "eth_sendRawTransaction"))
      (check-equal? (requests) `(,@filled "eth_sendRawTransaction"))))

  (test-case "C3: a managed send's bytes are an unmanaged one's with the same nonce"
    (for ([row (in-list fee-rows)])
      (match-define (list fields _) row)
      (define (raw from)
        (define p (node))
        (call-with-fields send-transaction (list* '#:provider p '#:value 5 fields)
                          from anvil-bob)
        (asked p "eth_sendRawTransaction"))
      (check-equal? (raw (nonce-manager signer0)) (raw signer0) (format "~s" row))))

  (test-case "C4, a guard: without a manager every send asks for the count, before the fees"
    (for ([row (in-list fee-rows)])
      (match-define (list fields fees) row)
      (define p (node))
      (for ([_ (in-range 2)])
        (call-with-fields send-transaction (list* '#:provider p fields) signer0 anvil-bob))
      (define one
        `("eth_chainId" "eth_estimateGas" "eth_getTransactionCount" ,@fees "eth_sendRawTransaction"))
      (check-equal? (method-names (mock-provider-calls p)) (append one one))
      (check-equal? (sent-nonces p) '(0 0))))

  (test-case "C5: every procedure that sends from a signer takes the manager's nonces"
    (define p
      (node (hash "eth_getTransactionReceipt"
                  (lambda (params)
                    (hash-set* mined 'transactionHash (first params) 'contractAddress token)))))
    (define manager (nonce-manager signer0))
    (define senders
      (append (for/list ([procedure (list send-signed-transaction send-signed-transaction/receipt
                                          send-transaction send-transaction/receipt)])
                (lambda () (procedure manager anvil-bob #:provider p)))
              (for/list ([entry (in-list contract-entries)]
                         #:when (memq (contract-entry-kind entry) '(send deploy)))
                (lambda () ((contract-entry-run entry) manager `(#:provider ,p))))))
    (for ([send! (in-list senders)]) (send!))
    (check-true (> (length senders) 12))
    (check-equal? (sent-nonces p) (range (length senders)))
    (check-equal? (count-reads p) 1))

  (test-case "C6: current-account may be a manager"
    (define p (node))
    (parameterize ([current-account (nonce-manager signer0)]
                   [current-provider p])
      (contract-send token "transfer(address,uint256)" anvil-bob 1)
      (contract-send token "transfer(address,uint256)" anvil-bob 1))
    (check-equal? (list (sent-nonces p) (count-reads p)) '((0 1) 1)))

  (test-case "C7: a count is one manager's, for one provider and one chain id"
    (define manager (nonce-manager signer0))
    (define chain-id (box "0x7a69"))
    (define left (node (hash "eth_chainId" (lambda (_) (unbox chain-id))) #:count (box 3)))
    (define right (node #:count (box 40)))
    (send manager left)
    (send manager right)
    (send manager left)
    (send manager right)
    (check-equal? (list (sent-nonces left) (sent-nonces right)) '((3 4) (40 41)))
    (set-box! chain-id "0x1")
    (send manager left)
    (set-box! chain-id "0x7a69")
    (send manager left)
    (send (nonce-manager signer0) left)
    (check-equal? (sent-nonces left) '(3 4 3 5 3))
    (check-equal? (list (count-reads left) (count-reads right)) '(3 1)))

  (test-case "C8: a manager does not keep a provider"
    (define manager (nonce-manager signer0))
    (define kept
      (let ([p (node)])
        (send manager p)
        (make-weak-box p)))
    (collect-garbage)
    (check-false (weak-box-value kept))
    (check-pred signer? manager))

  (test-case "C9: a manager drops the count of a provider that is gone"
    (define manager (nonce-manager signer0))
    (for ([_ (in-range 5)]) (send manager (node)))
    (collect-garbage)
    (define p (node))
    (send manager p)
    (check-equal? (counted-providers manager) (list p)))

  ;;;; a nonce given, a fill, a look, a reset

  (test-case "G1: a nonce given is sent, with no count request, and is not the manager's to count"
    (define p (node #:count (box 5)))
    (define manager (nonce-manager signer0))
    (send manager p #:nonce 2)
    (check-equal? (list (sent-nonces p) (count-reads p)) '((2) 0))
    (send manager p)
    (send manager p #:nonce 9)
    (send manager p #:nonce 5)
    (send manager p)
    (check-equal? (sent-nonces p) '(2 5 9 5 6)))

  (test-case "G2: a nonce given that is the next one moves the count past it"
    (define p (node))
    (define manager (nonce-manager signer0))
    (send manager p)
    (send manager p #:nonce 1)
    (send manager p)
    (check-equal? (list (sent-nonces p) (count-reads p)) '((0 1 2) 1)))

  (test-case "G3: a fill has the next nonce and takes none, on every procedure that fills"
    (define count (box 4))
    (define p (node #:count count))
    (define manager (nonce-manager signer0))
    (define (filled-nonces)
      (cons (transaction-nonce (fill-transaction manager anvil-bob #:provider p))
            (for/list ([entry (in-list contract-entries)]
                       #:when (eq? (contract-entry-kind entry) 'fill))
              (transaction-nonce ((contract-entry-run entry) manager `(#:provider ,p))))))
    (check-equal? (remove-duplicates (filled-nonces)) '(4))
    (send manager p)
    (check-equal? (remove-duplicates (filled-nonces)) '(5) "the node still says 4")
    (send manager p)
    (check-equal? (sent-nonces p) '(4 5))
    (check-equal? (transaction-nonce (fill-transaction manager anvil-bob #:nonce 77 #:provider p))
                  77))

  (test-case "G4: the send after a fill asks again, since the transaction may have been sent"
    (define count (box 0))
    (define p (node #:count count))
    (define manager (nonce-manager signer0))
    (send manager p)
    (check-equal? (transaction-nonce (fill-transaction manager anvil-bob #:provider p)) 1)
    (set-box! count 2)
    (send manager p)
    (check-equal? (sent-nonces p) '(0 2)))

  (test-case "G5: a filled transaction's requests are in the same order from a manager"
    (define (requests from)
      (define p (node))
      (define tx (fill-transaction from anvil-bob #:provider p))
      (list tx (mock-provider-calls p)))
    (check-equal? (requests (nonce-manager signer0)) (requests signer0)))

  (test-case "G6: nonce-manager-nonce is the next send's nonce, and takes none"
    (define p (node #:count (box 4)))
    (define manager (nonce-manager signer0))
    (check-equal? (nonce-manager-nonce manager #:provider p) 4)
    (check-equal? (mock-provider-calls p)
                  `(("eth_chainId") ("eth_getTransactionCount" ,anvil-alice "pending")))
    (parameterize ([current-provider p])
      (check-equal? (nonce-manager-nonce manager) 4))
    (send manager p)
    (check-equal? (nonce-manager-nonce manager #:provider p) 5)
    (send manager p)
    (check-equal? (sent-nonces p) '(4 5)))

  (test-case "G7: calls and estimates ask no nonce and leave the count"
    (define p (node))
    (define manager (nonce-manager signer0))
    (send manager p)
    (call-transaction manager anvil-bob #:provider p)
    (estimate-transaction manager anvil-bob #:provider p)
    (contract-call token "f(uint256)()" 1 #:from manager #:provider p)
    (send manager p)
    (check-equal? (list (sent-nonces p) (count-reads p)) '((0 1) 1)))

  (test-case "G8: a node behind the count does not pull it back, and after a reset it does"
    (define count (box 10))
    (define p (node #:count count))
    (define other (node #:count (box 20)))
    (define manager (nonce-manager signer0))
    (send manager p)
    (send manager other)
    (set-box! count 3)
    (send manager p)
    (check-equal? (nonce-manager-nonce manager #:provider p) 12)
    (check-pred void? (nonce-manager-reset! manager))
    (send manager p)
    (send manager p)
    (send manager other)
    (check-equal? (list (sent-nonces p) (sent-nonces other)) '((10 11 3 4) (20 20)))
    (check-pred void? (nonce-manager-reset! (nonce-manager signer0))))

  (test-case "G9: past the last nonce there is, the count is read again"
    (define p (node #:count (box last-nonce)))
    (define manager (nonce-manager signer0))
    (send manager p)
    (send manager p)
    (check-equal? (list (remove-duplicates (sent-nonces p)) (count-reads p))
                  (list (list last-nonce) 2)))

  (test-case "G10: a malformed count or chain id raises exn:fail:web3, and is not kept"
    (define (check-malformed p what)
      (define e (raised (lambda () (nonce-manager-nonce manager #:provider p))))
      (check-pred exn:fail:web3? e)
      (check-regexp-match (format "^nonce-manager-nonce: malformed ~a from the node" what)
                          (exn-message e)))
    (define manager (nonce-manager signer0))
    (define answer (box "0x10000000000000000"))
    (define p (node (hash "eth_getTransactionCount" (lambda (_) (unbox answer)))))
    (check-malformed p "transaction count")
    (set-box! answer "many")
    (check-malformed p "transaction count")
    (set-box! answer "0x5")
    (send manager p)
    (check-equal? (sent-nonces p) '(5))
    (check-malformed (node (hash "eth_chainId" "0x10000000000000000")) "chain id"))

  (test-case "G11: after a nonce given that is not the next, or is refused, the count is read again"
    (define count (box 4))
    (define refusing? (box #f))
    (define p
      (node (hash "eth_sendRawTransaction"
                  (lambda (params)
                    (if (unbox refusing?) ((refuse "nonce too low") params) (raw-answer params))))
            #:count count))
    (define manager (nonce-manager signer0))
    (send manager p)
    (send manager p #:nonce 9)
    (send manager p)
    (check-equal? (list (sent-nonces p) (count-reads p)) '((4 9 5) 2))
    (set-box! refusing? #t)
    (check-exn exn:fail:web3:rpc? (lambda () (send manager p #:nonce 6)))
    (set-box! refusing? #f)
    (set-box! count 7)
    (send manager p)
    (check-equal? (list (sent-nonces p) (count-reads p)) '((4 9 5 6 7) 3)))

  ;;;; a send that fails

  ;; Each fails the second send, whose nonce is 5; `raises` is what it raises.
  (define failures
    (list
     (list "refused, nonce too low" (refuse "nonce too low") exn:fail:web3:rpc?)
     (list "refused, underpriced" (refuse "replacement transaction underpriced") exn:fail:web3:rpc?)
     (list "refused, no money" (refuse "Insufficient funds for gas * price + value")
           exn:fail:web3:rpc?)
     (list "refused with a 4xx"
           (lambda (_) (raise (exn:fail:web3:http "429" (current-continuation-marks)
                                                  "eth_sendRawTransaction" "node" 8545 429 '() #"")))
           exn:fail:web3:http?)
     (list "never connected" (lose 'connect) exn:fail:web3:transport?)
     (list "answer lost" (lose 'response) exn:fail:web3:sent?)
     (list "another hash" (lambda (_) (filled-hash #\b)) exn:fail:web3:sent?)
     (list "broken" (lambda (_) (raise (exn:break "break" (current-continuation-marks)
                                                  (let/ec k k))))
           exn:break:web3:sent?)))

  (test-case "F1: after a send that got no hash the count is read again, and never goes back"
    (for* ([failure (in-list failures)]
           [node-says+next (in-list '((5 . 5) (6 . 6) (9 . 9) (3 . 5)))])
      (match-define (list name reply raises?) failure)
      (match-define (cons node-says next) node-says+next)
      (define label (format "~a, then the node says ~a" name node-says))
      (define count (box 4))
      (define p
        (node (hash "eth_sendRawTransaction" (in-turn raw-answer reply)) #:count count))
      (define manager (nonce-manager signer0))
      (send manager p)
      (check-pred raises? (outcome (lambda () (send manager p))) label)
      (check-equal? (count-reads p) 1 label)
      (set-box! count node-says)
      (send manager p)
      (send manager p)
      (check-equal? (sent-nonces p) (list 4 5 next (add1 next)) label)
      (check-equal? (count-reads p) 2 label)))

  (test-case "F2: a refused send is not made again, and its error is the node's"
    (define (refused from)
      (define p
        (node (hash "eth_sendRawTransaction" (in-turn (refuse "nonce too low")))))
      (define e (outcome (lambda () (send from p))))
      (list (exn-message e) (exn:fail:web3:rpc-code e) (length (asked p "eth_sendRawTransaction"))))
    (check-equal? (refused (nonce-manager signer0)) (refused signer0))
    (match-define (list _ _ sends) (refused (nonce-manager signer0)))
    (check-equal? sends 1))

  (test-case "F3: a send that ends before it has a nonce leaves the count as it was"
    (define estimate (box "0x5208"))
    (define p
      (node (hash "eth_estimateGas"
                  (lambda (params)
                    (match (unbox estimate)
                      [(? procedure? raise!) (raise! params)]
                      [gas gas])))))
    (define manager (nonce-manager signer0))
    (send manager p)
    (check-exn exn:fail:contract? (lambda () (send manager p #:value -1)))
    (check-exn exn:fail:web3:fill?
               (lambda () (send-transaction manager anvil-bob #:chain-id 1 #:provider p)))
    (set-box! estimate (reverting "eth_estimateGas"))
    (check-exn exn:fail:web3:rpc:revert? (lambda () (send manager p)))
    (set-box! estimate "0x5208")
    (send manager p)
    (check-equal? (list (sent-nonces p) (count-reads p)) '((0 1) 1)))

  (test-case "F4: a signer that fails, and a count that cannot be read, use no nonce"
    (define refusing? (box #f))
    (struct moody (key)
      #:methods gen:signer
      [(define (signer-address s) (secret-key->address (moody-key s)))
       (define (signer-sign-digest s digest)
         (when (unbox refusing?) (error "the wallet said no"))
         (sign-digest (moody-key s) digest))])
    (define down? (box #t))
    (define p
      (node (hash "eth_getTransactionCount"
                  (lambda (_params)
                    (if (unbox down?) (raise-rpc-error "eth_getTransactionCount" -1 "down") "0x0")))))
    (define manager (nonce-manager (moody key0)))
    (check-exn exn:fail:web3:rpc? (lambda () (send manager p)))
    (set-box! down? #f)
    (send manager p)
    (set-box! refusing? #t)
    (check-exn #rx"the wallet said no" (lambda () (send manager p)))
    (set-box! refusing? #f)
    (send manager p)
    (check-equal? (sent-nonces p) '(0 1)))

  (test-case "F5: a transaction that fails once mined has used its nonce"
    (define p
      (node (hash "eth_getTransactionReceipt"
                  (lambda (params) (hash-set failed 'transactionHash (first params))))))
    (define manager (nonce-manager signer0))
    (check-exn exn:fail:web3:transaction?
               (lambda () (send-transaction/receipt manager anvil-bob #:provider p)))
    (send manager p)
    (check-equal? (list (sent-nonces p) (count-reads p)) '((0 1) 1)))

  (test-case "F6: a nonce given in place of a refused send's leaves the count to be read again"
    (define count (box 4))
    (define p
      (node (hash "eth_sendRawTransaction" (in-turn raw-answer (refuse "nonce too low")))
            #:count count))
    (define manager (nonce-manager signer0))
    (send manager p)
    (check-exn exn:fail:web3:rpc? (lambda () (send manager p)))
    (set-box! count 7)
    (send manager p #:nonce 5)
    (check-equal? (count-reads p) 1)
    (send manager p)
    (send manager p)
    (check-equal? (list (sent-nonces p) (count-reads p)) '((4 5 5 7 8) 2))))
