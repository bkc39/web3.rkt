#lang racket/base

;; Sends whose answer was lost: what raises exn:fail:web3:sent, and
;; exn:break:web3:sent for a break, on every send path, against a mock
;; provider and canned-node.rkt's node.

(module+ test
  (require (only-in json jsexpr?)
           racket/list
           racket/match
           rackunit
           web3
           (only-in (submod web3/contract internal) contract-send/who)
           "canned-node.rkt"
           "helpers/mock.rkt"
           (only-in "helpers/resends.rkt" busy-page)
           (only-in "helpers/signers.rkt" key0 signer0)
           (only-in "helpers/waits.rkt" call-without-waiting)
           (only-in "util.rkt" anvil-alice anvil-bob filled-hash raised))

  (define value (ether->wei "1.5"))
  (define sends '("eth_sendRawTransaction" "eth_sendTransaction"))

  (define (sent-fields e)
    (match e
      [(exn:fail:web3:sent _ _ tx-hash transaction cause) (list tx-hash transaction cause)]
      [_ e]))

  (define (transaction->hex stx)
    (bytes->hex-string (signed-transaction->bytes stx)))

  ;; Answers each request from `answers`, a mock table, unless `overrides`
  ;; has a reply for its method: a procedure of the request, or a reply.
  (define ((answering answers [overrides (hash)]) request)
    (define method (hash-ref request 'method))
    (match (hash-ref overrides method #f)
      [(? procedure? reply) (reply request)]
      [#f
       (define answer (hash-ref answers method))
       (result-body (hash-ref request 'id)
                    (if (procedure? answer) (answer (hash-ref request 'params)) answer))]
      [reply reply]))

  (define (node-script answers [overrides (hash)])
    (make-list 12 (answering answers overrides)))

  (define (signed-send p #:procedure [procedure send-transaction])
    (outcome (lambda () (procedure signer0 anvil-bob #:value value #:gas-margin 0 #:provider p))))

  (define (node-send p #:procedure [procedure send-transaction])
    (outcome (lambda () (procedure anvil-alice anvil-bob #:value value #:provider p))))

  (define ((timed seconds) url)
    (url->http-provider url #:timeout seconds))

  (test-case "S1: a dropped answer to eth_sendRawTransaction is :sent with the hash, the bytes and the cause"
    (call-with-canned-node
     (node-script (filling) (hash "eth_sendRawTransaction" (raw #"")))
     (lambda (p seen)
       (define e (signed-send p))
       (check-pred exn:fail:web3:sent? e)
       (match-define (list tx-hash transaction cause) (sent-fields e))
       (check-equal? tx-hash eip1559-hash)
       (check-equal? (requests-of seen "eth_sendRawTransaction") (list (list (transaction->hex transaction))))
       (check-pred exn:fail:web3:transport? cause)
       (check-eq? (exn:fail:web3:transport-stage cause) 'response)
       (check-equal? (exn-message e)
                     (format (string-append "send-transaction: sent transaction ~a, outcome unknown: "
                                            "eth_sendRawTransaction: the connection to ~a ended before "
                                            "an answer")
                             eip1559-hash (where p))))))

  (test-case "S2: a 502 answer to the send, with or without a JSON-RPC error, is :sent"
    (define html (answer 502 '("Content-Type: text/html") "<html>bad gateway</html>"))
    (define (json-error request)
      (answer 502 '("Content-Type: application/json")
              (error-body (hash-ref request 'id) -32000 "upstream unavailable")))
    (for ([reply (list html json-error)]
          [kind? (list exn:fail:web3:http? exn:fail:web3:rpc:http?)])
      (call-with-canned-node
       (node-script (filling) (hash "eth_sendRawTransaction" reply))
       (lambda (p _seen)
         (define e (signed-send p))
         (check-pred exn:fail:web3:sent? e)
         (match-define (list _ _ cause) (sent-fields e))
         (check-pred kind? cause)))))

  (test-case "R8: a send answered 503 each time raises :sent, sent once under a policy of reads"
    (for ([row (in-list `((,retryable-method? 5) (,read-method? 1)))])
      (match-define (list retry? times) row)
      (call-with-canned-node
       (node-script (filling) (hash "eth_sendRawTransaction" busy-page))
       #:connect (lambda (url)
                   (url->http-provider url #:retry (retry-policy #:retry-method? retry? #:backoff 0)))
       (lambda (p seen)
         (define label (format "~a" retry?))
         (define e (signed-send p))
         (check-pred exn:fail:web3:sent? e label)
         (check-equal? (exn:fail:web3:http-status (exn:fail:web3:sent-cause e)) 503 label)
         (check-equal? (length (requests-of seen "eth_sendRawTransaction")) times label)))))

  (define everything (retry-policy #:retry-method? (lambda (_) #t) #:backoff 0))

  (test-case "a send the node signs is tried once whatever the policy, through every provider"
    (define (retried p) (retry-provider p everything))
    (define (retried-twice p) (retried (retried p)))
    (for ([wrap (in-list (list values retried retried-twice))])
      (call-with-canned-node
       (node-script (sending) (hash "eth_sendTransaction" busy-page))
       #:connect (lambda (url) (url->http-provider url #:retry everything))
       (lambda (p seen)
         (define label (format "~a" wrap))
         (define e (node-send (wrap p)))
         (check-pred exn:fail:web3:sent? e label)
         (check-equal? (length (requests-of seen "eth_sendTransaction")) 1 label)))))

  (test-case "a method without \"send\" in its name is retried under the same policy"
    (call-with-canned-node
     (list busy-page (echo-id "0x1"))
     #:connect (lambda (url) (url->http-provider url #:retry everything))
     (lambda (p seen)
       (check-equal? (rpc-call "evm_mine" '() #:provider p) "0x1")
       (check-equal? (length (requests-of seen "evm_mine")) 2))))

  (test-case "S3: refusals of the send pass through unchanged"
    (define (rpc-error status code message [data #f])
      (lambda (request)
        (answer status '("Content-Type: application/json")
                (error-body (hash-ref request 'id) code message data))))
    (define revert-data (bytes->hex-string insufficient-payload))
    (define rows
      (list (list (answer 429 '("Content-Type: text/html") "<html>slow down</html>")
                  (lambda (e) (and (exn:fail:web3:http? e) (= (exn:fail:web3:http-status e) 429))))
            (list (rpc-error 200 -32000 "nonce too low")
                  (lambda (e) (and (exn:fail:web3:rpc? e) (not (exn:fail:web3:rpc:http? e))
                                   (equal? (exn:fail:web3:rpc-rpc-message e) "nonce too low"))))
            (list (rpc-error 500 -32000 "nonce too low")
                  (lambda (e) (and (exn:fail:web3:rpc:http? e) (= (exn:fail:web3:rpc:http-status e) 500)
                                   (equal? (exn:fail:web3:rpc-rpc-message e) "nonce too low"))))
            (list (rpc-error 500 3 "execution reverted" revert-data) exn:fail:web3:rpc:revert?)))
    (for ([row (in-list rows)]
          [i (in-naturals)])
      (match-define (list reply ok?) row)
      (call-with-canned-node
       (node-script (filling) (hash "eth_sendRawTransaction" reply))
       (lambda (p _seen)
         (define e (signed-send p))
         (check-false (exn:fail:web3:sent? e) (format "row ~a" i))
         (check-true (ok? e) (format "row ~a: ~a" i (if (exn? e) (exn-message e) e)))))))

  (test-case "S4: a send held past #:timeout 0.2 is :sent with a timeout at response"
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (node-script (filling)
                  (hash "eth_sendRawTransaction"
                        (lambda (request)
                          (held arrived release (result-body (hash-ref request 'id) eip1559-hash)))))
     #:connect (timed 0.2)
     (lambda (p _seen)
       (define e (signed-send p))
       (semaphore-post release)
       (match-define (list _ _ cause) (sent-fields e))
       (check-pred exn:fail:web3:timeout? cause)
       (check-eq? (and (exn:fail:web3:timeout? cause) (exn:fail:web3:transport-stage cause))
                  'response))))

  ;; Forwards to `inner`, running `before-send` before each send.
  (struct gated (inner before-send)
    #:methods gen:provider
    [(define (provider-request p method params)
       (when (member method sends)
         ((gated-before-send p)))
       (rpc-call method params #:provider (gated-inner p)))])

  (test-case "S5: a send that finds no slot free raises the timeout at pool, unwrapped, and sends nothing"
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (node-script (filling) (hash "hold" (held arrived release echo)))
     #:connect (lambda (url) (url->http-provider url #:timeout 0.2 #:max-connections 1))
     (lambda (p seen)
       (define holder #f)
       (define (hold-the-slot)
         (set! holder (thread (lambda () (outcome (lambda () (rpc-call "hold" '("x") #:provider p))))))
         (sync arrived)
         (thread-suspend holder))
       (define e (signed-send (gated p hold-the-slot)))
       (check-pred exn:fail:web3:timeout? e)
       (check-false (exn:fail:web3:sent? e))
       (check-eq? (and (exn:fail:web3:timeout? e) (exn:fail:web3:transport-stage e)) 'pool)
       (check-equal? (requests-of seen "eth_sendRawTransaction") '())
       (semaphore-post release)
       (thread-resume holder)
       (await-end holder))))

  (test-case "S6: a dropped answer to eth_sendTransaction is :sent from the address, with no hash"
    (call-with-canned-node
     (node-script (sending) (hash "eth_sendTransaction" (raw #"")))
     (lambda (p seen)
       (define e (node-send p))
       (check-pred exn:fail:web3:sent? e)
       (match-define (list tx-hash transaction cause) (sent-fields e))
       (check-equal? (list tx-hash transaction) '(#f #f))
       (check-pred exn:fail:web3:transport? cause)
       (check-equal? (exn-message e)
                     (format (string-append "send-transaction: sent a transaction from ~a, outcome "
                                            "unknown: eth_sendTransaction: the connection to ~a ended "
                                            "before an answer")
                             anvil-alice (where p)))
       (check-equal? (length (requests-of seen "eth_sendTransaction")) 1))))

  (struct exn:fail:web3:rpc:custom exn:fail:web3:rpc ())

  (define-contract sink "function poke(uint256 a)")

  ;; Every path that waits for a receipt, as (name signed? thunk).
  (define receipt-paths
    (list
     (list "send-transaction/receipt from a signer" #t
           (lambda () (send-transaction/receipt signer0 anvil-bob #:value value)))
     (list "send-signed-transaction/receipt" #t
           (lambda () (send-signed-transaction/receipt signer0 anvil-bob #:value value)))
     (list "send-transaction/receipt from an address" #f
           (lambda () (send-transaction/receipt anvil-alice anvil-bob #:value value)))
     (list "contract-send" #f
           (lambda () (contract-send token "transfer(address,uint256)" anvil-bob 10 #:from anvil-alice)))
     (list "contract-send from a signer" #t
           (lambda () (contract-send token "transfer(address,uint256)" anvil-bob 10 #:from signer0)))
     (list "deploy-contract" #f
           (lambda () (deploy-contract #"\x60\x80" #:from anvil-alice)))
     (list "a define-contract function" #f
           (lambda () (sink-poke token 1 #:from anvil-alice)))
     (list "contract-send/who" #f
           (lambda () (contract-send/who 'token-transfer token "transfer(address,uint256)" anvil-bob 1
                                         #:from anvil-alice)))))

  (define (run-path/calls signed? thunk #:receipt receipt #:replay [replay "0x"])
    (define answers
      (if signed?
          (filling #:receipt receipt #:replay replay)
          (sending #:receipt receipt #:replay replay)))
    (call-without-waiting (lambda () (run-mock answers thunk))))

  (define (run-path signed? thunk #:receipt receipt #:replay [replay "0x"])
    (define-values (result _calls)
      (run-path/calls signed? thunk #:receipt receipt #:replay replay))
    result)

  (test-case "S7: when waiting for the receipt fails, cause is the very exception raised"
    (define failures
      (list (exn:fail:web3:rpc:custom "eth_getTransactionReceipt: busy" (current-continuation-marks)
                                      "eth_getTransactionReceipt" -32005 "busy" #f)
            (exn:fail:web3:rpc "eth_getTransactionReceipt: header not found"
                               (current-continuation-marks)
                               "eth_getTransactionReceipt" -32000 "header not found" #f)
            (exn:fail:web3:timeout "eth_getTransactionReceipt: node:8545 did not answer within 0.2 s"
                                   (current-continuation-marks)
                                   "eth_getTransactionReceipt" "node" 8545 'response #f 0.2)
            (exn:fail:network "connection reset" (current-continuation-marks))))
    (for* ([path (in-list receipt-paths)]
           [failure (in-list failures)])
      (match-define (list name signed? thunk) path)
      (define e (run-path signed? thunk #:receipt (lambda (_params) (raise failure))))
      (check-pred exn:fail:web3:sent? e name)
      (check-eq? (and (exn:fail:web3:sent? e) (exn:fail:web3:sent-cause e)) failure name)
      (check-regexp-match #px"^[^:]+: sent transaction 0x[0-9a-f]{64}, outcome unknown: " (exn-message e)
                          name)
      (match (sent-fields e)
        [(list hash (? signed-transaction? stx) _)
         (check-true signed? name)
         (check-equal? hash (signed-transaction-hash stx) name)]
        [(list hash #f _)
         (check-false signed? name)
         (check-equal? hash tx-hash name)])))

  (test-case "S7: no receipt in time, an unreadable receipt and one with no status are :sent"
    (define receipts
      (list 'null
            (hash-set mined 'status "0x2")
            (hash-set (hash-remove mined 'status) 'root (filled-hash #\c))))
    (for* ([path (in-list receipt-paths)]
           [receipt (in-list receipts)])
      (match-define (list name signed? thunk) path)
      (define e (run-path signed? thunk #:receipt receipt))
      (check-pred exn:fail:web3:sent? e (format "~a, ~e" name receipt))
      (check-pred exn:fail:web3? (and (exn:fail:web3:sent? e) (exn:fail:web3:sent-cause e))
                  (format "~a, ~e" name receipt))))

  (test-case "a deploy mined with no contract address is :sent"
    (define abi (contract-abi '() #:bytecode #"\x60\x80"))
    (define deploys
      (list (list "deploy-contract" (lambda (from) (deploy-contract #"\x60\x80" #:from from)))
            (list "deploy-contract/receipt"
                  (lambda (from) (deploy-contract/receipt #"\x60\x80" #:from from)))
            (list "deploy-contract-instance" (lambda (from) (deploy-contract-instance abi #:from from)))))
    (for* ([deploy (in-list deploys)]
           [signed? (in-list '(#t #f))])
      (match-define (list name thunk) deploy)
      (define e (run-path signed?
                          (lambda () (thunk (if signed? signer0 anvil-alice)))
                          #:receipt (hash-set mined 'contractAddress 'null)))
      (define label (format "~a, ~a" name (if signed? "signed here" "node-signed")))
      (check-pred exn:fail:web3:sent? e label)
      (when (exn:fail:web3:sent? e)
        (match-define (list hash stx cause) (sent-fields e))
        (check-equal? (signed-transaction? stx) signed? label)
        (check-equal? hash (if stx (signed-transaction-hash stx) tx-hash) label)
        (check-regexp-match #rx"malformed receipt contract address" (exn-message cause) label))))

  (test-case "a transaction mined with status 0 is exn:fail:web3:transaction, however its replay fails"
    (define replays
      (list (lambda (_params) (raise-rpc-error "eth_call" 3 "execution reverted" "0x"))
            (lambda (_params)
              (raise (exn:fail:web3:transport "eth_call: lost" (current-continuation-marks)
                                              "eth_call" "node" 8545 'response #f)))
            (lambda (_params) (raise (exn:fail "odd" (current-continuation-marks))))))
    (for* ([path (in-list receipt-paths)]
           [replay (in-list replays)])
      (match-define (list name signed? thunk) path)
      (define e (run-path signed? thunk #:receipt failed #:replay replay))
      (check-pred exn:fail:web3:transaction? e name)))

  ;; A reply that breaks the thread asking for it.
  (define ((breaking [kind #f]) _params)
    (break-thread (current-thread) kind)
    (sync/timeout 10 never-evt))

  ;; An answer whose break is held back until breaks are next checked.
  (define ((answering-broken answer) params)
    (parameterize-break #f
      (break-thread (current-thread))
      (if (procedure? answer) (answer params) answer)))

  (define ((delivering-breaks thunk))
    (begin0 (thunk)
            (break-enabled (break-enabled))))

  (define (broken-send signed? method answer)
    (define-values (e _calls)
      (run-mock (hash-set (if signed? (filling) (sending)) method answer)
                (delivering-breaks
                 (lambda ()
                   (send-transaction (if signed? signer0 anvil-alice) anvil-bob #:value value
                                     #:gas-margin 0)))))
    e)

  (define (break-fields e)
    (match e
      [(exn:break:web3:sent message _ _ tx-hash transaction) (list message tx-hash transaction)]
      [_ e]))

  (test-case "a break during the send is :sent, with the hash and the transaction when signed here"
    (for ([reply (list (breaking) (answering-broken raw-answer))])
      (check-equal? (break-fields (broken-send #t "eth_sendRawTransaction" reply))
                    (list (format (string-append "send-transaction: interrupted, and transaction ~a "
                                                 "may have been sent")
                                  eip1559-hash)
                          eip1559-hash
                          (bytes->signed-transaction (hex-string->bytes eip1559-raw)))))
    (for ([reply (list (breaking) (answering-broken tx-hash))])
      (check-equal? (break-fields (broken-send #f "eth_sendTransaction" reply))
                    (list (format (string-append "send-transaction: interrupted, and a transaction "
                                                 "from ~a may have been sent")
                                  anvil-alice)
                          #f
                          #f))))

  (define (sent-hash calls)
    (match (filter (lambda (call) (member (first call) sends)) calls)
      [(list (list "eth_sendRawTransaction" raw))
       (signed-transaction-hash (bytes->signed-transaction (hex-string->bytes raw)))]
      [(list (list "eth_sendTransaction" _)) tx-hash]))

  (test-case "a break during the wait, or the replay of a failed transaction, is :sent with the hash"
    (define (mined-as-polled params)
      (hash-set* mined 'transactionHash (first params) 'contractAddress token))
    (define stages
      (list (list "wait" (breaking) "0x")
            (list "end of the wait" (answering-broken mined-as-polled) "0x")
            (list "replay" failed (breaking))
            (list "end of the replay" failed (answering-broken "0x"))))
    (for* ([path (in-list receipt-paths)]
           [stage (in-list stages)])
      (match-define (list name signed? thunk) path)
      (match-define (list at receipt replay) stage)
      (define-values (e calls)
        (run-path/calls signed? (delivering-breaks thunk) #:receipt receipt #:replay replay))
      (define label (format "~a, ~a" name at))
      (define hash (sent-hash calls))
      (match (break-fields e)
        [(list message (== hash) stx)
         (check-regexp-match
          (pregexp (format "^[^:]+: interrupted, and transaction ~a may have been sent$" hash))
          message label)
         (check-equal? (and stx (signed-transaction-hash stx)) (and signed? hash) label)]
        [other (fail (format "~a: ~e" label other))])))

  (test-case "a break before the send, and one that ends the program, pass unchanged"
    (for ([signed? (in-list '(#t #f))]
          [method (in-list sends)])
      (define before (broken-send signed? "eth_estimateGas" (breaking)))
      (check-pred exn:break? before method)
      (check-false (exn:break:web3:sent? before) method)
      (check-pred exn:break:hang-up? (broken-send signed? method (breaking 'hang-up)) method)
      (check-pred exn:break:terminate? (broken-send signed? method (breaking 'terminate)) method))
    (for ([path (in-list receipt-paths)])
      (match-define (list name signed? thunk) path)
      (check-pred exn:break:hang-up? (run-path signed? thunk #:receipt (breaking 'hang-up)) name)
      (check-pred exn:break:terminate?
                  (run-path signed? thunk #:receipt failed #:replay (breaking 'terminate))
                  name)))

  (test-case "a send interrupted over HTTP can be sent again from the break"
    (define arrived (make-semaphore))
    (define (held-once request)
      (if (sync/timeout 0 arrived)
          (result-body (hash-ref request 'id) eip1559-hash)
          (held arrived (make-semaphore) "")))
    (call-with-canned-node
     (node-script (filling) (hash "eth_sendRawTransaction" held-once))
     (lambda (p seen)
       (define caller (current-thread))
       (thread (lambda ()
                 (sync (semaphore-peek-evt arrived))
                 (break-thread caller)))
       (define e (signed-send p))
       (check-pred exn:break:web3:sent? e)
       (define again (transaction->hex (exn:break:web3:sent-transaction e)))
       (check-equal? (eth-send-raw-transaction again #:provider p) (exn:break:web3:sent-tx-hash e))
       (check-equal? (requests-of seen "eth_sendRawTransaction") (list (list again) (list again))))))

  (test-case "S8: an answer other than the hash is :sent with no cause and the message unchanged"
    (for* ([procedure (in-list (list send-transaction send-signed-transaction
                                     send-signed-transaction/receipt))]
           [answer (list (filled-hash #\b) 42)])
      (define-values (result _calls)
        (run-mock (filling #:raw answer)
                  (lambda () (procedure signer0 anvil-bob #:value value #:gas-margin 0))))
      (define e result)
      (check-pred exn:fail:web3:sent? e)
      (check-equal? (sent-fields e)
                    (list eip1559-hash
                          (bytes->signed-transaction (hex-string->bytes eip1559-raw))
                          #f))
      (check-equal? (exn-message e)
                    (format "~a: sent transaction ~a, but the node answered ~e"
                            (object-name procedure) eip1559-hash answer))))

  (test-case "S9: exn->halt and exn->abi-revert of any :sent are #f"
    (define causes
      (list #f
            (exn:fail:web3:rpc "eth_sendTransaction: execution reverted" (current-continuation-marks)
                               "eth_sendTransaction" 3 "execution reverted"
                               (bytes->hex-string insufficient-payload))
            (exn:fail:web3:rpc "eth_sendTransaction: EVM error OutOfGas" (current-continuation-marks)
                               "eth_sendTransaction" -32003 "EVM error OutOfGas" #f)))
    (for ([cause (in-list causes)])
      (define e (exn:fail:web3:sent "send-transaction: sent" (current-continuation-marks)
                                    tx-hash #f cause))
      (check-false (exn->halt e))
      (check-false (exn->abi-revert e))))

  (test-case "S10: sending the :sent transaction raw sends the same bytes"
    (define first? (box #t))
    (define (dropped-once request)
      (if (box-cas! first? #t #f)
          (raw #"")
          (result-body (hash-ref request 'id) eip1559-hash)))
    (call-with-canned-node
     (node-script (filling) (hash "eth_sendRawTransaction" dropped-once))
     (lambda (p seen)
       (define e (signed-send p))
       (define again (transaction->hex (exn:fail:web3:sent-transaction e)))
       (check-equal? (eth-send-raw-transaction again #:provider p) eip1559-hash)
       (match (requests-of seen "eth_sendRawTransaction")
         [(list first second) (check-equal? second first)]))))

  ;; A provider whose sends end in `outcome`: an exception raised, or an
  ;; answer returned.
  (struct answered (value))

  (struct scripted (inner outcome)
    #:methods gen:provider
    [(define (provider-request p method params)
       (cond
         [(member method sends)
          (match (scripted-outcome p)
            [(answered v) v]
            [e (raise e)])]
         [else (rpc-call method params #:provider (scripted-inner p))]))])

  (struct exn:fail:custom exn:fail ())
  (struct exn:fail:web3:transport:custom exn:fail:web3:transport ())

  (define (marks) (current-continuation-marks))
  (define (rpc-error code [data #f]) (exn:fail:web3:rpc "m: x" (marks) "m" code "x" data))
  (define (rpc-http status) (exn:fail:web3:rpc:http "m: x" (marks) "m" -32000 "x" #f status '()))
  (define (http status) (exn:fail:web3:http "m: x" (marks) "m" "node" 8545 status '() #"x"))
  (define (transport stage) (exn:fail:web3:transport "m: x" (marks) "m" "node" 8545 stage #f))
  (define (timeout stage) (exn:fail:web3:timeout "m: x" (marks) "m" "node" 8545 stage #f 0.2))

  ;; S11: what the send raises, by what the send's request raised or answered.
  (define sent-table
    `((,(rpc-error -32000) unsent)
      (,(rpc-error 3 (bytes->hex-string insufficient-payload)) unsent)
      (,(exn:fail:web3:rpc:revert "m: x" (marks) "m" 3 "x" #f #f) unsent)
      (,(exn:fail:web3:rpc:custom "m: x" (marks) "m" -32005 "x" #f) unsent)
      ,@(for/list ([s (in-list '(200 400 401 403 404 429 500 501 505))]) `(,(rpc-http s) unsent))
      ,@(for/list ([s (in-list '(502 503 504))]) `(,(rpc-http s) sent))
      ,@(for/list ([s (in-list '(400 401 403 404 413 429 499))]) `(,(http s) unsent))
      ,@(for/list ([s (in-list '(100 101 300 301 302 500 501 502 503 504 505 599))]) `(,(http s) sent))
      ,@(for*/list ([make (in-list (list transport timeout))]
                    [stage (in-list '(pool connect tls))])
          `(,(make stage) unsent))
      ,@(for*/list ([make (in-list (list transport timeout))]
                    [stage (in-list '(request response body))])
          `(,(make stage) sent))
      (,(exn:fail:web3:transport:custom "m: x" (marks) "m" "node" 8545 'connect #f) unsent)
      (,(exn:fail:web3:transport:custom "m: x" (marks) "m" "node" 8545 'body #f) sent)
      (,(exn:fail:contract "m: x" (marks)) sent)
      (,(exn:fail:contract:arity "m: x" (marks)) sent)
      (,(exn:fail:web3 "m: x" (marks)) sent)
      (,(exn:fail:web3:transaction "m: x" (marks) #f #f #f) sent)
      (,(exn:fail:web3:sent "m: x" (marks) #f #f #f) sent)
      (,(exn:fail:network "m: x" (marks)) sent)
      (,(exn:fail:filesystem "m: x" (marks)) sent)
      (,(exn:fail:out-of-memory "m: x" (marks)) sent)
      (,(exn:fail:custom "m: x" (marks)) sent)
      (,(exn:fail "m: x" (marks)) sent)
      (,(answered 42) sent)
      (,(answered 'null) sent)
      (,(answered "0x1234") sent)
      (,(answered (hasheq 'hash "0x1234")) sent)
      (,(answered (filled-hash #\b)) sent-if-signed)
      (,(answered (void)) sent)))

  (test-case "S11: the table of what counts as sent, for sends signed here and by the node"
    (for* ([row (in-list sent-table)]
           [signed? (in-list '(#t #f))])
      (match-define (list given expected) row)
      (define name (format "~a, ~a" (if signed? "signed here" "node-signed")
                           (match given
                             [(answered v) (format "answer ~e" v)]
                             [e (format "~a ~a" (object-name e) (exn-message e))])))
      (define p (scripted (mock-provider (if signed? (filling) (sending))) given))
      (define e (if signed? (signed-send p) (node-send p)))
      (match* (expected given)
        [('sent-if-signed (answered v))
         (if signed?
             (check-pred exn:fail:web3:sent? e name)
             (check-equal? e v name))]
        [('sent (answered v))
         (check-pred exn:fail:web3:sent? e name)
         (define cause (and (exn:fail:web3:sent? e) (exn:fail:web3:sent-cause e)))
         (if (and signed? (jsexpr? v))
             (check-false cause name)
             (check-pred exn:fail:web3? cause name))]
        [('sent _)
         (check-pred exn:fail:web3:sent? e name)
         (check-eq? (and (exn:fail:web3:sent? e) (exn:fail:web3:sent-cause e)) given name)]
        [('unsent _)
         (check-false (exn:fail:web3:sent? e) name)
         (check-true (or (eq? e given) (exn:fail:web3:rpc:revert? e)) name)])))

  (test-case "a custom provider failing as it answers the send it forwarded is :sent"
    (struct forwarding (inner)
      #:methods gen:provider
      [(define (provider-request p method params)
         (define answer (rpc-call method params #:provider (forwarding-inner p)))
         (if (member method sends)
             (hash-ref (hasheq) 'result)
             answer))])
    (for ([signed? (in-list '(#t #f))])
      (define inner (mock-provider (if signed? (filling) (sending))))
      (define p (forwarding inner))
      (define e (if signed? (signed-send p) (node-send p)))
      (check-pred exn:fail:web3:sent? e)
      (check-pred exn:fail:contract? (and (exn:fail:web3:sent? e) (exn:fail:web3:sent-cause e)))
      (check-equal? (count (lambda (call) (member (car call) sends)) (mock-provider-calls inner)) 1)))

  (test-case "a send with no provider raises what rpc-call does, before anything is sent"
    (define e (parameterize ([current-provider #f])
                (outcome (lambda () (send-transaction anvil-alice anvil-bob #:value value
                                                      #:gas-limit 21000)))))
    (check-false (exn:fail:web3:sent? e))
    (check-equal? (exn-message e)
                  (exn-message (raised (lambda () (rpc-call "eth_sendTransaction" '()
                                                            #:provider #f))))))

  (test-case "failures before the send pass unchanged, timeouts included"
    (define lost (timeout 'response))
    (define (losing _params) (raise lost))
    (define cases
      (append
       (for/list ([method (in-list '("eth_chainId" "eth_estimateGas" "eth_getTransactionCount"
                                     "eth_getBlockByNumber" "eth_maxPriorityFeePerGas"))])
         (list method (hash-set (filling) method losing)
               (lambda () (send-transaction signer0 anvil-bob #:value value))))
       (list (list "eth_signTransaction" (hash-set (filling) "eth_signTransaction" losing)
                   (lambda () (send-transaction (node-signer anvil-alice) anvil-bob #:value value)))
             (list "eth_estimateGas from an address" (hash-set (sending) "eth_estimateGas" losing)
                   (lambda () (send-transaction anvil-alice anvil-bob #:value value)))
             (list "eth_gasPrice from an address"
                   (hash-set* (sending) "eth_gasPrice" losing)
                   (lambda () (send-transaction anvil-alice anvil-bob #:value value #:type 0)))
             (list "eth_chainId from an address" (hash-set* (sending) "eth_chainId" losing)
                   (lambda () (send-transaction anvil-alice anvil-bob #:value value #:chain-id 1))))))
    (for ([c (in-list cases)])
      (match-define (list name answers thunk) c)
      (define-values (result calls) (run-mock answers thunk))
      (check-eq? result lost name)
      (check-false (ormap (lambda (call) (member (car call) sends)) calls) name))))
