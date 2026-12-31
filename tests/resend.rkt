#lang racket/base

;; A signed transaction sent again after a failure (#129), with no node: which failures and how
;; often, how the answers after a lost one are read, and what is raised.  No test waits.

(module+ test
  (require (only-in racket/file file->list)
           (only-in racket/list make-list)
           racket/match
           racket/runtime-path
           rackunit
           web3
           (only-in (submod web3/private/resend internal) already-known-messages)
           (only-in (submod web3/private/retry internal) current-retry-sleep read-methods)
           "canned-node.rkt"
           (only-in "helpers/manual.rkt" manual-text)
           "helpers/mock.rkt"
           (only-in "helpers/nonces.rkt" sent-nonces)
           "helpers/resends.rkt"
           (only-in "helpers/signers.rkt" signer0)
           (only-in "util.rkt" anvil-alice anvil-bob check-blames-here filled-hash))

  (define value (ether->wei "1.5"))
  (define send-method "eth_sendRawTransaction")
  (define look-up-method "eth_getTransactionByHash")

  (define (node raw #:known [known 'null])
    (mock-provider (hash-set* (filling #:raw raw) look-up-method known)))

  (define has-it (lambda (params) (hasheq 'hash (car params))))

  (define (send p [from signer0] #:procedure [procedure send-transaction])
    (procedure from anvil-bob #:value value #:gas-margin 0 #:provider p))

  (define (send-raw p [raw eip1559-raw])
    (eth-send-raw-transaction raw #:provider p))

  (define (string-upcase-digits hex)
    (string-append "0x" (string-upcase (substring hex 2))))

  (define (raw-sends p)
    (params-of (mock-provider-calls p) send-method))

  (define (look-ups p)
    (params-of (mock-provider-calls p) look-up-method))

  ;; What a send through a policy gives, the waits, and how often it was sent and looked for.
  (define (tried p [policy (retry-policy)] #:by [send send-raw])
    (define-values (result waits)
      (call-counting-waits (lambda () (send (retry-provider p policy)))))
    (list result waits (length (raw-sends p)) (length (look-ups p))))

  ;;;; which are sent again

  (test-case "B1: a raw send is made again by default as a read is, the same bytes, and gives the hash"
    (for ([send (in-list (list send-raw send))])
      (define p (node (in-turn busy dropped raw-answer)))
      (check-equal? (tried p #:by send) (list eip1559-hash '(0.125 0.25) 3 0))
      (check-equal? (raw-sends p) (make-list 3 (list eip1559-raw)))))

  (test-case "B2: five attempts, 0.125, 0.25, 0.5 and 1 s apart, and the last failure as it was"
    (define p (node (in-turn busy)))
    (check-equal? (tried p) (list busy '(0.125 0.25 0.5 1.0) 5 0)))

  (test-case "B3: only what a read is retried for is"
    (for ([e (in-list (list (status 429) (status 502) (status 503) (status 504)
                            (transport 'request) (transport 'response) (transport 'body)))])
      (check-equal? (tried (node (in-turn e raw-answer))) (list eip1559-hash '(0.125) 2 0)
                    (exn-message e)))
    (for ([e (in-list (list (status 400) (status 401) (status 500) slow
                            (transport 'pool) (transport 'connect) (transport 'tls)
                            (refused "nonce too low") (refused "already known")))])
      (check-equal? (tried (node (in-turn e raw-answer))) (list e '() 1 0) (exn-message e))))

  (test-case "B4: Retry-After is waited for, and one above #:max-delay ends the attempts"
    (define (after seconds) (status 503 (list (cons "retry-after" seconds))))
    (check-equal? (tried (node (in-turn (after "2") raw-answer))) (list eip1559-hash '(2.0) 2 0))
    (define long (after "31"))
    (check-equal? (tried (node (in-turn long raw-answer))) (list long '() 1 0)))

  (test-case "B5: #:retry-method? decides: with read-method? a raw send is made once"
    (for ([row (in-list `((,read-method? 1) (,retryable-method? 2) (,(lambda (_) #t) 2)
                          (,(lambda (m) (equal? m send-method)) 2) (,(lambda (_) #f) 1)))])
      (match-define (list retry? times) row)
      (match-define (list _ _ sent _)
        (tried (node (in-turn busy raw-answer)) (retry-policy #:retry-method? retry?)))
      (check-equal? sent times)))

  (test-case "B6: retryable-method? is the reads and eth_sendRawTransaction"
    (for ([method (in-list (cons send-method read-methods))])
      (check-true (retryable-method? method) method))
    (check-false (read-method? send-method))
    (for ([method (in-list '("eth_sendTransaction" "eth_sendRawTransactionSync"
                             "eth_sendRawTransactionConditional" "ETH_SENDRAWTRANSACTION"
                             "eth_sendPrivateTransaction" "eth_newFilter" "evm_mine" ""))])
      (check-false (retryable-method? method) method))
    (check-blames-here (retryable-method? 'eth_call)))

  (test-case "B7: any other method that sends is made once, whatever the policy"
    (define everything (retry-policy #:retry-method? (lambda (_) #t)))
    (for ([method (in-list '("eth_sendTransaction" "eth_sendRawTransactionSync"
                             "eth_sendRawTransactionConditional" "eth_sendPrivateTransaction"
                             "wallet_sendCalls"))])
      (define p (mock-provider (hash method (in-turn busy raw-answer))))
      (define-values (e _waits)
        (call-counting-waits
         (lambda () (rpc-call method (list eip1559-raw) #:provider (retry-provider p everything)))))
      (check-eq? e busy method)
      (check-equal? (length (mock-provider-calls p)) 1 method))
    (define p (mock-provider (hash-set (sending) "eth_sendTransaction" (in-turn busy tx-hash))))
    (define-values (e _waits)
      (call-counting-waits
       (lambda () (send-transaction anvil-alice anvil-bob #:value value
                                    #:provider (retry-provider p everything)))))
    (check-pred exn:fail:web3:sent? e)
    (check-equal? (length (params-of (mock-provider-calls p) "eth_sendTransaction")) 1))

  ;; The hash of a blob transaction leaves out the blobs its bytes carry here.
  (test-case "B8: bytes whose hash is not known are sent once: a blob transaction, a new type, no bytes"
    (for ([params (in-list '(("0x03f8") ("0x05f8") ("0x00") ("0x7ff8") ("0x") ("0x0") ("02f8") (42) ()
                             ("0x02f8" "0x02f8")))])
      (define p (mock-provider (hash send-method (in-turn busy "0x1"))))
      (define-values (e waits)
        (call-counting-waits (lambda () (rpc-call send-method params #:provider (retry-provider p)))))
      (check-equal? (list e waits) (list busy '()) (format "~s" params)))
    (for ([raw (in-list (list legacy-raw eip1559-raw (string-upcase-digits eip1559-raw)
                              "0x01c0" "0x04c0" "0xc0" "0xff"))])
      (define p (mock-provider (hash send-method (in-turn busy "0x1"))))
      (check-equal? (tried p #:by (lambda (p) (rpc-call send-method (list raw) #:provider p))) (list "0x1" '(0.125) 2 0)
                    raw)))

  (test-case "B9: #:retry-method? is asked about eth_sendRawTransaction and about no other send"
    (define asked '())
    (define known (hash "eth_estimateGas" #t send-method #t))
    (define (known-method? method)
      (set! asked (cons method asked))
      (hash-ref known method))
    (define policy (retry-policy #:retry-method? known-method?))
    (define p (mock-provider (sending)))
    (check-equal? (outcome (lambda ()
                             (send-transaction anvil-alice anvil-bob #:value value
                                               #:provider (retry-provider p policy))))
                  tx-hash)
    (check-equal? (reverse asked) '("eth_estimateGas"))
    (set! asked '())
    (check-equal? (send-raw (retry-provider (node raw-answer) policy)) eip1559-hash)
    (check-equal? asked (list send-method)))

  ;;;; how an answer after a lost one is read

  (test-case "C1: each of the table's messages, after a lost attempt, is the hash, and nothing is asked"
    (check-equal? already-known-messages
                  '("already known" "transaction already imported" "known transaction"))
    (for* ([message (in-list already-known-messages)]
           [words (in-list (list message (string-upcase message)))]
           [lost (in-list (list busy dropped))]
           [send (in-list (list send-raw send))])
      (check-equal? (tried (node (in-turn lost (refused words))) #:by send)
                    (list eip1559-hash '(0.125) 2 0)
                    words)))

  (test-case "C2: the hash is the transaction's, for each type and spelling of the bytes"
    (for ([row (in-list `((,legacy-raw ,legacy-hash) (,eip1559-raw ,eip1559-hash)
                          (,(string-upcase-digits eip1559-raw) ,eip1559-hash)))])
      (match-define (list raw hash) row)
      (check-equal? (tried (node (in-turn busy (refused "already known")))
                           #:by (lambda (p) (send-raw p raw)))
                    (list hash '(0.125) 2 0))))

  ;; Two equal transactions signed at once are one, and only one payment is made.
  (test-case "C3: \"already known\" is the node's refusal when no earlier attempt can have arrived"
    (define e (refused "already known"))
    (for ([send (in-list (list send-raw send))])
      (check-equal? (tried (node (in-turn e)) #:by send) (list e '() 1 0))
      (check-equal? (tried (node (in-turn (status 429) e)) #:by send) (list e '(0.125) 2 0))))

  (define refusals
    (list (refused "nonce too low") (refused "nonce too low: next nonce 8, tx nonce 7")
          (refused "replacement transaction underpriced") (refused "insufficient funds")
          (refused "known transaction: 0x12") (refused "block already known")
          (refused "words no node has used" -32603)))

  (test-case "C4: any other refusal after a lost attempt has the node asked once for the transaction"
    (for* ([e (in-list refusals)]
           [send (in-list (list send-raw send))])
      (define p (node (in-turn busy e) #:known has-it))
      (check-equal? (tried p #:by send) (list eip1559-hash '(0.125) 2 1) (exn-message e))
      (check-equal? (look-ups p) (list (list eip1559-hash)))))

  (define (sent-fields e)
    (match e
      [(exn:fail:web3:sent message _ tx-hash transaction cause)
       (list message tx-hash (and transaction (signed-transaction-hash transaction)) cause)]
      [_ e]))

  (test-case "C5: a node without the transaction leaves the send :sent, with the refusal as its cause"
    (for ([e (in-list refusals)])
      (match-define (list by-hand _ 2 1) (tried (node (in-turn busy e))))
      (check-equal? (sent-fields by-hand)
                    (list (format "~a: sent transaction ~a, outcome unknown: ~a"
                                  send-method eip1559-hash (exn-message e))
                          eip1559-hash #f e))
      (match-define (list sent _ 2 1) (tried (node (in-turn busy e)) #:by send))
      (check-equal? (sent-fields sent)
                    (list (format "send-transaction: sent transaction ~a, outcome unknown: ~a"
                                  eip1559-hash (exn-message e))
                          eip1559-hash eip1559-hash e))))

  (test-case "C6: an answer to the look-up that is not the transaction is no answer"
    (define e (refused "nonce too low"))
    (for ([known (in-list (list 'null 42 "0x" '() (hasheq) (hasheq 'hash 42)
                                (hasheq 'hash (filled-hash #\b))
                                (lambda (_) (raise (refused "transaction indexing is in progress")))
                                (lambda (_) (raise slow))))])
      (match-define (list result _ 2 1) (tried (node (in-turn busy e) #:known known)))
      (check-pred exn:fail:web3:sent? result)
      (check-eq? (exn:fail:web3:sent-cause result) e)))

  (test-case "C7: the look-up is a read, retried as one"
    (define p (node (in-turn busy (refused "nonce too low")) #:known (in-turn busy has-it)))
    (check-equal? (tried p) (list eip1559-hash '(0.125 0.125) 2 2)))

  ;; Without this a caller is told that nothing was sent, sends again, and may pay twice.
  (test-case "C8: a last failure that shows its own attempt unsent does not unsend an earlier one"
    (for* ([last (in-list (list (transport 'connect) (transport 'tls) (transport 'pool)
                                (status 400) (status 401)))]
           [lost (in-list (list busy dropped))]
           [send (in-list (list send-raw send))])
      (match-define (list e _ 2 0) (tried (node (in-turn lost last)) #:by send))
      (check-pred exn:fail:web3:sent? e (exn-message last))
      (check-eq? (exn:fail:web3:sent-cause e) last))
    (match-define (list e _ 5 0) (tried (node (in-turn busy (status 429))) #:by send))
    (check-pred exn:fail:web3:sent? e))

  (test-case "C9: with every attempt certainly unsent the last failure is raised as it was"
    (define last (transport 'connect))
    (for ([send (in-list (list send-raw send))])
      (check-equal? (tried (node (in-turn (status 429) last)) #:by send) (list last '(0.125) 2 0))))

  (test-case "C10: when every attempt fails a send raises one :sent, with the last failure"
    (define last (status 502))
    (match-define (list e _ 5 0)
      (tried (node (in-turn busy busy busy busy last)) #:by send))
    (match-define (list message hash stx cause) (sent-fields e))
    (check-equal? message (format "send-transaction: sent transaction ~a, outcome unknown: ~a"
                                  eip1559-hash (exn-message last)))
    (check-equal? (list hash stx) (list eip1559-hash eip1559-hash))
    (check-eq? cause last))

  (test-case "C11: a policy inside another: what the inner lost the outer remembers"
    (define two (retry-policy #:attempts 2))
    (define p (node (in-turn busy busy (refused "already known"))))
    (define-values (result _waits)
      (call-counting-waits (lambda () (send (retry-provider (retry-provider p two) two)))))
    (check-equal? result eip1559-hash)
    (define q (node (in-turn busy (refused "nonce too low"))))
    (define-values (e _w)
      (call-counting-waits (lambda () (send (retry-provider (retry-provider q two) two)))))
    (check-pred exn:fail:web3:rpc? (and (exn:fail:web3:sent? e) (exn:fail:web3:sent-cause e)))
    (check-equal? (length (raw-sends q)) 2))

  (test-case "C12: a policy that retries timeouts remembers that a slow attempt may have arrived"
    (define slow-too
      (retry-policy #:retry-exn? (lambda (e) (or (retryable-exn? e) (exn:fail:web3:timeout? e)))))
    (check-equal? (tried (node (in-turn slow (refused "already known"))) slow-too #:by send)
                  (list eip1559-hash '(0.125) 2 0)))

  (test-case "C13: another answer than the hash is judged as in a send made once"
    (match-define (list e _ 2 0) (tried (node (in-turn busy (filled-hash #\b))) #:by send))
    (check-pred exn:fail:web3:sent? e)
    (check-false (exn:fail:web3:sent-cause e)))

  (define (refused/status code message)
    (exn:fail:web3:rpc:http message (current-continuation-marks) send-method -32000 message #f
                            code '()))

  (test-case "C14: a JSON-RPC refusal under an HTTP status is read by both"
    (define e (refused/status 503 "already known"))
    (check-equal? (tried (node (in-turn e raw-answer))) (list eip1559-hash '(0.125) 2 0))
    (check-equal? (tried (node (in-turn e))) (list eip1559-hash '(0.125) 2 0))
    (check-equal? (tried (node (in-turn e)) (retry-policy #:attempts 1)) (list e '() 1 0))
    (for ([code (in-list '(400 429 500))])
      (define p (node (in-turn busy (refused/status code "nonce too low")) #:known has-it))
      (match-define (list result _ _ 1) (tried p))
      (check-equal? result eip1559-hash)))

  ;;;; breaks

  (define ((breaking-at stop) p)
    (define t (current-thread))
    (define (sleep-once seconds)
      (when (eq? stop 'wait) (break-thread t))
      (sleep 0))
    (outcome (lambda ()
               (parameterize ([current-retry-sleep sleep-once])
                 (begin0 (send (retry-provider p))
                         (sleep 0))))))

  (test-case "D1: a break in the wait, or while the node is asked, ends the send with its hash"
    (define held? #f)
    (define (break-here _params)
      (break-thread (current-thread))
      (sync/timeout 2 never-evt)
      (set! held? #t))
    (for ([row (in-list `((wait ,(node (in-turn busy)) 1)
                          (look-up ,(node (in-turn busy (refused "nonce too low"))
                                          #:known break-here)
                                   2)))])
      (match-define (list at p times) row)
      (define e ((breaking-at at) p))
      (check-pred exn:break:web3:sent? e (symbol->string at))
      (check-equal? (exn:break:web3:sent-tx-hash e) eip1559-hash)
      (check-equal? (length (raw-sends p)) times))
    (check-false held? "the look-up can be broken"))

  ;;;; over HTTP

  (define (http-node . replies)
    (define answers (filling))
    (define left replies)
    (lambda (request)
      (match (hash-ref request 'method)
        [(== send-method)
         (define reply (car left))
         (set! left (if (null? (cdr left)) left (cdr left)))
         (if (procedure? reply) (reply request) reply)]
        [method
         (define answer (hash-ref answers method 'null))
         (result-body (hash-ref request 'id)
                      (if (procedure? answer) (answer (hash-ref request 'params)) answer))])))

  (define busy-page (answer 503 '() "<p>busy</p>"))
  (define ((error-reply message) request)
    (error-body (hash-ref request 'id) -32000 message))
  (define hash-reply (echo-id eip1559-hash))

  (define (over-http reply #:connect [connect url->http-provider])
    (call-with-canned-node
     (make-list 20 reply)
     #:connect connect
     (lambda (p seen)
       (define-values (result _waits) (call-counting-waits (lambda () (send p))))
       (list result (length (requests-of seen send-method))))))

  (test-case "E1: an HTTP provider sends again after a 503 and after a dropped connection"
    (for ([lost (in-list (list busy-page (raw #"")))])
      (check-equal? (over-http (http-node lost hash-reply)) (list eip1559-hash 2))
      (check-equal? (over-http (http-node lost (error-reply "already known"))) (list eip1559-hash 2))))

  (test-case "E2: with #:retry #f, or a policy of reads alone, it sends once"
    (for ([retry (in-list (list #f (retry-policy #:retry-method? read-method?)))])
      (match-define (list e 1)
        (over-http (http-node busy-page hash-reply)
                   #:connect (lambda (url) (url->http-provider url #:retry retry))))
      (check-pred exn:fail:web3:sent? e)))

  (test-case "E3: a provider shut down while it waits leaves the send :sent"
    (define owner (make-custodian))
    (call-with-canned-node
     (make-list 20 (http-node busy-page))
     #:connect (lambda (url) (parameterize ([current-custodian owner]) (url->http-provider url)))
     (lambda (p seen)
       (define e
         (parameterize ([current-retry-sleep (lambda (_) (custodian-shutdown-all owner))])
           (outcome (lambda () (send p)))))
       (check-pred exn:fail:web3:sent? e)
       (check-eq? (exn:fail:web3:transport-stage (exn:fail:web3:sent-cause e)) 'connect)
       (check-equal? (length (requests-of seen send-method)) 1))))

  ;;;; with a nonce manager

  (test-case "F1: a manager's next nonce after a send made again is the one after it, with no request"
    (for ([steps (in-list (list (list busy raw-answer)
                                (list busy (refused "already known") raw-answer)))])
      (define p (node (apply in-turn (append steps (list raw-answer)))))
      (define manager (nonce-manager signer0))
      (define provider (retry-provider p))
      (call-counting-waits (lambda ()
                             (send provider manager)
                             (send provider manager)))
      (check-equal? (sent-nonces p) '(0 0 1))
      (check-equal? (length (params-of (mock-provider-calls p) "eth_getTransactionCount")) 1)))

  (test-case "F2: after attempts that all fail, or are refused, the manager asks the node again"
    (for ([steps (in-list (list (make-list 5 busy) (list busy (refused "nonce too low"))))])
      (define p (node (apply in-turn (append steps (list raw-answer)))))
      (define manager (nonce-manager signer0))
      (define provider (retry-provider p))
      (define-values (e _waits) (call-counting-waits (lambda () (send provider manager))))
      (check-pred exn:fail:web3:sent? e)
      (call-counting-waits (lambda () (send provider manager)))
      (check-equal? (length (params-of (mock-provider-calls p) "eth_getTransactionCount")) 2)))

  ;;;; web3.py

  (define-runtime-path vectors "vectors/resends.rktd")

  ;; What this library does otherwise than web3.py, by the name of the row: its policy for reads is
  ;; the policy (Retry-After, no retry of a timeout or of another status, one of a dropped
  ;; connection), and a node that has the transaction is success.
  (define departures
    (hash "400, then the hash" '(1 () (status 400))
          "401, then the hash" '(1 () (status 401))
          "404, then the hash" '(1 () (status 404))
          "500, then the hash" '(1 () (status 500))
          "429 that asks for 3 s, then the hash" '(2 (3.0) hash)
          "a reset connection, then the hash" '(2 (0.125) hash)
          "no answer in time, then the hash" '(1 () silence)
          "503, then already known" '(2 (0.125) hash)
          "503, then transaction already imported" '(2 (0.125) hash)
          "503, then known transaction" '(2 (0.125) hash)))

  (define reply->step
    (match-lambda
      ['hash eip1559-hash]
      ['reset dropped]
      ['silence slow]
      [(list 'error message) (refused message)]
      [(list 'status code) (status code)]
      [(list 'status code seconds)
       (status code (list (cons "retry-after" (number->string seconds))))]))

  (define (result->outcome result)
    (match result
      [(== eip1559-hash) 'hash]
      [(exn:fail:web3:sent _ _ _ _ cause) (result->outcome cause)]
      [(? exn:fail:web3:timeout?) 'silence]
      [(? exn:fail:web3:transport?) 'reset]
      [(struct* exn:fail:web3:rpc ([rpc-message message])) (list 'error message)]
      [(struct* exn:fail:web3:http ([status code])) (list 'status code)]))

  (test-case "P1: tries, waits and outcomes are web3.py's, but for the departures"
    (define rows (cdr (file->list vectors)))
    (define names
      (for/list ([row (in-list rows)])
        (match-define (list 'resend name (app symbol->string method) replies made ...) row)
        (define p
          (mock-provider (hash method (apply in-turn (map reply->step replies)) look-up-method 'null)))
        (define-values (result waits)
          (call-counting-waits
           (lambda () (rpc-call method (list eip1559-raw) #:provider (retry-provider p)))))
        (define ours
          (list (length (params-of (mock-provider-calls p) method)) waits (result->outcome result)))
        (define departure (hash-ref departures name #f))
        (check-equal? ours (or departure made) name)
        (when departure (check-not-equal? departure made name))
        name))
    (for ([name (in-hash-keys departures)])
      (check-not-false (member name names) name)))

  ;;;; the manual

  (test-case "G1: the manual's table of messages is the library's"
    (match-define (list _ entry)
      (regexp-match #px"@defproc\\[\\(retryable-method\\?(.*?)@defproc\\[\\(retryable-exn\\?"
                    (manual-text)))
    (check-equal? (regexp-match* #px"@litchar\\{([^}]*)\\}" entry #:match-select cadr)
                  already-known-messages)))
