#lang racket/base

;; Shared by the tests of waits: a node whose chain is a function of the time waited.  Sleeping only
;; moves the clock, so no test waits.

(require racket/match
         web3
         (only-in (submod web3/eth internal) current-receipt-clock current-receipt-sleep)
         (only-in "../util.rkt" filled-hash)
         (only-in "mock.rkt" call-with-fields filling mined token tx-hash))

(provide (struct-out waited)
         call-without-waiting
         chain
         included
         indexing
         simulate
         simulate-wait)

;; What a wait gave or raised, its requests, its sleeps and the seconds it took.
(struct waited (result calls slept seconds) #:transparent)

(define indexing "transaction indexing is in progress")

;; The receipt of a transaction in block `number` of the fork `fork`, a hex digit.
(define (included number #:fork [fork #\1] #:status [status "0x1"])
  (hash-set* mined
             'blockNumber (number->hex-string number)
             'blockHash (filled-hash fork)
             'status status
             'contractAddress token))

;; A chain at a moment.  `receipt` is a receipt's JSON, #f or the message of a JSON-RPC error, and
;; `safe` and `finalized` are block numbers, #f or such a message.
(define (chain head receipt #:safe [safe 0] #:finalized [finalized 0])
  (hash 'head head 'receipt receipt "safe" safe "finalized" finalized))

(define (answer-or-error method v ->json)
  (match v
    [(? string? message) (raise-rpc-error method -32000 message)]
    [#f 'null]
    [_ (->json v)]))

(define ((answers-at at now others) method params)
  (match* (method params)
    [("eth_getTransactionReceipt" (list hash))
     (answer-or-error method (hash-ref (at (now)) 'receipt)
                      (lambda (json) (hash-set json 'transactionHash hash)))]
    [("eth_blockNumber" '()) (number->hex-string (hash-ref (at (now)) 'head))]
    [("eth_getBlockByNumber" (list (and tag (or "safe" "finalized")) #f))
     (answer-or-error method (hash-ref (at (now)) tag)
                      (lambda (number) (hasheq 'number (number->hex-string number))))]
    [(_ _)
     (match (hash-ref others method)
       [(? procedure? answer) (answer params)]
       [answer answer])]))

(define most-requests 20000)

;; A sleep ends a little late, as a real one does.
(define overrun 1e-6)

;; thunk's result, with no wait for a receipt taking any time.
(define (call-without-waiting thunk)
  (define seconds 0)
  (parameterize ([current-receipt-clock (lambda () (* 1000.0 seconds))]
                 [current-receipt-sleep (lambda (s) (set! seconds (+ seconds s overrun)))])
    (thunk)))

;; `use` of a provider whose chain after `t` seconds is (at t).  Each request takes `latency`
;; seconds, and the chain is read when it ends.
(define (simulate at use #:latency [latency 0] #:others [others (filling)])
  (define seconds 0)
  (define slept '())
  (define requests 0)
  (define answer (answers-at at (lambda () seconds) others))
  (define node
    (mock-provider
     (lambda (method params)
       (set! seconds (+ seconds latency))
       (set! requests (add1 requests))
       (when (> requests most-requests)
         (error 'simulate "more than ~a requests" most-requests))
       (answer method params))))
  (define result
    (parameterize ([current-receipt-clock (lambda () (* 1000.0 seconds))]
                   [current-receipt-sleep (lambda (s)
                                            (set! slept (cons s slept))
                                            (set! seconds (+ seconds s overrun)))])
      (with-handlers ([exn:fail? values]) (use node))))
  (waited result (mock-provider-calls node) (reverse slept) seconds))

(define (simulate-wait at #:latency [latency 0] . fields)
  (simulate at
            (lambda (node)
              (call-with-fields wait-for-receipt (list* '#:provider node fields) tx-hash))
            #:latency latency))
