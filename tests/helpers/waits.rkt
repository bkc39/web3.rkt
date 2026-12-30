#lang racket/base

;; Shared by the tests of waits: a node whose chain is a function of the time waited.  Sleeping only
;; moves the clock, so no test waits.

(require racket/match
         web3
         (only-in (submod web3/eth internal) current-receipt-clock current-receipt-sleep)
         (only-in "../util.rkt" filled-hash)
         (only-in "mock.rkt" call-with-fields filling method-names mined token tx-hash))

(provide (struct-out chain-state)
         (struct-out waited)
         call-without-waiting
         chain
         included
         indexing
         methods
         simulate
         simulate-wait
         still)

;; What a wait gave or raised, its requests, its sleeps and the seconds it took.
(struct waited (result calls slept seconds) #:transparent)

(define (methods w)
  (method-names (waited-calls w)))

(define indexing "transaction indexing is in progress")

;; The receipt of a transaction in block `number` of the fork `fork`, a hex digit.
(define (included number #:fork [fork #\1] #:status [status "0x1"])
  (hash-set* mined
             'blockNumber (number->hex-string number)
             'blockHash (filled-hash fork)
             'status status
             'contractAddress token))

;; A chain at a moment.  `receipt` is a receipt's JSON, or a procedure from a hash to one, and the
;; others are block numbers; each may be the message of a JSON-RPC error, and each but `head` #f.
(struct chain-state (head receipt safe finalized))

(define (chain head receipt #:safe [safe 0] #:finalized [finalized 0])
  (chain-state head receipt safe finalized))

(define (still head receipt)
  (lambda (_t) (chain head receipt)))

(define (answer-or-error method v ->json)
  (match v
    [(? string? message) (raise-rpc-error method -32000 message)]
    [#f 'null]
    [_ (->json v)]))

(define ((answers-at at now others) method params)
  (match-define (chain-state head receipt safe finalized) (at (now)))
  (define (tagged-block number)
    (answer-or-error method number
                     (lambda (number) (hasheq 'number (number->hex-string number)))))
  (match* (method params)
    [("eth_getTransactionReceipt" (list hash))
     (answer-or-error method (if (procedure? receipt) (receipt hash) receipt)
                      (lambda (json) (hash-set json 'transactionHash hash)))]
    [("eth_blockNumber" '()) (answer-or-error method head number->hex-string)]
    [("eth_getBlockByNumber" (list "safe" #f)) (tagged-block safe)]
    [("eth_getBlockByNumber" (list "finalized" #f)) (tagged-block finalized)]
    [(_ _)
     (match (hash-ref others method)
       [(? procedure? answer) (answer params)]
       [answer answer])]))

(define most-requests 20000)

;; A sleep ends a little late, as a real one does.
(define overrun 1e-6)

(struct clock ([seconds #:mutable]))

(define (advance! c . seconds)
  (set-clock-seconds! c (apply + (clock-seconds c) seconds)))

;; thunk's result, with every wait for a receipt on the clock `c`, and each of its sleeps noted.
(define (call-with-clock c note-sleep! thunk)
  (parameterize ([current-receipt-clock (lambda () (* 1000.0 (clock-seconds c)))]
                 [current-receipt-sleep (lambda (s)
                                          (note-sleep! s)
                                          (advance! c s overrun))])
    (thunk)))

;; thunk's result, with no wait for a receipt taking any time.
(define (call-without-waiting thunk)
  (call-with-clock (clock 0) void thunk))

;; `use` of a provider whose chain after `t` seconds is (at t).  Each request takes `latency`
;; seconds, and the chain is read when it ends.
(define (simulate at use #:latency [latency 0] #:others [others (filling)])
  (define c (clock 0))
  (define slept '())
  (define requests 0)
  (define answer (answers-at at (lambda () (clock-seconds c)) others))
  (define node
    (mock-provider
     (lambda (method params)
       (advance! c latency)
       (set! requests (add1 requests))
       (when (> requests most-requests)
         (error 'simulate "more than ~a requests" most-requests))
       (answer method params))))
  (define result
    (call-with-clock c
                     (lambda (s) (set! slept (cons s slept)))
                     (lambda () (with-handlers ([exn:fail? values]) (use node)))))
  (waited result (mock-provider-calls node) (reverse slept) (clock-seconds c)))

(define (simulate-wait at #:latency [latency 0] . fields)
  (simulate at
            (lambda (node)
              (call-with-fields wait-for-receipt (list* '#:provider node fields) tx-hash))
            #:latency latency))
