#lang racket/base

;; Shared by the tests of a transaction that is sent again: the failures an attempt can end in, and
;; providers that lose answers, before or after the node has the transaction.

(require racket/match
         web3
         (only-in (submod web3/private/retry internal) current-retry-random current-retry-sleep)
         (only-in "mock.rkt" outcome))

(provide busy
         call-counting-waits
         dropped
         in-turn
         losing
         refused
         slow
         status
         transport)

(define send-method "eth_sendRawTransaction")

(define (marks) (current-continuation-marks))

(define (status n [headers '()])
  (exn:fail:web3:http (format "~a: node:8545 answered HTTP ~a" send-method n) (marks)
                      send-method "node" 8545 n headers #""))

(define (transport stage)
  (exn:fail:web3:transport (format "~a: failed at ~a" send-method stage) (marks)
                           send-method "node" 8545 stage #f))

(define busy (status 503))
(define dropped (transport 'response))
(define slow
  (exn:fail:web3:timeout (format "~a: node:8545 did not answer within 30 s" send-method) (marks)
                         send-method "node" 8545 'response #f 30))

(define (refused message [code -32000])
  (exn:fail:web3:rpc (format "~a: ~a" send-method message) (marks) send-method code message #f))

;; A mock's answer that gives each step in turn, and the last again: an exception it raises, a
;; procedure of the params, or an answer.
(define (in-turn . steps)
  (define left steps)
  (lambda (params)
    (define step (car left))
    (unless (null? (cdr left))
      (set! left (cdr left)))
    (match step
      [(? exn?) (raise step)]
      [(? procedure?) (step params)]
      [_ step])))

;; `node`, but each send ends as the next step says, and after the last step as the node has it.
;; Step 'lost hands the transaction over and then raises `dropped`, and 'mined does so once it is
;; mined; an exception is raised with nothing handed over.
(struct losing (node steps)
  #:methods gen:provider
  [(define (provider-request p method params)
     (define (forward) (rpc-call method params #:provider (losing-node p)))
     (match* (method (unbox (losing-steps p)))
       [((== send-method) (cons step more))
        (set-box! (losing-steps p) more)
        (match step
          ['lost
           (forward)
           (raise dropped)]
          ['mined
           (wait-for-receipt (forward) #:provider (losing-node p) #:timeout 20)
           (raise dropped)]
          [(? exn?) (raise step)])]
       [(_ _) (forward)]))])

;; What `thunk` gave or raised, and the seconds of each wait between attempts, none of them waited.
(define (call-counting-waits thunk)
  (define waits '())
  (define result
    (parameterize ([current-retry-sleep (lambda (seconds) (set! waits (cons seconds waits)))]
                   [current-retry-random (lambda () 0)])
      (outcome thunk)))
  (values result (reverse waits)))
