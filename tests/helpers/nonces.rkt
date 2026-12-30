#lang racket/base

;; Shared by the nonce manager's tests: a node with a pending count, and sends to it.

(require (only-in racket/list first)
         web3
         (only-in "../util.rkt" anvil-bob)
         (only-in "mock.rkt" filling raw-transactions))

(provide asked
         node
         outcome
         send
         sent-nonces)

;; A node that answers as `filling` does, but for `overrides`, a table of methods, whose
;; procedures take the params.  `count`, a box, is its pending count.
(define (node [overrides (hash)] #:count [count (box 0)])
  (define answers
    (for/fold ([answers (hash-set (filling) "eth_getTransactionCount"
                                  (lambda (_params) (number->hex-string (unbox count))))])
              ([(method answer) (in-hash overrides)])
      (hash-set answers method answer)))
  (mock-provider answers))

(define (send from p #:nonce [nonce #f] #:value [value 1])
  (send-transaction from anvil-bob #:value value #:nonce nonce #:provider p))

(define (sent-nonces p)
  (map transaction-nonce (raw-transactions (mock-provider-calls p))))

(define (asked p method)
  (for/list ([call (in-list (mock-provider-calls p))]
             #:when (equal? (first call) method))
    call))

(define (outcome thunk)
  (with-handlers ([(lambda (_) #t) values]) (thunk)))
