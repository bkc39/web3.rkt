#lang racket/base

;; How long wait-for-receipt waits between polls (#124).  An interval given is web3.py's
;; poll_latency; without one the wait doubles from 2 ms to a quarter second.  Sleeping only adds
;; to a count, so no test waits.

(module+ test
  (require rackunit
           web3
           (only-in (submod web3/eth internal) current-receipt-sleep)
           (only-in "helpers/mock.rkt" call-with-fields mined sending tx-hash)
           (only-in "util.rkt" anvil-alice anvil-bob check-blames-here))

  (define (call-noting-sleeps thunk)
    (define slept '())
    (parameterize ([current-receipt-sleep (lambda (s) (set! slept (cons s slept)))])
      (thunk))
    (reverse slept))

  ;; The waits before the receipt comes, at the ninth poll.
  (define (waits . fields)
    (define polls 0)
    (define node
      (mock-provider (lambda (_method _params)
                       (set! polls (add1 polls))
                       (if (< polls 9) 'null mined))))
    (call-noting-sleeps
     (lambda () (call-with-fields wait-for-receipt (list* '#:provider node fields) tx-hash))))

  ;; How often the receipt is asked for when it is there after `seconds` of waiting.
  (define (polls-of seconds wait)
    (define slept 0)
    (define (receipt _params)
      (if (< slept seconds) 'null mined))
    (define node (mock-provider (hash-set (sending) "eth_getTransactionReceipt" receipt)))
    (parameterize ([current-receipt-sleep (lambda (s) (set! slept (+ slept s)))])
      (wait node))
    (for/sum ([call (in-list (mock-provider-calls node))]
              #:when (equal? (car call) "eth_getTransactionReceipt"))
      1))

  (define (polls seconds . fields)
    (polls-of seconds
              (lambda (node)
                (call-with-fields wait-for-receipt (list* '#:provider node fields) tx-hash))))

  (test-case "W1: with no interval, or #f, the wait doubles from 2 ms to a quarter second"
    (define doubling '(0.002 0.004 0.008 0.016 0.032 0.064 0.128 0.25))
    (check-equal? (waits) doubling)
    (check-equal? (waits '#:interval #f) doubling))

  (test-case "W2: an interval given is the time between every two polls"
    (for ([interval (in-list '(0 0.002 0.1 0.2 1/4 1 1.5))])
      (check-equal? (waits '#:interval interval)
                    (for/list ([_ (in-range 8)]) (exact->inexact interval))
                    (format "~a" interval))))

  (test-case "W3: a 12 second block costs fewer than half the requests of web3.py's 0.1 s"
    (check-equal? (polls 12) 55)
    (check-true (< (polls 12) (/ (polls 12 '#:interval 0.1) 2)))
    (check-equal? (polls 12 '#:interval 4) 4))

  (test-case "W4: a send that waits asks as wait-for-receipt does with no interval"
    (define token "0x5FbDB2315678afecb367f032d93F642f64180aa3")
    (for ([send (in-list (list (lambda (node)
                                 (send-transaction/receipt anvil-alice anvil-bob #:provider node))
                               (lambda (node)
                                 (contract-send token "f()" #:from anvil-alice #:provider node))))])
      (check-equal? (polls-of 12 send) (polls 12))))

  (test-case "W5: an interval that is not #f or a real number at least 0 blames the caller"
    (define node (mock-provider (hash "eth_getTransactionReceipt" mined)))
    (check-blames-here (wait-for-receipt tx-hash #:interval -1 #:provider node))
    (check-blames-here (wait-for-receipt tx-hash #:interval +nan.0 #:provider node))
    (check-blames-here (wait-for-receipt tx-hash #:interval "1" #:provider node))))
