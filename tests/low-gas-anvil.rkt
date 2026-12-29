#lang racket/base

;; A send whose gas limit is below what its transaction costs before it runs (#109).  Nothing is
;; checked before the node, as in web3.py: anvil refuses a limit below 21000, and takes any other
;; and never mines it.  The laws hold too for a node that refuses them all.

(module+ test
  (require (only-in racket/list first)
           racket/match
           rackunit
           web3
           (only-in (submod web3/contract internal) receipt-timeout)
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "helpers/mock.rkt" call-with-fields)
           (only-in "util.rkt" anvil-alice anvil-bob raised raised-or-value))

  (define alice (local-signer (hex-string->secret-key (first anvil-keys))))
  (define nobody (integer->address #xdead1))
  (define data (bytes-append (make-bytes 10 0) (make-bytes 7 9)))
  (define init (hex-string->bytes "0x60006000f3"))
  (define access-list (list (list anvil-bob (make-bytes 32 1))))

  ;; The least gas limit of a transaction whose code, if any, uses `run` gas.
  (define (least to data access-list #:run run #:floor? floor?)
    (max (+ run (intrinsic-gas data #:creation? (not to) #:access-list access-list))
         (if floor? (floor-gas data) 0)))

  ;; to, data, access list and the gas the code uses
  (define cases
    `((,nobody ,data () 0)
      (,nobody #"\1" () 0)
      (,nobody #"" ,access-list 0)
      (#f ,init () 6)))

  (define (send from to data access-list limit)
    (call-with-fields send-transaction/receipt
                      (append (list '#:data data '#:gas-limit limit)
                              (if (null? access-list) '() (list '#:access-list access-list)))
                      from to))

  (define (count)
    (eth-get-transaction-count anvil-alice))

  (define (check-never-mined from to data access-list limit)
    (define before (count))
    (define e
      (parameterize ([receipt-timeout 0.2])
        (raised (lambda () (send from to data access-list limit)))))
    (define label (format "~s" (list (signer? from) to data access-list limit)))
    (check-true (or (exn:fail:web3:sent? e) (exn:fail:web3:rpc? e)) label)
    (anvil-mine)
    (when (exn:fail:web3:sent? e)
      (check-false (eth-get-transaction-receipt (exn:fail:web3:sent-tx-hash e)) label))
    (check-equal? (count) before label))

  (define (check-fork #:floor? floor?)
    (for* ([from (in-list (list anvil-alice alice))]
           [row (in-list cases)])
      (match-define (list to data access-list run) row)
      (define limit (least to data access-list #:run run #:floor? floor?))
      (check-never-mined from to data access-list (- limit run 1))
      (define receipt (send from to data access-list limit))
      (check-true (receipt-succeeded? receipt))
      (check-equal? (transaction-info-nonce
                     (eth-get-transaction-by-hash (receipt-transaction-hash receipt)))
                    (sub1 (count)))))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping low gas anvil tests: anvil not found")]
    [else
     (with-anvil ()
       (test-case "L1: one gas below the least limit is never mined; the least limit is, at its nonce"
         (check-fork #:floor? #t))

       (test-case "L2: a limit below 21000 is refused at once: the node's own error, nothing sent"
         (for ([from (in-list (list anvil-alice alice))])
           (define before (count))
           (define e (raised-or-value (lambda () (send from nobody #"" '() 20999))))
           (check-pred exn:fail:web3:rpc? e)
           (check-regexp-match #rx"intrinsic gas too low" (exn-message e))
           (check-equal? (eth-get-transaction-count anvil-alice "pending") before))))

     (with-anvil (#:hardfork "cancun")
       (test-case "L3: on cancun, before EIP-7623's floor, the least limit is the intrinsic gas"
         (check-fork #:floor? #f)))]))
