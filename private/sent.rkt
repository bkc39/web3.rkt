#lang racket/base

;; Once a transaction may have left, its outcome is unknown: failures are
;; raised as exn:fail:web3:sent with the failure as its cause.

(require racket/match
         "exn.rkt")

(provide call-after-sending
         call-sending
         sent-from
         sent-transaction)

;; Whether `e`, raised by the request that hands a transaction to the
;; node, says the node refused it or never got it.  Anything else may
;; have sent it.
(define (certainly-unsent? e)
  (match e
    [(exn:fail:web3:rpc:http _ _ _ _ _ _ status _) (not (memv status '(502 503 504)))]
    [(? exn:fail:web3:rpc?) #t]
    [(exn:fail:web3:http _ _ _ _ _ status _ _) (<= 400 status 499)]
    [(exn:fail:web3:transport _ _ _ _ _ stage _) (and (memq stage '(pool connect tls)) #t)]
    [(? exn:fail:contract?) #t]
    [_ #f]))

(define (call-sending sent send)
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (certainly-unsent? e))))
                   (lambda (e) (raise (sent e)))])
    (send)))

(define (call-after-sending sent thunk)
  (with-handlers ([exn:fail? (lambda (e) (raise (sent e)))])
    (thunk)))

(define ((sent-transaction who tx-hash stx) cause)
  (exn:fail:web3:sent (format "~a: sent transaction ~a, outcome unknown: ~a"
                              who tx-hash (exn-message cause))
                      (current-continuation-marks)
                      tx-hash
                      stx
                      cause))

(define ((sent-from who address) cause)
  (exn:fail:web3:sent (format "~a: sent a transaction from ~a, outcome unknown: ~a"
                              who address (exn-message cause))
                      (current-continuation-marks)
                      #f
                      #f
                      cause))
