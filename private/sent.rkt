#lang racket/base

;; Once a transaction may have left, its outcome is unknown: failures are
;; raised as exn:fail:web3:sent with the failure as its cause.

(require racket/match
         "exn.rkt")

(provide call-after-sending
         call-sending
         sent-answer
         sent-from
         sent-transaction)

;; Whether `e`, raised by the request that hands a transaction to the
;; node, says the node refused it or never got it.  Anything else may
;; have sent it.
(define (certainly-unsent? e)
  (match e
    [(struct* exn:fail:web3:rpc:http ([status status])) (not (memv status '(502 503 504)))]
    [(? exn:fail:web3:rpc?) #t]
    [(struct* exn:fail:web3:http ([status status])) (<= 400 status 499)]
    [(struct* exn:fail:web3:transport ([stage stage])) (and (memq stage '(pool connect tls)) #t)]
    [_ #f]))

(define (call-sending ->sent provider method send)
  (unless provider
    (raise-no-provider method))
  (with-handlers ([(lambda (e) (and (exn:fail? e) (not (certainly-unsent? e))))
                   (lambda (e) (raise (->sent e)))])
    (send)))

(define (call-after-sending ->sent thunk)
  (with-handlers ([exn:fail? (lambda (e) (raise (->sent e)))])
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

(define (sent-answer who tx-hash stx answer)
  (exn:fail:web3:sent (format "~a: sent transaction ~a, but the node answered ~e"
                              who tx-hash answer)
                      (current-continuation-marks)
                      tx-hash
                      stx
                      #f))
