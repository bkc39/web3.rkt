#lang racket/base

;; Once a transaction may have left, its outcome is unknown: failures are
;; raised as exn:fail:web3:sent with the failure as its cause, and breaks
;; as exn:break:web3:sent.

(require racket/match
         "exn.rkt")

(provide call-after-sending
         call-explaining
         call-sending
         certainly-unsent?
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

;; The breaks that end a program stay as they are: Racket and programs
;; act on their types.
(define (interruption? e)
  (and (exn:break? e) (not (exn:break:hang-up? e)) (not (exn:break:terminate? e))))

(define (call-raising-sent ->sent sent? thunk)
  (with-handlers ([(lambda (e) (or (interruption? e) (sent? e)))
                   (lambda (e) (raise (->sent e)))])
    (begin0 (thunk)
            ;; Raises a break held back while `thunk` had breaks disabled.
            (break-enabled (break-enabled)))))

(define (call-sending ->sent provider method send)
  (unless provider
    (raise-no-provider method))
  (call-raising-sent ->sent
                     (lambda (e) (and (exn:fail? e) (not (certainly-unsent? e))))
                     send))

(define (call-after-sending ->sent thunk)
  (call-raising-sent ->sent exn:fail? thunk))

(define (call-explaining ->sent thunk)
  (call-raising-sent ->sent (lambda (_) #f) thunk))

;; A provider that sends again raises exn:fail:web3:sent itself, which has no transaction: it is
;; raised again with `stx`, not as a cause.
(define ((sent-transaction who tx-hash stx) e)
  (define cause
    (match e
      [(exn:fail:web3:sent _ _ (== tx-hash) #f (? exn:fail? cause)) cause]
      [_ e]))
  (sent who (format "transaction ~a" tx-hash) tx-hash stx cause))

(define ((sent-from who address) cause)
  (sent who (format "a transaction from ~a" address) #f #f cause))

(define (sent who what tx-hash stx cause)
  (match cause
    [(exn:break _ marks continuation)
     (exn:break:web3:sent (format "~a: interrupted, and ~a may have been sent" who what)
                          marks
                          continuation
                          tx-hash
                          stx)]
    [_
     (exn:fail:web3:sent (format "~a: sent ~a, outcome unknown: ~a" who what (exn-message cause))
                         (current-continuation-marks)
                         tx-hash
                         stx
                         cause)]))

(define (sent-answer who tx-hash stx answer)
  (exn:fail:web3:sent (format "~a: sent transaction ~a, but the node answered ~e"
                              who tx-hash answer)
                      (current-continuation-marks)
                      tx-hash
                      stx
                      #f))
