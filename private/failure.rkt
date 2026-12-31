#lang racket/base

;; Why a mined transaction failed: from its trace, or from its replay when the trace does not say.

(require racket/match
         (only-in "../abi.rkt" abi-revert->string rpc-exn->revert)
         (only-in "../eth.rkt" eth-call)
         (only-in "../eth/call-trace.rkt" call-trace-error call-trace-output)
         (only-in (submod "../eth/call-trace.rkt" internal) jsexpr->call-trace/who)
         (only-in "../halt.rkt" exn->halt message->halt)
         "exn.rkt"
         (only-in "hex.rkt" bytes->hex)
         (only-in "trace-endpoints.rkt" debug-trace-transaction))

(provide failure-reason)

;; The revert or #f, the halt or #f, and the words that end the message.
(define (failure-reason tx-hash tx block errors provider)
  (match (traced-failure tx-hash provider)
    [#f (replayed-reason tx block errors provider)]
    [e (node-reason e errors)]))

(define (node-reason e errors)
  (define revert (rpc-exn->revert e #:errors errors))
  (cond
    [revert (values revert #f (format "reverted with ~a" (abi-revert->string revert)))]
    [else (values #f (exn->halt e) (exn:fail:web3:rpc-rpc-message e))]))

;;;; the trace

(define top-call-options
  (hasheq 'tracer "callTracer" 'tracerConfig (hasheq 'onlyTopCall #t)))

(define (top-call-trace tx-hash provider)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (jsexpr->call-trace/who 'debug_traceTransaction
                            (debug-trace-transaction tx-hash top-call-options
                                                     #:provider provider))))

;; The exception an eth_call that ended as the transaction did would raise, or #f.
(define (traced-failure tx-hash provider)
  (define trace (top-call-trace tx-hash provider))
  (define (failure words data)
    (exn:fail:web3:rpc words (current-continuation-marks) "debug_traceTransaction" #f words data))
  (match (and trace (call-trace-error trace))
    [(and (? string? words) (regexp #rx"^execution reverted"))
     (failure words (bytes->hex (call-trace-output trace)))]
    [(and (? string? words) (app message->halt (? symbol?))) (failure words #f)]
    [_ #f]))

;;;; the replay

(define (replayed-reason tx block errors provider)
  (with-handlers ([exn:fail:web3:rpc? (lambda (e) (node-reason e errors))]
                  [exn:fail?
                   (lambda (e) (values #f #f (format "replaying it raised: ~a" (exn-message e))))])
    (eth-call tx block #:provider provider)
    (values #f #f "replaying it did not fail")))
