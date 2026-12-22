#lang racket/base

(require (only-in racket/list make-list)
         racket/match
         (only-in web3 http-provider-url)
         (only-in "../../scribblings/recording.rkt" mainnet-recording recorded-answers)
         (only-in "../canned-node.rkt" call-with-canned-node error-body result-body))

(provide call-with-recorded-node)

;; A local node that answers from the mainnet recording, once for each answer it holds; a request
;; it does not hold is refused.  proc receives the node's URL.
(define (call-with-recorded-node proc)
  (define answers (recorded-answers (mainnet-recording)))
  (define (recorded-answer request)
    (match-define (hash-table ('id id) ('method method) ('params params)) request)
    (match (hash-ref answers (list method params) #f)
      [#f (error-body id -32601 (format "not recorded: ~a ~s" method params))]
      [result (result-body id result)]))
  (call-with-canned-node (make-list (hash-count answers) recorded-answer)
                         (lambda (node _seen) (proc (http-provider-url node)))))
