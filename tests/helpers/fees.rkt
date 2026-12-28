#lang racket/base

(require (only-in racket/list make-list)
         racket/match
         (only-in racket/port port->list)
         racket/runtime-path
         web3
         (only-in "mock.rkt" base-block filling mined token tx-hash))

(provide fee-fields
         fee-requests
         fee-vectors
         history-of
         without-method)

(define-runtime-path vectors-path "../vectors/fees.rktd")

(define vectors (call-with-input-file vectors-path (lambda (in) (port->list read in))))

;; The rows of a kind, history, fill or anvil, without the kind.
(define (fee-vectors kind)
  (for/list ([row (in-list vectors)]
             #:when (eq? (car row) kind))
    (cdr row)))

;; A fee history with one reward a block, as a node answers it.
(define (history-of rewards)
  (define blocks (length rewards))
  (hasheq 'oldestBlock "0x1"
          'baseFeePerGas (make-list (add1 blocks) "0x3b9aca00")
          'gasUsedRatio (make-list blocks 0.5)
          'reward (for/list ([reward (in-list rewards)]) (list (number->hex-string reward)))))

;; Answers to every send, from a node without eth_maxPriorityFeePerGas.
(define (without-method history #:block [block base-block])
  (hash-set* (hash-remove (filling #:block block #:receipt (hash-set mined 'contractAddress token))
                          "eth_maxPriorityFeePerGas")
             "eth_feeHistory" history
             "eth_sendTransaction" tx-hash))

(define (fee-requests calls)
  (filter (lambda (call)
            (member (car call) '("eth_maxPriorityFeePerGas" "eth_feeHistory" "eth_gasPrice")))
          calls))

(define (fee-fields tx)
  (match (transaction-type tx)
    [2 (list 2 (transaction-max-priority-fee-per-gas tx) (transaction-max-fee-per-gas tx))]
    [type (list type (transaction-gas-price tx))]))
