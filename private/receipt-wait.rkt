#lang racket/base

(require (for-syntax racket/base
                     syntax/parse)
         racket/contract/base
         (only-in racket/math nan?)
         syntax/parse/define
         (only-in "../eth/receipt.rkt" receipt?)
         (only-in (submod "../eth/receipt.rkt" internal) jsexpr->receipt-of)
         (only-in "../rpc.rkt" current-provider provider?)
         (only-in "argument.rkt" hash-argument/c))

(provide await-receipt
         current-receipt-clock
         current-receipt-sleep
         wait-for-receipt
         wait-for-receipt/c
         with-wait-keywords)

(define default-wait-timeout 120)

(define confirmations/c
  (flat-named-contract 'confirmations/c (or/c exact-positive-integer? "safe" "finalized")))
(define wait-timeout/c
  (flat-named-contract 'wait-timeout/c (or/c #f (and/c real? (not/c nan?)))))
(define wait-interval/c (or/c #f (>=/c 0)))

;; (with-wait-keywords (form ...)) is (form ... (row ...)), a row for each keyword of a wait.
(define-syntax-parse-rule (with-wait-keywords (form ...))
  (form ... ([#:confirmations confirmations confirmations/c 1]
             [#:timeout timeout wait-timeout/c default-wait-timeout]
             [#:interval interval wait-interval/c #f])))

(define current-receipt-sleep (make-parameter sleep))
(define current-receipt-clock (make-parameter current-inexact-milliseconds))

(define (await-receipt _who _tx-hash _read _confirmations _timeout _interval _provider)
  (error 'unimplemented))

(define-syntax-parse-rule (define-receipt-wait name:id name/c:id
                            ([kw:keyword option:id option/c:expr default:expr] ...))
  (begin
    (define (name tx-hash (~@ kw [option default]) ... #:provider [provider (current-provider)])
      (await-receipt 'name tx-hash jsexpr->receipt-of option ... provider))
    (define name/c
      (->* (hash-argument/c) ((~@ kw option/c) ... #:provider (or/c #f provider?)) receipt?))))

(with-wait-keywords (define-receipt-wait wait-for-receipt wait-for-receipt/c))
