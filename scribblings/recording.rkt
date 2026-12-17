#lang racket/base

(require (only-in racket/match match-define))

(provide mainnet-recording
         recorded-answers)

(define (mainnet-recording)
  (collection-file-path "17-mainnet.rktd" "web3" "tests" "examples"))

(define (recorded-answers path)
  (for/hash ([entry (in-list (call-with-input-file path read))])
    (match-define (list method params result) entry)
    (values (list method params) result)))
