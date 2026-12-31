#lang racket/base

(provide failure-reason)

(define (failure-reason tx-hash tx block errors provider)
  (error 'unimplemented))
