#lang racket/base

(require racket/generic)

(provide gen:provider
         provider-close
         provider-request
         provider?)

(define-generics provider
  (provider-request provider method params)
  (provider-close provider)
  #:requires [provider-request]
  #:fallbacks [(define (provider-close _provider) (void))])
