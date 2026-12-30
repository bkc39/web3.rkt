#lang racket/base

(require racket/generic)

(provide gen:signer
         signer?
         signer-implements?
         write-signer
         (prefix-out generic-
                     (combine-out signer-address
                                  signer-sign-digest
                                  signer-sign-message
                                  signer-sign-transaction
                                  signer-sign-typed-data)))

(define-generics signer
  (signer-address signer)
  (signer-sign-digest signer digest)
  (signer-sign-message signer message)
  (signer-sign-transaction signer tx)
  (signer-sign-typed-data signer data)
  #:requires [signer-address]
  #:defined-predicate signer-implements?)

(define (write-signer kind address port)
  (write-string (format "#<~a ~a>" kind address) port))
