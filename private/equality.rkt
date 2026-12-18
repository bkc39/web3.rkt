#lang racket/base

(provide equal+hash-by)

;; For prop:equal+hash of an opaque struct: values are equal when their keys are.
(define (equal+hash-by key)
  (list (lambda (this other _) (equal? (key this) (key other)))
        (lambda (this _) (equal-hash-code (key this)))
        (lambda (this _) (equal-secondary-hash-code (key this)))))
