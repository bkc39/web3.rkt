#lang racket/base

(require (only-in racket/list remove-duplicates)
         (only-in racket/match match)
         (only-in racket/string string-join))

(provide arity-message
         count-of
         or-list)

(define (count-of n what)
  (format "~a ~a~a" n what (if (= n 1) "" "s")))

(define (or-list vs)
  (match (map (lambda (v) (format "~a" v)) vs)
    [(list s) s]
    [(list ss ... s) (format "~a or ~a" (string-join ss ", ") s)]))

(define (arity-message what arities given #:deploy? [deploy? #f])
  (define sorted (sort (remove-duplicates arities) <))
  (define takes
    (if (null? (cdr sorted))
        (count-of (car sorted) "argument")
        (format "~a arguments" (or-list sorted))))
  (cond
    [deploy? (format "takes ~a; given ~a" takes given)]
    [given (format "~a takes ~a after the address; given ~a" what takes given)]
    [else (format "the address is missing; ~a takes it, then ~a" what takes)]))
