#lang racket/base

(require (only-in racket/string string-join)
         (submod "fill-keywords.rkt" names))

(provide all-keywords
         calls?
         keyword-message
         keywords-of)

(define all-keywords `(#:from ,@contract-fields #:block #:gas-margin ,@contract-options))

(define (calls? kind mutability)
  (or (eq? kind 'call) (and (eq? kind 'function) (memq mutability '(view pure)) #t)))

(define (sends? kind mutability)
  (not (or (eq? kind 'estimate) (calls? kind mutability))))

(define (keywords-of kind mutability)
  (filter (lambda (kw)
            (case kw
              [(#:value) (eq? mutability 'payable)]
              [(#:block) (not (sends? kind mutability))]
              [(#:gas-margin) (sends? kind mutability)]
              [else #t]))
          all-keywords))

(define (keyword-message kind what how kw allowed)
  (cond
    [(eq? kw '#:gas-margin)
     (format "~a is ~a, not sent; ~a is not allowed"
             what (if (eq? kind 'estimate) "estimated" "called") kw)]
    [(memq kw all-keywords) (format "~a is ~a; ~a is not allowed" what how kw)]
    [else
     (format "unknown keyword ~a; allowed: ~a"
             kw
             (string-join (map (lambda (k) (format "~a" k)) allowed) " "))]))
