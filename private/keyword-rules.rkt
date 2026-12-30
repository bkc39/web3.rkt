#lang racket/base

(require (only-in racket/string string-join)
         (submod "fill-keywords.rkt" names))

(provide all-keywords
         calls?
         keyword-message
         keywords-of)

(define all-keywords
  `(#:from ,@contract-fields #:block #:gas-margin ,@wait-options ,@contract-options))

(define (calls? kind mutability)
  (or (eq? kind 'call) (and (eq? kind 'function) (memq mutability '(view pure)) #t)))

(define (sends? kind mutability)
  (not (or (eq? kind 'estimate) (calls? kind mutability))))

(define (waits? kind mutability)
  (and (sends? kind mutability) (not (eq? kind 'fill))))

(define (keywords-of kind mutability)
  (filter (lambda (kw)
            (cond
              [(eq? kw '#:value) (eq? mutability 'payable)]
              [(eq? kw '#:block) (not (sends? kind mutability))]
              [(eq? kw '#:gas-margin) (sends? kind mutability)]
              [(memq kw wait-options) (waits? kind mutability)]
              [else #t]))
          all-keywords))

(define (keyword-message kind function mutability kw)
  (define (refused how)
    (format "~a is ~a; ~a is not allowed" (or function "the constructor") how kw))
  (cond
    [(or (eq? kw '#:gas-margin) (memq kw wait-options))
     (refused (case kind
                [(estimate) "estimated, not sent"]
                [(fill) "filled, not sent"]
                [else "called, not sent"]))]
    [(eq? kw '#:block) (refused (if (eq? kind 'fill) "filled, not called" "sent, not called"))]
    [(memq kw all-keywords) (refused (if function mutability "not payable"))]
    [else
     (format "unknown keyword ~a; allowed: ~a"
             kw
             (string-join (map (lambda (k) (format "~a" k)) (keywords-of kind mutability)) " "))]))
