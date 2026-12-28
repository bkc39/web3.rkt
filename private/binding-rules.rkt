#lang racket/base

(require (only-in racket/list remove-duplicates)
         (only-in racket/match match)
         (only-in racket/string string-join))

(provide all-keywords
         arity-message
         calls?
         count-of
         keyword-message
         keywords-of
         or-list)

(define all-keywords '(#:from #:value #:block #:gas #:gas-margin #:errors #:provider))

(define (calls? kind mutability)
  (or (eq? kind 'call) (and (memq mutability '(view pure)) #t)))

(define (keywords-of kind mutability)
  (filter (lambda (kw)
            (case kw
              [(#:value) (eq? mutability 'payable)]
              [(#:block) (calls? kind mutability)]
              [(#:gas-margin) (not (calls? kind mutability))]
              [else #t]))
          all-keywords))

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

(define (keyword-message what how kw allowed)
  (cond
    [(eq? kw '#:gas-margin) (format "~a is called, not sent; ~a is not allowed" what kw)]
    [(memq kw all-keywords) (format "~a is ~a; ~a is not allowed" what how kw)]
    [else
     (format "unknown keyword ~a; allowed: ~a"
             kw
             (string-join (map (lambda (k) (format "~a" k)) allowed) " "))]))
