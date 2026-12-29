#lang racket/base

(require (for-template (only-in racket/base set!))
         (only-in racket/match match-define struct*)
         syntax/parse
         (only-in "binding-rules.rkt" arity-message)
         (only-in "keyword-rules.rkt" keyword-message keywords-of))

(provide (struct-out bound-procedure-info)
         (struct-out overload))

(struct overload (arity mutability) #:prefab)

(define-splicing-syntax-class argument
  #:description "an argument"
  #:attributes (keyword)
  (pattern (~seq kw:keyword (~describe "a value after the keyword" _:expr))
           #:attr keyword #'kw)
  (pattern _:expr #:attr keyword #f))

(define (check-application self stx)
  (match-define (struct* bound-procedure-info ([name name] [function function]
                                               [overloads overloads] [kind kind]))
    self)
  (define deploy? (not function))
  (define what (or function "the constructor"))
  (define (refuse at message)
    (raise-syntax-error name message stx at))
  (syntax-parse stx
    [(_ . (~not (_ ...))) (refuse #f "bad syntax")]
    [(_ arg:argument ...)
     #:do [(define keywords (filter values (attribute arg.keyword)))
           (define positional (- (length (attribute arg.keyword)) (length keywords)))
           (define given (cond
                           [deploy? positional]
                           [(zero? positional) #f]
                           [else (sub1 positional)]))
           (define chosen (and given (findf (lambda (o) (= (overload-arity o) given)) overloads)))]
     #:fail-unless chosen
     (arity-message what (map overload-arity overloads) given #:deploy? deploy?)
     #:do [(define mutability (overload-mutability chosen))
           (define allowed (keywords-of kind mutability))]
     (for ([kw (in-list keywords)]
           #:unless (memq (syntax-e kw) allowed))
       (refuse kw (keyword-message kind
                                   what
                                   (if deploy? "not payable" mutability)
                                   (syntax-e kw)
                                   allowed)))]))

(struct bound-procedure-info (reference name function overloads kind)
  #:property prop:set!-transformer
  (lambda (self stx)
    (define reference (bound-procedure-info-reference self))
    (syntax-parse stx
      #:literals (set!)
      [(set! _ _)
       (raise-syntax-error (bound-procedure-info-name self) "cannot mutate a bound procedure" stx)]
      [_:id reference]
      [(_ . args)
       (check-application self stx)
       (datum->syntax stx (cons reference #'args) stx stx)])))
