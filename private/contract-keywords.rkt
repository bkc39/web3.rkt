#lang racket/base

(require (for-syntax racket/base
                     (only-in racket/list append* remove-duplicates)
                     (only-in racket/syntax format-id)
                     syntax/parse
                     (only-in "keyword-rules.rkt" keywords-of))
         racket/contract/base
         syntax/parse/define
         (only-in "contracts.rkt" from/c)
         (only-in "eth-params.rkt" block-param/c)
         (only-in "field-contracts.rkt" uint64/c)
         (only-in "fill-keywords.rkt" fill-table-contracts)
         (only-in "opaque.rkt" opaque))

(provide bound-procedure/c
         contract-keyword/c
         contract-procedure/c
         define/options)

(define keyword-contracts
  (hash-set* fill-table-contracts
             '#:from from/c
             '#:block (opaque block-param/c)
             '#:gas-margin (opaque uint64/c)))

(define (contract-keyword/c kw)
  (hash-ref keyword-contracts kw))

(begin-for-syntax
  (define-syntax-class kind
    #:description "function, call, deploy or estimate"
    (pattern (~and name:id (~or* (~datum function) (~datum call) (~datum deploy) (~datum estimate)))
             #:attr keywords (keywords-of (syntax-e #'name) 'payable)))

  (define-syntax-class formal
    #:description "an argument, or [argument default]"
    (pattern _:id #:attr required? #t)
    (pattern [_:id _:expr] #:attr required? #f)))

(define-syntax-parse-rule (bound-procedure/c (k:kind ...) (positional ...))
  #:with (kw ...) (remove-duplicates (append* (attribute k.keywords)))
  (->* (positional ...)
       ((~@ kw (contract-keyword/c 'kw)) ...)
       #:rest list?
       any))

(define-syntax-parse-rule (contract-procedure/c k:kind (required ...) (optional ...) result)
  #:with (kw ...) (remq* (map syntax-e (attribute optional)) (attribute k.keywords))
  #:with (name ...) (for/list ([kw (in-list (attribute kw))])
                      (format-id #'k "~a" (keyword->string (syntax-e kw))))
  (->i (required ...)
       (optional ... (~@ kw [name (contract-keyword/c 'kw)]) ...)
       #:rest [args list?]
       result))

(define (options-procedure name least allowed run)
  (define (call kws vs . positional)
    (define options (for/hasheq ([kw (in-list kws)] [v (in-list vs)]) (values kw v)))
    (apply run options positional))
  (procedure-reduce-keyword-arity (make-keyword-procedure call) (arity-at-least least) '() allowed
                                  name))

(define-syntax-parse-rule (define/options (name:id who:id k:kind options:id f:formal ... . args:id)
                            body:expr ...+)
  #:with name/who (format-id #'name "~a/who" #'name #:source #'name)
  #:with least (length (filter values (attribute f.required?)))
  #:with allowed (sort (attribute k.keywords) keyword<?)
  (begin
    (define (run options who f ... . args) body ...)
    (define name/who (options-procedure 'name/who (add1 'least) 'allowed run))
    (define name
      (options-procedure 'name 'least 'allowed
                         (lambda (options . positional) (apply run options 'name positional))))))
