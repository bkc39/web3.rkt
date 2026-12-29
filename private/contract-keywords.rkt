#lang racket/base

(require (for-syntax racket/base
                     (only-in racket/syntax format-id)
                     syntax/parse
                     (only-in "keyword-rules.rkt" all-keywords keywords-of))
         racket/contract/base
         syntax/parse/define
         (only-in "contracts.rkt" from/c)
         (only-in "eth-params.rkt" block-param/c)
         (only-in "fill-keywords.rkt" fill-table-contracts gas-margin/c)
         (only-in "opaque.rkt" opaque))

(provide bound-procedure/c
         contract-keyword/c
         contract-procedure/c
         define/options)

(define keyword-contracts
  (hash-set* fill-table-contracts
             '#:from from/c
             '#:block (opaque block-param/c)
             '#:gas-margin (opaque gas-margin/c)))

(define estimate-contracts
  (hash-set keyword-contracts '#:block (opaque (or/c #f block-param/c))))

(define (contract-keyword/c kw [kind #f])
  (hash-ref (if (eq? kind 'estimate) estimate-contracts keyword-contracts) kw))

(begin-for-syntax
  (define-syntax-class kind
    #:description "send, call, deploy, estimate or fill"
    (pattern (~datum send)
             #:attr keywords (keywords-of 'function 'payable))
    (pattern (~and name:id (~or* (~datum call) (~datum deploy) (~datum estimate) (~datum fill)))
             #:attr keywords (keywords-of (syntax-e #'name) 'payable)))

  (define-syntax-class formal
    #:description "an argument, or [argument default]"
    (pattern _:id #:attr required? #t)
    (pattern [_:id _:expr] #:attr required? #f)))

(define-syntax-parse-rule (bound-procedure/c kind:id positional:expr ...)
  #:with (kw ...) all-keywords
  (->* (positional ...)
       ((~@ kw (contract-keyword/c 'kw 'kind)) ...)
       #:rest list?
       any))

(define-syntax-parse-rule (contract-procedure/c k:kind (required ...) (optional ...) result)
  #:with (kw ...) (remq* (map syntax-e (attribute optional)) (attribute k.keywords))
  #:with (name ...) (for/list ([kw (in-list (attribute kw))])
                      (format-id #'k "~a" (keyword->string (syntax-e kw))))
  (->i (required ...)
       (optional ... (~@ kw [name (contract-keyword/c 'kw 'k)]) ...)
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
