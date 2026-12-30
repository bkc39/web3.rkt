#lang racket/base

(require (for-syntax racket/base
                     (only-in racket/syntax format-id)
                     syntax/parse)
         racket/contract/base
         (only-in "../rpc.rkt" current-provider)
         (only-in "../transaction.rkt" access-list/c uint256/c uint64/c)
         (only-in "contracts.rkt" errors/c provider/c to/c)
         (only-in "opaque.rkt" opaque opaque->)
         (only-in "receipt-wait.rkt" wait-keywords wait-order wait-table)
         syntax/parse/define
         (only-in "who.rkt" define/who))

(provide changing->
         changing/receipt->
         contract-options->order
         default-gas-margin
         define/changing
         define/changing/receipt
         define/filling
         define/sending
         define/sending/receipt
         fill-order
         fill-order->hash
         fill-order-access-list
         fill-order-chain-id
         fill-order-data
         fill-order-errors
         fill-order-gas-limit
         fill-order-gas-price
         fill-order-max-fee-per-gas
         fill-order-max-priority-fee-per-gas
         fill-order-nonce
         fill-order-provider
         fill-order-ref
         fill-order-set
         fill-order-type
         fill-order-value
         fields->fill-order
         fill-table-contracts
         filling->
         gas-margin/c
         sending->
         sending/receipt->)

(define default-gas-margin 100000)
(define gas-margin/c uint64/c)

(begin-for-syntax
  (define-syntax-class fill-keyword
    #:description (string-append "[#:keyword field contract unset], optionally with "
                                 "#:contract-keyword and a keyword or #f")
    (pattern [kw:keyword field:id contract:expr unset:expr
              (~optional (~seq #:contract-keyword (~and other (~or* _:keyword #f))))]
             #:with contract-keyword #'(~? other kw))))

(define (or-false/c contract)
  (if ((flat-contract-predicate contract) #f) contract (or/c #f contract)))

(define-syntax-parse-rule (define-fill-keywords order:id define/filling:id filling->:id
                            options->order:id table-contracts:id
                            #:fields (sent:fill-keyword ...)
                            #:options (option:fill-keyword ...)
                            #:waiting wait:wait-table
                            #:changing define/changing:id changing->:id)
  #:with (key:fill-keyword ...) #'(sent ... option ...)
  #:with new-order (format-id #'order "new-~a" #'order)
  #:with order-ref (format-id #'order "~a-ref" #'order)
  #:with order-set (format-id #'order "~a-set" #'order)
  #:with order->hash (format-id #'order "~a->hash" #'order)
  #:with fields->order (format-id #'order "fields->~a" #'order)
  #:with (accessor ...) (for/list ([field (in-list (attribute key.field))])
                          (format-id #'order "~a-~a" #'order field))
  #:with (sent-accessor ...) (for/list ([field (in-list (attribute sent.field))])
                               (format-id #'order "~a-~a" #'order field))
  #:with (option-accessor ...) (for/list ([field (in-list (attribute option.field))])
                                 (format-id #'order "~a-~a" #'order field))
  (begin
    (struct order (key.field ...) #:constructor-name new-order #:omit-define-syntaxes)
    (define (order (~@ key.kw [key.field key.unset]) ...)
      (new-order key.field ...))
    (define (order-ref fields kw)
      (case kw
        [(key.kw) (accessor fields)] ...))
    (define (order-set fields (~@ key.kw [key.field (accessor fields)]) ...)
      (new-order key.field ...))
    (define (order->hash fields)
      (for/hasheq ([name (in-list '(sent.field ...))]
                   [value (in-list (list (sent-accessor fields) ...))]
                   [unset (in-list (list sent.unset ...))]
                   #:unless (equal? value unset))
        (values name value)))
    (define (fields->order fields options)
      (new-order (hash-ref fields 'sent.field sent.unset) ... (option-accessor options) ...))
    (module names racket/base
      (provide contract-fields contract-options wait-options)
      (define contract-fields (filter values '(sent.contract-keyword ...)))
      (define contract-options '(option.contract-keyword ...))
      (define wait-options '(wait.kw ...)))
    (define (options->order options)
      (new-order (hash-ref options 'key.contract-keyword (lambda () key.unset)) ...))
    (define table-contracts
      (for/hasheq ([kw (in-list '(key.contract-keyword ... wait.kw ...))]
                   [contract (in-list (list key.contract ... wait.contract ...))]
                   #:when kw)
        (values kw (opaque contract))))
    (define-syntax-parse-rule (define/filling (name:id who:id (positional:id (... ...)) fields:id
                                               (~seq extra-kw:keyword [extra:id default:expr])
                                               (... ...))
                                body:expr (... ...+))
      (define/who (name who positional (... ...) (~@ key.kw [key.field key.unset]) ...
                        (... (~@ extra-kw [extra default])) (... ...))
        (define fields (new-order key.field ...))
        body (... ...)))
    (define-syntax-parse-rule (filling-> (positional/c:expr (... ...))
                                         [extra-kw:keyword extra/c:expr] (... ...)
                                         result/c:expr)
      (opaque-> positional/c (... ...) [key.kw key.contract] ...
                [extra-kw extra/c] (... ...) result/c))
    ;; `given` is a hash of the fields given, 'to among them, and `options` an order without fields.
    (define-syntax-parse-rule (define/changing (name:id who:id (positional:id (... ...)) given:id
                                                 options:id
                                                 (~seq extra-kw:keyword [extra:id default:expr])
                                                 (... ...))
                                body:expr (... ...+))
      (define/who (name who positional (... ...) #:to [to #f] (~@ sent.kw [sent.field #f]) ...
                        (~@ option.kw [option.field option.unset]) ...
                        (... (~@ extra-kw [extra default])) (... ...))
        (define given
          (for/hasheq ([field (in-list '(to sent.field ...))]
                       [value (in-list (list to sent.field ...))]
                       #:when value)
            (values field value)))
        (define options (order (~@ option.kw option.field) ...))
        body (... ...)))
    (define-syntax-parse-rule (changing-> (positional/c:expr (... ...))
                                          [extra-kw:keyword extra/c:expr] (... ...)
                                          result/c:expr)
      (opaque-> positional/c (... ...) [#:to to/c] [sent.kw (or-false/c sent.contract)] ...
                [option.kw option.contract] ... [extra-kw extra/c] (... ...) result/c))))

(define-fill-keywords fill-order define/filling filling->
  contract-options->order fill-table-contracts
  #:fields
  ([#:value value uint256/c 0]
   [#:data data bytes? #"" #:contract-keyword #f]
   [#:nonce nonce (or/c #f uint64/c) #f]
   [#:gas-limit gas-limit (or/c #f uint64/c) #f #:contract-keyword #:gas]
   [#:chain-id chain-id (or/c #f uint64/c) #f]
   [#:type type (or/c #f 0 1 2) #f]
   [#:gas-price gas-price (or/c #f uint256/c) #f]
   [#:max-priority-fee-per-gas max-priority-fee-per-gas (or/c #f uint256/c) #f]
   [#:max-fee-per-gas max-fee-per-gas (or/c #f uint256/c) #f]
   [#:access-list access-list (or/c #f access-list/c) #f])
  #:options
  ([#:errors errors errors/c '()]
   [#:provider provider provider/c (current-provider)])
  #:waiting wait-keywords
  #:changing define/changing changing->)

(define-syntax-parse-rule (define-with-wait define/waiting:id waiting->:id
                            define/base:id base->:id wait:wait-table)
  (begin
    (define-syntax-parse-rule (define/waiting (name:id who:id positional given:id (... ...) waited:id
                                               (~seq extra-kw:keyword extra) (... ...))
                                body:expr (... ...+))
      (define/base (name who positional given (... ...) (... (~@ extra-kw extra)) (... ...)
                         (~@ wait.kw [wait.field wait.default]) ...)
        (define waited (wait-order wait.field ...))
        body (... ...)))
    (define-syntax-parse-rule (waiting-> positional/c extra (... ...) result/c:expr)
      (base-> positional/c extra (... ...) [wait.kw wait.contract] ... result/c))))

(define-with-wait define/waiting waiting-> define/filling filling-> wait-keywords)
(define-with-wait define/changing/receipt changing/receipt-> define/changing changing-> wait-keywords)

(define-syntax-parse-rule (define-with-gas-margin define/sending:id sending->:id
                            define/base:id base->:id)
  (begin
    (define-syntax-parse-rule (define/sending (name:id who:id positional order:id margin:id
                                               waited:id (... ...))
                                body:expr (... ...+))
      (define/base (name who positional order waited (... ...)
                         #:gas-margin [margin default-gas-margin])
        body (... ...)))
    (define-syntax-parse-rule (sending-> positional/c result/c:expr)
      (base-> positional/c [#:gas-margin gas-margin/c] result/c))))

(define-with-gas-margin define/sending sending-> define/filling filling->)
(define-with-gas-margin define/sending/receipt sending/receipt-> define/waiting waiting->)
