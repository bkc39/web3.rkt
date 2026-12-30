#lang racket/base

(require (for-syntax racket/base
                     (only-in racket/syntax format-id)
                     syntax/parse)
         racket/contract/base
         (only-in "../rpc.rkt" current-provider)
         (only-in "../transaction.rkt" access-list/c uint256/c uint64/c)
         (only-in "contracts.rkt" errors/c provider/c to/c)
         (only-in "opaque.rkt" opaque opaque->)
         (only-in "receipt-wait.rkt" with-wait-keywords)
         syntax/parse/define
         (only-in "who.rkt" define/who))

(provide contract-options->order
         contract-options->wait
         default-gas-margin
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
         fill-table-contracts
         filling->
         gas-margin/c
         sending->
         sending/receipt->
         wait-order-confirmations
         wait-order-interval
         wait-order-timeout)

(define default-gas-margin 100000)
(define gas-margin/c uint64/c)

(begin-for-syntax
  (define-syntax-class fill-keyword
    #:description (string-append "[#:keyword field contract unset], optionally with "
                                 "#:contract-keyword and a keyword or #f")
    (pattern [kw:keyword field:id contract:expr unset:expr
              (~optional (~seq #:contract-keyword (~and other (~or* _:keyword #f))))]
             #:with contract-keyword #'(~? other kw))))

(define-syntax-parse-rule (define-fill-keywords order:id define/filling:id filling->:id
                            options->order:id table-contracts:id
                            #:fields (sent:fill-keyword ...)
                            #:options (option:fill-keyword ...)
                            #:waiting wait-order:id define/waiting:id waiting->:id options->wait:id
                            (wait:fill-keyword ...))
  #:with (key:fill-keyword ...) #'(sent ... option ...)
  #:with new-order (format-id #'order "new-~a" #'order)
  #:with order-ref (format-id #'order "~a-ref" #'order)
  #:with order-set (format-id #'order "~a-set" #'order)
  #:with order->hash (format-id #'order "~a->hash" #'order)
  #:with (accessor ...) (for/list ([field (in-list (attribute key.field))])
                          (format-id #'order "~a-~a" #'order field))
  #:with (sent-accessor ...) (for/list ([field (in-list (attribute sent.field))])
                               (format-id #'order "~a-~a" #'order field))
  (begin
    (struct order (key.field ...) #:constructor-name new-order #:omit-define-syntaxes)
    (define (order (~@ key.kw [key.field key.unset]) ...)
      (new-order key.field ...))
    (define (order-ref fields kw)
      (case kw
        [(key.kw) (accessor fields)] ...))
    (define (order-set fields kw value)
      (new-order (if (eq? kw 'key.kw) value (accessor fields)) ...))
    (define (order->hash fields)
      (for/hasheq ([name (in-list '(sent.field ...))]
                   [value (in-list (list (sent-accessor fields) ...))]
                   [unset (in-list (list sent.unset ...))]
                   #:unless (equal? value unset))
        (values name value)))
    (module names racket/base
      (provide contract-fields contract-options wait-options)
      (define contract-fields (filter values '(sent.contract-keyword ...)))
      (define contract-options '(option.contract-keyword ...))
      (define wait-options '(wait.contract-keyword ...)))
    (define (options->order options)
      (new-order (hash-ref options 'key.contract-keyword (lambda () key.unset)) ...))
    (define table-contracts
      (for/hasheq ([kw (in-list '(key.contract-keyword ... wait.contract-keyword ...))]
                   [contract (in-list (list key.contract ... wait.contract ...))]
                   #:when kw)
        (values kw (opaque contract))))
    (define-syntax-parse-rule (define/filling (name:id who:id from:id to:id fields:id
                                               (~seq extra-kw:keyword [extra:id default:expr])
                                               (... ...))
                                body:expr (... ...+))
      (define/who (name who from to (~@ key.kw [key.field key.unset]) ...
                        (... (~@ extra-kw [extra default])) (... ...))
        (define fields (new-order key.field ...))
        body (... ...)))
    (define-syntax-parse-rule (filling-> first/c:expr [extra-kw:keyword extra/c:expr] (... ...)
                                         result/c:expr)
      (opaque-> first/c to/c [key.kw key.contract] ... [extra-kw extra/c] (... ...) result/c))
    (struct wait-order (wait.field ...))
    (define (options->wait options)
      (wait-order (hash-ref options 'wait.contract-keyword (lambda () wait.unset)) ...))
    (define-syntax-parse-rule (define/waiting (name:id who:id from:id to:id fields:id waited:id
                                               extra (... ...))
                                body:expr (... ...+))
      (define/filling (name who from to fields extra (... ...)
                            (~@ wait.kw [wait.field wait.unset]) ...)
        (define waited (wait-order wait.field ...))
        body (... ...)))
    (define-syntax-parse-rule (waiting-> first/c:expr extra (... ...) result/c:expr)
      (filling-> first/c extra (... ...) [wait.kw wait.contract] ... result/c))))

(with-wait-keywords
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
   #:waiting wait-order define/waiting waiting-> contract-options->wait))

(define-syntax-parse-rule (define/sending (name:id who:id from:id to:id order:id margin:id)
                            body:expr ...+)
  (define/filling (name who from to order #:gas-margin [margin default-gas-margin])
    body ...))

(define-syntax-parse-rule (sending-> first/c:expr result/c:expr)
  (filling-> first/c [#:gas-margin gas-margin/c] result/c))

(define-syntax-parse-rule (define/sending/receipt (name:id who:id from:id to:id order:id margin:id
                                                           wait:id)
                            body:expr ...+)
  (define/waiting (name who from to order wait #:gas-margin [margin default-gas-margin])
    body ...))

(define-syntax-parse-rule (sending/receipt-> first/c:expr result/c:expr)
  (waiting-> first/c [#:gas-margin gas-margin/c] result/c))
