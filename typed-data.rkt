#lang racket/base

;; EIP-712 typed data: struct types, checked values, the hashes, and the JSON wallets exchange.

(require racket/contract/base
         (only-in "private/argument.rkt" argument/c closed-call/c)
         "private/exn.rkt"
         (only-in "private/field-contracts.rkt" bytes32/c)
         "private/who.rkt")

(define typed-data/c
  (argument/c 'typed-data?
              "typed data"
              (lambda (v) (typed-data-value? v))
              (lambda (v)
                (if (hash? v) "a hash, which jsexpr->typed-data reads" "not a typed-data value"))))

(define struct-types/c
  (argument/c 'list? "a list of struct types" list? (lambda (_) "not a list")))

(define type-name/c
  (argument/c 'symbol? "a struct type's name" symbol? (lambda (_) "not a symbol")))

(define struct-value/c
  (argument/c '(or/c hash? list?)
              "a struct's value"
              (lambda (v) (or (hash? v) (list? v)))
              (lambda (_) "neither a hash nor a list")))

(provide (struct-out exn:fail:web3:typed-data)
         (contract-out
          [typed-data
           (closed-call/c
            (-> struct-types/c type-name/c struct-value/c struct-value/c typed-data?))]
          [rename typed-data-value? typed-data? (closed-call/c (-> any/c boolean?))]
          [typed-data-types (closed-call/c (-> typed-data/c list?))]
          [typed-data-primary-type (closed-call/c (-> typed-data/c symbol?))]
          [typed-data-domain (closed-call/c (-> typed-data/c hash?))]
          [typed-data-message (closed-call/c (-> typed-data/c hash?))]
          [typed-data-domain-separator (closed-call/c (-> typed-data/c bytes32/c))]
          [hash-typed-data (closed-call/c (-> typed-data/c bytes32/c))]
          [encode-type (closed-call/c (-> struct-types/c type-name/c string?))]
          [hash-struct (closed-call/c (-> struct-types/c type-name/c struct-value/c bytes32/c))]
          [jsexpr->typed-data (closed-call/c (-> any/c typed-data?))]
          [typed-data->jsexpr (closed-call/c (-> typed-data/c hash?))]))

;; For signing: the contract of typed data, and the reader under its caller's who.
(module* internal #f
  (provide jsexpr->typed-data/who
           typed-data/c))

(define (not-implemented who)
  (error who "not implemented"))

;; The implementer chooses the fields; typed-data is a procedure, so the struct has another name.
(struct typed-data-value ())
(define typed-data? typed-data-value?)

(define (typed-data types primary-type domain message)
  (not-implemented 'typed-data))

(define (typed-data-types data)
  (not-implemented 'typed-data-types))

(define (typed-data-primary-type data)
  (not-implemented 'typed-data-primary-type))

(define (typed-data-domain data)
  (not-implemented 'typed-data-domain))

(define (typed-data-message data)
  (not-implemented 'typed-data-message))

(define (typed-data-domain-separator data)
  (not-implemented 'typed-data-domain-separator))

(define (hash-typed-data data)
  (not-implemented 'hash-typed-data))

(define (encode-type types name)
  (not-implemented 'encode-type))

(define (hash-struct types name value)
  (not-implemented 'hash-struct))

(define/who (jsexpr->typed-data who j)
  (not-implemented who))

(define (typed-data->jsexpr data)
  (not-implemented 'typed-data->jsexpr))
