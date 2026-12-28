#lang racket/base

(require (only-in racket/match match struct*)
         "../abi.rkt"
         (submod "../abi.rkt" internal)
         (only-in (submod "../abi/type.rkt" private) raise-abi-type-error)
         (only-in "../eth.rkt" eth-call)
         (only-in "../eth/receipt.rkt" receipt-contract-address)
         "../rpc.rkt"
         "exn.rkt"
         (only-in "fill-keywords.rkt" default-gas-margin)
         (only-in "fill.rkt" call-object call-raising-reverts estimate-gas sender-address)
         (only-in "send.rkt" receipt-timeout submit)
         (only-in "signer.rkt" signer?))

(provide call-function
         current-account
         default-gas-margin
         deploy-code
         estimate-function
         init-code->bytes
         receipt-timeout
         send-function)

(define current-account (make-parameter #f))

(define (required-sender who from)
  (or from
      (raise (exn:fail:web3 (format "~a: no sender; pass #:from or set current-account" who)
                            (current-continuation-marks)))))

(define (from-address who from)
  (if (signer? from) (sender-address who from) from))

(define (call-function who address signature args
                       #:from from
                       #:value value
                       #:gas gas
                       #:block block
                       #:errors errors
                       #:provider provider)
  (define sig (result-signature/who who signature))
  (check-error-signatures/who who errors)
  (define tx (call-object #:to address
                           #:from (from-address who from)
                           #:data (apply encode-call/who who sig args)
                           #:value value
                           #:gas gas))
  (define result (call-raising-reverts errors (lambda () (eth-call tx block #:provider provider))))
  (apply values
         (cond
           [(null? (abi-signature-outputs sig)) '()]
           [else (decode-result/who who sig result)])))

(define (send-function who address signature args
                       #:from from #:value value #:gas gas #:gas-margin margin
                       #:errors errors #:provider provider)
  (define sig (string->abi-signature/who who signature))
  (check-error-signatures/who who errors)
  (define data (apply encode-call/who who sig args))
  (define-values (_tx-hash receipt)
    (submit who (required-sender who from)
            #:to address #:data data #:value value #:gas gas #:gas-margin margin
            #:errors errors #:provider provider))
  receipt)

(define (estimate-function who address signature args
                           #:from from #:value value #:errors errors #:provider provider)
  (define sig (string->abi-signature/who who signature))
  (check-error-signatures/who who errors)
  (define data (apply encode-call/who who sig args))
  (estimate-gas who
                (call-object #:to address #:from (from-address who from) #:data data #:value value
                             #:gas #f)
                errors
                provider))

(define (constructor-signature who constructor)
  (match (string->abi-signature/who who constructor)
    [(and sig (struct* abi-signature ([name "constructor"] [outputs #f]))) sig]
    [sig (raise-abi-type-error who "a constructor signature is constructor(T,...)"
                               (abi-signature->string sig #:outputs? #t) #f)]))

(define (init-code->bytes code)
  (if (bytes? code) code (hex-string->bytes code)))

(define (deploy-code who init-code constructor args
                     #:from from #:value value #:gas gas #:gas-margin margin
                     #:errors errors #:provider provider)
  (define sig (constructor-signature who constructor))
  (check-error-signatures/who who errors)
  (define data
    (bytes-append (init-code->bytes init-code)
                  (encode-inputs who sig args)))
  (define-values (_tx-hash receipt)
    (submit who (required-sender who from)
            #:to #f #:data data #:value value #:gas gas #:gas-margin margin
            #:errors errors #:provider provider))
  (values (receipt-contract-address receipt) receipt))
