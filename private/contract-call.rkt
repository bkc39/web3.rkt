#lang racket/base

(require (only-in racket/match match struct*)
         "../abi.rkt"
         (submod "../abi.rkt" internal)
         (only-in (submod "../abi/type.rkt" private) raise-abi-type-error)
         (only-in "../eth.rkt" eth-call)
         (only-in "../eth/receipt.rkt" receipt-contract-address)
         "../rpc.rkt"
         (only-in "eth-params.rkt" block-param->string)
         "exn.rkt"
         (only-in "fill-keywords.rkt"
                  contract-options->order
                  default-gas-margin
                  fill-order-set)
         (only-in "fill.rkt" fill node-gas-estimate)
         (only-in "send.rkt" call-order receipt-timeout submit))

(provide call-function
         current-account
         deploy-address
         deploy-code
         estimate-deploy
         estimate-function
         fill-deploy
         fill-function
         init-code->bytes
         options-within
         receipt-timeout
         send-function)

(define current-account (make-parameter #f))

(define (options-within options errors #:from [from #f] #:provider [provider #f])
  (hash-set* options
             '#:from (hash-ref options '#:from (lambda () (or from (current-account))))
             '#:provider (hash-ref options '#:provider (lambda () (or provider (current-provider))))
             '#:errors (append errors (hash-ref options '#:errors '()))))

(define (sender options)
  (hash-ref options '#:from current-account))

(define (required-sender who options)
  (or (sender options)
      (raise (exn:fail:web3 (format "~a: no sender; pass #:from or set current-account" who)
                            (current-continuation-marks)))))

(define (order-with-data options data)
  (fill-order-set (contract-options->order options) '#:data data))

(define (call-function who address signature args options)
  (define sig (result-signature/who who signature))
  (define order (order-with-data options (apply encode-call/who who sig args)))
  (define block (hash-ref options '#:block "latest"))
  (define (request tx provider) (eth-call tx block #:provider provider))
  (define result (call-order who (sender options) address order request))
  (apply values
         (cond
           [(null? (abi-signature-outputs sig)) '()]
           [else (decode-result/who who sig result)])))

(define (send who to data options)
  (define-values (_tx-hash receipt)
    (submit who (required-sender who options) to (order-with-data options data)
            (hash-ref options '#:gas-margin default-gas-margin)))
  receipt)

(define (estimate who to data options)
  (define block (hash-ref options '#:block #f))
  (define at (if block (list (block-param->string block)) '()))
  (define (request tx provider) (rpc-call "eth_estimateGas" (cons tx at) #:provider provider))
  (node-gas-estimate who (call-order who (sender options) to (order-with-data options data) request)))

(define (filled who to data options)
  (define-values (_address tx)
    (fill who (required-sender who options) to (order-with-data options data)
          (hash-ref options '#:gas-margin default-gas-margin)))
  tx)

(define (function-data who signature args)
  (apply encode-call/who who (string->abi-signature/who who signature) args))

(define (send-function who address signature args options)
  (send who address (function-data who signature args) options))

(define (estimate-function who address signature args options)
  (estimate who address (function-data who signature args) options))

(define (fill-function who address signature args options)
  (filled who address (function-data who signature args) options))

(define (constructor-signature who constructor)
  (match (string->abi-signature/who who constructor)
    [(and sig (struct* abi-signature ([name "constructor"] [outputs #f]))) sig]
    [sig (raise-abi-type-error who "a constructor signature is constructor(T,...)"
                               (abi-signature->string sig #:outputs? #t) #f)]))

(define (init-code->bytes code)
  (if (bytes? code) code (hex-string->bytes code)))

(define (deploy-data who init-code constructor args)
  (define sig (constructor-signature who constructor))
  (bytes-append (init-code->bytes init-code) (encode-inputs who sig args)))

(define (deploy-code who init-code constructor args options)
  (define receipt (send who #f (deploy-data who init-code constructor args) options))
  (values (receipt-contract-address receipt) receipt))

(define (deploy-address who init-code constructor args options)
  (define-values (address _receipt) (deploy-code who init-code constructor args options))
  address)

(define (estimate-deploy who init-code constructor args options)
  (estimate who #f (deploy-data who init-code constructor args) options))

(define (fill-deploy who init-code constructor args options)
  (filled who #f (deploy-data who init-code constructor args) options))
