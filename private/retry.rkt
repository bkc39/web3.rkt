#lang racket/base

(require (only-in racket/contract -> ->* any/c contract-out)
         (only-in racket/generic define/generic)
         racket/match
         (only-in racket/string string-trim)
         (only-in "argument.rkt" argument/c closed-call/c)
         "exn.rkt"
         (only-in "provider.rkt" gen:provider provider-close provider-request provider?))

(provide (contract-out
          [retry-policy (closed-call/c
                         (->* ()
                              (#:attempts attempts/c
                               #:backoff seconds/c
                               #:max-delay seconds/c
                               #:jitter jitter/c
                               #:retry-method? retry-method/c
                               #:retry-exn? retry-exn/c)
                              retry-policy?))]
          [retry-policy? (-> any/c boolean?)]
          [retry-provider (closed-call/c (->* (inner-provider/c) (policy/c) retry-provider?))]
          [retry-provider? (-> any/c boolean?)]
          [read-method? (closed-call/c (-> method/c boolean?))]
          [retryable-exn? (closed-call/c (-> exn/c boolean?))])
         call-with-retries
         retry/c)

(module+ internal
  (provide current-retry-random
           current-retry-sleep
           read-methods))

(define attempts/c
  (argument/c 'attempts/c "a count of attempts" exact-positive-integer?
              (lambda (_) "not an exact positive integer")))

(define seconds/c
  (argument/c 'seconds/c "a delay" (lambda (v) (and (real? v) (>= v 0)))
              (lambda (_) "not a real number at least 0")))

(define jitter/c
  (argument/c 'jitter/c "a jitter" (lambda (v) (and (real? v) (<= 0 v 1)))
              (lambda (_) "not a real number from 0 to 1")))

(define (unary? v)
  (and (procedure? v) (procedure-arity-includes? v 1)))

(define retry-method/c
  (argument/c 'retry-method/c "a predicate on method names" unary?
              (lambda (_) "not a procedure of one argument")))

(define retry-exn/c
  (argument/c 'retry-exn/c "a predicate on exceptions" unary?
              (lambda (_) "not a procedure of one argument")))

(define method/c
  (argument/c 'method/c "a method name" string? (lambda (_) "not a string")))

(define exn/c
  (argument/c 'exn/c "an exception" exn? (lambda (_) "not an exception")))

(define inner-provider/c
  (argument/c (quote inner-provider/c) "a provider" provider? (lambda (_) "not a provider")))

(define policy/c
  (argument/c 'policy/c "a retry policy" (lambda (v) (retry-policy? v))
              (lambda (_) "not a retry policy")))

(define retry/c
  (argument/c 'retry/c "a retry policy or #f" (lambda (v) (or (not v) (retry-policy? v)))
              (lambda (_) "neither #f nor a retry policy")))

;;;; policies

(struct retry-policy (attempts backoff max-delay jitter retry-method? retry-exn?)
  #:constructor-name new-retry-policy
  #:omit-define-syntaxes)

(define (retry-policy #:attempts [attempts 5]
                      #:backoff [backoff 0.125]
                      #:max-delay [max-delay 30]
                      #:jitter [jitter 0.5]
                      #:retry-method? [retry-method? read-method?]
                      #:retry-exn? [retry-exn? retryable-exn?])
  (new-retry-policy attempts backoff max-delay jitter retry-method? retry-exn?))

(define read-methods
  '("web3_clientVersion" "web3_sha3" "net_version" "net_listening" "net_peerCount"
    "eth_protocolVersion" "eth_syncing" "eth_coinbase" "eth_chainId" "eth_mining"
    "eth_hashrate" "eth_gasPrice" "eth_maxPriorityFeePerGas" "eth_blobBaseFee" "eth_feeHistory"
    "eth_accounts" "eth_blockNumber" "eth_getBalance" "eth_getStorageAt"
    "eth_getTransactionCount" "eth_getProof" "eth_getBlockTransactionCountByHash"
    "eth_getBlockTransactionCountByNumber" "eth_getCode" "eth_getBlockByNumber"
    "eth_getBlockByHash" "eth_getBlockReceipts" "eth_getTransactionByBlockHashAndIndex"
    "eth_getTransactionByBlockNumberAndIndex" "eth_call" "eth_estimateGas"
    "eth_createAccessList" "eth_getTransactionByHash" "eth_getTransactionReceipt"
    "eth_getRawTransactionByHash" "eth_getLogs" "eth_getFilterLogs"
    "debug_traceCall" "debug_traceTransaction" "trace_call" "trace_transaction"))

(define reads (for/hash ([m (in-list read-methods)]) (values m #t)))

(define (read-method? method)
  (hash-ref reads method #f))

(define (retryable-status? status)
  (and (memv status '(429 502 503 504)) #t))

(define (retryable-exn? e)
  (match e
    [(? exn:fail:web3:timeout?) #f]
    [(struct* exn:fail:web3:transport ([stage stage])) (and (memq stage '(request response body)) #t)]
    [(struct* exn:fail:web3:http ([status status])) (retryable-status? status)]
    [(struct* exn:fail:web3:rpc:http ([status status])) (retryable-status? status)]
    [_ #f]))

;;;; waiting

;; The jitter's own generator, so a program that seeds the current one
;; draws the same numbers whether or not a request was retried.
(define jitter-generator (make-pseudo-random-generator))

(define current-retry-random (make-parameter (lambda () (random jitter-generator))))
(define current-retry-sleep (make-parameter sleep))

(define (header-value headers name)
  (match (and (list? headers)
              (findf (lambda (h) (and (pair? h) (string? (car h)) (string-ci=? (car h) name)))
                     headers))
    [(cons _ (? string? value)) value]
    [_ #f]))

;; More than 18 digits is longer than any program will wait.
(define (delta-seconds value)
  (define digits (string-trim value))
  (define significant (string-trim digits "0" #:right? #f #:repeat? #t))
  (cond
    [(not (regexp-match? #px"^[0-9]+$" digits)) #f]
    [(> (string-length significant) 18) +inf.0]
    [(string=? significant "") 0]
    [else (string->number significant)]))

(define (retry-after e)
  (define headers
    (match e
      [(struct* exn:fail:web3:http ([headers headers])) headers]
      [(struct* exn:fail:web3:rpc:http ([headers headers])) headers]
      [_ '()]))
  (define value (header-value headers "retry-after"))
  (and value (delta-seconds value)))

(define (backoff-delay backoff max-delay k)
  (if (zero? backoff)
      0
      (min max-delay (* backoff (expt 2.0 (sub1 k))))))

(define (pause! policy k after)
  (define delay (* (backoff-delay (retry-policy-backoff policy) (retry-policy-max-delay policy) k)
                   (- 1 (* (retry-policy-jitter policy) ((current-retry-random))))))
  ((current-retry-sleep) (if after (max delay after) delay)))

;;;; retrying

(define (call-with-retries policy method attempt)
  (if (and policy ((retry-policy-retry-method? policy) method))
      (retrying policy attempt 1)
      (attempt)))

;; Nothing is held while waiting: the wait runs after the handler has
;; returned, and a failure not retried propagates as it was raised.
(define (retrying policy attempt k)
  (define (again? e)
    (define after (retry-after e))
    (and (< k (retry-policy-attempts policy))
         (exn:fail? e)
         ((retry-policy-retry-exn? policy) e)
         (not (and after (> after (retry-policy-max-delay policy))))))
  (define next
    (with-handlers ([again? (lambda (e)
                              (lambda ()
                                (pause! policy k (retry-after e))
                                (retrying policy attempt (add1 k))))])
      (call-with-values attempt (lambda results (lambda () (apply values results))))))
  (next))

;;;; providers

(struct retry-provider (inner policy)
  #:constructor-name new-retry-provider
  #:omit-define-syntaxes
  #:methods gen:provider
  [(define/generic inner-request provider-request)
   (define/generic inner-close provider-close)
   (define (provider-request p method params)
     (define inner (retry-provider-inner p))
     (call-with-retries (retry-provider-policy p)
                        method
                        (lambda () (inner-request inner method params))))
   (define (provider-close p)
     (inner-close (retry-provider-inner p)))])

(define (retry-provider inner [policy (retry-policy)])
  (new-retry-provider inner policy))
