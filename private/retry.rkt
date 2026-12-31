#lang racket/base

(require (only-in racket/contract -> ->* any/c contract-out)
         (only-in racket/generic define/generic)
         racket/match
         (only-in racket/string string-trim)
         (only-in "argument.rkt" argument/c closed-call/c count/c)
         "exn.rkt"
         (only-in "provider.rkt" gen:provider provider-close provider-request provider?)
         (only-in "resend.rkt" call-resending resent-hash))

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
          [retryable-exn? (closed-call/c (-> exn/c boolean?))]
          [retryable-method? (closed-call/c (-> method/c boolean?))])
         call-with-retries
         retry/c)

(module+ internal
  (provide current-retry-random
           current-retry-sleep
           read-methods
           retry-policy->list)

  (define (retry-policy->list policy)
    (map (lambda (part) (part policy))
         (list retry-policy-attempts
               retry-policy-backoff
               retry-policy-max-delay
               retry-policy-jitter
               retry-policy-retry-method?
               retry-policy-retry-exn?))))

(struct retry-policy (attempts backoff max-delay jitter retry-method? retry-exn?)
  #:constructor-name new-retry-policy
  #:omit-define-syntaxes)

(define attempts/c (count/c 'attempts/c "a count of attempts"))

(define seconds/c
  (argument/c 'seconds/c "a delay" (lambda (v) (and (real? v) (>= v 0)))
              (lambda (_) "not a real number at least 0")))

(define jitter/c
  (argument/c 'jitter/c "a jitter" (lambda (v) (and (real? v) (<= 0 v 1)))
              (lambda (_) "not a real number from 0 to 1")))

(define (predicate/c name noun)
  (argument/c name noun
              (lambda (v) (and (procedure? v) (procedure-arity-includes? v 1)))
              (lambda (_) "not a procedure of one argument")))

(define retry-method/c (predicate/c 'retry-method/c "a predicate on method names"))
(define retry-exn/c (predicate/c 'retry-exn/c "a predicate on exceptions"))

(define method/c
  (argument/c 'method/c "a method name" string? (lambda (_) "not a string")))

(define exn/c
  (argument/c 'exn/c "an exception" exn? (lambda (_) "not an exception")))

(define inner-provider/c
  (argument/c 'inner-provider/c "a provider" provider? (lambda (_) "not a provider")))

(define policy/c
  (argument/c 'policy/c "a retry policy" retry-policy? (lambda (_) "not a retry policy")))

(define retry/c
  (argument/c 'retry/c "a retry policy or #f" (lambda (v) (or (not v) (retry-policy? v)))
              (lambda (_) "neither #f nor a retry policy")))

;;;; policies

(define (retry-policy #:attempts [attempts 5]
                      #:backoff [backoff 0.125]
                      #:max-delay [max-delay 30]
                      #:jitter [jitter 0.5]
                      #:retry-method? [retry-method? retryable-method?]
                      #:retry-exn? [retry-exn? retryable-exn?])
  (new-retry-policy attempts backoff max-delay jitter retry-method? retry-exn?))

(define read-methods
  '("web3_clientVersion" "web3_sha3" "net_version" "net_listening" "net_peerCount"
    "eth_protocolVersion" "eth_syncing" "eth_coinbase" "eth_chainId" "eth_mining"
    "eth_hashrate" "eth_gasPrice" "eth_maxPriorityFeePerGas" "eth_blobBaseFee" "eth_feeHistory"
    "eth_accounts" "eth_blockNumber" "eth_getBalance" "eth_getStorageAt"
    "eth_getTransactionCount" "eth_getProof" "eth_getBlockTransactionCountByHash"
    "eth_getBlockTransactionCountByNumber" "eth_getUncleCountByBlockHash"
    "eth_getUncleCountByBlockNumber" "eth_getCode" "eth_getBlockByNumber"
    "eth_getBlockByHash" "eth_getBlockReceipts" "eth_getTransactionByBlockHashAndIndex"
    "eth_getTransactionByBlockNumberAndIndex" "eth_getUncleByBlockHashAndIndex"
    "eth_getUncleByBlockNumberAndIndex" "eth_call" "eth_estimateGas"
    "eth_createAccessList" "eth_getTransactionByHash" "eth_getTransactionReceipt"
    "eth_getRawTransactionByHash" "eth_getLogs" "eth_getFilterLogs"
    "debug_traceCall" "debug_traceTransaction" "trace_call" "trace_transaction"))

(define reads (for/hash ([m (in-list read-methods)]) (values m #t)))

(define (read-method? method)
  (hash-ref reads method #f))

(define (retryable-method? method)
  (or (read-method? method) (string=? method "eth_sendRawTransaction")))

(define (tried-once? method)
  (and (regexp-match? #rx"(?i:send)" method) (not (string=? method "eth_sendRawTransaction"))))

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

;; Its own generator, so seeding the current one draws the same numbers whether or not a request was retried.
(define jitter-generator (make-pseudo-random-generator))

(define current-retry-random (make-parameter (lambda () (random jitter-generator))))
(define current-retry-sleep (make-parameter sleep))

(define longest-wait-digits 18)

(define (delta-seconds value)
  (define digits (string-trim value))
  (define significant (string-trim digits "0" #:right? #f #:repeat? #t))
  (cond
    [(not (regexp-match? #px"^[0-9]+$" digits)) #f]
    [(> (string-length significant) longest-wait-digits) +inf.0]
    [(string=? significant "") 0]
    [else (string->number significant)]))

(define (retry-after e)
  (match e
    [(or (struct* exn:fail:web3:http ([headers headers]))
         (struct* exn:fail:web3:rpc:http ([headers headers])))
     (match (assoc "retry-after" headers)
       [(cons _ value) (delta-seconds value)]
       [#f #f])]
    [_ #f]))

(define (backoff-delay backoff max-delay k)
  (if (zero? backoff)
      0
      (min max-delay (* backoff (expt 2.0 (sub1 k))))))

(define (pause! policy k after)
  (define delay (* (backoff-delay (retry-policy-backoff policy) (retry-policy-max-delay policy) k)
                   (- 1 (* (retry-policy-jitter policy) ((current-retry-random))))))
  ((current-retry-sleep) (if after (max delay after) delay)))

;;;; retrying

(define (call-with-retries policy method params request #:stopped? [stopped? (lambda () #f)])
  (define (attempt)
    (request method params))
  (define (retry thunk)
    (retrying policy stopped? thunk 1))
  (define (look-up tx-hash)
    (call-with-retries policy "eth_getTransactionByHash" (list tx-hash) request
                       #:stopped? stopped?))
  (cond
    [(or (not policy) (tried-once? method)) (attempt)]
    [(not ((retry-policy-retry-method? policy) method)) (attempt)]
    [(not (string=? method "eth_sendRawTransaction")) (retry attempt)]
    [(resent-hash method params)
     => (lambda (tx-hash) (call-resending tx-hash attempt retry look-up))]
    [else (attempt)]))

;; `with-handlers*`, since `with-handlers` would run the handler, and so
;; the wait, with breaks disabled.
(define (retrying policy stopped? attempt k)
  (define (again? e after)
    (and (< k (retry-policy-attempts policy))
         (not (stopped?))
         ((retry-policy-retry-exn? policy) e)
         (not (and after (> after (retry-policy-max-delay policy))))))
  (with-handlers* ([exn:fail?
                    (lambda (e)
                      (define after (retry-after e))
                      (cond
                        [(again? e after)
                         (pause! policy k after)
                         (retrying policy stopped? attempt (add1 k))]
                        [else (raise e)]))])
    (attempt)))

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
                        params
                        (lambda (method params) (inner-request inner method params))))
   (define (provider-close p)
     (inner-close (retry-provider-inner p)))])

(define (retry-provider inner [policy (retry-policy)])
  (new-retry-provider inner policy))
