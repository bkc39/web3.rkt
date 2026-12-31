#lang racket/base

;; JSON-RPC transport: providers, structured errors, hex helpers, and the
;; `define-jsonrpc-endpoint` form that eth.rkt and anvil.rkt are built from.

(require json
         (only-in net/url string->url url-host url-port url-scheme)
         openssl
         racket/contract
         racket/match
         racket/string
         (only-in syntax/location quote-module-name quote-srcloc)
         syntax/parse/define
         (only-in "private/argument.rkt" argument/c closed-call/c)
         "private/exn.rkt"
         "private/hex.rkt"
         "private/http.rkt"
         (only-in "private/http-options.rkt"
                  ca-file/c
                  ca-file->ssl-context
                  default-request-timeout
                  headers/c
                  host-and-port
                  http-url/c
                  max-connections/c
                  request-header-lines
                  request-target
                  ssl-context/c
                  timeout/c)
         "private/jsonrpc.rkt"
         "private/pool.rkt"
         "private/provider.rkt"
         "private/retry.rkt"
         (for-syntax casemate
                     (only-in racket/list check-duplicates drop index-where)
                     racket/base
                     racket/syntax))

(provide (struct-out exn:fail:web3)
         (struct-out exn:fail:web3:rpc)
         (struct-out exn:fail:web3:rpc:http)
         (struct-out exn:fail:web3:transport)
         (struct-out exn:fail:web3:timeout)
         (struct-out exn:fail:web3:http)
         gen:provider
         provider?
         http-provider?
         mock-provider?
         with-provider
         define-jsonrpc-endpoint
         hex-string?
         (except-out (all-from-out "private/retry.rkt") call-with-retries retry/c)
         (contract-out
          [rename send-request provider-request (-> provider? string? (listof jsexpr?) any)]
          [rename close-provider provider-close (-> provider? void?)]
          [current-provider (parameter/c (or/c #f provider?))]
          [url->http-provider
           (closed-call/c
            (->i ([url http-url/c])
                 (#:headers [headers (url) (headers/c url)]
                  #:ssl-context [ssl-context (url) (ssl-context/c url)]
                  #:ca-file [ca-file (url ssl-context) (ca-file/c url ssl-context)]
                  #:max-connections [max-connections max-connections/c]
                  #:timeout [timeout timeout/c]
                  #:retry [retry retry/c])
                 [_ http-provider?]))]
          [http-provider-url (-> http-provider? string?)]
          [mock-provider (-> mock-handler/c mock-provider?)]
          [mock-provider-calls (-> mock-provider? (listof (cons/c string? list?)))]
          [raise-rpc-error (->* (string? (or/c #f exact-integer?) string?)
                                ((or/c #f jsexpr?))
                                any)]
          [rpc-call (->* (string? (listof jsexpr?))
                         (#:provider (or/c #f provider?))
                         any)]
          [hex-string->number (-> hex-string? exact-nonnegative-integer?)]
          [bytes->natural (closed-call/c (-> bytes-argument/c exact-nonnegative-integer?))])
         number->hex-string
         bytes->hex-string
         hex-string->bytes)

(module+ internal
  (provide http-provider-retry
           http-provider-timeout))

(module+ test
  (require racket/tcp
           rackunit
           (only-in (submod "private/pool.rkt" internal) connection-pool-idle)))

;;;; providers

;; Providers are written by users, so what they return is checked here.
(define (send-request provider method params)
  (define result (provider-request provider method params))
  (unless (jsexpr? result)
    (raise-web3-error method "the provider returned ~e, not a JSON value" result))
  result)

(define (close-provider provider)
  (provider-close provider)
  (void))

(define current-provider (make-parameter #f))

(define-syntax-parse-rule (with-provider provider body:expr ...+)
  #:declare provider (expr/c #'(or/c #f provider?) #:name "the provider")
  (parameterize ([current-provider provider.c])
    body ...))

;;;; HTTP

(struct http-provider (url path host port header-lines pool timeout retry last-id)
  #:methods gen:provider
  [(define (provider-request p method params)
     (call-with-retries (http-provider-retry p)
                        method
                        params
                        (lambda (method params) (request-once p method params))
                        #:stopped? (lambda () (connection-pool-dead? (http-provider-pool p)))))
   (define (provider-close p)
     (connection-pool-close! (http-provider-pool p)))])

(define (request-once p method params)
  (match-define (struct* http-provider ([path path] [host host] [port port]
                                        [header-lines header-lines] [pool pool]
                                        [timeout timeout]))
    p)
  (define id (next-id! p))
  (define request (jsexpr->bytes (hasheq 'jsonrpc "2.0" 'id id 'method method 'params params)))
  (define deadline (timeout->deadline timeout))
  (define reply
    (call-with-transport-failures
     method host port timeout deadline
     (lambda ()
       (call-with-pooled-connection
        pool
        #:deadline deadline
        (lambda (connection)
          (answer->reply method host port id
                         (http-exchange! connection path header-lines request)))))))
  (reply->result method host port id reply))

(define (https-scheme? u)
  (equal? "https" (url-scheme u)))

(define (url->http-provider url-string
                           #:headers [headers (hash)]
                           #:ssl-context [ssl-context #f]
                           #:ca-file [ca-file #f]
                           #:max-connections [max-connections 10]
                           #:timeout [timeout default-request-timeout]
                           #:retry [retry (retry-policy)])
  (define u (string->url url-string))
  (define https? (https-scheme? u))
  (define path (request-target url-string))
  (define host (url-host u))
  (define port (or (url-port u) (if https? 443 80)))
  (define context (provider-ssl-context https? ssl-context ca-file))
  (define pool
    (with-handlers ([exn:fail:pool?
                     (lambda (_)
                       (raise-web3-error 'url->http-provider
                                         "the current custodian has been shut down"))])
      (connection-pool max-connections
                       (lambda () (open-connection host port context))
                       connection-reusable?)))
  (http-provider url-string path host port (request-header-lines url-string headers)
                 pool timeout retry (box 0)))

(define (provider-ssl-context https? ssl-context ca-file)
  (cond
    [(not https?) #f]
    [ssl-context ssl-context]
    [(not ssl-available?)
     (raise-web3-error 'url->http-provider "TLS is not available: ~a" ssl-load-fail-reason)]
    [ca-file (ca-file->ssl-context ca-file)]
    [else (ssl-secure-client-context)]))

(define (next-id! p)
  (define last-id (http-provider-last-id p))
  (define previous (unbox last-id))
  (if (box-cas! last-id previous (add1 previous))
      (add1 previous)
      (next-id! p)))

(define (timeout->deadline timeout)
  (and timeout
       (< timeout +inf.0)
       (+ (current-inexact-monotonic-milliseconds) (* 1000 timeout))))

;; Messages name the host and port only: the URL may carry an API key.
;; Once the deadline has passed, a failure is a timeout, whatever its
;; account of itself.
(define (call-with-transport-failures method host port timeout deadline thunk)
  (define where (host-and-port host port))
  (define (transport-failure stage cause [message (transport-message method where stage cause)])
    (raise (exn:fail:web3:transport message (current-continuation-marks)
                                    method host port stage cause)))
  (define (timed-out stage cause)
    (raise (exn:fail:web3:timeout (timeout-message method where stage timeout)
                                  (current-continuation-marks)
                                  method host port stage cause timeout)))
  (define (passed? e)
    (and (exn:fail:exchange? e)
         deadline
         (>= (current-inexact-monotonic-milliseconds) deadline)))
  (with-handlers ([exn:fail:pool:timeout? (lambda (_) (timed-out 'pool #f))]
                  [passed?
                   (match-lambda
                     [(struct* exn:fail:exchange ([stage stage] [cause cause]))
                      (timed-out stage cause)])]
                  [exn:fail:exchange:garbled?
                   (lambda (_)
                     (raise-web3-error method "the answer from ~a is not HTTP" where))]
                  [exn:fail:exchange?
                   (match-lambda
                     [(struct* exn:fail:exchange ([stage stage] [cause cause]))
                      (transport-failure stage cause)])]
                  [exn:fail:pool?
                   (lambda (e)
                     (transport-failure 'connect e (transport-message method where 'connect #f)))])
    (thunk)))

(define (timeout-message method where stage seconds)
  (match stage
    ['pool (format "~a: no connection to ~a was free within ~a s" method where seconds)]
    [(or 'connect 'tls) (format "~a: could not connect to ~a within ~a s" method where seconds)]
    [_ (format "~a: ~a did not answer within ~a s" method where seconds)]))

;; With no cause, only a custodian shutdown keeps a connection from opening.
(define (transport-message method where stage cause)
  (define (connection-to what)
    (format "~a: the connection to ~a ~a" method where what))
  (match* (stage cause)
    [((or 'connect 'tls) #f)
     (format "~a: cannot connect to ~a: the provider's custodian is shut down" method where)]
    [('connect _) (format "~a: ~a" method (exn-message cause))]
    [('tls _) (format "~a: TLS handshake with ~a failed: ~a" method where (exn-message cause))]
    [('request _) (connection-to "failed while sending the request")]
    [('response _) (connection-to "ended before an answer")]
    [('body _) (connection-to "ended in the middle of the answer")]))

;;;; mock

(define mock-handler/c
  (or/c (-> string? list? jsexpr?)
        (hash/c string? (or/c (-> list? jsexpr?) jsexpr?))))

(struct mock-provider (handler log)
  #:constructor-name new-mock-provider
  #:omit-define-syntaxes
  #:methods gen:provider
  [(define (provider-request p method params)
     (record-call! (mock-provider-log p) (cons method params))
     (mock-answer (mock-provider-handler p) method params))])

(define (mock-provider handler)
  (new-mock-provider handler (box '())))

(define (record-call! log call)
  (define calls (unbox log))
  (unless (box-cas! log calls (cons call calls))
    (record-call! log call)))

(define (mock-answer handler method params)
  (define answer
    (cond
      [(hash? handler)
       (hash-ref handler method (lambda () (raise-rpc-error method -32601 "Method not found")))]
      [else (lambda (ps) (handler method ps))]))
  (cond
    [(procedure? answer) (answer params)]
    [else answer]))

(define (mock-provider-calls p)
  (reverse (unbox (mock-provider-log p))))

;;;; calls

(define (rpc-call method params #:provider [provider (current-provider)])
  (cond
    [provider (send-request provider method params)]
    [else (raise-no-provider method)]))

;;;; endpoints

(begin-for-syntax
  (define-syntax-class contract-expr
    (pattern :expr
             #:fail-when (syntax-parse this-syntax [(_ ... #:default . _) this-syntax] [_ #f])
             "expected a contract; [contract #:default value] must precede the result contract"))

  (define-splicing-syntax-class param-spec
    #:commit
    #:attributes (keyword contract required optional ->param default)
    (pattern (~seq keyword:keyword [contract:contract-expr #:default default:expr])
             #:fail-when (and (eq? (syntax-e #'keyword) '#:provider) #'keyword)
             "every endpoint takes #:provider"
             #:with ->param #'values
             #:attr required #f
             #:attr optional #f)
    (pattern [contract:contract-expr
              (~optional ->param:expr #:defaults ([->param #'values]))
              #:default default:expr]
             #:with optional #'contract
             #:attr keyword #f
             #:attr required #f)
    (pattern (~or* [contract:contract-expr ->param:expr]
                   (~and contract:contract-expr (~bind [->param #'values])))
             #:with required #'contract
             #:attr optional #f
             #:attr keyword #f
             #:attr default #f))

  (define (required-after-optional required optional)
    (define first-optional (index-where optional values))
    (and first-optional (findf values (drop required first-optional))))

  (define (expand-endpoint-use endpoint stx)
    (define checked
      #`(#,(endpoint-transformer-checked-for endpoint)
         #,(syntax-local-lift-expression #'(quote-module-name))))
    (syntax-parse stx
      [_:id checked]
      [(_ . args) (quasisyntax/loc stx (#,checked . args))]))

  (struct endpoint-transformer (checked-for) #:property prop:procedure expand-endpoint-use))

(define ((transform->reader transform) _method raw . _arguments)
  (transform raw))

(define (endpoint-checker signature procedure positive name srcloc)
  (define checked (make-hash))
  (lambda (negative)
    (hash-ref! checked
               negative
               (lambda () (contract signature procedure positive negative name srcloc)))))

(define-syntax-parse-rule
  (define-jsonrpc-endpoint rpc-name:id
    ((~datum ->) spec ... result)
    (~optional (~or* (~seq #:result-transform transform:expr)
                     (~seq #:result-reader reader:expr))
               #:defaults ([transform #'values])))
  #:with (p:param-spec ...) #'(spec ...)
  #:with result-contract:contract-expr #'result
  #:fail-when (check-duplicates (filter values (attribute p.keyword)) #:key syntax-e)
  "duplicate keyword spec"
  #:fail-when (required-after-optional (attribute p.required) (attribute p.optional))
  "a required argument cannot follow an optional one"
  #:with fn-name (format-id #'rpc-name "~a" (->kebab-case (syntax-e #'rpc-name)))
  #:with method (datum->syntax #'rpc-name (symbol->string (syntax-e #'rpc-name)))
  #:with (arg ...) (generate-temporaries #'(p ...))
  #:with (result? transformer unchecked signature checked-for)
  (generate-temporaries '(result? transformer unchecked signature checked-for))
  #:with procedure
  (syntax-property #'(lambda ((~? (~@ p.keyword [arg p.default]) (~? [arg p.default] arg)) ...
                              #:provider [provider (current-provider)])
                       (call-endpoint method (list (p.->param arg) ...) provider
                                      (lambda (raw) (transformer method raw arg ...))
                                      result?))
                   'inferred-name
                   (syntax-e #'fn-name))
  (begin
    (define transformer (~? (transform->reader transform) reader))
    (define result? (flat-contract-predicate (coerce-flat-contract 'fn-name result-contract)))
    (define unchecked procedure)
    (define signature
      (closed-call/c
       (->* ((~? p.required) ...)
            ((~? p.optional) ... (~? (~@ p.keyword p.contract)) ... #:provider (or/c #f provider?))
            any)))
    (define checked-for
      (endpoint-checker signature unchecked (quote-module-name) 'fn-name (quote-srcloc rpc-name)))
    (define-syntax fn-name (endpoint-transformer (quote-syntax checked-for)))))

;; The node's result is untrusted: one the transform rejects or the result
;; contract refuses is the node's fault, not the caller's.
(define (call-endpoint method params provider transform ok?)
  (define raw (rpc-call method params #:provider provider))
  (match (with-handlers ([exn:fail:web3? raise]
                         [exn:fail? (lambda (_) #f)])
           (list (transform raw)))
    [(list (? ok? result)) result]
    [_ (raise-web3-error method "unexpected result ~e" raw)]))

;;;; hex

(define (hex-string? v)
  (and (string? v) (regexp-match? #px"^0x[0-9a-fA-F]*$" v)))

(define bytes-argument/c (argument/c 'bytes? "bytes" bytes? (lambda (_) "not a byte string")))

(define (hex-string->number s)
  (if (string=? s "0x") 0 (string->number (substring s 2) 16)))

(define/contract (number->hex-string n)
  (-> exact-nonnegative-integer? string?)
  (natural->hex n))

(define/contract (bytes->hex-string bs)
  (-> bytes? string?)
  (bytes->hex bs))

(define/contract (hex-string->bytes s)
  (-> string? bytes?)
  (define h (if (string-prefix? s "0x") s (string-append "0x" s)))
  (unless (even? (string-length h))
    (raise-argument-error 'hex-string->bytes "hex string of even length" s))
  (hex->bytes h))

(module+ test
  (check-equal? (number->hex-string #xbeef) "0xbeef")
  (check-equal? (bytes->hex-string (bytes 0 15 255)) "0x000fff")
  (check-equal? (hex-string->bytes "0x000fff") (bytes 0 15 255))
  (check-true (hex-string? "0xAb01"))
  (check-false (hex-string? "ab"))
  (check-exn #rx"no provider"
             (lambda () (parameterize ([current-provider #f]) (rpc-call "eth_chainId" '()))))

  (test-case "raise-rpc-error"
    (define e (with-handlers ([values values]) (raise-rpc-error "eth_call" 3 "reverted" "0x08c3")))
    (check-pred exn:fail:web3:rpc? e)
    (check-equal? (exn-message e) "eth_call: reverted")
    (check-equal? (list (exn:fail:web3:rpc-method e)
                        (exn:fail:web3:rpc-code e)
                        (exn:fail:web3:rpc-rpc-message e)
                        (exn:fail:web3:rpc-data e))
                  '("eth_call" 3 "reverted" "0x08c3"))
    (check-false (exn:fail:web3:rpc-data
                  (with-handlers ([values values]) (raise-rpc-error "m" #f "x"))))))

;; White-box: the provider's connection struct is not visible outside.
(module+ test
  (define (serve-requests in out arrived)
    (define length
      (for/fold ([n 0])
                ([line (in-lines in 'return-linefeed)]
                 #:break (string=? line ""))
        (match (regexp-match #px"^(?i:content-length): *([0-9]+)" line)
          [(list _ digits) (string->number digits)]
          [_ n])))
    (define request (bytes->jsexpr (read-bytes length in)))
    (define body (jsexpr->bytes (hasheq 'jsonrpc "2.0" 'id (hash-ref request 'id) 'result "0x1")))
    (fprintf out "HTTP/1.1 200 OK\r\nContent-Length: ~a\r\n\r\n" (bytes-length body))
    (flush-output out)
    (when (equal? (hash-ref request 'method) "hold")
      (semaphore-post arrived)
      (sync never-evt))
    (write-bytes body out)
    (flush-output out)
    (serve-requests in out arrived))

  (test-case "an interrupted request's connection struct is never reused"
    (define server (make-custodian))
    (define arrived (make-semaphore))
    (define port
      (parameterize ([current-custodian server])
        (define listener (tcp-listen 0 4 #t "127.0.0.1"))
        (thread (lambda ()
                  (let accept ()
                    (define-values (in out) (tcp-accept listener))
                    (thread (lambda ()
                              (with-handlers ([exn:fail? void]) (serve-requests in out arrived))))
                    (accept))))
        (define-values (_host port _rhost _rport) (tcp-addresses listener #t))
        port))
    (define p (url->http-provider (format "http://127.0.0.1:~a/" port)))
    (define (connection) (car (connection-pool-idle (http-provider-pool p))))
    (define (run)
      (rpc-call "ok" '() #:provider p)
      (define before (connection))
      (define caller
        (thread (lambda ()
                  (with-handlers ([exn:break? void])
                    (rpc-call "hold" '() #:provider p)))))
      (sync arrived)
      (break-thread caller)
      (thread-wait caller)
      (list (rpc-call "ok" '() #:provider p) (eq? before (connection))))
    (define outcome (make-channel))
    (define runner
      (thread (lambda () (channel-put outcome (with-handlers ([exn:fail? exn-message]) (run))))))
    (check-equal? (sync/timeout 20 outcome) '("0x1" #f))
    (kill-thread runner)
    (custodian-shutdown-all server)
    (provider-close p)))
