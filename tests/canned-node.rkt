#lang racket/base

;; A canned node: a local server that serves each connection in a thread
;; of its own, answering each request with the next reply of one shared
;; script, so the HTTP provider is tested without anvil.

(require json
         (only-in net/url string->url url-port)
         openssl
         racket/match
         racket/tcp
         rackunit
         web3
         (only-in "util.rkt" raised))

(provide (struct-out held)
         (struct-out held-body)
         (struct-out closing)
         (struct-out dripping)
         (struct-out answer)
         (struct-out headed)
         (struct-out raw)
         await-end
         breakable-thread
         call-with-canned-node
         echo
         echo-id
         error-body
         exn-fields
         failed-call
         managed-threads
         most-open-ports
         node-port
         open-ports
         requests-of
         result-body
         test-pem
         where
         within)

;; A reply is a body string, bytes written as they are, a procedure from
;; the request to a reply, or one of these.  A `closing` reply ends its
;; connection and then posts `closed`; a `held-body` reply pauses after
;; half its body; an `answer` gets a Content-Length; `headed` writes its
;; head, flushes and pauses `delay` seconds when given, then its reply;
;; the connection ends after a `raw` reply; a `dripping` reply writes its
;; body a byte every `interval` seconds, then sets `finished` to #t.  A
;; procedure's reply is resolved before the connection's fate is decided.
(struct held (arrived release reply))
(struct held-body (arrived release reply))
(struct closing (reply closed))
(struct answer (status headers body))
(struct headed (head delay reply))
(struct raw (bytes))
(struct dripping (interval finished reply))

(define (write-answer! out status headers body)
  (define bs (if (bytes? body) body (string->bytes/utf-8 body)))
  (fprintf out "HTTP/1.1 ~a Status\r\n" status)
  (for ([h (in-list headers)]) (fprintf out "~a\r\n" h))
  (fprintf out "Content-Length: ~a\r\n\r\n" (bytes-length bs))
  (write-bytes bs out)
  (flush-output out))

(define (error-body id code message [data #f])
  (define e (hasheq 'code code 'message message))
  (jsexpr->string (hasheq 'jsonrpc "2.0" 'id id 'error (if data (hash-set e 'data data) e))))

(define (result-body id result)
  (jsexpr->string (hasheq 'jsonrpc "2.0" 'id id 'result result)))

(define ((echo-id result) request)
  (result-body (hash-ref request 'id) result))

(define (echo request)
  (result-body (hash-ref request 'id) (car (hash-ref request 'params))))

(define (node-port p)
  (url-port (string->url (http-provider-url p))))

(define (where p)
  (format "127.0.0.1:~a" (node-port p)))

(define (failed-call p [method "eth_chainId"])
  (raised (lambda () (rpc-call method '() #:provider p))))

(define (exn-fields e)
  (match e
    [(exn:fail:web3:transport _ _ method host port stage _) (list method host port stage)]
    [(exn:fail:web3:http _ _ method host port status _ body) (list method host port status body)]
    [(exn:fail:web3:rpc:http _ _ method code message data status _)
     (list method code message data status)]
    [(exn:fail:web3:rpc _ _ method code message data) (list method code message data)]))

(define (within seconds thunk)
  (define outcome #f)
  (define worker
    (thread (lambda ()
              (set! outcome
                    (with-handlers ([(lambda (_) #t) (lambda (e) (lambda () (raise e)))])
                      (call-with-values thunk (lambda vs (lambda () (apply values vs)))))))))
  (cond
    [(or (sync/timeout seconds worker) (thread-dead? worker)) (outcome)]
    [else
     (kill-thread worker)
     (fail (format "no answer within ~as" seconds))]))

;; `thread-wait`, for Racket 8.8, where it may never return for a thread
;; that is dead.
(define (await-end t)
  (unless (thread-dead? t)
    (sync/timeout 0.05 (thread-dead-evt t))
    (await-end t)))

;; A thread that ends quietly on a break, even one sent before it starts.
(define (breakable-thread thunk)
  (parameterize-break #f
    (thread (lambda () (with-handlers ([exn:break? void]) (parameterize-break #t (thunk)))))))

;; The ports `custodian` and the custodians under it manage.
(define (open-ports custodian)
  (for/sum ([v (in-list (custodian-managed-list custodian (current-custodian)))])
    (cond
      [(port? v) 1]
      [(custodian? v) (open-ports v)]
      [else 0])))

;; The threads `custodian` and the custodians under it manage.
(define (managed-threads custodian)
  (for/sum ([v (in-list (custodian-managed-list custodian (current-custodian)))])
    (cond
      [(thread? v) 1]
      [(custodian? v) (managed-threads v)]
      [else 0])))

;; The most ports `custodian` managed at once while `thunk` ran.
(define (most-open-ports custodian thunk)
  (define most 0)
  (define sampler
    (thread (lambda ()
              (let sample ()
                (set! most (max most (open-ports custodian)))
                (sleep 0)
                (sample)))))
  (thunk)
  (kill-thread sampler)
  most)

(define (read-head-line in)
  (define line (read-bytes-line in 'return-linefeed))
  (if (eof-object? line) #"" line))

(define (read-request in)
  (define-values (length head)
    (for/fold ([n 0] [head '()] #:result (values n (reverse head)))
              ([line (in-producer (lambda () (bytes->string/latin-1 (read-head-line in))))]
               #:break (string=? line ""))
      (match (regexp-match #px"^(?i:content-length): *([0-9]+)" line)
        [(list _ digits) (values (string->number digits) (cons line head))]
        [_ (values n (cons line head))])))
  (values head (bytes->jsexpr (read-bytes length in))))

(define (respond! out request reply)
  (match reply
    [(held arrived release reply)
     (semaphore-post arrived)
     (sync release)
     (respond! out request reply)]
    [(closing reply _closed) (respond! out request reply)]
    [(raw bytes) (respond! out request bytes)]
    [(headed head delay reply)
     (write-bytes head out)
     (when delay
       (flush-output out)
       (sleep delay))
     (respond! out request reply)]
    [(answer status headers body) (write-answer! out status headers body)]
    [(? procedure?) (respond! out request (reply request))]
    [(? bytes?)
     (write-bytes reply out)
     (flush-output out)]
    [(? string?) (write-response! out reply void)]
    [(dripping interval finished reply)
     (define body (string->bytes/utf-8 reply))
     (fprintf out "HTTP/1.1 200 OK\r\nContent-Length: ~a\r\n\r\n" (bytes-length body))
     (for ([b (in-bytes body)])
       (flush-output out)
       (sleep interval)
       (write-byte b out))
     (flush-output out)
     (set-box! finished #t)]
    [(held-body arrived release reply)
     (write-response! out reply (lambda ()
                                  (semaphore-post arrived)
                                  (sync release)))]))

(define (resolved reply request)
  (if (procedure? reply) (reply request) reply))

(define (ends-connection? reply)
  (match reply
    [(or (? closing?) (? raw?)) #t]
    [(held _arrived _release reply) (ends-connection? reply)]
    [_ #f]))

;; The pause between head and body catches a client that reads a
;; response another thread is waiting for.
(define (write-response! out reply pause)
  (define body (string->bytes/utf-8 reply))
  (define half (quotient (bytes-length body) 2))
  (fprintf out "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: ~a\r\n\r\n"
           (bytes-length body))
  (flush-output out)
  (sleep 0.001)
  (write-bytes body out 0 half)
  (flush-output out)
  (pause)
  (write-bytes body out half)
  (flush-output out))

(define test-pem (collection-file-path "test.pem" "openssl"))

(define (server-context certificate)
  (match-define (list chain key) certificate)
  (define context (ssl-make-server-context 'auto))
  (ssl-load-certificate-chain! context chain)
  (ssl-load-private-key! context key)
  context)

;; A refused handshake waits for the client to end the connection, then
;; posts `refused`.
(define (server-ports tls? context in out refused)
  (cond
    [(not tls?) (values in out)]
    [else
     (with-handlers ([exn:fail? (lambda (_)
                                  (with-handlers ([exn:fail? void])
                                    (let drain () (unless (eof-object? (read-byte in)) (drain))))
                                  (tcp-abandon-port in)
                                  (tcp-abandon-port out)
                                  (semaphore-post refused)
                                  (values #f #f))])
       (ports->ssl-ports in out #:mode 'accept #:context context #:close-original? #t))]))

;; `accepted` runs in each connection's thread before its handshake, and
;; `serving` after it, before the first request is read.  `certificate`
;; is the node's chain and key files.
(define (requests-of seen method)
  (define-values (requests _connections) (seen))
  (for/list ([r (in-list requests)]
             #:when (equal? (hash-ref r 'method) method))
    (hash-ref r 'params)))

(define (call-with-canned-node replies proc
                               #:tls? [tls? #f]
                               #:certificate [certificate (list test-pem test-pem)]
                               #:connect [connect (lambda (url) (url->http-provider url #:retry #f))]
                               #:address [address "127.0.0.1"]
                               #:path [path "/"]
                               #:heads [heads (box '())]
                               #:accepted [accepted void]
                               #:serving [serving void]
                               #:refused [refused (make-semaphore)])
  (define server-custodian (make-custodian))
  (define context (and tls? (server-context certificate)))
  (define lock (make-semaphore 1))
  (define script replies)
  (define requests '())
  (define connections 0)
  (define (next-reply! head request)
    (call-with-semaphore
     lock
     (lambda ()
       (match script
         ['() #f]
         [(cons reply rest)
          (set! script rest)
          (set! requests (append requests (list request)))
          (set-box! heads (append (unbox heads) (list head)))
          reply]))))
  (define (next-request in)
    (with-handlers ([exn:fail? (lambda (_) eof)])
      (if (eof-object? (peek-byte in))
          eof
          (call-with-values (lambda () (read-request in)) cons))))
  (define (serve in out)
    (match (next-request in)
      [(? eof-object?) void]
      [(cons head request)
       (match (resolved (next-reply! head request) request)
         [#f void]
         [reply
          (with-handlers ([exn:fail? void])
            (respond! out request reply))
          (match reply
            [(closing _reply closed) (lambda () (semaphore-post closed))]
            [(? ends-connection?) void]
            [_ (serve in out)])])]))
  (define (connection tcp-in tcp-out)
    (accepted)
    (define-values (in out) (server-ports tls? context tcp-in tcp-out refused))
    (when in
      (serving)
      (define closed! (serve in out))
      (close-input-port in)
      (with-handlers ([exn:fail? void]) (close-output-port out))
      (closed!)))
  (define port
    (parameterize ([current-custodian server-custodian])
      (define listener (tcp-listen 0 16 #t address))
      (thread (lambda ()
                (let accept ()
                  (define-values (tcp-in tcp-out) (tcp-accept listener))
                  (call-with-semaphore lock (lambda () (set! connections (add1 connections))))
                  (thread (lambda () (connection tcp-in tcp-out)))
                  (accept))))
      (define-values (_host port _rhost _rport) (tcp-addresses listener #t))
      port))
  (define (seen)
    (call-with-semaphore lock (lambda () (values requests connections))))
  (define host (if (regexp-match? #rx":" address) (format "[~a]" address) address))
  (define p (connect (format "~a://~a:~a~a" (if tls? "https" "http") host port path)))
  (dynamic-wind
    void
    (lambda () (within 20 (lambda () (proc p seen))))
    (lambda ()
      (custodian-shutdown-all server-custodian)
      (within 5 (lambda () (provider-close p))))))
