#lang racket/base

;; The HTTP provider against canned-node.rkt's node: the envelope,
;; failures, reconnection and interrupted requests, without anvil.

(module+ test
  (require file/gzip
           openssl
           racket/list
           racket/match
           racket/string
           racket/tcp
           rackunit
           web3
           "canned-node.rkt"
           (only-in "util.rkt" raised))

  (define token "0x00000000000000000000000000000000000c0de0")

  (define (once url)
    (url->http-provider url #:retry #f))

  (define (gzip-bytes s)
    (define out (open-output-bytes))
    (gzip-through-ports (open-input-bytes (if (bytes? s) s (string->bytes/utf-8 s))) out #f 0)
    (get-output-bytes out))

  (define (deflate-bytes s)
    (define out (open-output-bytes))
    (deflate (open-input-bytes (string->bytes/utf-8 s)) out)
    (get-output-bytes out))

  (test-case "HTTP: the request envelope and the result"
    (call-with-canned-node
     '("{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":\"0x7a69\"}"
       "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":null}")
     (lambda (p seen)
       (check-equal? (rpc-call "eth_getBalance" '("0xabc" "latest") #:provider p) "0x7a69")
       (check-equal? (provider-request p "eth_syncing" '()) 'null)
       (define-values (requests _connections) (seen))
       (match-define (list first-request second-request) requests)
       (check-equal? (hash-ref first-request 'jsonrpc) "2.0")
       (check-equal? (hash-ref first-request 'method) "eth_getBalance")
       (check-equal? (hash-ref first-request 'params) '("0xabc" "latest"))
       (check-true (< (hash-ref first-request 'id) (hash-ref second-request 'id))))))

  (test-case "HTTP: error responses become exn:fail:web3:rpc"
    (define rows
      '(("{\"code\":3,\"message\":\"execution reverted\",\"data\":\"0x08c3\"}"
         (3 "execution reverted" "0x08c3"))
        ("\"boom\"" (#f "boom" #f))
        ("{\"code\":\"x\",\"message\":7}" (#f "the node sent an error without a message" #f))
        ("{\"code\":1,\"message\":5,\"data\":\"0x01\"}"
         (1 "the node sent an error without a message" "0x01"))
        ("7" (#f "the node sent an error without a message" #f))))
    (define ((error-reply e) request)
      (format "{\"jsonrpc\":\"2.0\",\"id\":~a,\"error\":~a}" (hash-ref request 'id) e))
    (call-with-canned-node
     (append (map (match-lambda [(list e _) (error-reply e)]) rows)
             (list (error-body 'null -32700 "Parse error")))
     (lambda (p _seen)
       (for ([row (in-list rows)])
         (match-define (list _ (list code message data)) row)
         (define e (failed-call p "eth_call"))
         (check-equal? (exn-message e) (format "eth_call: ~a" message))
         (check-equal? (exn-fields e) (list "eth_call" code message data)))
       (check-equal? (exn:fail:web3:rpc-code (failed-call p "eth_call")) -32700))))

  (test-case "HTTP: a null error is no error"
    (call-with-canned-node
     '("{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":\"0x1\",\"error\":null}")
     (lambda (p _seen)
       (check-equal? (rpc-call "eth_blockNumber" '() #:provider p) "0x1"))))

  (test-case "HTTP: a status other than 2xx with a body that is not JSON-RPC is exn:fail:web3:http"
    (define rows
      '((429 ("Retry-After: 2" "Content-Type: text/html") "<html>slow down</html>")
        (502 () "Bad Gateway")
        (503 ("Content-Type: application/json") "{\"message\":\"overloaded\"}")
        (504 () "")
        (401 () "{\"jsonrpc\":\"2.0\",\"id\":1}")
        (401 () "{\"error\":\"invalid project id\"}")
        (301 ("Location: https://elsewhere.example/") "")))
    (call-with-canned-node
     (append (for/list ([row (in-list rows)]) (apply answer row)) (list (echo-id "0x2")))
     #:connect once
     (lambda (p seen)
       (for ([row (in-list rows)])
         (match-define (list status headers body) row)
         (define e (failed-call p))
         (check-pred exn:fail:web3:http? e)
         (check-false (exn:fail:web3:rpc? e))
         (check-false (exn:fail:web3:transport? e))
         (check-equal? (exn-message e) (format "eth_chainId: ~a answered HTTP ~a" (where p) status))
         (check-equal? (exn-fields e)
                       (list "eth_chainId" "127.0.0.1" (node-port p) status
                             (string->bytes/utf-8 body)))
         (for ([line (in-list headers)])
           (match-define (list _ name value) (regexp-match #px"^([^:]+): (.*)$" line))
           (check-equal? (assoc (string-downcase name) (exn:fail:web3:http-headers e))
                         (cons (string-downcase name) value))))
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x2")
       (define-values (_requests connections) (seen))
       (check-equal? connections 1))))

  (test-case "HTTP: exn:fail:web3:http keeps the first 1024 bytes of the body"
    (define body (build-string 5000 (lambda (i) (integer->char (+ 97 (modulo i 26))))))
    (call-with-canned-node
     (list (answer 503 '() body))
     #:connect once
     (lambda (p _seen)
       (check-equal? (exn:fail:web3:http-body (failed-call p))
                     (subbytes (string->bytes/utf-8 body) 0 1024)))))

  (test-case "HTTP: a JSON-RPC error with a status other than 2xx is exn:fail:web3:rpc:http"
    (call-with-canned-node
     (list (lambda (r) (answer 429 '("Retry-After: 1")
                               (error-body (hash-ref r 'id) -32005 "daily request count exceeded")))
           (lambda (r) (answer 200 '() (error-body (hash-ref r 'id) -32005 "busy"))))
     #:connect once
     (lambda (p _seen)
       (define e (failed-call p))
       (check-pred exn:fail:web3:rpc:http? e)
       (check-false (exn:fail:web3:http? e))
       (check-equal? (exn-message e) "eth_chainId: daily request count exceeded")
       (check-equal? (exn-fields e) '("eth_chainId" -32005 "daily request count exceeded" #f 429))
       (check-equal? (assoc "retry-after" (exn:fail:web3:rpc:http-headers e))
                     '("retry-after" . "1"))
       (define ok (failed-call p))
       (check-pred exn:fail:web3:rpc? ok)
       (check-false (exn:fail:web3:rpc:http? ok)))))

  (test-case "HTTP: a revert or a halt sent with status 500 is read as with 200"
    (define payload (bytes->hex-string (encode-call "Error(string)" "oops!")))
    (call-with-canned-node
     (list (lambda (r) (answer 500 '() (error-body (hash-ref r 'id) 3 "execution reverted" payload)))
           (lambda (r) (answer 500 '() (error-body (hash-ref r 'id) -32003 "EVM error InvalidJump"))))
     (lambda (p _seen)
       (define reverted (raised (lambda () (call-transaction #f token #:provider p))))
       (check-pred exn:fail:web3:rpc:revert? reverted)
       (check-equal? (abi-revert-arguments (exn->abi-revert reverted)) '("oops!"))
       (define halted (failed-call p "eth_call"))
       (check-pred exn:fail:web3:rpc:http? halted)
       (check-eq? (exn->halt halted) 'invalid-jump))))

  (test-case "HTTP: a 2xx answer that is not a JSON-RPC response is exn:fail:web3, without the body"
    (define rows
      `(("<html>body-secret</html>" "is not JSON")
        ("[1]" "is not a JSON-RPC response")
        ("{\"jsonrpc\":\"2.0\",\"id\":3}" "is not a JSON-RPC response")
        ("{\"jsonrpc\":\"2.0\",\"id\":null,\"result\":\"0x1\"}" "does not answer request 4")
        (,(result-body 99 "0x63") "does not answer request 5")
        (,(raw #"garbage\r\n\r\n") "is not HTTP")
        (,(raw #"HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n\r\n") "is not HTTP")))
    (call-with-canned-node
     (append (map first rows) (list (echo-id "0x2")))
     (lambda (p seen)
       (for ([row (in-list rows)])
         (match-define (list _ problem) row)
         (define e (failed-call p))
         (check-equal? (exn-message e)
                       (format "eth_chainId: the answer from ~a ~a" (where p) problem))
         (for ([sub? (list exn:fail:web3:rpc? exn:fail:web3:http? exn:fail:web3:transport?)])
           (check-false (sub? e))))
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x2")
       (define-values (requests connections) (seen))
       (check-equal? (list (length requests) connections) '(8 8)))))

  (test-case "HTTP: the tail of an answer out of step is not the next request's answer"
    (define stale (string->bytes/utf-8 (result-body 2 "0xstale")))
    (call-with-canned-node
     (list (headed #"HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n{\"jsonrpc\""
                  0.1
                  (answer 200 '() stale))
           (echo-id "0x2"))
     (lambda (p seen)
       (check-equal? (exn-message (failed-call p))
                     (format "eth_chainId: the answer from ~a is not JSON" (where p)))
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x2")
       (define-values (requests connections) (seen))
       (check-equal? (list (length requests) connections) '(2 2)))))

  (test-case "HTTP: informational answers before the final one are skipped"
    (define ((final result) request)
      (answer 200 '() (result-body (hash-ref request 'id) result)))
    (call-with-canned-node
     (list (headed #"HTTP/1.1 100 Continue\r\n\r\n" #f (final "0x1"))
           (echo-id "0x2")
           (headed #"HTTP/1.1 103 Early Hints\r\nLink: </x>; rel=preload\r\n\r\n" #f (final "0x3"))
           (echo-id "0x4")
           (headed #"HTTP/1.1 102 Processing\r\n\r\n" 0.1 (final "0x5"))
           (echo-id "0x6"))
     (lambda (p seen)
       (check-equal? (for/list ([_ (in-range 6)]) (rpc-call "eth_chainId" '() #:provider p))
                     '("0x1" "0x2" "0x3" "0x4" "0x5" "0x6"))
       (define-values (requests connections) (seen))
       (check-equal? (list (length requests) connections) '(6 1)))))

  (test-case "HTTP: a 1xx answer that closes the connection ends it before the answer"
    (call-with-canned-node
     (list (headed #"HTTP/1.1 100 Continue\r\nConnection: close\r\n\r\n" #f (echo-id "0x1"))
           (echo-id "0x2"))
     #:connect once
     (lambda (p _seen)
       (check-equal? (exn-fields (failed-call p)) (list "eth_chainId" "127.0.0.1" (node-port p) 'response))
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x2"))))

  (test-case "HTTP: an answer framed by the end of the connection is read whole"
    (call-with-canned-node
     (list (raw (lambda (r)
                  (bytes-append #"HTTP/1.0 200 OK\r\n\r\n"
                                (string->bytes/utf-8 (result-body (hash-ref r 'id) "0x1"))))))
     (lambda (p _seen) (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x1"))))

  (test-case "HTTP: a chunked body the client cannot read is an empty body"
    (define ((chunked status size-line) request)
      (define body (string->bytes/utf-8 (result-body (hash-ref request 'id) "0x1")))
      (bytes-append (string->bytes/latin-1 (format "HTTP/1.1 ~a Status\r\n" status))
                    #"Transfer-Encoding: chunked\r\n\r\n"
                    (string->bytes/latin-1 (size-line (bytes-length body)))
                    #"\r\n" body #"\r\n0\r\n\r\n"))
    (define (extended n) (format "~x;name=value" n))
    (call-with-canned-node
     (list (chunked 200 extended) (chunked 200 (lambda (_) "zz")) (chunked 500 extended)
           (echo-id "0x2"))
     (lambda (p seen)
       (for ([_ (in-range 2)])
         (check-equal? (exn-message (failed-call p))
                       (format "eth_chainId: the answer from ~a is not JSON" (where p))))
       (define e (failed-call p))
       (check-equal? (exn-fields e) (list "eth_chainId" "127.0.0.1" (node-port p) 500 #""))
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x2")
       (define-values (requests _connections) (seen))
       (check-equal? (length requests) 4))))

  (define cut-answers
    `((#"" response)
      (#"HTTP/1.1 200 OK\r\nContent-Le" response)
      (#"HTTP/1.1 200 OK\r\nContent-Length: 60\r\n\r\n" body)
      (,(lambda (r) (bytes-append #"HTTP/1.1 200 OK\r\nContent-Length: 60\r\n\r\n"
                                  (string->bytes/utf-8 (result-body (hash-ref r 'id) "0x1"))))
       body)
      (#"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n5\r\n{\"jso\r\n" body)
      (#"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n50\r\n{\"jso" body)))

  (define (check-cut p e stage)
    (check-pred exn:fail:web3:transport? e)
    (check-equal? (exn-fields e) (list "eth_chainId" "127.0.0.1" (node-port p) stage))
    (check-equal? (exn-message e)
                  (format (if (eq? stage 'response)
                              "eth_chainId: the connection to ~a ended before an answer"
                              "eth_chainId: the connection to ~a ended in the middle of the answer")
                          (where p))))

  (test-case "HTTP: a connection that ends before or during the answer is exn:fail:web3:transport"
    (call-with-canned-node
     (append (map (match-lambda [(list bytes _) (raw bytes)]) cut-answers) (list (echo-id "0x2")))
     #:connect once
     (lambda (p seen)
       (for ([row (in-list cut-answers)])
         (match-define (list _ stage) row)
         (check-cut p (failed-call p) stage))
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x2")
       (define-values (requests connections) (seen))
       (check-equal? (list (length requests) connections) (list 7 7)))))

  (test-case "HTTP: an answer cut mid-chunk prints nothing to the error port"
    (define errors (open-output-string))
    (call-with-canned-node
     (list (raw #"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n50\r\n{\"body-secret"))
     #:connect once
     (lambda (p _seen)
       (parameterize ([current-error-port errors])
         (check-cut p (failed-call p) 'body))
       (sync (system-idle-evt))
       (check-equal? (get-output-string errors) ""))))

  (test-case "HTTP: the request asks for gzip only"
    (define heads (box '()))
    (call-with-canned-node
     (list (echo-id "0x1"))
     #:heads heads
     (lambda (p _seen)
       (rpc-call "eth_chainId" '() #:provider p)
       (match-define (list head) (unbox heads))
       (check-equal? (filter (lambda (line) (regexp-match? #rx"^(?i:accept-encoding):" line)) head)
                     '("Accept-Encoding: gzip")))))

  (test-case "HTTP: a body that does not decode is read as it came"
    (define whole (gzip-bytes (result-body 1 "0x1")))
    (define gzipped '("Content-Encoding: gzip"))
    (call-with-canned-node
     (list (answer 200 gzipped #"not gzip")
           (answer 200 gzipped (subbytes whole 0 20))
           (lambda (r) (answer 200 '("Content-Encoding: deflate")
                               (deflate-bytes (result-body (hash-ref r 'id) "0x1"))))
           (answer 500 gzipped #"not gzip")
           (echo-id "0x2"))
     (lambda (p _seen)
       (for ([_ (in-range 3)])
         (check-equal? (exn-message (failed-call p))
                       (format "eth_chainId: the answer from ~a is not JSON" (where p))))
       (check-equal? (exn-fields (failed-call p))
                     (list "eth_chainId" "127.0.0.1" (node-port p) 500 #"not gzip"))
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x2"))))

  (test-case "HTTP: a refused connection is exn:fail:web3:transport at stage connect"
    (define listener (tcp-listen 0 4 #t "127.0.0.1"))
    (define-values (_host port _rhost _rport) (tcp-addresses listener #t))
    (tcp-close listener)
    (define p (url->http-provider (format "http://127.0.0.1:~a/" port)))
    (define e (failed-call p))
    (check-pred exn:fail:web3:transport? e)
    (check-equal? (exn-fields e) (list "eth_chainId" "127.0.0.1" port 'connect))
    (check-pred exn:fail:network? (exn:fail:web3:transport-cause e))
    (check-regexp-match #rx"^eth_chainId: tcp-connect: " (exn-message e)))

  (test-case "HTTP: no failure shows the URL's path or query, or the body"
    (define secrets '("s3cr3t-key" "hunter2" "body-secret"))
    (call-with-canned-node
     (list (answer 429 '("X-Echo: s3cr3t-key") "<p>body-secret</p>")
           (answer 200 '() "<p>body-secret</p>")
           (raw #"HTTP/1.1 200 OK\r\nContent-Length: 99\r\n\r\n{\"body-secret\"")
           (lambda (r) (answer 500 '() (error-body (hash-ref r 'id) -32000 "limit"))))
     #:path "/v3/s3cr3t-key?apikey=hunter2"
     #:connect once
     (lambda (p _seen)
       (for ([_ (in-range 4)])
         (define e (failed-call p))
         (for* ([text (list (exn-message e) (format "~v" e) (format "~s" e))]
                [secret secrets])
           (check-false (string-contains? text secret) secret))))))

  (test-case "HTTP: an answer longer than the client's buffers is read whole"
    (define long-answer (make-string 100000 #\a))
    (call-with-canned-node
     (list echo (lambda (r) (answer 200 '() (result-body (hash-ref r 'id) long-answer))))
     (lambda (p _seen)
       (check-equal? (within 5 (lambda () (rpc-call "echo" (list long-answer) #:provider p)))
                     long-answer)
       (check-equal? (within 5 (lambda () (rpc-call "eth_chainId" '() #:provider p)))
                     long-answer))))

  (test-case "HTTP: a gzip-encoded answer is decoded"
    (call-with-canned-node
     (list (lambda (r) (answer 200 '("Content-Encoding: gzip")
                               (gzip-bytes (result-body (hash-ref r 'id) "0x7a69")))))
     (lambda (p _seen) (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x7a69"))))

  (test-case "HTTP: a response to another request is refused"
    (call-with-canned-node
     (list (result-body 99 "0x63") (result-body 2 "0x2"))
     (lambda (p _seen)
       (define e (failed-call p "eth_blockNumber"))
       (check-pred exn:fail:web3? e)
       (check-regexp-match #rx"the answer from 127[.]0[.]0[.]1:[0-9]+ does not answer request 1$"
                           (exn-message e))
       (check-equal? (rpc-call "eth_blockNumber" '() #:provider p) "0x2"))))

  (test-case "HTTP: provider-close, then the next request reconnects"
    (call-with-canned-node
     (list (result-body 1 "0x1") (result-body 2 "0x2"))
     (lambda (p seen)
       (check-equal? (rpc-call "eth_blockNumber" '() #:provider p) "0x1")
       (provider-close p)
       (check-equal? (rpc-call "eth_blockNumber" '() #:provider p) "0x2")
       (define-values (_requests connections) (seen))
       (check-equal? connections 2))))

  (test-case "HTTP: a keep-alive connection the node closed is reopened"
    (define closed (make-semaphore))
    (call-with-canned-node
     (list (closing (result-body 1 "0x1") closed) (result-body 2 "0x2"))
     (lambda (p seen)
       (check-equal? (rpc-call "eth_blockNumber" '() #:provider p) "0x1")
       (sync closed)
       (check-equal? (rpc-call "eth_blockNumber" '() #:provider p) "0x2")
       (define-values (requests connections) (seen))
       (check-equal? (list (length requests) connections) '(2 2)))))

  (define (interrupted-request stop! [hold held])
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list (hold arrived release (result-body 1 "0x1")) (result-body 2 "0x2"))
     (lambda (p _seen)
       (define caller
         (thread (lambda ()
                   (with-handlers ([exn:break? void])
                     (rpc-call "eth_blockNumber" '() #:provider p)))))
       (sync arrived)
       (sync (system-idle-evt))
       (stop! caller)
       (semaphore-post release)
       (within 2 (lambda () (rpc-call "eth_blockNumber" '() #:provider p))))))

  (test-case "HTTP: a broken request's late reply is not the next one's"
    (check-equal? (interrupted-request (lambda (caller)
                                         (break-thread caller)
                                         (await-end caller)))
                  "0x2"))

  (test-case "HTTP: a request broken while reading its body leaves the next one alone"
    (check-equal? (interrupted-request (lambda (caller)
                                         (break-thread caller)
                                         (await-end caller))
                                       held-body)
                  "0x2"))

  (test-case "HTTP: a request killed mid-exchange does not block the next"
    (check-equal? (interrupted-request kill-thread) "0x2"))

  (test-case "HTTP: a request killed while reading its body does not block the next"
    (check-equal? (interrupted-request kill-thread held-body) "0x2"))

  ;; The first two replies wait for each other, so two requests overlap.
  (define (check-shared-provider #:tls? [tls? #f] #:connect [connect url->http-provider])
    (define (questions t)
      (for/list ([i (in-range 5)]) (format "~a.~a" t i)))
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (append (make-list 2 (held arrived release echo)) (make-list 38 echo))
     #:tls? tls?
     #:connect (lambda (url) (connect url #:max-connections 4))
     (lambda (p seen)
       (define answers (make-vector 8 #f))
       (define askers
         (for/list ([t (in-range 8)])
           (thread (lambda ()
                     (vector-set! answers t
                                  (for/list ([q (in-list (questions t))])
                                    (with-handlers ([exn:fail:web3? exn-message])
                                      (rpc-call "echo" (list q) #:provider p))))))))
       (check-equal? (for/list ([_ (in-range 2)]) (and (sync/timeout 5 arrived) #t)) '(#t #t))
       (semaphore-post release)
       (semaphore-post release)
       (for-each await-end askers)
       (check-equal? (vector->list answers) (map questions (range 8)))
       (define-values (requests connections) (seen))
       (check-equal? (length requests) 40)
       (check-true (<= 2 connections 4))
       (check-false (check-duplicates (map (lambda (r) (hash-ref r 'id)) requests))))))

  (test-case "HTTP: threads sharing a provider each get their own answer, on 2 to 4 connections"
    (check-shared-provider))

  (define (roots->sources roots)
    (match roots
      ['none '()]
      ['test-pem (list test-pem)]))

  (define (client-context roots host-names)
    (define context (ssl-make-client-context 'auto))
    (define sources (roots->sources roots))
    (for ([source (in-list sources)])
      (ssl-load-verify-source! context source))
    (ssl-set-verify! context (pair? sources))
    (ssl-set-verify-hostname! context (eq? host-names 'checked))
    context)

  (define (connector spec)
    (match spec
      [`(default ,roots)
       (lambda (url #:max-connections [max-connections 10])
         (parameterize ([ssl-default-verify-sources (roots->sources roots)])
           (url->http-provider url #:max-connections max-connections)))]
      [`(explicit ,roots ,host-names)
       (lambda (url #:max-connections [max-connections 10])
         (url->http-provider url
                             #:ssl-context (client-context roots host-names)
                             #:max-connections max-connections))]))

  (define refusal-texts
    (hash 'chain #rx"certificate verify failed"
          'host-name #rx"certificate verify failed|certificate not valid for hostname"))

  (define (refused p [refusal 'chain])
    (define e (failed-call p))
    (check-pred exn:fail:web3:transport? e)
    (check-eq? (exn:fail:web3:transport-stage e) 'tls)
    (check-regexp-match #px"^eth_chainId: TLS handshake with 127[.]0[.]0[.]1:[0-9]+ failed: "
                        (exn-message e))
    (check-regexp-match (hash-ref refusal-texts refusal) (exn-message e))
    e)

  (define ((check-refuses refusal) p seen)
    (refused p refusal)
    (define-values (requests _connections) (seen))
    (check-equal? requests '()))

  (define (check-accepts p _seen)
    (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x7a69"))

  (define outcome-checks
    (hash 'accepts check-accepts
          'refuses/chain (check-refuses 'chain)
          'refuses/host-name (check-refuses 'host-name)))

  (test-case "HTTPS: which contexts accept a self-signed node"
    (for ([row (in-list '(("no trusted roots" (default none) refuses/chain)
                          ("the node's certificate trusted, its host name wrong"
                           (default test-pem) refuses/host-name)
                          ("a context trusting the certificate, host names unchecked"
                           (explicit test-pem unchecked) accepts)
                          ("a context trusting the certificate, host names checked"
                           (explicit test-pem checked) refuses/host-name)
                          ("a context that checks nothing" (explicit none unchecked) accepts)))])
      (match-define (list name spec outcome) row)
      (test-case name
        (call-with-canned-node
         (list (result-body 1 "0x7a69"))
         #:tls? #t
         #:connect (connector spec)
         (hash-ref outcome-checks outcome)))))

  (test-case "HTTPS: a context the caller changes applies to the next connection"
    (define context (ssl-make-client-context 'auto))
    (ssl-set-verify! context #t)
    (call-with-canned-node
     (list (result-body 2 "0x7a69"))
     #:tls? #t
     #:connect (lambda (url) (url->http-provider url #:ssl-context context))
     (lambda (p seen)
       (refused p)
       (ssl-load-verify-source! context test-pem)
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x7a69")
       (define-values (requests connections) (seen))
       (check-equal? (list (length requests) connections) '(1 2)))))

  (test-case "HTTPS: every connection uses the provider's context"
    (define closed (make-semaphore))
    (call-with-canned-node
     (list (result-body 1 "0x1") (closing (result-body 2 "0x2") closed) (result-body 3 "0x3"))
     #:tls? #t
     #:connect (connector '(explicit test-pem unchecked))
     (lambda (p seen)
       (check-equal? (rpc-call "eth_blockNumber" '() #:provider p) "0x1")
       (provider-close p)
       (check-equal? (rpc-call "eth_blockNumber" '() #:provider p) "0x2")
       (sync closed)
       (check-equal? (rpc-call "eth_blockNumber" '() #:provider p) "0x3")
       (define-values (requests connections) (seen))
       (check-equal? (list (length requests) connections) '(3 3))))
    (call-with-canned-node
     '()
     #:tls? #t
     #:connect (connector '(default none))
     (lambda (p seen)
       (refused p)
       (refused p)
       (provider-close p)
       (refused p)
       (define-values (requests connections) (seen))
       (check-equal? (list (length requests) connections) '(0 3)))))

  (test-case "HTTPS: a refused handshake names the host and port, not the URL"
    (call-with-canned-node
     '()
     #:tls? #t
     #:connect (connector '(default none))
     #:path "/v3/s3cr3t-key?apikey=hunter2"
     (lambda (p _seen)
       (define message (exn-message (refused p)))
       (match-define (list _ port) (regexp-match #px":([0-9]+)/" (http-provider-url p)))
       (check-true (string-contains? message (format "127.0.0.1:~a" port)))
       (check-false (string-contains? message "s3cr3t-key"))
       (check-false (string-contains? message "hunter2")))))

  (test-case "HTTPS: after a refused handshake the node sees the connection end"
    (define ended (make-semaphore))
    (call-with-canned-node
     '()
     #:tls? #t
     #:connect (connector '(default none))
     #:refused ended
     (lambda (p _seen)
       (refused p)
       (check-not-false (sync/timeout 5 ended)))))

  (test-case "HTTPS: a request broken during the handshake raises the break, and the node sees the connection end"
    (define server (make-custodian))
    (define accepted (make-semaphore))
    (define ended (make-semaphore))
    (define port
      (parameterize ([current-custodian server])
        (define listener (tcp-listen 0 4 #t "127.0.0.1"))
        (thread (lambda ()
                  (define-values (in _out) (tcp-accept listener))
                  (semaphore-post accepted)
                  (with-handlers ([exn:fail? void])
                    (let drain () (unless (eof-object? (read-byte in)) (drain))))
                  (semaphore-post ended)))
        (define-values (_host port _rhost _rport) (tcp-addresses listener #t))
        port))
    (define p ((connector '(explicit none unchecked)) (format "https://127.0.0.1:~a/" port)))
    (define outcome #f)
    (define caller
      (thread (lambda ()
                (set! outcome (with-handlers ([exn:break? values])
                                (rpc-call "eth_chainId" '() #:provider p))))))
    (sync accepted)
    (sync (system-idle-evt))
    (break-thread caller)
    (within 5 (lambda () (await-end caller)))
    (check-pred exn:break? outcome)
    (check-not-false (sync/timeout 5 ended))
    (custodian-shutdown-all server)
    (provider-close p))

  (test-case "HTTPS: a refused TCP connect is not a TLS failure"
    (define listener (tcp-listen 0 4 #t "127.0.0.1"))
    (define-values (_host port _rhost _rport) (tcp-addresses listener #t))
    (tcp-close listener)
    (define p ((connector '(explicit none unchecked)) (format "https://127.0.0.1:~a/" port)))
    (define e (failed-call p))
    (check-pred exn:fail:web3:transport? e)
    (check-eq? (exn:fail:web3:transport-stage e) 'connect)
    (check-regexp-match #rx"^eth_chainId: tcp-connect" (exn-message e))
    (check-false (regexp-match? #rx"TLS handshake" (exn-message e))))

  (test-case "HTTPS: an answer cut short is exn:fail:web3:transport, and a whole one is read"
    (call-with-canned-node
     (list (raw #"HTTP/1.1 200 OK\r\nContent-Length: 60\r\n\r\n{\"jso") (echo-id "0x2"))
     #:tls? #t
     #:connect (lambda (url)
                 (url->http-provider url
                                     #:ssl-context (client-context 'test-pem 'unchecked)
                                     #:retry #f))
     (lambda (p seen)
       (check-cut p (failed-call p) 'body)
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x2")
       (define-values (requests connections) (seen))
       (check-equal? (list (length requests) connections) '(2 2)))))

  (test-case "HTTPS: a trusting context serves concurrent callers"
    (check-shared-provider #:tls? #t #:connect (connector '(explicit test-pem unchecked)))))
