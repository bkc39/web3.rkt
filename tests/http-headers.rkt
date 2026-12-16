#lang racket/base

;; The HTTP provider's headers, URL credentials and certificate authority files.

(module+ test
  (require (only-in net/base64 base64-encode)
           racket/file
           racket/match
           racket/runtime-path
           racket/string
           racket/tcp
           (only-in net/http-client http-conn http-conn-open! http-conn-send!)
           (only-in openssl ssl-make-client-context ssl-set-verify!)
           (only-in racket/contract exn:fail:contract:blame?)
           rackunit
           web3
           (only-in web3/private/http-options ca-file->ssl-context request-header-lines)
           "canned-node.rkt"
           (only-in "util.rkt" raised))

  (define-runtime-path certs "certs")

  (define ca-pem (build-path certs "ca.pem"))
  (define ca-dir (build-path certs "ca-dir"))
  (define node-certificate
    (list (build-path certs "node.pem") (build-path certs "node-test-key.pem")))
  (define self-signed-certificate
    (list (build-path certs "self-signed.pem") (build-path certs "self-signed-test-key.pem")))

  (define (with-user-info url user-info)
    (string-replace url "://" (string-append "://" user-info "@") #:all? #f))

  (define (header-lines heads name)
    (for*/list ([head (in-list heads)]
                [line (in-list head)]
                #:when (regexp-match? (pregexp (string-append "^(?i:" (regexp-quote name) "):"))
                                      line))
      line))

  (define (basic credentials)
    (string-append "Authorization: Basic "
                   (bytes->string/latin-1 (base64-encode credentials #""))))

  (define (send-once connect)
    (define heads (box '()))
    (call-with-canned-node
     (list (result-body 1 "0x7a69"))
     #:connect connect
     #:heads heads
     (lambda (p _seen)
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x7a69")))
    (unbox heads))

  (test-case "HTTP headers: the node sees each header from #:headers"
    (define headers (hash "X-Api-Key" "k3y" "x-trace" " a b\tc ~!" "X-Empty" ""))
    (define heads (send-once (lambda (url) (url->http-provider url #:headers headers))))
    (for ([(name value) (in-hash headers)])
      (check-equal? (header-lines heads name) (list (format "~a: ~a" name value)) name))
    (check-equal? (header-lines heads "Authorization") '()))

  (test-case "HTTP headers: one Content-Type and one User-Agent, the caller's"
    (for ([row (in-list `((,(hash "content-type" "application/json; charset=utf-8"
                                  "User-Agent" "probe/1")
                           ("content-type: application/json; charset=utf-8")
                           ("User-Agent: probe/1"))
                          (,(hash "User-Agent" "") ("Content-Type: application/json")
                                                   ("User-Agent: "))))])
      (match-define (list headers content-type user-agent) row)
      (define heads (send-once (lambda (url) (url->http-provider url #:headers headers))))
      (check-equal? (header-lines heads "Content-Type") content-type)
      (check-equal? (header-lines heads "User-Agent") user-agent))
    (define heads (send-once url->http-provider))
    (check-equal? (header-lines heads "Content-Type") '("Content-Type: application/json"))
    (check-match (header-lines heads "User-Agent") (list (pregexp #px"^User-Agent: Racket/"))))

  (test-case "HTTP credentials: the URL's user-info is sent as Basic credentials"
    (for ([row (in-list `(("al%40ce:p%3Ass" #"al@ce:p:ss")
                          ("user" #"user:")
                          ("user:" #"user:")
                          (":pass" #":pass")
                          ("user:pa:ss" #"user:pa:ss")
                          ("%C3%BCser:p%C3%A4ss" ,(string->bytes/utf-8 "\u00fcser:p\u00e4ss"))
                          ("user:p%40ss%3A" #"user:p@ss:")
                          ("us%25er:p%2F%3F%23" #"us%er:p/?#")
                          ("u:%FF%0D%0A" #"u:\377\r\n")))])
      (match-define (list user-info credentials) row)
      (define heads
        (send-once (lambda (url)
                     (url->http-provider (with-user-info url user-info)
                                         #:headers (hash "X-Other" "1")))))
      (check-equal? (header-lines heads "Authorization") (list (basic credentials)) user-info)))

  (test-case "HTTP credentials: an Authorization header is sent as given when the URL has none"
    (define heads
      (send-once (lambda (url)
                   (url->http-provider url #:headers (hash "authorization" "Bearer t0ken")))))
    (check-equal? (header-lines heads "Authorization") '("authorization: Bearer t0ken")))

  (define secret "v4lue-s3cret")
  (define secret-url "http://127.0.0.1:1/v3/url-s3cret?apikey=query-s3cret")

  (define (blames-here? e)
    (and (exn:fail:contract:blame? e)
         (regexp-match? #rx"blaming: [^\n]*tests/http-headers[.]rkt" (exn-message e))))

  (define (check-message e expected)
    (check-pred blames-here? e)
    (check-equal? (regexp-replace #rx"\n  blaming: [^\n]*$" (exn-message e) "") expected))

  (define (check-refused e reason secrets)
    (check-pred blames-here? e)
    (check-true (string-contains? (exn-message e) reason) (exn-message e))
    (for ([s (in-list secrets)])
      (check-false (string-contains? (exn-message e) s) s)))

  (define not-ascii
    (string-append "the value of header \"X-Key\" has a character other than printable ASCII, "
                   "a space or a tab"))

  (test-case "HTTP headers: each refusal names the header, never its value or the URL"
    (for ([row (in-list
                `(,@(for/list ([bad (in-list '("\r\nX-Evil: 1" "\r" "\n" "\u0000" "\u0001" "\u007f"
                                               "\u00e9" "\u20ac"))])
                      (list (hash "X-Key" (string-append secret bad)) not-ascii))
                  (,(hash "User-Agent" "caf\u00e9")
                   ,(string-append "the value of header \"User-Agent\" has a character other than "
                                   "printable ASCII, a space or a tab"))
                  (,(hash "X-Key" secret "x-key" secret) "is given twice, ignoring case")
                  (,(hash "host" secret) "header \"host\" is the provider's own")
                  (,(hash "Content-Length" secret)
                   "header \"Content-Length\" is the provider's own")
                  (,(hash "TRANSFER-ENCODING" secret)
                   "header \"TRANSFER-ENCODING\" is the provider's own")
                  (,(hash "Connection" secret) "header \"Connection\" is the provider's own")
                  (,(hash "Accept-Encoding" secret)
                   "header \"Accept-Encoding\" is the provider's own")
                  (,(hash "X Key" secret) "a header name is not an HTTP token")
                  (,(hash (string-append "Authorization: Bearer " secret) "x")
                   "a header name is not an HTTP token")
                  (,(hash "" secret) "a header name is not an HTTP token")
                  (,(hash "X-Key" 42) "the value of header \"X-Key\" is not a string")
                  (,(hash 'X-Key secret) "a header name is not a string")
                  (,(make-hash (list (cons "X-Key" secret))) "not an immutable hash table")
                  (,(list (cons "X-Key" secret)) "not an immutable hash table")))])
      (match-define (list headers reason) row)
      (check-refused (raised (lambda () (url->http-provider secret-url #:headers headers)))
                     reason
                     (list secret "url-s3cret" "query-s3cret"))))

  (test-case "HTTP headers: Authorization is refused when the URL carries credentials"
    (for ([user-info (in-list '("us3r:pa55w0rd" "us3r" "us3r:"))])
      (define e
        (raised (lambda ()
                  (url->http-provider (with-user-info secret-url user-info)
                                      #:headers (hash "Authorization" secret)))))
      (check-refused e "header \"Authorization\" is given and the URL carries credentials"
                     (list secret "us3r" "pa55w0rd" "url-s3cret"))))

  (test-case "HTTP headers: a refusal's whole message"
    (check-message
     (raised (lambda ()
               (url->http-provider secret-url
                                   #:headers (hash "X-Key" (string-append secret "\n")))))
     (string-append "url->http-provider: not request headers: " not-ascii "\n"
                    "  argument: #:headers\n"
                    "  given: a hash table")))

  (test-case "HTTP URLs: a URL not http or https, with no host or unparsed, is refused unseen"
    (define encode "it has a character that must be percent-encoded")
    (define not-host "its host is not a host name or address")
    (for ([row (in-list `(("ftp://127.0.0.1/s3cr3t" "its scheme is neither http nor https")
                          ("s3cr3t" "its scheme is neither http nor https")
                          ("http:///s3cr3t" "it has no host")
                          ("http:s3cr3t" "it has no host")
                          ("http://h:notaport/s3cr3t" "not a URL")
                          ("http://h:1:2/s3cr3t" "not a URL")
                          ("http://127.0.0.1:0/s3cr3t" "its port is not between 1 and 65535")
                          ("http://127.0.0.1:65536/s3cr3t" "its port is not between 1 and 65535")
                          ("http://127.0.0.1:1/s3cr3t HTTP/1.1\r\nX-Injected: 1" ,encode)
                          ("http://127.0.0.1:1/s3cr3t\n" ,encode)
                          ("http://127.0.0.1:1/s3cr3t x" ,encode)
                          ("http://127.0.0.1:1/s3cr3t\u0001" ,encode)
                          ("http://127.0.0.1:1/s3cr3t\u007f" ,encode)
                          ("http://127.0.0.1:1/s3cr3t\u00e9" ,encode)
                          ("http://\u00fcser:s3cr3t@127.0.0.1:1/" ,encode)
                          ("http://us3r:s3cr3t@w0rd@127.0.0.1:1/" ,not-host)
                          ("http://s3cr3t!/" ,not-host)
                          ("http://[s3cr3t]:1/" ,not-host)
                          ("http://u%3As3cr3t:p@127.0.0.1:1/" "its user name contains a colon")
                          (42 "not a string")))])
      (match-define (list url reason) row)
      (check-refused (raised (lambda () (url->http-provider url))) reason '("s3cr3t"))
      (define e
        (raised (lambda ()
                  (url->http-provider url
                                      #:headers (hash "Authorization" "x")
                                      #:ssl-context (ssl-make-client-context)
                                      #:ca-file "ca.pem"))))
      (check-refused e reason '("s3cr3t"))
      (check-regexp-match #rx"\n  argument: 1st\n" (exn-message e)))
    (check-message (raised (lambda () (url->http-provider "ftp://h/s3cr3t")))
                   (string-append "url->http-provider: not an http or https URL: "
                                  "its scheme is neither http nor https\n"
                                  "  argument: 1st\n"
                                  "  given: a string of 14 characters")))

  (test-case "HTTP URLs: no refusal of url->http-provider's arguments shows the URL or a header"
    (define url (with-user-info secret-url "us3r:pa55w0rd"))
    (define https (string-replace url "http:" "https:"))
    (define headers (hash "X-Api-Key" secret))
    (for ([call (in-list
                 (list (lambda () (url->http-provider url #:headers headers #:timeout -1))
                       (lambda () (url->http-provider url #:headers headers #:max-connections 0))
                       (lambda () (url->http-provider url #:headers headers
                                                      #:ssl-context (ssl-make-client-context)))
                       (lambda () (url->http-provider https #:headers headers #:ssl-context secret))
                       (lambda () (url->http-provider https #:headers headers #:ca-file 42))
                       (lambda () (url->http-provider url #:header headers))
                       (lambda () (url->http-provider "http://us3r:pa55@w0rd@127.0.0.1:1/"
                                                      #:headers headers))
                       (lambda () (url->http-provider url headers))
                       (lambda () (url->http-provider #:headers headers))
                       (lambda () (keyword-apply url->http-provider '(#:headerz) (list headers)
                                                 (list url)))))])
      (define e (raised call))
      (check-pred blames-here? e)
      (for ([s (in-list (list secret "us3r" "pa55" "w0rd" "url-s3cret" "query-s3cret"))])
        (check-false (string-contains? (exn-message e) s) (exn-message e)))))

  (test-case "HTTP URLs: an unknown keyword's whole message"
    (define message
      (exn-message (raised (lambda () (url->http-provider secret-url #:header (hash))))))
    (check-regexp-match
     (pregexp (string-append "^url->http-provider: contract violation\n"
                             "  expected: keywords #:ca-file, #:headers, #:max-connections, "
                             "#:retry, #:ssl-context, #:timeout\n"
                             "  given: keyword #:header\n"))
     message))

  (define (request-lines heads)
    (for/list ([head (in-list heads)])
      (car head)))

  (test-case "HTTP URLs: the request target is the path and query, never the fragment"
    (for ([row (in-list '(("" "/")
                          ("/" "/")
                          ("/v3/k3y" "/v3/k3y")
                          ("?apikey=k3y" "/?apikey=k3y")
                          ("/rpc?apikey=k3y#frag" "/rpc?apikey=k3y")
                          ("#frag" "/")
                          ("/a%20b" "/a%20b")))])
      (match-define (list path target) row)
      (define heads (box '()))
      (call-with-canned-node
       (list (result-body 1 "0x7a69"))
       #:path path
       #:heads heads
       (lambda (p _seen) (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x7a69")))
      (check-equal? (request-lines (unbox heads)) (list (format "POST ~a HTTP/1.1" target)) path)))

  (define (ipv6-loopback?)
    (with-handlers ([exn:fail:network? (lambda (_) #f)])
      (tcp-close (tcp-listen 0 1 #t "::1"))
      #t))

  (test-case "HTTP URLs: one Host line, an IPv6 address in brackets"
    (for ([address (in-list (if (ipv6-loopback?) '("127.0.0.1" "::1") '("127.0.0.1")))])
      (define heads (box '()))
      (define port
        (call-with-canned-node
         (list (result-body 1 "0x7a69"))
         #:address address
         #:heads heads
         (lambda (p _seen)
           (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x7a69")
           (node-port p))))
      (define host (if (equal? address "::1") "[::1]" address))
      (check-equal? (header-lines (unbox heads) "Host") (list (format "Host: ~a:~a" host port)))))

  ;; The Host line net/http-client writes when it is given none.
  (define (client-host-line host port https?)
    (define-values (in out) (make-pipe))
    (define conn (http-conn))
    (http-conn-open! conn host #:port port #:ssl? (list https? (open-input-bytes #"") out void))
    (http-conn-send! conn "/" #:method #"POST" #:data #"")
    (close-output-port out)
    (for/first ([line (in-lines in 'return-linefeed)]
                #:when (regexp-match? #rx"^Host:" line))
      line))

  (test-case "HTTP URLs: the Host line of a name or an IPv4 address is net/http-client's"
    (for* ([host (in-list '("node.example" "127.0.0.1"))]
           [scheme (in-list '("http" "https"))]
           [port (in-list '(#f 80 443 8545))])
      (define url (format "~a://~a~a/" scheme host (if port (format ":~a" port) "")))
      (define https? (equal? scheme "https"))
      (check-equal? (bytes->string/latin-1 (car (request-header-lines url (hash))))
                    (client-host-line host (or port (if https? 443 80)) https?)
                    url))
    (for ([row (in-list '(("http://[::1]/" "Host: [::1]")
                          ("https://[::1]:443/" "Host: [::1]")
                          ("http://[::1]:8545/" "Host: [::1]:8545")
                          ("https://[fe80::1]:80/" "Host: [fe80::1]:80")))])
      (match-define (list url line) row)
      (check-equal? (bytes->string/latin-1 (car (request-header-lines url (hash)))) line url)))

  (test-case "HTTP: a message names an IPv6 node in brackets"
    (define owner (make-custodian))
    (define p
      (parameterize ([current-custodian owner])
        (url->http-provider "http://[::1]:8545/")))
    (custodian-shutdown-all owner)
    (check-equal? (exn-message (raised (lambda () (rpc-call "eth_chainId" '() #:provider p))))
                  (string-append "eth_chainId: cannot connect to [::1]:8545: "
                                 "the provider's custodian is shut down")))

  (define user-info "us3r:pa55w0rd")
  (define header-secret "h3ader-s3cret")
  (define secrets
    (list "us3r" "pa55" "w0rd" header-secret "url-s3cret" "query-s3cret"
          (bytes->string/latin-1 (base64-encode #"us3r:pa55w0rd" #""))))

  (define (printed e)
    (define displayed (open-output-string))
    (parameterize ([current-error-port displayed])
      ((error-display-handler) (exn-message e) e))
    (append (list (exn-message e) (format "~v" e) (format "~s" e) (format "~e" e)
                  (get-output-string displayed))
            (match e
              [(exn:fail:web3:transport _ _ _ _ _ _ (? exn? cause)) (printed cause)]
              [_ '()])))

  (define (check-unseen texts)
    (for* ([text (in-list texts)]
           [s (in-list secrets)])
      (check-false (string-contains? text s) text)))

  ;; Runs `thunk`, returning what it printed to the error port or logged, and its exceptions.
  (define (watched thunk)
    (define receiver (make-log-receiver (current-logger) 'debug))
    (define errors (open-output-string))
    (define raised-list (parameterize ([current-error-port errors]) (thunk)))
    (define logged
      (let drain ()
        (match (sync/timeout 0 receiver)
          [(vector _ message data _) (list* message (format "~s" data) (drain))]
          [#f '()])))
    (values (cons (get-output-string errors) logged) raised-list))

  (define (secret-provider url #:timeout [timeout 30] #:retry [retry (retry-policy)])
    (url->http-provider (with-user-info url user-info)
                        #:headers (hash "X-Api-Key" header-secret)
                        #:timeout timeout
                        #:retry retry))

  (test-case "HTTP credentials: no failure shows the password, a header value or the URL"
    (define-values (outputs failures)
      (watched
       (lambda ()
         (define closed-port
           (let ([listener (tcp-listen 0 4 #t "127.0.0.1")])
             (define-values (_host port _rhost _rport) (tcp-addresses listener #t))
             (tcp-close listener)
             port))
         (define refused
           (secret-provider (format "http://127.0.0.1:~a/v3/url-s3cret?apikey=query-s3cret"
                                    closed-port)))
         (define at-sign
           (url->http-provider (format "http://us3r:pa55%40w0rd@127.0.0.1:~a/" closed-port)))
         (define kinds
           (list (answer 429 (list (string-append "X-Echo: " header-secret)) "<p>no</p>")
                 (answer 200 '() "<p>not JSON-RPC</p>")
                 (lambda (r) (answer 500 '() (error-body (hash-ref r 'id) -32000 "limit")))
                 (lambda (r) (error-body (hash-ref r 'id) -32000 "limit"))
                 (result-body 999 "0x1")
                 (raw #"garbage\r\n\r\n")
                 (raw #"")
                 (raw #"HTTP/1.1 200 OK\r\nContent-Length: 99\r\n\r\n{\"x\"")
                 (held (make-semaphore) (make-semaphore) "never")))
         (define failures
           (call-with-canned-node
            kinds
            #:path "/v3/url-s3cret?apikey=query-s3cret"
            #:connect (lambda (url) (secret-provider url #:timeout 1 #:retry #f))
            (lambda (p _seen)
              (check-unseen (list (format "~v" p) (format "~s" p) (format "~a" p)))
              (for/list ([_ (in-list kinds)])
                (failed-call p)))))
         (define tls-failure
           (call-with-canned-node
            '()
            #:tls? #t
            #:path "/v3/url-s3cret?apikey=query-s3cret"
            #:connect secret-provider
            (lambda (p _seen) (failed-call p))))
         (list* (failed-call refused) (failed-call at-sign) tls-failure failures))))
    (check-equal? (map (lambda (e)
                         (cond
                           [(exn:fail:web3:timeout? e) 'timeout]
                           [(exn:fail:web3:transport? e) (exn:fail:web3:transport-stage e)]
                           [(exn:fail:web3:rpc:http? e) 'rpc:http]
                           [(exn:fail:web3:rpc? e) 'rpc]
                           [(exn:fail:web3:http? e) 'http]
                           [else 'web3]))
                       failures)
                  '(connect connect tls http web3 rpc:http rpc web3 web3 response body timeout))
    (check-equal? (exn:fail:web3:transport-host (cadr failures)) "127.0.0.1")
    (check-unseen outputs)
    (for ([e (in-list failures)])
      (check-unseen (printed e))))

  (test-case "HTTP credentials: the provider prints without its URL; http-provider-url gives it"
    (define url (with-user-info secret-url user-info))
    (define p (url->http-provider url #:headers (hash "X-Api-Key" header-secret)))
    (check-unseen (list (format "~v" p) (format "~s" p) (format "~a" p)))
    (check-equal? (http-provider-url p) url))

  (define (tls-outcome #:certificate [certificate node-certificate] connect)
    (call-with-canned-node
     (list (result-body 1 "0x7a69"))
     #:tls? #t
     #:certificate certificate
     #:connect connect
     (lambda (p seen)
       (with-handlers ([exn:fail:web3:transport?
                        (lambda (e)
                          (define-values (requests _connections) (seen))
                          (list (exn:fail:web3:transport-stage e) (length requests)))])
         (rpc-call "eth_chainId" '() #:provider p)))))

  (test-case "HTTPS: #:ca-file trusts the node its authority signed; the default context does not"
    (check-equal? (tls-outcome (lambda (url) (url->http-provider url #:ca-file ca-pem))) "0x7a69")
    (check-equal? (tls-outcome (lambda (url)
                                 (url->http-provider url #:ca-file (path->string ca-pem))))
                  "0x7a69")
    (check-equal? (tls-outcome (lambda (url) (url->http-provider url #:ca-file ca-dir))) "0x7a69")
    (check-equal? (tls-outcome url->http-provider) '(tls 0)))

  (test-case "HTTPS: #:ca-file trusts only that file, and checks the host name"
    (define other-host (list test-pem test-pem))
    (check-equal? (tls-outcome #:certificate other-host
                               (lambda (url) (url->http-provider url #:ca-file ca-pem)))
                  '(tls 0))
    (check-equal? (tls-outcome #:certificate other-host
                               (lambda (url) (url->http-provider url #:ca-file test-pem)))
                  '(tls 0))
    (check-equal? (tls-outcome #:certificate self-signed-certificate
                               (lambda (url) (url->http-provider url #:ca-file ca-pem)))
                  '(tls 0)))

  (test-case "HTTPS: #:ca-file's context is sealed"
    (check-pred exn:fail? (raised (lambda () (ssl-set-verify! (ca-file->ssl-context ca-pem) #f)))))

  ;; Root can read a file whatever its mode.
  (define (unreadable? path)
    (not (memq 'read (file-or-directory-permissions path))))

  (test-case "HTTPS: a certificate authority file that cannot be read is exn:fail:web3"
    (define scratch (make-temporary-directory "web3-ca-~a"))
    (define locked-pem (build-path scratch "locked.pem"))
    (define locked-dir (build-path scratch "locked"))
    (define not-pem (build-path scratch "not.pem"))
    (copy-file ca-pem locked-pem)
    (copy-directory/files ca-dir locked-dir)
    (display-to-file "not a certificate" not-pem)
    (dynamic-wind
     (lambda ()
       (file-or-directory-permissions locked-pem 0)
       (file-or-directory-permissions locked-dir 0))
     (lambda ()
       (for ([path (in-list (list* (build-path scratch "missing.pem")
                                   (build-path scratch "missing")
                                   not-pem
                                   (filter unreadable? (list locked-pem locked-dir))))])
         (define e (raised (lambda () (url->http-provider "https://127.0.0.1:1/" #:ca-file path))))
         (check-pred exn:fail:web3? e)
         (check-equal? (exn-message e)
                       (format "url->http-provider: cannot read the certificate authority file ~a"
                               path))))
     (lambda ()
       (file-or-directory-permissions locked-dir #o700)
       (delete-directory/files scratch))))

  (test-case "HTTPS: #:ca-file with #:ssl-context, or with an http URL, is refused"
    (check-message
     (raised (lambda ()
               (url->http-provider "https://127.0.0.1:1/"
                                   #:ssl-context (ssl-make-client-context)
                                   #:ca-file ca-pem)))
     (string-append "url->http-provider: not a certificate authority file: "
                    "given together with #:ssl-context\n"
                    "  argument: #:ca-file\n"
                    "  given: a path"))
    (check-refused (raised (lambda ()
                             (url->http-provider "http://127.0.0.1:1/" #:ca-file "ca.pem")))
                   "not a certificate authority file: given with an http URL"
                   '())
    (check-not-exn (lambda () (url->http-provider "http://127.0.0.1:1/" #:ca-file #f)))))
