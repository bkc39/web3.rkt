#lang racket/base

;; The HTTP provider's deadline against canned-node.rkt's node: one per
;; request, over the wait for a slot, connecting, the handshake, writing
;; and reading.

(module+ test
  (require openssl
           racket/list
           racket/match
           racket/tcp
           rackunit
           web3
           (only-in web3/private/http exn:fail:exchange-stage http-exchange! open-connection)
           "canned-node.rkt"
           (only-in "util.rkt" check-blames-here raised))

  (define trusting
    (let ([context (ssl-make-client-context 'auto)])
      (ssl-load-verify-source! context test-pem)
      (ssl-set-verify! context #t)
      context))

  (define ((timed seconds #:slots [slots 10] #:tls? [tls? #f]) url)
    (if tls?
        (url->http-provider url #:timeout seconds #:max-connections slots #:ssl-context trusting)
        (url->http-provider url #:timeout seconds #:max-connections slots)))

  (define (counts seen)
    (define-values (requests connections) (seen))
    (list (length requests) connections))

  (define (methods seen)
    (define-values (requests _connections) (seen))
    (map (lambda (r) (hash-ref r 'method)) requests))

  (define (timeout-fields e)
    (match e
      [(exn:fail:web3:timeout _ _ method host port stage _ seconds)
       (list method host port stage seconds)]
      [_ e]))

  ;; The outcome of `thunk` in a thread of its own, or #f while it runs.
  (define (start thunk)
    (define outcome (box #f))
    (values (thread (lambda () (set-box! outcome (with-handlers ([(lambda (_) #t) values]) (thunk)))))
            outcome))

  (define (outcome-of t outcome)
    (await-end t)
    (unbox outcome))

  ;; The failure of a call to `p`, checked to come within 1 s after its
  ;; `seconds` have passed.
  (define (failed-on-time p seconds)
    (define start (current-inexact-monotonic-milliseconds))
    (define e (failed-call p))
    (define elapsed (/ (- (current-inexact-monotonic-milliseconds) start) 1000.0))
    (check-true (<= seconds elapsed (+ seconds 1)) (format "raised after ~a s" elapsed))
    e)

  (test-case "T1: a node that never answers gives a timeout at response, and the next request a new connection"
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list (held arrived release echo) echo)
     #:connect (timed 0.2)
     (lambda (p seen)
       (define e (failed-on-time p 0.2))
       (check-pred exn:fail:web3:transport? e)
       (check-equal? (timeout-fields e) (list "eth_chainId" "127.0.0.1" (node-port p) 'response 0.2))
       (check-equal? (exn-message e) (format "eth_chainId: ~a did not answer within 0.2 s" (where p)))
       (semaphore-post release)
       (check-equal? (rpc-call "echo" '("next") #:provider p) "next")
       (check-equal? (counts seen) '(2 2)))))

  (test-case "T2: a body that stalls halfway gives a timeout at body"
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list (held-body arrived release (result-body 1 "0x1")))
     #:connect (timed 0.2)
     (lambda (p _seen)
       (define e (failed-call p))
       (check-equal? (timeout-fields e) (list "eth_chainId" "127.0.0.1" (node-port p) 'body 0.2))
       (semaphore-post release))))

  (test-case "T3: the deadline covers the whole body, not each read"
    (define finished (box #f))
    (call-with-canned-node
     (list (dripping 0.05 finished (result-body 1 (make-string 30 #\a))))
     #:connect (timed 0.3)
     (lambda (p _seen)
       (define e (failed-call p))
       (check-false (unbox finished) "raised before the node finished the body")
       (check-equal? (timeout-fields e) (list "eth_chainId" "127.0.0.1" (node-port p) 'body 0.3)))))

  (test-case "T4: a node that accepts and never speaks TLS gives a timeout at tls"
    (define release (make-semaphore))
    (call-with-canned-node
     (list echo)
     #:tls? #t
     #:connect (timed 0.2 #:tls? #t)
     #:accepted (lambda () (sync release))
     (lambda (p seen)
       (define e (failed-call p))
       (check-equal? (timeout-fields e) (list "eth_chainId" "127.0.0.1" (node-port p) 'tls 0.2))
       (check-equal? (exn-message e) (format "eth_chainId: could not connect to ~a within 0.2 s" (where p)))
       (semaphore-post release)
       (check-equal? (counts seen) '(0 1)))))

  ;; A holder's own deadline closes its connection, but a suspended holder
  ;; keeps its slot until it resumes.
  (test-case "T5: with the one slot held, the next request times out at pool"
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list (held arrived release echo) echo)
     #:connect (timed 0.2 #:slots 1)
     (lambda (p seen)
       (define-values (holder outcome) (start (lambda () (rpc-call "echo" '("held") #:provider p))))
       (sync arrived)
       (thread-suspend holder)
       (define e (failed-on-time p 0.2))
       (check-equal? (timeout-fields e) (list "eth_chainId" "127.0.0.1" (node-port p) 'pool 0.2))
       (check-equal? (exn-message e)
                     (format "eth_chainId: no connection to ~a was free within 0.2 s" (where p)))
       (check-equal? (counts seen) '(1 1))
       (semaphore-post release)
       (thread-resume holder)
       (check-pred exn:fail:web3:timeout? (outcome-of holder outcome)))))

  (test-case "T6: with #:timeout #f or +inf.0, a request held 0.5 s is answered after release"
    (for ([timeout (in-list '(#f +inf.0))])
      (define arrived (make-semaphore))
      (define release (make-semaphore))
      (call-with-canned-node
       (list (held arrived release echo))
       #:connect (timed timeout)
       (lambda (p _seen)
         (define-values (t outcome) (start (lambda () (rpc-call "echo" '("a") #:provider p))))
         (sync arrived)
         (sleep 0.5)
         (check-false (unbox outcome) (format "~a: still waiting" timeout))
         (semaphore-post release)
         (check-equal? (outcome-of t outcome) "a" (format "~a" timeout))))))

  (test-case "T7: a #:timeout of 0, -1 or +nan.0 is the caller's error"
    (check-blames-here (url->http-provider "http://127.0.0.1:1/" #:timeout 0))
    (check-blames-here (url->http-provider "http://127.0.0.1:1/" #:timeout -1))
    (check-blames-here (url->http-provider "http://127.0.0.1:1/" #:timeout +nan.0)))

  ;; A listener that never accepts, its backlog filled: the next connect
  ;; hangs.  #f where the system completes or refuses it anyway.
  (define (hanging-port)
    (define listener (tcp-listen 0 1 #t "127.0.0.1"))
    (define-values (_host port _rhost _rport) (tcp-addresses listener #t))
    (let fill ([n 0])
      (define connecting (thread (lambda () (with-handlers ([exn:fail? void]) (tcp-connect "127.0.0.1" port)))))
      (cond
        [(not (sync/timeout 0.5 connecting))
         (kill-thread connecting)
         (values listener port)]
        [(< n 8) (fill (add1 n))]
        [else
         (tcp-close listener)
         (values #f #f)])))

  (test-case "a connect that hangs times out at connect"
    (define custodian (make-custodian))
    (parameterize ([current-custodian custodian])
      (define-values (listener port) (hanging-port))
      (cond
        [(not port) (printf "skipped: connects to a full backlog do not hang here\n")]
        [else
         (define p (url->http-provider (format "http://127.0.0.1:~a/" port) #:timeout 0.3))
         (define e (within 5 (lambda () (failed-call p))))
         (check-equal? (timeout-fields e) (list "eth_chainId" "127.0.0.1" port 'connect 0.3))
         (check-equal? (exn-message e)
                       (format "eth_chainId: could not connect to 127.0.0.1:~a within 0.3 s" port))
         (provider-close p)]))
    (custodian-shutdown-all custodian))

  (test-case "a request whose write blocks times out at request"
    (define reached (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list echo)
     #:connect (timed 0.3)
     #:serving (lambda () (semaphore-post reached) (sync release))
     (lambda (p _seen)
       (define e (raised (lambda ()
                           (rpc-call "echo" (make-list (* 256 1024) (make-string 64 #\a)) #:provider p))))
       (check-equal? (timeout-fields e) (list "echo" "127.0.0.1" (node-port p) 'request 0.3))
       (semaphore-post release))))

  (test-case "a 1xx line with no space after its code is not HTTP, even with the answer behind it"
    (for ([timeout (in-list '(1 #f))])
      (call-with-canned-node
       (list (headed #"HTTP/1.1 100\r\n\r\n" #f (echo-id "0x1")))
       #:connect (timed timeout)
       (lambda (p _seen)
         (define e (within 5 (lambda () (failed-call p))))
         (check-equal? (exn-message e) (format "eth_chainId: the answer from ~a is not HTTP" (where p))
                       (format "~a" timeout))))))

  (test-case "a caller killed while connecting sends nothing once the connection completes"
    (define connecting (make-semaphore))
    (define handshake (make-semaphore))
    (define owner (make-custodian))
    (call-with-canned-node
     (list echo)
     #:tls? #t
     #:connect (lambda (url)
                 (parameterize ([current-custodian owner])
                   ((timed #f #:tls? #t) url)))
     #:accepted (lambda () (semaphore-post connecting) (sync handshake))
     (lambda (p seen)
       (define-values (caller _outcome) (start (lambda () (rpc-call "echo" '("a") #:provider p))))
       (sync connecting)
       (kill-thread caller)
       (semaphore-post handshake)
       (sleep 0.3)
       (check-equal? (counts seen) '(0 1))
       (provider-close p)
       (check-equal? (managed-threads owner) 0)
       (check-equal? (open-ports owner) 0))))

  (test-case "a request ending as the deadline passes is answered or times out, nothing else"
    (define (late request)
      (sleep 0.1)
      (echo request))
    (call-with-canned-node
     (make-list 30 late)
     #:connect (timed 0.1)
     (lambda (p _seen)
       (for ([i (in-range 30)])
         (define outcome
           (with-handlers ([exn:fail? values])
             (rpc-call "echo" (list (format "q~a" i)) #:provider p)))
         (check-true (or (equal? outcome (format "q~a" i)) (exn:fail:web3:timeout? outcome))
                     (format "~a" (if (exn? outcome) (exn-message outcome) outcome)))))))

  (test-case "under timeouts, kills and breaks, no thread stays with an idle connection and all ports close"
    (define owner (make-custodian))
    (define (slow-echo request)
      (sleep (* 0.01 (random 8)))
      (echo request))
    (call-with-canned-node
     (make-list 400 slow-echo)
     #:connect (lambda (url)
                 (parameterize ([current-custodian owner])
                   ((timed 0.04 #:slots 3) url)))
     (lambda (p _seen)
       (define most
         (most-open-ports
          owner
          (lambda ()
            (define askers
              (for/list ([t (in-range 30)])
                (breakable-thread
                 (lambda ()
                   (for ([i (in-range 4)])
                     (with-handlers ([exn:fail:web3? void])
                       (rpc-call "echo" (list (format "~a.~a" t i)) #:provider p)))))))
            (for ([t (in-list (shuffle askers))]
                  [i (in-range 10)])
              (sleep (* 0.01 (random 4)))
              (if (even? i) (kill-thread t) (break-thread t)))
            (for-each await-end askers))))
       (check-true (<= most 6) (format "at most 3 connections, saw ~a ports" most))
       (sleep 0.1)
       (sync (system-idle-evt))
       (check-equal? (managed-threads owner) 0)
       (provider-close p)
       (check-equal? (open-ports owner) 0)
       (check-equal? (managed-threads owner) 0))))

  (test-case "a connection closed before the request is written fails at connect"
    (for ([tls? (in-list '(#f #t))])
      (call-with-canned-node
       (list echo)
       #:tls? tls?
       (lambda (p _seen)
         (define custodian (make-custodian))
         (parameterize ([current-custodian custodian])
           (define c (open-connection "127.0.0.1" (node-port p) (and tls? trusting)))
           (custodian-shutdown-all custodian)
           (define e (raised (lambda () (http-exchange! c "/" '() #"{}"))))
           (check-eq? (exn:fail:exchange-stage e) 'connect (format "TLS: ~a" tls?)))))))

  (test-case "opening a connection under a custodian already shut down fails at connect"
    (define custodian (make-custodian))
    (custodian-shutdown-all custodian)
    (define e
      (parameterize ([current-custodian custodian])
        (raised (lambda () (open-connection "127.0.0.1" 1 #f)))))
    (check-eq? (exn:fail:exchange-stage e) 'connect))

  (test-case "requests cut short by their deadlines log no errors"
    (define errors (make-log-receiver (current-logger) 'error))
    (for ([timeout (in-list '(1e-9 0.0003 0.001 0.002))])
      (call-with-canned-node
       (make-list 200 echo)
       #:connect (timed timeout #:slots 2)
       (lambda (p _seen)
         (for ([_ (in-range 100)])
           (with-handlers ([exn:fail:web3? void])
             (rpc-call "echo" '("x") #:provider p))))))
    (define (logged)
      (match (sync/timeout 0 errors)
        [(vector _level message _data _topic) (cons message (logged))]
        [#f '()]))
    (check-equal? (filter (lambda (m) (regexp-match? #rx"custodian" m)) (logged)) '())))
