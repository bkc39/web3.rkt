#lang racket/base

;; The HTTP provider's connection pool against canned-node.rkt's node:
;; requests from several threads, held, killed, broken and suspended.

(module+ test
  (require openssl
           racket/list
           racket/match
           rackunit
           web3
           (only-in (submod web3/private/retry internal) current-retry-sleep)
           "canned-node.rkt"
           (only-in "util.rkt" check-blames-here raised))

  (define ((pooled n) url)
    (url->http-provider url #:max-connections n))

  (define trusting
    (let ([context (ssl-make-client-context 'auto)])
      (ssl-load-verify-source! context test-pem)
      (ssl-set-verify! context #t)
      context))

  (define ((pooled/tls n) url)
    (url->http-provider url #:ssl-context trusting #:max-connections n))

  (define ((pooled-under custodian connect) url)
    (parameterize ([current-custodian custodian])
      (connect url)))

  ;; A thread asking `question`, and its outcome: the answer, the
  ;; exception or break it raised, or #f while it runs.
  (struct asker (thread outcome))

  (define (ask p question #:under [custodian (current-custodian)] #:method [method "echo"])
    (define outcome (box #f))
    (asker (thread (lambda ()
                     (set-box! outcome
                               (with-handlers ([(lambda (_) #t) values])
                                 (parameterize ([current-custodian custodian])
                                   (rpc-call method (list question) #:provider p))))))
           outcome))

  (define (answer-of a)
    (await-end (asker-thread a))
    (unbox (asker-outcome a)))

  (define (counts seen)
    (define-values (requests connections) (seen))
    (list (length requests) connections))

  (define (arrives? arrived)
    (and (sync/timeout 2 arrived) #t))

  ;; A held asker on its own connection: it has reached the node when this returns.
  (define (held-asker p arrived question)
    (define a (ask p question))
    (check-true (arrives? arrived) (format "~a reached the node" question))
    a)

  ;; A node whose first `n` replies each post `arrived`, then wait for a
  ;; release of their own before they echo; `later` follow.
  (define (call-with-held-requests n later proc #:connect [connect url->http-provider])
    (define arrived (make-semaphore))
    (define releases (for/list ([_ (in-range n)]) (make-semaphore)))
    (call-with-canned-node
     (append (for/list ([release (in-list releases)]) (held arrived release echo)) later)
     #:connect connect
     (lambda (p seen) (proc p seen arrived releases))))

  (test-case "with N slots, N held requests reach the node before any is released"
    (call-with-held-requests
     3 (list echo)
     #:connect (pooled 3)
     (lambda (p seen arrived releases)
       (define askers (for/list ([i (in-range 4)]) (ask p (format "q~a" i))))
       (check-equal? (for/list ([_ (in-range 3)]) (arrives? arrived)) '(#t #t #t))
       (sleep 0.3)
       (check-equal? (counts seen) '(3 3))
       (semaphore-post (first releases))
       (check-not-false (sync/timeout 2 (apply choice-evt (map asker-thread askers)))
                        "one answered")
       (for-each semaphore-post (rest releases))
       (check-equal? (map answer-of askers) '("q0" "q1" "q2" "q3"))
       (check-equal? (counts seen) '(4 3)))))

  (test-case "requests in a row from one thread use one connection"
    (call-with-canned-node
     (make-list 5 echo)
     (lambda (p seen)
       (for ([i (in-range 5)])
         (check-equal? (rpc-call "echo" (list (format "q~a" i)) #:provider p) (format "q~a" i)))
       (check-equal? (counts seen) '(5 1)))))

  (define (check-stopped-holder stop! check-stopped)
    (test-case "with 1 slot, the next request gets through on a new connection"
      (call-with-held-requests
       1 (list echo)
       #:connect (pooled 1)
       (lambda (p seen arrived releases)
         (define a (held-asker p arrived "a"))
         (stop! (asker-thread a))
         (check-stopped (answer-of a))
         (check-equal? (within 2 (lambda () (rpc-call "echo" '("next") #:provider p))) "next")
         (for-each semaphore-post releases)
         (check-equal? (counts seen) '(2 2)))))
    (test-case "with 2 slots, the other request in flight is unaffected"
      (call-with-held-requests
       2 (list echo)
       #:connect (pooled 2)
       (lambda (p seen arrived releases)
         (match-define (list release-a release-b) releases)
         (define a (held-asker p arrived "a"))
         (define b (held-asker p arrived "b"))
         (stop! (asker-thread a))
         (check-stopped (answer-of a))
         (semaphore-post release-b)
         (check-equal? (answer-of b) "b")
         (check-equal? (within 2 (lambda () (rpc-call "echo" '("next") #:provider p))) "next")
         (semaphore-post release-a)
         (check-equal? (counts seen) '(3 2))))))

  (test-case "a holder killed mid-exchange loses its slot"
    (check-stopped-holder kill-thread (lambda (outcome) (check-false outcome))))

  (test-case "a holder broken mid-exchange gets the break and loses its slot"
    (check-stopped-holder (lambda (t) (sync (system-idle-evt)) (break-thread t))
                          (lambda (outcome) (check-pred exn:break? outcome))))

  (test-case "a suspended holder keeps its slot and its connection"
    (test-case "with 2 slots, another request completes on the other"
      (call-with-held-requests
       1 (list echo)
       #:connect (pooled 2)
       (lambda (p seen arrived releases)
         (define a (held-asker p arrived "a"))
         (thread-suspend (asker-thread a))
         (for-each semaphore-post releases)
         (check-equal? (within 2 (lambda () (rpc-call "echo" '("b") #:provider p))) "b")
         (thread-resume (asker-thread a))
         (check-equal? (answer-of a) "a")
         (check-equal? (counts seen) '(2 2)))))
    (test-case "with 1 slot, the next request waits for the holder to resume"
      (call-with-held-requests
       1 (list echo)
       #:connect (pooled 1)
       (lambda (p seen arrived releases)
         (define a (held-asker p arrived "a"))
         (thread-suspend (asker-thread a))
         (define b (ask p "b"))
         (check-false (sync/timeout 0.3 (asker-thread b)))
         (for-each semaphore-post releases)
         (thread-resume (asker-thread a))
         (check-equal? (map answer-of (list a b)) '("a" "b"))
         (check-equal? (counts seen) '(2 1))))))

  (test-case "a request's connection outlives the custodian it was made under"
    (for ([tls? (in-list '(#f #t))])
      (test-case (if tls? "TLS" "HTTP")
        (call-with-canned-node
         (make-list 2 echo)
         #:tls? tls?
         #:connect ((if tls? pooled/tls pooled) 10)
         (lambda (p seen)
           (define requester (make-custodian))
           (parameterize ([current-custodian requester])
             (check-equal? (within 2 (lambda () (rpc-call "echo" '("a") #:provider p))) "a"))
           (custodian-shutdown-all requester)
           (check-equal? (rpc-call "echo" '("b") #:provider p) "b")
           (check-equal? (counts seen) '(2 1)))))))

  (test-case "a request gets its answer when its current custodian, not its thread's, is shut down"
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list (held-body arrived release (result-body 1 "a")) echo)
     (lambda (p seen)
       (define requester (make-custodian))
       (define a (ask p "a" #:under requester))
       (sync arrived)
       (custodian-shutdown-all requester)
       (semaphore-post release)
       (check-equal? (within 3 (lambda () (answer-of a))) "a")
       (check-equal? (rpc-call "echo" '("b") #:provider p) "b")
       (check-equal? (counts seen) '(2 1)))))

  (test-case "provider-close does not wait for a request in flight"
    (call-with-held-requests
     1 (list echo)
     (lambda (p seen arrived releases)
       (define a (held-asker p arrived "a"))
       (within 1 (lambda () (provider-close p)))
       (for-each semaphore-post releases)
       (check-equal? (answer-of a) "a")
       (check-equal? (rpc-call "echo" '("b") #:provider p) "b")
       (check-equal? (counts seen) '(2 2)))))

  (test-case "#:max-connections 0 is the caller's error"
    (check-blames-here (url->http-provider "http://127.0.0.1:1/" #:max-connections 0)))

  (test-case "a waiter wakes when any holder releases its slot or dies"
    (for ([stop (in-list '((release 0) (release 1) (kill 0) (kill 1)))])
      (test-case (format "~a" stop)
        (call-with-held-requests
         2 (list echo)
         #:connect (pooled 2)
         (lambda (p _seen arrived releases)
           (define holders (list (held-asker p arrived "a") (held-asker p arrived "b")))
           (define w (ask p "w"))
           (check-false (sync/timeout 0.2 (asker-thread w)))
           (match stop
             [(list 'release i) (semaphore-post (list-ref releases i))]
             [(list 'kill i) (kill-thread (asker-thread (list-ref holders i)))])
           (check-equal? (within 2 (lambda () (answer-of w))) "w")
           (for-each semaphore-post releases))))))

  (test-case "waiters broken or killed while waiting take no slot or wake-up from the others"
    (call-with-held-requests
     1 (list echo echo)
     #:connect (pooled 1)
     (lambda (p seen arrived releases)
       (define h (held-asker p arrived "h"))
       (match-define (list w1 w2 w3) (for/list ([q (in-list '("w1" "w2" "w3"))]) (ask p q)))
       (sync (system-idle-evt))
       (break-thread (asker-thread w1))
       (kill-thread (asker-thread w2))
       (for-each semaphore-post releases)
       (check-equal? (answer-of h) "h")
       (check-pred exn:break? (answer-of w1))
       (check-false (answer-of w2))
       (check-equal? (within 2 (lambda () (answer-of w3))) "w3")
       (check-equal? (rpc-call "echo" '("next") #:provider p) "next")
       (check-equal? (counts seen) '(3 1)))))

  (test-case "once the custodian the provider was made under is shut down, requests fail at connect"
    (define owner (make-custodian))
    (call-with-canned-node
     (list echo (echo-id "0x1"))
     #:connect (pooled-under owner url->http-provider)
     (lambda (p _seen)
       (check-equal? (rpc-call "echo" '("a") #:provider p) "a")
       (custodian-shutdown-all owner)
       (define e (within 2 (lambda () (failed-call p))))
       (check-pred exn:fail:web3:transport? e)
       (check-eq? (exn:fail:web3:transport-stage e) 'connect)
       (check-equal? (exn-message e)
                     (format "~a: cannot connect to ~a: the provider's custodian is shut down"
                             "eth_chainId"
                             (where p))))))

  ;; Big enough to fill the socket's buffers while the node reads nothing;
  ;; short strings, since 8.8 encodes a long one in quadratic time.
  (define long-question (make-list (* 16 1024) (make-string 1024 #\a)))

  (test-case "a read stops at the stage it reached when the provider's custodian is shut down, is no timeout and is not retried"
    (for* ([tls? (in-list '(#f #t))]
           [stage (in-list '(request response body))])
      (test-case (format "~a, ~a" (if tls? "TLS" "HTTP") stage)
        (define owner (make-custodian))
        (define reached (make-semaphore))
        (define release (make-semaphore))
        (define (hold) (semaphore-post reached) (sync release))
        (call-with-canned-node
         (list (match stage
                 ['request echo]
                 ['response (held reached release echo)]
                 ['body (held-body reached release (result-body 1 "a"))]))
         #:tls? tls?
         #:serving (if (eq? stage 'request) hold void)
         #:connect (pooled-under owner ((if tls? pooled/tls pooled) 10))
         (lambda (p _seen)
           (define slept '())
           (define a
             (parameterize ([current-retry-sleep (lambda (d) (set! slept (cons d slept)))])
               (ask p (if (eq? stage 'request) long-question "a") #:method "eth_call")))
           (sync reached)
           (sync (system-idle-evt))
           ;; On 8.8 the socket holds back a small write after another until
           ;; the first is acknowledged, 40 ms later.
           (sleep 0.25)
           (custodian-shutdown-all owner)
           (semaphore-post release)
           (define e (within 5 (lambda () (answer-of a))))
           (check-pred exn:fail:web3:transport? e)
           (check-false (exn:fail:web3:timeout? e))
           (check-eq? (exn:fail:web3:transport-stage e) stage)
           (check-equal? slept '())
           (check-eq? (exn:fail:web3:transport-stage (within 2 (lambda () (failed-call p))))
                      'connect))))))

  (test-case "a retry-provider tries a read once more after the shutdown of the custodian of the provider in it"
    (define owner (make-custodian))
    (define reached (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list (held-body reached release (result-body 1 "a")))
     #:connect (pooled-under owner (lambda (url) (url->http-provider url #:retry #f)))
     (lambda (p _seen)
       (define slept '())
       (define a
         (parameterize ([current-retry-sleep (lambda (d) (set! slept (cons d slept)))])
           (ask (retry-provider p) "a" #:method "eth_call")))
       (sync reached)
       (custodian-shutdown-all owner)
       (semaphore-post release)
       (define e (within 5 (lambda () (answer-of a))))
       (check-pred exn:fail:web3:transport? e)
       (check-eq? (exn:fail:web3:transport-stage e) 'connect)
       (check-equal? (length slept) 1))))

  (test-case "a request in its TLS handshake stops when the provider's custodian is shut down"
    (define owner (make-custodian))
    (define reached (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list echo)
     #:tls? #t
     #:accepted (lambda () (semaphore-post reached) (sync release))
     #:connect (pooled-under owner (pooled/tls 10))
     (lambda (p _seen)
       (define a (ask p "a"))
       (sync reached)
       (sync (system-idle-evt))
       (custodian-shutdown-all owner)
       (define e (within 5 (lambda () (answer-of a))))
       (semaphore-post release)
       (check-pred exn:fail:web3:transport? e)
       (check-eq? (exn:fail:web3:transport-stage e) 'tls)
       (check-equal? (exn-message e)
                     (format "echo: cannot connect to ~a: the provider's custodian is shut down"
                             (where p))))))

  (test-case "url->http-provider under a custodian already shut down raises exn:fail:web3"
    (define dead (make-custodian))
    (custodian-shutdown-all dead)
    (define e
      (raised (lambda ()
                (parameterize ([current-custodian dead])
                  (url->http-provider "http://127.0.0.1:1/")))))
    (check-pred exn:fail:web3? e)
    (check-equal? (exn-message e) "url->http-provider: the current custodian has been shut down"))

  (test-case "provider-close while a request is connecting closes that connection when it finishes"
    (define connecting (make-semaphore))
    (define handshake (make-semaphore))
    (define first? (box #t))
    (call-with-canned-node
     (make-list 2 echo)
     #:tls? #t
     #:connect (pooled/tls 10)
     #:accepted (lambda ()
                  (when (box-cas! first? #t #f)
                    (semaphore-post connecting)
                    (sync handshake)))
     (lambda (p seen)
       (define a (ask p "a"))
       (sync connecting)
       (within 1 (lambda () (provider-close p)))
       (semaphore-post handshake)
       (check-equal? (answer-of a) "a")
       (check-equal? (rpc-call "echo" '("b") #:provider p) "b")
       (check-equal? (counts seen) '(2 2)))))

  (test-case "an idle connection the node closed is closed before the next request"
    (define owner (make-custodian))
    (define closed (make-semaphore))
    (call-with-canned-node
     (list (closing (echo-id "0x1") closed) echo)
     #:connect (pooled-under owner url->http-provider)
     (lambda (p seen)
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x1")
       (sync closed)
       (check-equal? (rpc-call "echo" '("b") #:provider p) "b")
       (check-equal? (open-ports owner) 2)
       (provider-close p)
       (check-equal? (open-ports owner) 0)
       (check-equal? (counts seen) '(2 2)))))

  (test-case "under killed and broken requests, open ports stay within the limit and all close"
    (define owner (make-custodian))
    (define (slow-echo request)
      (sleep (* 0.001 (random 5)))
      (echo request))
    (call-with-canned-node
     (make-list 400 slow-echo)
     #:connect (pooled-under owner (pooled 3))
     (lambda (p _seen)
       (define most
         (most-open-ports
          owner
          (lambda ()
            (define askers
              (parameterize ([current-custodian owner])
                (for/list ([t (in-range 40)])
                  (breakable-thread
                   (lambda ()
                     (for ([i (in-range 3)])
                       (with-handlers ([exn:fail:web3? void] [exn:break? void])
                         (rpc-call "echo" (list (format "~a.~a" t i)) #:provider p))))))))
            (for ([t (in-list (shuffle askers))]
                  [i (in-range 20)])
              (sleep (* 0.001 (random 4)))
              (if (even? i) (kill-thread t) (break-thread t)))
            (for-each await-end askers))))
       (check-true (<= most 6) (format "at most 3 connections, saw ~a ports" most))
       (define later (for/list ([q (in-list '("x" "y" "z"))]) (ask p q)))
       (check-equal? (within 5 (lambda () (map answer-of later))) '("x" "y" "z"))
       (provider-close p)
       (check-equal? (open-ports owner) 0)))))
