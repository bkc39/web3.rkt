#lang racket/base

;; The HTTP provider's connection pool against canned-node.rkt's node:
;; requests from several threads, held, killed, broken and suspended.

(module+ test
  (require openssl
           racket/list
           racket/match
           rackunit
           web3
           "canned-node.rkt"
           (only-in "util.rkt" check-blames-here))

  (define ((pooled n) url)
    (url->http-provider url #:max-connections n))

  (define trusting
    (let ([context (ssl-make-client-context 'auto)])
      (ssl-load-verify-source! context test-pem)
      (ssl-set-verify! context #t)
      context))

  (define ((pooled/tls n) url)
    (url->http-provider url #:ssl-context trusting #:max-connections n))

  ;; A thread asking `question`, and its outcome: the answer, the
  ;; exception or break it raised, or #f while it runs.
  (struct asker (thread outcome))

  (define (ask p question)
    (define outcome (box #f))
    (asker (thread (lambda ()
                     (set-box! outcome
                               (with-handlers ([(lambda (_) #t) values])
                                 (rpc-call "echo" (list question) #:provider p)))))
           outcome))

  (define (answer-of a)
    (thread-wait (asker-thread a))
    (unbox (asker-outcome a)))

  (define (counts seen)
    (define-values (requests connections) (seen))
    (list (length requests) connections))

  (define (arrives? arrived)
    (and (sync/timeout 2 arrived) #t))

  (test-case "P1: with N slots, N held requests reach the node before any is released"
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (append (make-list 3 (held arrived release echo)) (list echo))
     #:connect (pooled 3)
     (lambda (p seen)
       (define askers (for/list ([i (in-range 4)]) (ask p (format "q~a" i))))
       (check-equal? (for/list ([_ (in-range 3)]) (arrives? arrived)) '(#t #t #t))
       (sleep 0.3)
       (check-equal? (counts seen) '(3 3))
       (semaphore-post release)
       (check-not-false (sync/timeout 2 (apply choice-evt (map asker-thread askers))) "one answered")
       (for ([_ (in-range 2)]) (semaphore-post release))
       (check-equal? (map answer-of askers) '("q0" "q1" "q2" "q3"))
       (check-equal? (counts seen) '(4 3)))))

  (test-case "P2: requests in a row from one thread use one connection"
    (call-with-canned-node
     (make-list 5 echo)
     (lambda (p seen)
       (for ([i (in-range 5)])
         (check-equal? (rpc-call "echo" (list (format "q~a" i)) #:provider p) (format "q~a" i)))
       (check-equal? (counts seen) '(5 1)))))

  ;; A held asker on its own connection: it has reached the node when this returns.
  (define (held-asker p arrived question)
    (define a (ask p question))
    (check-true (arrives? arrived) (format "~a reached the node" question))
    a)

  (define (check-stopped-holder stop! check-stopped)
    (test-case "with 1 slot, the next request gets through on a new connection"
      (define arrived (make-semaphore))
      (define release (make-semaphore))
      (call-with-canned-node
       (list (held arrived release echo) echo)
       #:connect (pooled 1)
       (lambda (p seen)
         (define a (held-asker p arrived "a"))
         (stop! (asker-thread a))
         (check-stopped (answer-of a))
         (check-equal? (within 2 (lambda () (rpc-call "echo" '("next") #:provider p))) "next")
         (semaphore-post release)
         (check-equal? (counts seen) '(2 2)))))
    (test-case "with 2 slots, the other request in flight is unaffected"
      (define arrived (make-semaphore))
      (define release-a (make-semaphore))
      (define release-b (make-semaphore))
      (call-with-canned-node
       (list (held arrived release-a echo) (held arrived release-b echo) echo)
       #:connect (pooled 2)
       (lambda (p seen)
         (define a (held-asker p arrived "a"))
         (define b (held-asker p arrived "b"))
         (stop! (asker-thread a))
         (check-stopped (answer-of a))
         (semaphore-post release-b)
         (check-equal? (answer-of b) "b")
         (check-equal? (within 2 (lambda () (rpc-call "echo" '("next") #:provider p))) "next")
         (semaphore-post release-a)
         (check-equal? (counts seen) '(3 2))))))

  (test-case "P4: a holder killed mid-exchange loses its slot"
    (check-stopped-holder kill-thread (lambda (outcome) (check-false outcome))))

  (test-case "P5: a holder broken mid-exchange gets the break and loses its slot"
    (check-stopped-holder (lambda (t) (sync (system-idle-evt)) (break-thread t))
                          (lambda (outcome) (check-pred exn:break? outcome))))

  (test-case "P6: a suspended holder keeps its slot and its connection"
    (test-case "with 2 slots, another request completes on the other"
      (define arrived (make-semaphore))
      (define release (make-semaphore))
      (call-with-canned-node
       (list (held arrived release echo) echo)
       #:connect (pooled 2)
       (lambda (p seen)
         (define a (held-asker p arrived "a"))
         (thread-suspend (asker-thread a))
         (semaphore-post release)
         (check-equal? (within 2 (lambda () (rpc-call "echo" '("b") #:provider p))) "b")
         (thread-resume (asker-thread a))
         (check-equal? (answer-of a) "a")
         (check-equal? (counts seen) '(2 2)))))
    (test-case "with 1 slot, the next request waits for the holder to resume"
      (define arrived (make-semaphore))
      (define release (make-semaphore))
      (call-with-canned-node
       (list (held arrived release echo) echo)
       #:connect (pooled 1)
       (lambda (p seen)
         (define a (held-asker p arrived "a"))
         (thread-suspend (asker-thread a))
         (define b (ask p "b"))
         (check-false (sync/timeout 0.3 (asker-thread b)))
         (semaphore-post release)
         (thread-resume (asker-thread a))
         (check-equal? (map answer-of (list a b)) '("a" "b"))
         (check-equal? (counts seen) '(2 1))))))

  (define (check-outlives-requester connect)
    (call-with-canned-node
     (make-list 2 echo)
     #:tls? (eq? connect pooled/tls)
     #:connect (connect 10)
     (lambda (p seen)
       (define requester (make-custodian))
       (parameterize ([current-custodian requester])
         (check-equal? (within 2 (lambda () (rpc-call "echo" '("a") #:provider p))) "a"))
       (custodian-shutdown-all requester)
       (check-equal? (rpc-call "echo" '("b") #:provider p) "b")
       (check-equal? (counts seen) '(2 1)))))

  (test-case "P7: a request's connection outlives the custodian it was made under"
    (check-outlives-requester pooled))

  (test-case "P7: a TLS connection outlives the custodian it was made under"
    (check-outlives-requester pooled/tls))

  (test-case "P8: provider-close does not wait for a request in flight"
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list (held arrived release echo) echo)
     (lambda (p seen)
       (define a (held-asker p arrived "a"))
       (within 1 (lambda () (provider-close p)))
       (semaphore-post release)
       (check-equal? (answer-of a) "a")
       (check-equal? (rpc-call "echo" '("b") #:provider p) "b")
       (check-equal? (counts seen) '(2 2)))))

  (test-case "P9: #:max-connections 0 is the caller's error"
    (check-blames-here (url->http-provider "http://127.0.0.1:1/" #:max-connections 0)))

  (test-case "a waiter wakes when any holder releases its slot or dies"
    (for ([stop (in-list '((release a) (release b) (kill a) (kill b)))])
      (test-case (format "~a" stop)
        (define arrived (make-semaphore))
        (define releases (hash 'a (make-semaphore) 'b (make-semaphore)))
        (call-with-canned-node
         (list (held arrived (hash-ref releases 'a) echo)
               (held arrived (hash-ref releases 'b) echo)
               echo)
         #:connect (pooled 2)
         (lambda (p _seen)
           (define holders (hash 'a (held-asker p arrived "a") 'b (held-asker p arrived "b")))
           (define w (ask p "w"))
           (check-false (sync/timeout 0.2 (asker-thread w)))
           (match-define (list how who) stop)
           (match how
             ['release (semaphore-post (hash-ref releases who))]
             ['kill (kill-thread (asker-thread (hash-ref holders who)))])
           (check-equal? (within 2 (lambda () (answer-of w))) "w")
           (for ([s (in-hash-values releases)]) (semaphore-post s)))))))

  (test-case "waiters broken or killed while waiting take no slot or wake-up from the others"
    (define arrived (make-semaphore))
    (define release (make-semaphore))
    (call-with-canned-node
     (list (held arrived release echo) echo echo)
     #:connect (pooled 1)
     (lambda (p seen)
       (define h (held-asker p arrived "h"))
       (define waiters (for/list ([q (in-list '("w1" "w2" "w3"))]) (ask p q)))
       (sync (system-idle-evt))
       (match-define (list w1 w2 w3) waiters)
       (break-thread (asker-thread w1))
       (kill-thread (asker-thread w2))
       (semaphore-post release)
       (check-equal? (answer-of h) "h")
       (check-pred exn:break? (answer-of w1))
       (check-false (answer-of w2))
       (check-equal? (within 2 (lambda () (answer-of w3))) "w3")
       (check-equal? (rpc-call "echo" '("next") #:provider p) "next")
       (check-equal? (counts seen) '(3 1)))))

  (test-case "after the custodian the provider was made under is shut down, a request fails at connect"
    (define owner (make-custodian))
    (call-with-canned-node
     (list echo (echo-id "0x1"))
     #:connect (lambda (url)
                 (parameterize ([current-custodian owner])
                   (url->http-provider url)))
     (lambda (p _seen)
       (check-equal? (rpc-call "echo" '("a") #:provider p) "a")
       (custodian-shutdown-all owner)
       (define e (within 2 (lambda () (failed-call p))))
       (check-pred exn:fail:web3:transport? e)
       (check-eq? (exn:fail:web3:transport-stage e) 'connect)
       (check-regexp-match #rx"^eth_chainId: cannot connect to 127[.]0[.]0[.]1:[0-9]+: the custodian"
                           (exn-message e))
       (check-regexp-match #rx"has been shut down" (exn-message e)))))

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
     #:connect (lambda (url)
                 (parameterize ([current-custodian owner])
                   (url->http-provider url)))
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
     #:connect (lambda (url)
                 (parameterize ([current-custodian owner])
                   (url->http-provider url #:max-connections 3)))
     (lambda (p _seen)
       (define most (box 0))
       (define sampler
         (thread (lambda ()
                   (let sample ()
                     (set-box! most (max (unbox most) (open-ports owner)))
                     (sleep 0)
                     (sample)))))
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
       (for-each thread-wait askers)
       (kill-thread sampler)
       (check-true (<= (unbox most) 6) (format "at most 3 connections, saw ~a ports" (unbox most)))
       (define later (for/list ([q (in-list '("x" "y" "z"))]) (ask p q)))
       (check-equal? (within 5 (lambda () (map answer-of later))) '("x" "y" "z"))
       (provider-close p)
       (check-equal? (open-ports owner) 0)))))
