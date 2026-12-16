#lang racket/base

;; private/pool.rkt with connections to a local listener: holders killed
;; at each step, closes racing returns, and the ports left open.

(module+ test
  (require (only-in ffi/unsafe/custodian register-custodian-shutdown)
           racket/list
           racket/tcp
           rackunit
           web3/private/pool
           (only-in (submod web3/private/pool internal) connection-pool-idle)
           (only-in "canned-node.rkt"
                    await-end
                    breakable-thread
                    managed-threads
                    most-open-ports
                    open-ports
                    within))

  (define server (make-custodian))

  (define port
    (parameterize ([current-custodian server])
      (define listener (tcp-listen 0 64 #t "127.0.0.1"))
      (thread (lambda ()
                (let accept ()
                  (define-values (in _out) (tcp-accept listener))
                  (thread (lambda ()
                            (with-handlers ([exn:fail? void])
                              (let drain () (unless (eof-object? (read-byte in)) (drain))))))
                  (accept))))
      (define-values (_host port _rhost _rport) (tcp-addresses listener #t))
      port))

  (struct connection (in out))

  (define (connect)
    (define-values (in out) (tcp-connect "127.0.0.1" port))
    (connection in out))

  (define (live? c)
    (not (port-closed? (connection-in c))))

  ;; A pool made under a custodian of its own, so its ports can be counted.
  (define (pool-of n #:open [open connect] #:reusable? [reusable? live?])
    (define owner (make-custodian))
    (values (parameterize ([current-custodian owner]) (connection-pool n open reusable?)) owner))

  (define (use pool [proc void])
    (call-with-pooled-connection pool (lambda (c) (proc c) c)))

  (define (stopped-at step)
    (define entered (make-semaphore))
    (define first? (box #t))
    (define (wait-here)
      (when (box-cas! first? #t #f)
        (semaphore-post entered)
        (sync never-evt)))
    (define-values (pool owner)
      (pool-of 1 #:open (case step
                          [(before-connecting) (lambda () (wait-here) (connect))]
                          [(after-connecting) (lambda () (begin0 (connect) (wait-here)))]
                          [else connect])))
    (define holder
      (thread (lambda () (use pool (if (eq? step 'holding) (lambda (_) (wait-here)) void)))))
    (sync entered)
    (kill-thread holder)
    (values pool owner))

  (test-case "a holder killed at any step gives its slot back and its ports are closed"
    (for ([step (in-list '(before-connecting after-connecting holding))])
      (test-case (format "~a" step)
        (define-values (pool owner) (stopped-at step))
        (define c (within 2 (lambda () (use pool))))
        (check-true (live? c))
        (check-equal? (open-ports owner) 2)
        (connection-pool-close! pool)
        (check-equal? (open-ports owner) 0))))

  (test-case "connection-pool-close! closes a dead holder's ports with nobody waiting"
    (define-values (pool owner) (stopped-at 'holding))
    (check-equal? (open-ports owner) 2)
    (connection-pool-close! pool)
    (check-equal? (open-ports owner) 0))

  (test-case "the pool runs no thread of its own"
    (define-values (pool owner) (pool-of 2))
    (for ([_ (in-range 3)]) (use pool))
    (define (threads c)
      (for/sum ([v (in-list (custodian-managed-list c (current-custodian)))])
        (cond
          [(thread? v) 1]
          [(custodian? v) (threads v)]
          [else 0])))
    (check-equal? (threads owner) 0)
    (connection-pool-close! pool))

  (test-case "requests in a row reuse the most recently used connection"
    (define-values (pool _owner) (pool-of 3))
    (define inside (make-semaphore))
    (define go (make-semaphore))
    (define others
      (for/list ([_ (in-range 2)])
        (thread (lambda () (use pool (lambda (_) (semaphore-post inside) (sync go)))))))
    (sync inside)
    (sync inside)
    (define latest (use pool))
    (semaphore-post go)
    (semaphore-post go)
    (for-each await-end others)
    (define later (use pool))
    (check-not-eq? later latest)
    (check-eq? (use pool) later)
    (check-equal? (length (connection-pool-idle pool)) 3)
    (connection-pool-close! pool))

  (test-case "a close racing a return leaves no connection idle"
    (define-values (pool owner) (pool-of 2))
    (for ([i (in-range 200)])
      (define inside (make-semaphore))
      (define go (make-semaphore))
      (define holder
        (thread (lambda () (use pool (lambda (_) (semaphore-post inside) (sync go))))))
      (sync inside)
      (define closer
        (thread (lambda ()
                  (for ([_ (in-range (random 3))]) (sleep 0))
                  (connection-pool-close! pool))))
      (for ([_ (in-range (random 3))]) (sleep 0))
      (semaphore-post go)
      (await-end holder)
      (await-end closer)
      (check-equal? (connection-pool-idle pool) '() (format "round ~a" i))
      (check-equal? (open-ports owner) 0 (format "round ~a" i))))

  (test-case "connection-pool-close! inside a request returns, and closes the request's connection"
    (define-values (pool owner) (pool-of 1))
    (use pool)
    (check-equal? (within 1 (lambda ()
                              (call-with-pooled-connection
                               pool
                               (lambda (_) (connection-pool-close! pool) 'closed))))
                  'closed)
    (check-equal? (connection-pool-idle pool) '())
    (check-equal? (open-ports owner) 0))

  (test-case "with 2 slots a request inside a request gets the other one"
    (define-values (pool _owner) (pool-of 2))
    (define-values (outer inner)
      (within 1 (lambda ()
                  (call-with-pooled-connection
                   pool
                   (lambda (c) (values c (use pool)))))))
    (check-not-eq? outer inner)
    (connection-pool-close! pool))

  ;; Within 1 s after `deadline`, in milliseconds.
  (define (check-on-time deadline)
    (define now (current-inexact-monotonic-milliseconds))
    (check-true (<= deadline now (+ deadline 1000))
                (format "~a ms after the deadline" (- now deadline))))

  (test-case "a request nested in its slot waits for itself until its deadline"
    (define-values (pool _owner) (pool-of 1))
    (define deadline (+ (current-inexact-monotonic-milliseconds) 200))
    (define e
      (within 5 (lambda ()
                  (call-with-pooled-connection
                   pool
                   (lambda (_)
                     (with-handlers ([exn:fail:pool:timeout? values])
                       (call-with-pooled-connection pool values #:deadline deadline)))))))
    (check-pred exn:fail:pool:timeout? e)
    (check-on-time deadline)
    (connection-pool-close! pool))

  (test-case "a deadline that passed before a slot is free is a timeout, and one never passing is none"
    (define-values (pool _owner) (pool-of 1))
    (define entered (make-semaphore))
    (define go (make-semaphore))
    (define holder (thread (lambda () (use pool (lambda (_) (semaphore-post entered) (sync go))))))
    (sync entered)
    (define deadline (current-inexact-monotonic-milliseconds))
    (check-exn exn:fail:pool:timeout?
               (lambda ()
                 (within 2 (lambda () (call-with-pooled-connection pool values #:deadline deadline)))))
    (check-on-time deadline)
    (semaphore-post go)
    (check-true (live? (within 2 (lambda () (call-with-pooled-connection pool values #:deadline #f)))))
    (await-end holder)
    (connection-pool-close! pool))

  (test-case "a request's alarm ends with it"
    (define-values (pool owner) (pool-of 1))
    (for ([_ (in-range 100)])
      (call-with-pooled-connection pool void
                                   #:deadline (+ (current-inexact-monotonic-milliseconds) 60000)))
    (check-equal? (managed-threads owner) 0)
    (connection-pool-close! pool))

  (test-case "a connection whose deadline passed is closed and never reused"
    (define-values (pool _owner) (pool-of 1 #:reusable? (lambda (_) #t)))
    (define expired
      (call-with-pooled-connection pool
                                   (lambda (c)
                                     (sync/timeout 5 (port-closed-evt (connection-in c)))
                                     c)
                                   #:deadline (+ (current-inexact-monotonic-milliseconds) 50)))
    (check-false (live? expired))
    (check-equal? (connection-pool-idle pool) '())
    (check-not-eq? (use pool) expired)
    (connection-pool-close! pool))

  (test-case "a deadline on a connection whose custodian is shut down has passed"
    (define-values (pool owner) (pool-of 1 #:reusable? (lambda (_) #t)))
    (use pool)
    (custodian-shutdown-all owner)
    (define c
      (call-with-pooled-connection pool values
                                   #:deadline (+ (current-inexact-monotonic-milliseconds) 60000)))
    (check-false (live? c))
    (check-equal? (connection-pool-idle pool) '()))

  (test-case "a holder whose custodian is shut down loses its slot"
    (define-values (pool owner) (pool-of 1))
    (define requester (make-custodian))
    (define entered (make-semaphore))
    (parameterize ([current-custodian requester])
      (thread (lambda () (use pool (lambda (_) (semaphore-post entered) (sync never-evt))))))
    (sync entered)
    (custodian-shutdown-all requester)
    (check-true (live? (within 2 (lambda () (use pool)))))
    (check-equal? (open-ports owner) 2)
    (connection-pool-close! pool)
    (check-equal? (open-ports owner) 0))

  (test-case "a pool whose custodian is shut down raises exn:fail:pool"
    (define-values (pool owner) (pool-of 1))
    (use pool)
    (custodian-shutdown-all owner)
    (check-exn exn:fail:pool? (lambda () (within 2 (lambda () (use pool))))))

  (test-case "a pool made under a custodian already shut down raises exn:fail:pool"
    (define dead (make-custodian))
    (custodian-shutdown-all dead)
    (parameterize ([current-custodian dead])
      (check-exn exn:fail:pool? (lambda () (connection-pool 1 connect live?)))))

  (test-case "a break during connection-pool-close! is raised once, as it returns, freeing the slots"
    (define breaking (box #f))
    (define (open-breaking-the-closer)
      (register-custodian-shutdown 'connection
                                   (lambda (_) (cond [(unbox breaking) => break-thread])))
      (connect))
    (define (outcome thunk)
      (with-handlers ([exn:break? (lambda (_) 'broken)])
        (thunk)
        'returned))
    (define (rest) (sleep 0.01))
    (for ([breaks? (in-list '(#t #f))]
          [expected (in-list '((broken returned returned) (returned broken returned)))])
      (define-values (pool _owner) (pool-of 1 #:open open-breaking-the-closer))
      (use pool)
      (define outcomes (make-channel))
      (define closer
        (thread (lambda ()
                  (set-box! breaking (current-thread))
                  (channel-put outcomes
                               (list (parameterize-break breaks?
                                       (outcome (lambda () (connection-pool-close! pool))))
                                     (outcome rest)
                                     (outcome rest)))
                  (sync never-evt))))
      (check-equal? (sync outcomes) expected (format "breaks enabled: ~a" breaks?))
      (set-box! breaking #f)
      (check-true (live? (within 2 (lambda () (use pool)))))
      (connection-pool-close! pool)
      (kill-thread closer)))

  (test-case "under random kills and breaks every waiter is served, and ports stay within the limit"
    (for ([slots (in-list '(1 3))])
      (test-case (format "~a slots" slots)
        (define-values (pool owner) (pool-of slots))
        (define (use-and-yield)
          (with-handlers ([exn:break? void])
            (use pool (lambda (_) (for ([_ (in-range (random 3))]) (sleep 0))))))
        (define (stress)
          (define users
            (for/list ([_ (in-range 12)])
              (breakable-thread (lambda () (for ([_ (in-range 20)]) (use-and-yield))))))
          (for ([t (in-list (shuffle users))]
                [i (in-range 8)])
            (for ([_ (in-range (random 4))]) (sleep 0))
            (if (even? i) (kill-thread t) (break-thread t)))
          (within 20 (lambda () (for-each await-end users)))
          (check-true (<= (length (connection-pool-idle pool)) slots)))
        (define most
          (most-open-ports owner (lambda () (for ([_ (in-range 20)]) (stress)))))
        (check-true (<= most (* 2 slots)) (format "at most ~a connections, saw ~a ports" slots most))
        (check-true (live? (within 2 (lambda () (use pool)))))
        (connection-pool-close! pool)
        (check-equal? (open-ports owner) 0))))

  (custodian-shutdown-all server))
