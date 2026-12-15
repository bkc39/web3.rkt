#lang racket/base

(require racket/match)

(provide (struct-out exn:fail:pool)
         call-with-pooled-connection
         connection-pool
         connection-pool-close!
         connection-pool-idle)

(struct exn:fail:pool exn:fail ())

;; The state is replaced whole with `box-cas!`, so a thread killed at any
;; point has either changed it or not.  Each connection has a custodian of
;; its own under the pool's, made before it is opened and recorded with
;; its holder, so shutting it down closes whatever was opened, however far
;; the holder got.
(struct connection-pool (max-connections open reusable? custodian state)
  #:constructor-name new-connection-pool
  #:omit-define-syntaxes)

;; `idle` is most recently used first.  Connections idle and held are
;; never more than `max-connections` together.  A close starts a new
;; generation; a connection taken in an older one is closed when it is
;; given back.
(struct pool-state (generation idle holders))

(struct idle (connection custodian))

;; `released` is posted once the holder is out of the state; a waiter also
;; wakes when the holder's thread dies.  `custodian` is #f until the
;; holder opens a connection, or the custodian of the idle one it took.
(struct holder (thread generation released [custodian #:mutable]))

(define (connection-pool max-connections open reusable?)
  (new-connection-pool max-connections open reusable? (make-custodian) (box (pool-state 0 '() '()))))

(define (connection-pool-idle pool)
  (map idle-connection (pool-state-idle (unbox (connection-pool-state pool)))))

(define (call-with-pooled-connection pool proc)
  (define breaks? (break-enabled))
  (define connection #f)
  (define finished? #f)
  (parameterize-break #f
    (define-values (me reused) (take! pool breaks?))
    (dynamic-wind
      void
      (lambda ()
        (set! connection (if (and reused ((connection-pool-reusable? pool) reused))
                             reused
                             (open! pool me breaks?)))
        (begin0 (parameterize ([current-custodian (holder-custodian me)])
                  (parameterize-break breaks? (proc connection)))
          (set! finished? #t)))
      (lambda ()
        (if finished?
            (give-back! pool me connection)
            (discard! pool (list me)))))))

;; Dead holders are reclaimed by whoever comes next: no thread watches for them.
(define (take! pool breaks?)
  (define state (connection-pool-state pool))
  (let retry ()
    (define s (unbox state))
    (match-define (pool-state generation idles holders) s)
    (define dead (filter holder-dead? holders))
    (define (hold! custodian)
      (define me (holder (current-thread) generation (make-semaphore) custodian))
      (define rest (if (pair? idles) (cdr idles) '()))
      (and (box-cas! state s (pool-state generation rest (cons me holders))) me))
    (cond
      [(pair? dead)
       (discard! pool dead)
       (retry)]
      [(>= (length holders) (connection-pool-max-connections pool))
       (apply (if breaks? sync/enable-break sync) (map holder-evt holders))
       (retry)]
      [(pair? idles)
       (match-define (idle connection custodian) (car idles))
       (cond
         [(hold! custodian) => (lambda (me) (values me connection))]
         [else (retry)])]
      [(hold! #f) => (lambda (me) (values me #f))]
      [else (retry)])))

(define (holder-dead? h)
  (thread-dead? (holder-thread h)))

(define (holder-evt h)
  (choice-evt (thread-dead-evt (holder-thread h)) (semaphore-peek-evt (holder-released h))))

;; The connection a holder took from the idle list failed its check, or it
;; took none: whatever it had is closed before the custodian is replaced.
(define (open! pool me breaks?)
  (shut-down! (list me))
  (define custodian
    (with-handlers ([exn:fail:contract?
                     (lambda (e)
                       (raise (exn:fail:pool (exn-message e) (exn-continuation-marks e))))])
      (make-custodian (connection-pool-custodian pool))))
  (set-holder-custodian! me custodian)
  (parameterize ([current-custodian custodian])
    (parameterize-break breaks? ((connection-pool-open pool)))))

(define (give-back! pool me connection)
  (define state (connection-pool-state pool))
  (let retry ()
    (define s (unbox state))
    (match-define (pool-state generation idles holders) s)
    (cond
      [(not (= generation (holder-generation me))) (discard! pool (list me))]
      [(box-cas! state s (pool-state generation
                                     (cons (idle connection (holder-custodian me)) idles)
                                     (remq me holders)))
       (semaphore-post (holder-released me))]
      [else (retry)])))

;; Closed before they leave the state: a thread killed in between leaves
;; them there, dead, for the next one to close again.
(define (discard! pool hs)
  (define state (connection-pool-state pool))
  (shut-down! hs)
  (let retry ()
    (define s (unbox state))
    (match-define (pool-state generation idles holders) s)
    (unless (box-cas! state s (pool-state generation idles (remq* hs holders)))
      (retry)))
  (for ([h (in-list hs)])
    (semaphore-post (holder-released h))))

(define (shut-down! hs)
  (for ([h (in-list hs)])
    (define custodian (holder-custodian h))
    (when custodian
      (custodian-shutdown-all custodian))))

;; The idle connections become this thread's to close, so a close killed
;; half way leaves them to the next request as a dead holder's.
(define (connection-pool-close! pool)
  (define state (connection-pool-state pool))
  (let retry ()
    (define s (unbox state))
    (match-define (pool-state generation idles holders) s)
    (define next (add1 generation))
    (define mine
      (for/list ([i (in-list idles)])
        (holder (current-thread) next (make-semaphore) (idle-custodian i))))
    (cond
      [(box-cas! state s (pool-state next '() (append mine holders)))
       (discard! pool (append mine (filter holder-dead? holders)))]
      [else (retry)])))
