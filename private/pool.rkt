#lang racket/base

(require racket/match)

(provide (struct-out exn:fail:pool)
         (struct-out exn:fail:pool:timeout)
         call-with-pooled-connection
         connection-pool
         connection-pool-close!)

(module* internal #f
  (provide connection-pool-idle))

(struct exn:fail:pool exn:fail ())
(struct exn:fail:pool:timeout exn:fail ())

(struct connection-pool (max-connections open reusable? custodian state)
  #:constructor-name new-connection-pool
  #:omit-define-syntaxes)

;; Connections idle and held are never more than `max-connections`
;; together.  A close starts a new generation; a connection taken in an
;; older one is closed when it is given back.
(struct pool-state (generation idle holders))

(struct pooled (connection custodian))

;; `custodian` is #f until the holder opens a connection or takes an idle one.
(struct holder (thread generation released [custodian #:mutable]))

(define (connection-pool max-connections open reusable?)
  (new-connection-pool max-connections
                       open
                       reusable?
                       (make-pool-custodian (current-custodian))
                       (box (pool-state 0 '() '()))))

(define (make-pool-custodian parent)
  (with-handlers ([exn:fail:contract?
                   (lambda (e)
                     (raise (exn:fail:pool "the custodian has been shut down"
                                           (exn-continuation-marks e))))])
    (make-custodian parent)))

(define (connection-pool-idle pool)
  (map pooled-connection (pool-state-idle (unbox (connection-pool-state pool)))))

(define (call-with-pooled-connection pool proc #:deadline [deadline #f])
  (define breaks? (break-enabled))
  (define connection #f)
  (define finished? #f)
  (parameterize-break #f
    (define-values (holding reused) (take! pool breaks? deadline))
    (dynamic-wind
      void
      (lambda ()
        (set! connection (if (and reused ((connection-pool-reusable? pool) reused))
                             reused
                             (replace-connection! pool holding breaks? deadline)))
        (begin0 (parameterize ([current-custodian (holder-custodian holding)])
                  (parameterize-break breaks? (proc connection)))
          (set! finished? #t)))
      (lambda ()
        (if finished?
            (give-back! pool holding connection)
            (discard! pool (list holding)))))))

;; Calls `update` on the state until the state it answers replaces it; an
;; answer of #f leaves the state as it is.  Returns `update`'s second value.
(define (update-state! pool update)
  (define state (connection-pool-state pool))
  (let retry ()
    (define old (unbox state))
    (define-values (new result) (update old))
    (if (or (not new) (box-cas! state old new))
        result
        (retry))))

(define (take! pool breaks? deadline)
  (define wait (if breaks? sync/enable-break sync))
  (define passed (if deadline (wrap-evt (alarm-evt deadline #t) (lambda (_) 'passed)) never-evt))
  (let retry ()
    (match (update-state! pool (hold-slot (connection-pool-max-connections pool)))
      [(list 'held holding connection) (values holding connection)]
      [(list 'dead dead)
       (discard! pool dead)
       (retry)]
      [(list 'full holders)
       (match (apply wait passed (map holder-evt holders))
         ['passed
          (raise (exn:fail:pool:timeout "no connection was free before the deadline"
                                        (current-continuation-marks)))]
         [_ (retry)])])))

(define ((hold-slot max-connections) state)
  (match-define (pool-state generation idle holders) state)
  (define (hold connection custodian rest)
    (define holding (holder (current-thread) generation (make-semaphore) custodian))
    (values (pool-state generation rest (cons holding holders)) (list 'held holding connection)))
  (define dead (filter holder-dead? holders))
  (cond
    [(pair? dead) (values #f (list 'dead dead))]
    [(>= (length holders) max-connections) (values #f (list 'full holders))]
    [else
     (match idle
       ['() (hold #f #f '())]
       [(cons (pooled connection custodian) rest) (hold connection custodian rest)])]))

(define (holder-dead? h)
  (thread-dead? (holder-thread h)))

(define (holder-evt h)
  (choice-evt (thread-dead-evt (holder-thread h)) (semaphore-peek-evt (holder-released h))))

(define (replace-connection! pool holding breaks? deadline)
  (shut-down! (list holding))
  (define custodian (make-pool-custodian (connection-pool-custodian pool)))
  (set-holder-custodian! holding custodian)
  (parameterize ([current-custodian custodian])
    (parameterize-break breaks? ((connection-pool-open pool) deadline))))

(define (give-back! pool holding connection)
  (define given-back?
    (update-state!
     pool
     (match-lambda
       [(pool-state generation idle holders)
        (if (= generation (holder-generation holding))
            (values (pool-state generation
                                (cons (pooled connection (holder-custodian holding)) idle)
                                (remq holding holders))
                    #t)
            (values #f #f))])))
  (if given-back?
      (semaphore-post (holder-released holding))
      (discard! pool (list holding))))

;; Closed before they leave the state: a thread killed in between leaves
;; them there, dead, for the next one to close again.
(define (discard! pool gone)
  (shut-down! gone)
  (update-state! pool
                 (match-lambda
                   [(pool-state generation idle holders)
                    (values (pool-state generation idle (remq* gone holders)) (void))]))
  (for ([h (in-list gone)])
    (semaphore-post (holder-released h))))

(define (shut-down! holders)
  (for ([h (in-list holders)])
    (define custodian (holder-custodian h))
    (when custodian
      (custodian-shutdown-all custodian))))

;; The idle connections become this thread's holders, so a close killed
;; half way leaves them to the next request as a dead holder's.  A break
;; waits until they are discarded, or a live thread would keep their slots,
;; and is raised on the way out.
(define (connection-pool-close! pool)
  (parameterize-break #f
    (discard! pool
              (update-state!
               pool
               (match-lambda
                 [(pool-state generation idle holders)
                  (define next (add1 generation))
                  (define closing
                    (for/list ([i (in-list idle)])
                      (holder (current-thread) next (make-semaphore) (pooled-custodian i))))
                  (values (pool-state next '() (append closing holders))
                          (append closing (filter holder-dead? holders)))]))))
  (break-enabled (break-enabled)))
