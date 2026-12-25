#lang racket/base

;; Runs code that may hang or allocate without bound, and times code.

(provide call-bounded
         cpu-milliseconds
         least-cpu-milliseconds)

(define memory-bound? (custodian-memory-accounting-available?))

(unless memory-bound?
  (displayln "memory bound unavailable"))

;; (list 'ok v), (list 'raised e), 'timeout or 'memory.
(define (call-bounded thunk #:seconds [seconds 2] #:megabytes [megabytes 64])
  (define custodian (make-custodian))
  (when memory-bound?
    (custodian-limit-memory custodian (* megabytes 1024 1024) custodian))
  (define result (box #f))
  (define worker
    (parameterize ([current-custodian custodian])
      (thread (lambda ()
                (set-box! result
                          (with-handlers ([(lambda (_) #t) (lambda (e) (list 'raised e))])
                            (list 'ok (thunk))))))))
  (define finished (sync/timeout seconds worker))
  (custodian-shutdown-all custodian)
  (cond
    [(unbox result)]
    [finished 'memory]
    [else 'timeout]))

;; CPU time, so a busy machine does not stretch it.
(define (cpu-milliseconds thunk)
  (define start (current-process-milliseconds (current-thread)))
  (thunk)
  (- (current-process-milliseconds (current-thread)) start))

;; The least of three runs, so that a collection during one does not count.
(define (least-cpu-milliseconds thunk)
  (for/fold ([least +inf.0]) ([_ (in-range 3)])
    (min least (cpu-milliseconds thunk))))

(module+ test
  (require rackunit)

  (test-case "cpu-milliseconds counts the time its thread runs, not the time it waits or another runs"
    (define busy (thread (lambda () (let loop () (loop)))))
    (define waited (cpu-milliseconds (lambda () (sleep 0.3))))
    (kill-thread busy)
    (check-true (< waited 100) (format "~a ms" waited))
    (check-true (> (cpu-milliseconds (lambda () (for ([_ (in-range 50000000)]) (void)))) 0)))

  (test-case "least-cpu-milliseconds runs three times and gives the shortest"
    (define runs 0)
    (define (work)
      (set! runs (add1 runs))
      (for ([_ (in-range (if (= runs 2) 1000 30000000))]) (void)))
    (define one (cpu-milliseconds (lambda () (for ([_ (in-range 30000000)]) (void)))))
    (check-true (< (least-cpu-milliseconds work) (max 1 (/ one 2))))
    (check-equal? runs 3))

  (test-case "call-bounded reports results, exceptions, timeouts and memory"
    (check-equal? (call-bounded (lambda () 1)) '(ok 1))
    (check-match (call-bounded (lambda () (error 'x "y"))) (list 'raised (? exn:fail?)))
    (check-equal? (call-bounded (lambda () (let loop () (loop))) #:seconds 0.2) 'timeout)
    (when memory-bound?
      (check-equal? (call-bounded (lambda () (let loop ([xs '()]) (loop (cons (make-vector 1024) xs))))
                                  #:seconds 30 #:megabytes 16)
                    'memory))))
