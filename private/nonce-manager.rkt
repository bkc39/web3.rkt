#lang racket/base

(require (only-in racket/match match match-define)
         (only-in "exn.rkt" exn:fail:web3 raise-web3-error)
         (only-in "signer.rkt" gen:signer generic-signer-address write-signer))

(provide call-with-nonce
         new-nonce-manager
         next-nonce
         nonce-manager-reset!
         nonce-manager-signer
         nonce-manager?)

(module* internal #f
  (provide counted-providers
           nonces-used-above))

(struct nonce-manager (signer address counts)
  #:property prop:custom-write
  (lambda (manager port _mode)
    (write-signer 'nonce-manager (nonce-manager-address manager) port))
  #:methods gen:signer
  [(define (signer-address manager) (generic-signer-address (nonce-manager-signer manager)))])

(define (new-nonce-manager signer address)
  (nonce-manager signer address (box '())))

(struct nonce-count (weak-provider chain-id state-box))

;; `next` is the first nonce not known to be used, or #f.  The next send has it when `settled?`, and
;; otherwise that nonce or a later one.  `highest` is the highest nonce sent, or -1, and a count is
;; settled only past it.  `used-above` has the nonces given that got their hash while they were above
;; `next` or it was #f, in increasing order; `next` goes past them.  A count that is held is not
;; settled until its send has its hash.  A state is replaced whole, so a holder killed at any point
;; has changed it or not; the next send takes a dead holder's place.
(struct state (holder next settled? highest used-above))
(struct holder (thread released))

(define last-nonce (sub1 (expt 2 64)))

(define (count-provider count)
  (weak-box-value (nonce-count-weak-provider count)))

;; #f where the provider is gone.
(define (counted-providers manager)
  (map count-provider (unbox (nonce-manager-counts manager))))

(define (nonces-used-above manager)
  (for/list ([count (in-list (unbox (nonce-manager-counts manager)))])
    (state-used-above (count-state count))))

(define (count-for! manager provider chain-id)
  (define counts (nonce-manager-counts manager))
  (define (sought? count)
    (and (eq? (count-provider count) provider) (= (nonce-count-chain-id count) chain-id)))
  (let retry ()
    (define old (unbox counts))
    (cond
      [(findf sought? old)]
      [else
       (define new (nonce-count (make-weak-box provider) chain-id (box (state #f #f #f -1 '()))))
       (if (box-cas! counts old (cons new (filter count-provider old))) new (retry))])))

(define (count-state count)
  (unbox (nonce-count-state-box count)))

;; No other thread changes a count while its holder lives.
(define (set-count-state! count new)
  (set-box! (nonce-count-state-box count) new))

(define (call-with-count who manager count refuse proc)
  (define breaks? (break-enabled))
  (define entered? #f)
  (define (enter)
    (when entered? (refuse))
    (set! entered? #t))
  (parameterize-break #f
    (define-values (next settled?) (hold! who manager count breaks?))
    (dynamic-wind
      enter
      (lambda () (parameterize-break breaks? (proc next settled?)))
      (lambda () (release! count)))))

(define (hold! who manager count breaks?)
  (define wait (if breaks? sync/enable-break sync))
  (define taking (holder (current-thread) (make-semaphore)))
  (let retry ()
    (define old (count-state count))
    (match-define (state current next settled? _ _) old)
    (cond
      [(or (not current) (thread-dead? (holder-thread current)))
       (if (box-cas! (nonce-count-state-box count) old
                     (struct-copy state old [holder taking] [settled? #f]))
           (values next settled?)
           (retry))]
      [(eq? (holder-thread current) (current-thread))
       (raise-web3-error who "a send from ~a is already under way in this thread"
                         (nonce-manager-address manager))]
      [else
       (wait (thread-dead-evt (holder-thread current))
             (semaphore-peek-evt (holder-released current)))
       (retry)])))

(define (release! count)
  (define old (count-state count))
  (set-count-state! count (struct-copy state old [holder #f]))
  (semaphore-post (holder-released (state-holder old))))

(define (pass-used nonce used)
  (match used
    [(cons lowest higher)
     #:when (<= lowest nonce)
     (pass-used (max nonce (add1 lowest)) higher)]
    [_ (values nonce used)]))

(define (move-to! count nonce known?)
  (define old (count-state count))
  (define-values (next used-above) (pass-used nonce (state-used-above old)))
  (set-count-state! count
                    (struct-copy state old
                                 [next next]
                                 [settled? (and known? (> next (state-highest old)))]
                                 [used-above used-above]))
  next)

(define (forget! count)
  (set-count-state! count
                    (struct-copy state (count-state count)
                                 [next #f] [settled? #f] [used-above '()])))

(define (read-next! count next settled? read-count)
  (move-to! count (if settled? next (max (read-count) (or next 0))) #f))

;; Before it is sent, since a send that is killed or gets no hash may still have reached the node.
(define (mark-sent! count nonce)
  (define old (count-state count))
  (set-count-state! count (struct-copy state old [highest (max nonce (state-highest old))])))

(define (move-past! count nonce known?)
  (if (< nonce last-nonce)
      (move-to! count (add1 nonce) known?)
      (forget! count)))

(define (add-used-above! count nonce)
  (define old (count-state count))
  (define used-above (sort (cons nonce (remv nonce (state-used-above old))) <))
  (set-count-state! count (struct-copy state old [used-above used-above])))

;; `send` gets its nonce and `refuse-as!`: once that is called with an `->exn`, the send entered again
;; raises what `->exn` makes of the refusal.
(define (call-with-nonce who manager provider chain-id given read-count send)
  (define count (count-for! manager provider chain-id))
  (define ->refusal values)
  (define (refuse-as! ->exn)
    (set! ->refusal ->exn))
  (define (refuse)
    (raise (->refusal (exn:fail:web3 (format "~a: a send from ~a cannot be entered again"
                                             who (nonce-manager-address manager))
                                     (current-continuation-marks)))))
  (call-with-count
   who manager count refuse
   (lambda (stored settled?)
     (define next (if given stored (read-next! count stored settled? read-count)))
     (define nonce (or given next))
     (mark-sent! count nonce)
     (begin0 (send nonce refuse-as!)
             (cond
               [(eqv? nonce next) (move-past! count nonce (or settled? (not given)))]
               [(< (or next -1) nonce last-nonce) (add-used-above! count nonce)])))))

(define (next-nonce who manager provider chain-id read-count)
  (define count (count-for! manager provider chain-id))
  (define (refuse)
    (raise-web3-error who "the nonce of ~a was being read, and cannot be entered again"
                      (nonce-manager-address manager)))
  (call-with-count who manager count refuse
                   (lambda (next settled?) (read-next! count next settled? read-count))))

(define (nonce-manager-reset! manager)
  (for ([count (in-list (unbox (nonce-manager-counts manager)))])
    (call-with-count 'nonce-manager-reset! manager count void
                     (lambda (_next _settled?) (forget! count)))))
