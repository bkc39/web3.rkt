#lang racket/base

;; A signer with a count of the nonces it has used.  A count is one state replaced whole, so a holder
;; killed at any point has changed it or not, and the next send takes a dead one's place.

(require racket/match
         (only-in "exn.rkt" raise-web3-error)
         (only-in "signer.rkt" gen:signer generic-signer-address write-signer))

(provide call-with-nonce
         new-nonce-manager
         next-nonce
         nonce-manager-reset!
         nonce-manager-signer
         nonce-manager?)

(struct nonce-manager (signer address counts)
  #:property prop:custom-write
  (lambda (manager port _mode)
    (write-signer 'nonce-manager (nonce-manager-address manager) port))
  #:methods gen:signer
  [(define (signer-address manager) (generic-signer-address (nonce-manager-signer manager)))])

(define (new-nonce-manager signer address)
  (nonce-manager signer address (box '())))

;; `provider` is a weak box.
(struct count (provider chain-id state))

;; `next` is the first nonce not known to be used, or #f.  The next send has it when `settled?`, and
;; otherwise that nonce or a later one.  A count that is held is not settled until its send has its
;; hash.
(struct state (holder next settled?))
(struct holder (thread released))

(define (count-of manager provider chain-id)
  (define counts (nonce-manager-counts manager))
  (define (sought? c)
    (and (eq? (weak-box-value (count-provider c)) provider) (= (count-chain-id c) chain-id)))
  (define (kept? c)
    (weak-box-value (count-provider c)))
  (let retry ()
    (define old (unbox counts))
    (cond
      [(findf sought? old)]
      [else
       (define new (count (make-weak-box provider) chain-id (box (state #f #f #f))))
       (if (box-cas! counts old (cons new (filter kept? old))) new (retry))])))

;; Gives `proc` the next nonce and whether it was settled.  No other thread changes a count while its
;; holder lives.
(define (call-with-count-held who manager held proc)
  (define breaks? (break-enabled))
  (parameterize-break #f
    (define-values (next settled?) (hold! who manager held breaks?))
    (dynamic-wind
      void
      (lambda () (parameterize-break breaks? (proc next settled?)))
      (lambda () (release! held)))))

(define (hold! who manager held breaks?)
  (define wait (if breaks? sync/enable-break sync))
  (define me (holder (current-thread) (make-semaphore)))
  (let retry ()
    (define old (unbox (count-state held)))
    (match-define (state holding next settled?) old)
    (cond
      [(or (not holding) (thread-dead? (holder-thread holding)))
       (if (box-cas! (count-state held) old (state me next #f))
           (values next settled?)
           (retry))]
      [(eq? (holder-thread holding) (current-thread))
       (raise-web3-error who "a send from ~a is already under way in this thread"
                         (nonce-manager-address manager))]
      [else
       (wait (thread-dead-evt (holder-thread holding))
             (semaphore-peek-evt (holder-released holding)))
       (retry)])))

(define (release! held)
  (match-define (state holding next settled?) (unbox (count-state held)))
  (set-box! (count-state held) (state #f next settled?))
  (semaphore-post (holder-released holding)))

(define (set-next! held next settled?)
  (match-define (state holding _ _) (unbox (count-state held)))
  (set-box! (count-state held) (state holding next settled?)))

(define (read-next! held next settled? read)
  (define nonce (if settled? next (max (read) (or next 0))))
  (set-next! held nonce #f)
  nonce)

(define (settle! held nonce)
  (define after (add1 nonce))
  (if (< after (expt 2 64))
      (set-next! held after #t)
      (set-next! held #f #f)))

(define (call-with-nonce who manager provider chain-id given read send)
  (define held (count-of manager provider chain-id))
  (call-with-count-held
   who manager held
   (lambda (known settled?)
     (define next (if given known (read-next! held known settled? read)))
     (define nonce (or given next))
     (begin0 (send nonce)
             (when (eqv? nonce next)
               (settle! held nonce))))))

(define (next-nonce who manager provider chain-id read)
  (define held (count-of manager provider chain-id))
  (call-with-count-held who manager held
                        (lambda (next settled?) (read-next! held next settled? read))))

(define (nonce-manager-reset! manager)
  (for ([held (in-list (unbox (nonce-manager-counts manager)))])
    (call-with-count-held 'nonce-manager-reset! manager held
                          (lambda (_next _settled?) (set-next! held #f #f)))))
