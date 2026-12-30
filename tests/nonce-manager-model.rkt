#lang racket/base

;; Nonces against a node in this process that keeps the transactions behind a gap, as anvil does: a
;; nonce given above the count, and random sequences of all that a nonce manager is asked for.

(module+ test
  (require racket/match
           rackunit
           web3
           (only-in "helpers/mock.rkt" method-names outcome raw-answer raw-transactions)
           "helpers/nonces.rkt"
           (only-in "helpers/signers.rkt" key0 signer0)
           (only-in "util.rkt" anvil-alice anvil-bob filled-hash seeded))

  ;; `taken` has the nonces it holds, `attempted` the nonce of the last transaction it was sent, and
  ;; `fault` what goes wrong with a send, or 'none.
  (struct pool-node (provider taken attempted fault))

  (define (pending-count taken)
    (for/first ([nonce (in-naturals)]
                #:unless (hash-has-key? taken nonce))
      nonce))

  (define (make-pool-node)
    (define taken (box (hasheqv)))
    (define attempted (box #f))
    (define fault (box 'none))
    (define (take! nonce)
      (when (hash-has-key? (unbox taken) nonce)
        (raise-rpc-error "eth_sendRawTransaction" -32003 "nonce taken"))
      (set-box! taken (hash-set (unbox taken) nonce #t)))
    (define (answer-send params)
      (match-define (list tx) (raw-transactions (list (cons "eth_sendRawTransaction" params))))
      (define nonce (transaction-nonce tx))
      (set-box! attempted nonce)
      (match (unbox fault)
        ['refused (raise-rpc-error "eth_sendRawTransaction" -32000 "no")]
        ['lost (error "lost on its way")]
        ['answer-lost (take! nonce) (error "lost on its way back")]
        ['other-hash (take! nonce) (filled-hash #\b)]
        ['broken (raise (exn:break "break" (current-continuation-marks) (let/ec k k)))]
        [_ (take! nonce) (raw-answer params)]))
    (define (answer-count _params)
      (when (eq? (unbox fault) 'unread)
        (raise-rpc-error "eth_getTransactionCount" -32000 "down"))
      (number->hex-string (pending-count (unbox taken))))
    (pool-node (node (hash "eth_getTransactionCount" answer-count
                           "eth_sendRawTransaction" answer-send))
               taken attempted fault))

  (define (count-reads p)
    (count-requests (method-names (mock-provider-calls p))))

  (test-case "P1: after a nonce given above the count, each send asks until the count is past it"
    (define p (pool-node-provider (make-pool-node)))
    (define manager (nonce-manager signer0))
    (define (reads-after-send #:nonce [nonce #f])
      (send manager p #:nonce nonce)
      (count-reads p))
    (check-equal? (list (reads-after-send)
                        (reads-after-send #:nonce 3)
                        (reads-after-send)
                        (reads-after-send)
                        (reads-after-send)
                        (reads-after-send))
                  '(1 1 2 3 4 4))
    (check-equal? (sent-nonces p) '(0 3 1 2 4 5)))

  (test-case "P2: a reset does not forget a nonce given above the count"
    (define p (pool-node-provider (make-pool-node)))
    (define manager (nonce-manager signer0))
    (send manager p #:nonce 2)
    (send manager p)
    (nonce-manager-reset! manager)
    (for ([_ (in-range 3)]) (send manager p))
    (check-equal? (list (sent-nonces p) (count-reads p)) '((2 0 1 3 4) 3)))

  (test-case "P3: a nonce given above the count is not given out again when its answer was lost"
    (match-define (pool-node p _ _ fault) (make-pool-node))
    (define manager (nonce-manager signer0))
    (send manager p)
    (set-box! fault 'answer-lost)
    (check-pred exn:fail:web3:sent? (outcome (lambda () (send manager p #:nonce 2))))
    (set-box! fault 'none)
    (for ([_ (in-range 2)]) (send manager p))
    (check-equal? (sent-nonces p) '(0 2 1 3)))

  ;;;; the model

  (define faults '(refused lost answer-lost other-hash broken unread unsigned))

  (struct faulty-signer (fault)
    #:methods gen:signer
    [(define (signer-address _) anvil-alice)
     (define (signer-sign-transaction signer tx)
       (when (eq? (unbox (faulty-signer-fault signer)) 'unsigned)
         (error "the wallet said no"))
       (sign-transaction key0 tx))])

  (define (random-fault)
    (list-ref faults (random (length faults))))

  ;; A send's nonce is written as its distance from the node's count, or #f for none.
  (define (random-step)
    (match (random 10)
      [(or 0 1 2) '(send #f none)]
      [3 `(send #f ,(random-fault))]
      [4 `(send ,(- (random 5) 1) ,(random-fault))]
      [(or 5 6) `(send ,(- (random 5) 1) none)]
      [7 '(fill)]
      [8 '(look)]
      [9 '(reset)]))

  (define (random-steps)
    (append (for/list ([_ (in-range (random 25))]) (random-step)) '((look))))

  ;; What is wrong with a nonce the manager gave, if the node held `taken`, or #f.
  (define (nonce-problem nonce taken)
    (define free (pending-count taken))
    (cond
      [(= nonce free) #f]
      [(hash-has-key? taken nonce) (format "nonce ~a again" nonce)]
      [else (format "nonce ~a, with ~a free" nonce free)]))

  (define (send-problem manager pool given going-wrong)
    (match-define (pool-node p (box taken) attempted fault) pool)
    (set-box! attempted #f)
    (set-box! fault going-wrong)
    (define result (outcome (lambda () (send manager p #:nonce given))))
    (set-box! fault 'none)
    (define nonce (unbox attempted))
    (cond
      [(and (not given) nonce (nonce-problem nonce taken))]
      [(string? result) #f]
      [(exn:fail:contract? result) (exn-message result)]
      [(and (eq? going-wrong 'none) (not (and given (hash-has-key? taken given))))
       (format "refused: ~a" (exn-message result))]
      [else #f]))

  (define (step-problem manager pool step)
    (match-define (pool-node p (box taken) _ _) pool)
    (match step
      ['(look) (nonce-problem (nonce-manager-nonce manager #:provider p) taken)]
      ['(fill)
       (define tx (fill-transaction manager anvil-bob #:provider p))
       (nonce-problem (transaction-nonce tx) taken)]
      ['(reset)
       (nonce-manager-reset! manager)
       #f]
      [(list 'send distance going-wrong)
       (define given (and distance (max 0 (+ (pending-count taken) distance))))
       (send-problem manager pool given going-wrong)]))

  (define (first-problem steps)
    (define pool (make-pool-node))
    (define manager (nonce-manager (faulty-signer (pool-node-fault pool))))
    (for/or ([step (in-list steps)])
      (step-problem manager pool step)))

  (test-case "P4: random sends, fills, looks and resets, failing in every way, never misplace a nonce"
    (parameterize ([current-pseudo-random-generator (seeded 8 4 1 6 5 3)])
      (for ([_ (in-range 300)])
        (define steps (random-steps))
        (check-false (first-problem steps) (format "~s" steps))))))
