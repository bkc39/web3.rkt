#lang racket/base

;; Nonces against a node in this process that keeps the transactions behind a gap, as anvil does: a
;; nonce given above the count, and random sequences of all that a nonce manager is asked for.  The
;; count it reports may be behind.

(module+ test
  (require (only-in racket/list first last range)
           racket/match
           rackunit
           web3
           (only-in (submod web3/private/nonce-manager internal) nonces-used-above)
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

  ;; `report` picks the count it reports from all it has had, the latest first.
  (define (make-pool-node [report first])
    (define taken (box (hasheqv)))
    (define counts (box '(0)))
    (define attempted (box #f))
    (define fault (box 'none))
    (define (take! nonce)
      (when (hash-has-key? (unbox taken) nonce)
        (raise-rpc-error "eth_sendRawTransaction" -32003 "nonce taken"))
      (set-box! taken (hash-set (unbox taken) nonce #t))
      (set-box! counts (cons (pending-count (unbox taken)) (unbox counts))))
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
      (number->hex-string (report (unbox counts))))
    (pool-node (node (hash "eth_getTransactionCount" answer-count
                           "eth_sendRawTransaction" answer-send))
               taken attempted fault))

  (define (count-reads p)
    (count-requests (method-names (mock-provider-calls p))))

  (test-case "P1: after a nonce given above the count, each send asks until the gap before it is full"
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
                  '(1 1 2 3 3 3))
    (check-equal? (sent-nonces p) '(0 3 1 2 4 5)))

  (test-case "P2: after a reset too, each send asks until the count is past a nonce given above it"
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

  ;; A manager's sends to a pool node.  `hashed` has the nonces that got their hash since the last
  ;; reset.
  (struct run (manager pool behind? hashed))

  ;; What is wrong with a nonce the manager gave, if the node held `taken`, or #f.  A node that is
  ;; behind may have it from a send whose answer was lost, or from before a reset.
  (define (nonce-problem nonce taken a-run)
    (match-define (run _ _ behind? (box hashed)) a-run)
    (define free (pending-count taken))
    (cond
      [(memv nonce hashed) (format "nonce ~a again" nonce)]
      [(> nonce free) (format "nonce ~a, with ~a free" nonce free)]
      [(and (< nonce free) (not behind?)) (format "nonce ~a, which is taken" nonce)]
      [else #f]))

  (define (send-problem a-run given going-wrong)
    (match-define (run manager (pool-node p (box taken) attempted fault) _ hashed) a-run)
    (set-box! attempted #f)
    (set-box! fault going-wrong)
    (define result (outcome (lambda () (send manager p #:nonce given))))
    (set-box! fault 'none)
    (define nonce (unbox attempted))
    (cond
      [(and (not given) nonce (nonce-problem nonce taken a-run))]
      [(string? result)
       (set-box! hashed (cons nonce (unbox hashed)))
       #f]
      [(exn:fail:contract? result) (exn-message result)]
      [(and (eq? going-wrong 'none) (not (hash-has-key? taken nonce)))
       (format "refused: ~a" (exn-message result))]
      [else #f]))

  (define (step-problem a-run step)
    (match-define (run manager (pool-node p (box taken) _ _) _ hashed) a-run)
    (match step
      ['(look) (nonce-problem (nonce-manager-nonce manager #:provider p) taken a-run)]
      ['(fill)
       (define tx (fill-transaction manager anvil-bob #:provider p))
       (nonce-problem (transaction-nonce tx) taken a-run)]
      ['(reset)
       (nonce-manager-reset! manager)
       (set-box! hashed '())
       #f]
      [(list 'send distance going-wrong)
       (define given (and distance (max 0 (+ (pending-count taken) distance))))
       (send-problem a-run given going-wrong)]))

  (define (first-problem steps report)
    (define pool (make-pool-node report))
    (define manager (nonce-manager (faulty-signer (pool-node-fault pool))))
    (define a-run (run manager pool (not (eq? report first)) (box '())))
    (for/or ([step (in-list steps)])
      (step-problem a-run step)))

  (define (any-of counts)
    (list-ref counts (random (length counts))))

  (test-case "P4: random sends, fills, looks and resets, failing in every way, never misplace a nonce"
    (parameterize ([current-pseudo-random-generator (seeded 8 4 1 6 5 3)])
      (for* ([_ (in-range 100)]
             [report (in-list (list first any-of last))])
        (define steps (random-steps))
        (check-false (first-problem steps report) (format "~a ~s" report steps)))))

  ;;;; nonces given above the count that got their hash

  (define (send-all manager p nonces)
    (for ([nonce (in-list nonces)]) (send manager p #:nonce nonce)))

  (test-case "P5: with a node whose count is stuck, no nonce that got its hash is given out again"
    (define p (node #:count (box 5)))
    (send-all (nonce-manager signer0) p '(#f 7 #f #f))
    (check-equal? (sent-nonces p) '(5 7 6 8)))

  (test-case "P6: the count goes past nonces given one after another above it, in any order"
    (for ([given (in-list '((7 8) (8 7) (5 7 8) (8 5 7)))])
      (define p (node #:count (box 5)))
      (define manager (nonce-manager signer0))
      (send-all manager p given)
      (define left (if (memv 5 given) '(6 9 10) '(5 6 9)))
      (send-all manager p '(#f #f #f))
      (check-equal? (sent-nonces p) (append given left))))

  (test-case "P7: a look and a fill go past a nonce given above the count that got its hash"
    (define p (node #:count (box 5)))
    (define manager (nonce-manager signer0))
    (define (look+fill)
      (list (nonce-manager-nonce manager #:provider p)
            (transaction-nonce (fill-transaction manager anvil-bob #:provider p))))
    (send-all manager p '(5 7))
    (check-equal? (look+fill) '(6 6))
    (send manager p)
    (check-equal? (look+fill) '(8 8))
    (send manager p)
    (check-equal? (sent-nonces p) '(5 7 6 8)))

  (test-case "P8: a nonce given above the count that got no hash is given out, one that did is not"
    (for* ([going-wrong (in-list '(refused lost broken))]
           [report (in-list (list first last))])
      (match-define (pool-node p _ _ fault) (make-pool-node report))
      (define manager (nonce-manager signer0))
      (send manager p)
      (set-box! fault going-wrong)
      (check-pred exn? (outcome (lambda () (send manager p #:nonce 2))))
      (set-box! fault 'none)
      (send-all manager p '(3 #f #f #f))
      (check-equal? (sent-nonces p) '(0 2 3 1 2 4) (format "~a ~a" going-wrong report))))

  (test-case "P9: a nonce given above the count that the node dropped is given out only after a reset"
    (for ([row (in-list '((() (#f #f #f) (0 2 1 2 3))
                          ((#f #f) (#f #f) (0 2 1 3 2 4))))])
      (match-define (list before-reset after-reset nonces) row)
      (match-define (pool-node p taken _ _) (make-pool-node))
      (define manager (nonce-manager signer0))
      (send-all manager p '(#f 2))
      (set-box! taken (hash-remove (unbox taken) 2))
      (send-all manager p before-reset)
      (nonce-manager-reset! manager)
      (send-all manager p after-reset)
      (check-equal? (sent-nonces p) nonces)))

  (test-case "P10: once the gap before nonces given above the count is filled, no send asks"
    (define p (pool-node-provider (make-pool-node)))
    (send-all (nonce-manager signer0) p '(#f 2 3 #f #f #f))
    (check-equal? (list (sent-nonces p) (count-reads p)) '((0 2 3 1 4 5) 2)))

  (test-case "P11: a manager keeps the nonces given above the count until the count is past them"
    (define count (box 5))
    (define p (node #:count count))
    (define manager (nonce-manager signer0))
    (define (kept-after . nonces)
      (send-all manager p nonces)
      (match-define (list kept) (nonces-used-above manager))
      kept)
    (check-equal? (kept-after 9 7 7 #f) '(7 9))
    (check-equal? (kept-after #f) '(9))
    (set-box! count 20)
    (check-equal? (kept-after #f) '())
    (check-equal? (kept-after 3 30) '(30))
    (nonce-manager-reset! manager)
    (check-equal? (kept-after) '()))

  (test-case "P12: the last nonce there is, given above the count, is not counted as used"
    (define last-nonce (sub1 (expt 2 64)))
    (define p (node #:count (box (sub1 last-nonce))))
    (send-all (nonce-manager signer0) p (list last-nonce #f #f))
    (check-equal? (sent-nonces p) (list last-nonce (sub1 last-nonce) last-nonce)))

  ;; What the one count of `manager` keeps after sends with `nonces`.
  (define (kept-after manager p nonces)
    (send-all manager p nonces)
    (match-define (list kept) (nonces-used-above manager))
    kept)

  (test-case "P13: a program that gives every nonce keeps one entry, and not one for each send"
    (define p (node))
    (define manager (nonce-manager signer0))
    (check-equal? (kept-after manager p (range 200)) '((0 . 199)))
    (check-equal? (kept-after manager p '(#f)) '())
    (check-equal? (last (sent-nonces p)) 200))

  (test-case "P14: two runs of nonces given become one when the nonce between them is given"
    (define p (node #:count (box 5)))
    (define manager (nonce-manager signer0))
    (check-equal? (kept-after manager p '(10 11 7 8)) '((7 . 8) (10 . 11)))
    (check-equal? (kept-after manager p '(8 14)) '((7 . 8) (10 . 11) 14))
    (check-equal? (kept-after manager p '(9)) '((7 . 11) 14))
    (check-equal? (kept-after manager p '(13 6)) '((6 . 11) (13 . 14)))
    (check-equal? (kept-after manager p '(#f #f #f)) '())
    (check-equal? (sent-nonces p) '(10 11 7 8 8 14 9 13 6 5 12 15)))

  (test-case "P15: the count goes past a run of nonces given, and later past the next"
    (define p (node #:count (box 5)))
    (define manager (nonce-manager signer0))
    (check-equal? (kept-after manager p '(6 7 9 10 #f)) '((9 . 10)))
    (check-equal? (kept-after manager p '(#f)) '())
    (send manager p)
    (check-equal? (sent-nonces p) '(6 7 9 10 5 8 11)))

  (test-case "P16: a node's count inside a run of nonces given goes past the whole run"
    (define p (node #:count (box 9)))
    (define manager (nonce-manager signer0))
    (check-equal? (kept-after manager p '(7 8 9 10 #f)) '())
    (check-equal? (sent-nonces p) '(7 8 9 10 11)))

  (test-case "P17: a nonce given to one provider is not counted as used for another"
    (define left (node #:count (box 5)))
    (define right (node #:count (box 5)))
    (define manager (nonce-manager signer0))
    (send manager right)
    (send manager left #:nonce 7)
    (send-all manager right '(#f #f #f))
    (check-equal? (sent-nonces right) '(5 6 7 8)))

  (test-case "P18: a node's count that jumps past a run of nonces given and into the next passes both"
    (define count (box 5))
    (define p (node #:count count))
    (define manager (nonce-manager signer0))
    (send-all manager p '(7 8 12 13 14))
    (set-box! count 13)
    (send manager p)
    (check-equal? (sent-nonces p) '(7 8 12 13 14 15))))
