#lang racket/base

;; Sends at once from a nonce manager, and sends killed, broken or refused among them.

(module+ test
  (require (only-in racket/list first range)
           racket/match
           rackunit
           web3
           (only-in "canned-node.rkt" breakable-thread within)
           (only-in "helpers/mock.rkt" raw-answer raw-transactions)
           "helpers/nonces.rkt"
           (only-in "helpers/signers.rkt" key0 signer0)
           (only-in "util.rkt" anvil-alice anvil-bob))

  ;; A node that takes only the nonce after the last it took, and holds a send whose value is in
  ;; `held`, a table to semaphores, until its semaphore is posted, posting `arrived` first.
  (struct strict (taken most open held arrived log)
    #:methods gen:provider
    [(define (provider-request p method params)
       (set-box! (strict-log p) (cons method (unbox (strict-log p))))
       (sleep 0)
       (match method
         ["eth_getTransactionCount" (number->hex-string (length (unbox (strict-taken p))))]
         ["eth_sendRawTransaction" (take! p params)]
         ["eth_getTransactionReceipt" 'null]
         [_ (rpc-call method params #:provider answers-node)]))])

  (define answers-node (node))

  (define (strict-node [held (hasheqv)])
    (strict (box '()) (box 0) (box 0) held (make-semaphore) (box '())))

  (define (times-asked p method)
    (for/sum ([asked (in-list (unbox (strict-log p)))])
      (if (equal? asked method) 1 0)))

  (define (strict-counts p)
    (times-asked p "eth_getTransactionCount"))

  (define (take! p params)
    (match-define (strict taken most open held arrived _) p)
    (define tx (first (raw-transactions (list (cons "eth_sendRawTransaction" params)))))
    (dynamic-wind
      (lambda () (set-box! open (add1 (unbox open))))
      (lambda ()
        (set-box! most (max (unbox most) (unbox open)))
        (define gate (hash-ref held (transaction-value tx) #f))
        (when gate
          (semaphore-post arrived)
          (sync gate))
        (sleep 0)
        (unless (= (transaction-nonce tx) (length (unbox taken)))
          (raise-rpc-error "eth_sendRawTransaction" -32003 "nonce gap"))
        (set-box! taken (cons (transaction-value tx) (unbox taken)))
        (raw-answer params))
      (lambda () (set-box! open (sub1 (unbox open))))))

  (define (strict-values p) (sort (unbox (strict-taken p)) <))

  (define (await-all threads)
    (within 15 (lambda () (for ([t (in-list threads)]) (sync t)))))

  (test-case "T1: sends at once from one manager reach the node one at a time, nonces in order"
    (define p (strict-node))
    (define manager (nonce-manager signer0))
    (await-all (for/list ([t (in-range 12)])
                 (thread (lambda ()
                           (for ([i (in-range 5)]) (send manager p #:value (+ (* 5 t) i)))))))
    (check-equal? (strict-values p) (range 60))
    (check-equal? (list (unbox (strict-most p)) (strict-counts p)) '(1 1)))

  (test-case "T2: some of the sends at once refused leave no gap"
    (define p (strict-node))
    (define fussy (lambda (value) (zero? (modulo value 3))))
    (struct picky ()
      #:methods gen:signer
      [(define (signer-address _) anvil-alice)
       (define (signer-sign-transaction _ tx)
         (sleep 0)
         (when (fussy (transaction-value tx)) (error "no"))
         (sign-transaction key0 tx))])
    (define manager (nonce-manager (picky)))
    (await-all (for/list ([i (in-range 30)])
                 (thread (lambda () (with-handlers ([exn:fail? void]) (send manager p #:value i))))))
    (check-equal? (strict-values p) (filter (lambda (v) (not (fussy v))) (range 30))))

  ;; Runs `proc` while a send of value 1 waits at the node, holding the manager.
  (define (with-held-send proc)
    (define gate (make-semaphore))
    (define p (strict-node (hasheqv 1 gate)))
    (define manager (nonce-manager signer0))
    (define result (box #f))
    (define holder
      (breakable-thread
       (lambda () (set-box! result (outcome (lambda () (send manager p #:value 1)))))))
    (within 5 (lambda () (sync (strict-arrived p))))
    (proc p manager holder gate result))

  (define (send-in-thread manager p value)
    (thread (lambda () (send manager p #:value value))))

  (test-case "T3: a send waits for the one under way, and only on its own provider"
    (with-held-send
     (lambda (p manager holder gate _)
       (define waiting (send-in-thread manager p 2))
       (define elsewhere (strict-node))
       (await-all (list (send-in-thread manager elsewhere 3)))
       (check-equal? (strict-values elsewhere) '(3))
       (check-false (sync/timeout 0.1 waiting))
       (semaphore-post gate)
       (await-all (list holder waiting))
       (check-equal? (unbox (strict-taken p)) '(2 1)))))

  (test-case "T4: a thread killed at the node does not hold the manager, and the count is read again"
    (with-held-send
     (lambda (p manager holder _gate _result)
       (define waiting (send-in-thread manager p 2))
       (check-false (sync/timeout 0.1 waiting))
       (kill-thread holder)
       (await-all (list waiting))
       (await-all (list (send-in-thread manager p 3)))
       (check-equal? (list (unbox (strict-taken p)) (strict-counts p)) '((3 2) 2)))))

  (test-case "T5: a break at the node raises exn:break:web3:sent and gives the manager back"
    (with-held-send
     (lambda (p manager holder _gate result)
       (define waiting (send-in-thread manager p 2))
       (check-false (sync/timeout 0.1 waiting))
       (break-thread holder)
       (await-all (list holder waiting))
       (check-pred exn:break:web3:sent? (unbox result))
       (check-equal? (list (unbox (strict-taken p)) (strict-counts p)) '((2) 2)))))

  (test-case "T6: a send broken or killed while it waits has sent nothing and used no nonce"
    (with-held-send
     (lambda (p manager holder gate _)
       (define broken (box #f))
       (define waiting
         (breakable-thread
          (lambda () (set-box! broken (outcome (lambda () (send manager p #:value 2)))))))
       (define killed (send-in-thread manager p 3))
       (sync/timeout 0.1 waiting killed)
       (break-thread waiting)
       (kill-thread killed)
       (await-all (list waiting))
       (check-pred exn:break? (unbox broken))
       (check-false (exn:break:web3:sent? (unbox broken)))
       (semaphore-post gate)
       (await-all (list holder (send-in-thread manager p 4)))
       (check-equal? (list (unbox (strict-taken p)) (strict-counts p)) '((4 1) 1)))))

  (test-case "T7: a send that waits for its receipt does not hold the manager"
    (define p (strict-node))
    (define manager (nonce-manager signer0))
    (define waiting
      (thread (lambda () (send-transaction/receipt manager anvil-bob #:value 1 #:provider p))))
    (within 5 (lambda () (let loop () (when (null? (unbox (strict-taken p))) (sleep 0.01) (loop)))))
    (await-all (list (send-in-thread manager p 2)))
    (check-false (thread-dead? waiting))
    (kill-thread waiting)
    (check-equal? (unbox (strict-taken p)) '(2 1)))

  (test-case "T8: a reset waits for the send under way"
    (with-held-send
     (lambda (p manager holder gate _)
       (define resetting (thread (lambda () (nonce-manager-reset! manager))))
       (check-false (sync/timeout 0.1 resetting))
       (semaphore-post gate)
       (await-all (list holder resetting (send-in-thread manager p 2)))
       (check-equal? (list (unbox (strict-taken p)) (strict-counts p)) '((2 1) 2)))))

  (test-case "T9: a send from inside the manager's own send raises, and does not wait for itself"
    (define manager (nonce-manager signer0))
    (define inner (box #f))
    (define p
      (node (hash "eth_sendRawTransaction"
                  (lambda (params)
                    (unless (unbox inner)
                      (set-box! inner #t)
                      (set-box! inner (outcome (lambda () (send manager p)))))
                    (raw-answer params)))))
    (within 5 (lambda () (send manager p)))
    (check-pred exn:fail:web3? (unbox inner))
    (check-equal? (exn-message (unbox inner))
                  (format "send-transaction: a send from ~a is already under way in this thread"
                          anvil-alice))
    (check-equal? (sent-nonces p) '(0)))

  (test-case "T10: a send fills its transaction before it waits, so only sending is one at a time"
    (with-held-send
     (lambda (p manager holder gate _)
       (define waiting (send-in-thread manager p 2))
       (within 5 (lambda ()
                   (let loop ()
                     (when (< (times-asked p "eth_maxPriorityFeePerGas") 2)
                       (sleep 0.01)
                       (loop)))))
       (check-equal? (unbox (strict-taken p)) '())
       (semaphore-post gate)
       (await-all (list holder waiting))
       (check-equal? (unbox (strict-taken p)) '(2 1)))))

  (test-case "T11: a thread suspended at the node holds the manager until it resumes"
    (with-held-send
     (lambda (p manager holder gate _)
       (define waiting (send-in-thread manager p 2))
       (thread-suspend holder)
       (semaphore-post gate)
       (check-false (sync/timeout 0.1 waiting))
       (thread-resume holder)
       (await-all (list holder waiting))
       (check-equal? (list (unbox (strict-taken p)) (strict-counts p)) '((2 1) 1)))))

  (test-case "T12: a waiting send goes on when the one under way ends, though its thread lives on"
    (define gate (make-semaphore))
    (define p (strict-node (hasheqv 1 gate)))
    (define manager (nonce-manager signer0))
    (define holder (thread (lambda () (send manager p #:value 1) (sync never-evt))))
    (within 5 (lambda () (sync (strict-arrived p))))
    (define waiting (send-in-thread manager p 2))
    (check-false (sync/timeout 0.1 waiting))
    (semaphore-post gate)
    (await-all (list waiting))
    (check-false (thread-dead? holder))
    (kill-thread holder)
    (check-equal? (unbox (strict-taken p)) '(2 1))))
