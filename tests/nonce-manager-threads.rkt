#lang racket/base

;; Sends at once from a nonce manager, sends killed, broken or refused among them, and sends left by
;; a continuation jump and entered again.

(module+ test
  (require (only-in racket/list range)
           racket/match
           rackunit
           web3
           (only-in "canned-node.rkt" breakable-thread within)
           (only-in "helpers/entry-points.rkt"
                    contract-entries contract-entry-kind contract-entry-run contract-entry-who)
           (only-in "helpers/mock.rkt" outcome raw-answer raw-transactions)
           "helpers/nonces.rkt"
           (only-in "helpers/signers.rkt" key0 signer0)
           (only-in "util.rkt" anvil-alice anvil-bob))

  ;; A node that takes only the nonce after the last it took, and holds a send whose value is in
  ;; `gates`, a table to semaphores, until its semaphore is posted, posting `arrived` first.
  (struct in-order-node (taken most-open open gates arrived log)
    #:methods gen:provider
    [(define (provider-request p method params)
       (log-method! (in-order-node-log p) method)
       (sleep 0)
       (match method
         ["eth_getTransactionCount" (number->hex-string (length (taken-by p)))]
         ["eth_sendRawTransaction" (call-with-request-open p (lambda () (take! p params)))]
         ["eth_getTransactionReceipt" 'null]
         [_ (rpc-call method params #:provider answers-node)]))])

  (define answers-node (node))

  (define (make-in-order-node [gates (hasheqv)])
    (in-order-node (box '()) (box 0) (box 0) gates (make-semaphore) (box '())))

  (define (log-method! log method)
    (define methods (unbox log))
    (unless (box-cas! log methods (cons method methods))
      (log-method! log method)))

  (define (methods-asked p)
    (unbox (in-order-node-log p)))

  (define (count-reads p)
    (count-requests (methods-asked p)))

  ;; The values of the transactions it took, the last one first.
  (define (taken-by p)
    (unbox (in-order-node-taken p)))

  (define (call-with-request-open p proc)
    (match-define (in-order-node _ most-open open _ _ _) p)
    (dynamic-wind
      (lambda ()
        (set-box! open (add1 (unbox open)))
        (set-box! most-open (max (unbox most-open) (unbox open))))
      proc
      (lambda () (set-box! open (sub1 (unbox open))))))

  (define (take! p params)
    (match-define (in-order-node taken _ _ gates arrived _) p)
    (match-define (list tx) (raw-transactions (list (cons "eth_sendRawTransaction" params))))
    (define gate (hash-ref gates (transaction-value tx) #f))
    (when gate
      (semaphore-post arrived)
      (sync gate))
    (sleep 0)
    (unless (= (transaction-nonce tx) (length (unbox taken)))
      (raise-rpc-error "eth_sendRawTransaction" -32003 "nonce gap"))
    (set-box! taken (cons (transaction-value tx) (unbox taken)))
    (raw-answer params))

  (define (wait-until done?)
    (within 5 (lambda ()
                (let loop ()
                  (unless (done?)
                    (sleep 0.01)
                    (loop))))))

  (define (await-all threads)
    (within 15 (lambda () (for ([t (in-list threads)]) (sync t)))))

  (test-case "T1: sends at once from one manager reach the node one at a time, nonces in order"
    (define p (make-in-order-node))
    (define manager (nonce-manager signer0))
    (await-all (for/list ([t (in-range 12)])
                 (thread (lambda ()
                           (for ([i (in-range 5)]) (send manager p #:value (+ (* 5 t) i)))))))
    (check-equal? (sort (taken-by p) <) (range 60))
    (check-equal? (list (unbox (in-order-node-most-open p)) (count-reads p)) '(1 1)))

  (test-case "T2: some of the sends at once refused leave no gap"
    (define p (make-in-order-node))
    (define (refused? value) (zero? (modulo value 3)))
    (struct picky ()
      #:methods gen:signer
      [(define (signer-address _) anvil-alice)
       (define (signer-sign-transaction _ tx)
         (sleep 0)
         (when (refused? (transaction-value tx)) (error "no"))
         (sign-transaction key0 tx))])
    (define manager (nonce-manager (picky)))
    (await-all (for/list ([i (in-range 30)])
                 (thread (lambda () (with-handlers ([exn:fail? void]) (send manager p #:value i))))))
    (check-equal? (sort (taken-by p) <) (filter (lambda (value) (not (refused? value))) (range 30))))

  ;; Runs `proc` while a send of value 1 waits at the node, holding the manager.
  (define (call-with-held-send proc)
    (define gate (make-semaphore))
    (define p (make-in-order-node (hasheqv 1 gate)))
    (define manager (nonce-manager signer0))
    (define result (box #f))
    (define holder
      (breakable-thread
       (lambda () (set-box! result (outcome (lambda () (send manager p #:value 1)))))))
    (within 5 (lambda () (sync (in-order-node-arrived p))))
    (proc p manager holder gate result))

  (define (send-in-thread manager p value)
    (thread (lambda () (send manager p #:value value))))

  (test-case "T3: a send waits for the one under way, and only on its own provider"
    (call-with-held-send
     (lambda (p manager holder gate _)
       (define waiting (send-in-thread manager p 2))
       (define elsewhere (make-in-order-node))
       (await-all (list (send-in-thread manager elsewhere 3)))
       (check-equal? (taken-by elsewhere) '(3))
       (check-false (sync/timeout 0.1 waiting))
       (semaphore-post gate)
       (await-all (list holder waiting))
       (check-equal? (taken-by p) '(2 1)))))

  (test-case "T4: a thread killed at the node does not hold the manager, and the count is read again"
    (call-with-held-send
     (lambda (p manager holder _gate _result)
       (define waiting (send-in-thread manager p 2))
       (check-false (sync/timeout 0.1 waiting))
       (kill-thread holder)
       (await-all (list waiting))
       (await-all (list (send-in-thread manager p 3)))
       (check-equal? (list (taken-by p) (count-reads p)) '((3 2) 2)))))

  (test-case "T5: a break at the node raises exn:break:web3:sent and gives the manager back"
    (call-with-held-send
     (lambda (p manager holder _gate result)
       (define waiting (send-in-thread manager p 2))
       (check-false (sync/timeout 0.1 waiting))
       (break-thread holder)
       (await-all (list holder waiting))
       (check-pred exn:break:web3:sent? (unbox result))
       (check-equal? (list (taken-by p) (count-reads p)) '((2) 2)))))

  (test-case "T6: a send broken or killed while it waits has sent nothing and used no nonce"
    (call-with-held-send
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
       (check-equal? (list (taken-by p) (count-reads p)) '((4 1) 1)))))

  (test-case "T7: a send that waits for its receipt does not hold the manager"
    (define p (make-in-order-node))
    (define manager (nonce-manager signer0))
    (define waiting
      (thread (lambda () (send-transaction/receipt manager anvil-bob #:value 1 #:provider p))))
    (wait-until (lambda () (pair? (taken-by p))))
    (await-all (list (send-in-thread manager p 2)))
    (check-false (thread-dead? waiting))
    (kill-thread waiting)
    (check-equal? (taken-by p) '(2 1)))

  (test-case "T8: a reset waits for the send under way"
    (call-with-held-send
     (lambda (p manager holder gate _)
       (define resetting (thread (lambda () (nonce-manager-reset! manager))))
       (check-false (sync/timeout 0.1 resetting))
       (semaphore-post gate)
       (await-all (list holder resetting (send-in-thread manager p 2)))
       (check-equal? (list (taken-by p) (count-reads p)) '((2 1) 2)))))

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
    (call-with-held-send
     (lambda (p manager holder gate _)
       (define waiting (send-in-thread manager p 2))
       (wait-until (lambda () (= (times-asked "eth_maxPriorityFeePerGas" (methods-asked p)) 2)))
       (check-equal? (taken-by p) '())
       (semaphore-post gate)
       (await-all (list holder waiting))
       (check-equal? (taken-by p) '(2 1)))))

  (test-case "T11: a thread suspended at the node holds the manager until it resumes"
    (call-with-held-send
     (lambda (p manager holder gate _)
       (define waiting (send-in-thread manager p 2))
       (thread-suspend holder)
       (semaphore-post gate)
       (check-false (sync/timeout 0.1 waiting))
       (thread-resume holder)
       (await-all (list holder waiting))
       (check-equal? (list (taken-by p) (count-reads p)) '((2 1) 1)))))

  (test-case "T12: a waiting send goes on when the one under way ends, though its thread lives on"
    (define gate (make-semaphore))
    (define p (make-in-order-node (hasheqv 1 gate)))
    (define manager (nonce-manager signer0))
    (define holder (thread (lambda () (send manager p #:value 1) (sync never-evt))))
    (within 5 (lambda () (sync (in-order-node-arrived p))))
    (define waiting (send-in-thread manager p 2))
    (check-false (sync/timeout 0.1 waiting))
    (semaphore-post gate)
    (await-all (list waiting))
    (check-false (thread-dead? holder))
    (kill-thread holder)
    (check-equal? (taken-by p) '(2 1)))

  (define left-tag (make-continuation-prompt-tag 'left))

  ;; Leaves the `left-at` that is running, for `point`.
  (define (leave point)
    (call-with-composable-continuation
     (lambda (enter-again) (abort-current-continuation left-tag point enter-again))
     left-tag))

  ;; Leaves the send while it signs a transaction of value 9.
  (struct yielding-signer ()
    #:methods gen:signer
    [(define (signer-address _) anvil-alice)
     (define (signer-sign-transaction _ tx)
       (when (= (transaction-value tx) 9)
         (leave 'signing))
       (sign-transaction key0 tx))])

  ;; Runs `thunk` until it is left at `point`, and gives a procedure that enters it again there, each
  ;; time it is called, and gives its outcome.
  (define (left-at point thunk)
    (define (enter proc)
      (call-with-continuation-prompt proc left-tag values))
    (define-values (left enter-again) (enter (lambda () (values (outcome thunk) #f))))
    (check-equal? left point)
    (lambda ()
      (define-values (result _) (enter enter-again))
      result))

  (define (left-send manager p)
    (left-at 'signing (lambda () (send manager p #:value 9))))

  (define (refusal who)
    (format "~a: a send from ~a cannot be entered again" who anvil-alice))

  (define (check-not-entered e)
    (check-pred exn:fail:web3? e)
    (check-false (exn:fail:web3:sent? e))
    (check-equal? (exn-message e) (refusal 'send-transaction)))

  ;; `tx` is the transaction that the send handed over.
  (define (check-sent-not-entered e who tx)
    (check-pred exn:fail:web3:sent? e)
    (match-define (exn:fail:web3:sent message _ tx-hash stx cause) e)
    (check-equal? (signed-transaction-transaction stx) tx)
    (check-equal? tx-hash (signed-transaction-hash stx))
    (check-equal? message
                  (format "~a: sent transaction ~a, outcome unknown: ~a" who tx-hash (refusal who)))
    (check-false (exn:fail:web3:sent? cause))
    (check-pred exn:fail:web3? cause)
    (check-equal? (exn-message cause) (refusal who)))

  (test-case "T13: a send left by a continuation jump and entered again raises, and sends nothing"
    (define p (make-in-order-node))
    (define manager (nonce-manager (yielding-signer)))
    (define enter-again (left-send manager p))
    (check-not-entered (enter-again))
    (check-equal? (taken-by p) '())
    (define enter-late (left-send manager p))
    (send manager p #:value 1)
    (check-not-entered (enter-late))
    (send manager p #:value 2)
    (check-equal? (taken-by p) '(2 1))
    (check-equal? (times-asked "eth_sendRawTransaction" (methods-asked p)) 2))

  (test-case "T14: a send entered again leaves another thread's send at the node as it is"
    (define gate (make-semaphore))
    (define p (make-in-order-node (hasheqv 1 gate)))
    (define manager (nonce-manager (yielding-signer)))
    (define enter-again (left-send manager p))
    (define result (box #f))
    (define holder
      (thread (lambda () (set-box! result (outcome (lambda () (send manager p #:value 1)))))))
    (within 5 (lambda () (sync (in-order-node-arrived p))))
    (define waiting (send-in-thread manager p 2))
    (check-not-entered (enter-again))
    (check-false (sync/timeout 0.1 waiting))
    (semaphore-post gate)
    (await-all (list holder waiting))
    (check-pred string? (unbox result))
    (check-equal? (list (taken-by p) (unbox (in-order-node-most-open p))) '((2 1) 1)))

  (test-case "T15: a look and a fill wait for the send under way, and answer after it"
    (call-with-held-send
     (lambda (p manager holder gate _)
       (define looked (box #f))
       (define filled (box #f))
       (define looking
         (thread (lambda () (set-box! looked (nonce-manager-nonce manager #:provider p)))))
       (define filling
         (thread (lambda () (set-box! filled (fill-transaction manager anvil-bob #:provider p)))))
       (wait-until (lambda ()
                     (and (= (times-asked "eth_chainId" (methods-asked p)) 3)
                          (= (times-asked "eth_estimateGas" (methods-asked p)) 2))))
       (check-false (sync/timeout 0.1 looking filling))
       (semaphore-post gate)
       (await-all (list holder looking filling))
       (check-equal? (list (unbox looked) (transaction-nonce (unbox filled))) '(1 1)))))

  (test-case "T16: a send runs its requests with breaks on or off, as its caller has them"
    (define seen (box '()))
    (define ((noting answer) params)
      (set-box! seen (cons (break-enabled) (unbox seen)))
      (answer params))
    (define p
      (node (hash "eth_getTransactionCount" (noting (lambda (_) "0x0"))
                  "eth_sendRawTransaction" (noting raw-answer))))
    (for ([breaks? (in-list '(#f #t))])
      (set-box! seen '())
      (parameterize-break breaks? (send (nonce-manager signer0) p))
      (check-equal? (unbox seen) (list breaks? breaks?))))

  ;; Leaves a send once its node has taken the transaction.
  (define (yielding-node [pending (box 0)])
    (node (hash "eth_sendRawTransaction"
                (lambda (params)
                  (set-box! pending (add1 (unbox pending)))
                  (leave 'sent)
                  (raw-answer params)))
          #:count pending))

  (test-case "T17: a send left once its node has the transaction and entered again has its hash"
    (define p (yielding-node))
    (define manager (nonce-manager signer0))
    (define (send-left)
      (left-at 'sent (lambda () (send manager p))))
    (define enter-first (send-left))
    (define enter-second (send-left))
    (check-equal? (sent-nonces p) '(0 1))
    (match-define (list first-tx second-tx) (raw-transactions (mock-provider-calls p)))
    (check-sent-not-entered (enter-second) 'send-transaction second-tx)
    (check-sent-not-entered (enter-first) 'send-transaction first-tx)
    (send-left)
    (check-equal? (sent-nonces p) '(0 1 2)))

  (test-case "T18: every procedure that sends from a manager raises that when entered again"
    (define senders
      (append (for/list ([procedure (list send-signed-transaction send-signed-transaction/receipt
                                          send-transaction send-transaction/receipt)])
                (cons (object-name procedure)
                      (lambda (manager p) (procedure manager anvil-bob #:provider p))))
              (for/list ([entry (in-list contract-entries)]
                         #:when (memq (contract-entry-kind entry) '(send deploy)))
                (cons (contract-entry-who entry)
                      (lambda (manager p) ((contract-entry-run entry) manager `(#:provider ,p)))))))
    (for ([sender (in-list senders)])
      (match-define (cons who send!) sender)
      (define p (yielding-node))
      (define result ((left-at 'sent (lambda () (send! (nonce-manager signer0) p)))))
      (match-define (list tx) (raw-transactions (mock-provider-calls p)))
      (check-sent-not-entered result who tx)))

  (test-case "T19: without a manager a send left at the node and entered again goes on"
    (define p (yielding-node))
    (define enter-again (left-at 'sent (lambda () (send signer0 p))))
    (check-pred string? (enter-again))
    (check-equal? (sent-nonces p) '(0)))

  (test-case "T20: a look or a fill left and entered again is refused, and not as a send"
    (define leaving? (box #f))
    (define p
      (node (hash "eth_getTransactionCount"
                  (lambda (_params)
                    (when (unbox leaving?) (leave 'reading))
                    "0x5"))))
    (define manager (nonce-manager signer0))
    (for ([(who read-nonce)
           (in-hash (hash 'nonce-manager-nonce
                          (lambda () (nonce-manager-nonce manager #:provider p))
                          'fill-transaction
                          (lambda () (fill-transaction manager anvil-bob #:provider p))))])
      (set-box! leaving? #t)
      (define enter-again (left-at 'reading read-nonce))
      (set-box! leaving? #f)
      (define e (enter-again))
      (check-pred exn:fail:web3? e)
      (check-equal? (exn-message e)
                    (format "~a: the nonce of ~a was being read, and cannot be entered again"
                            who anvil-alice))
      (check-equal? (nonce-manager-nonce manager #:provider p) 5)))

  ;; The send is left where it asks for the chain id, and entered twice from there: the first time it
  ;; is left at the node, and the second while it signs.
  (test-case "T21: a send left while signing was not sent, though one from the same continuation was"
    (define tag (make-continuation-prompt-tag))
    (define left (box '()))
    (define leaving (box '("eth_chainId" "eth_sendRawTransaction" signing)))
    (define (leave-at point)
      (match (unbox leaving)
        [(cons (== point) later)
         (set-box! leaving later)
         (call-with-composable-continuation
          (lambda (k)
            (set-box! left (cons k (unbox left)))
            (abort-current-continuation tag void))
          tag)]
        [_ (void)]))
    (define (enter k)
      (call-with-continuation-prompt k tag))
    (struct leaving-signer ()
      #:methods gen:signer
      [(define (signer-address _) anvil-alice)
       (define (signer-sign-transaction _ tx)
         (leave-at 'signing)
         (sign-transaction key0 tx))])
    (define p
      (node (hash "eth_chainId" (lambda (_params) (leave-at "eth_chainId") "0x7a69")
                  "eth_sendRawTransaction"
                  (lambda (params) (leave-at "eth_sendRawTransaction") (raw-answer params)))))
    (define manager (nonce-manager (leaving-signer)))
    (enter (lambda () (outcome (lambda () (send manager p)))))
    (match-define (list start) (unbox left))
    (enter start)
    (enter start)
    (match-define (list while-signing at-node (== start)) (unbox left))
    (match-define (list tx) (raw-transactions (mock-provider-calls p)))
    (check-sent-not-entered (enter at-node) 'send-transaction tx)
    (check-not-entered (enter while-signing)))

  ;; Checks what entering a send again gives, twice in this thread and then in another.
  (define (check-each-entry enter-again check-entry)
    (for ([_ (in-range 2)]) (check-entry (enter-again)))
    (define elsewhere (box #f))
    (await-all (list (thread (lambda () (set-box! elsewhere (enter-again))))))
    (check-entry (unbox elsewhere)))

  (test-case "T22: a send left while signing is refused each time it is entered again, in any thread"
    (define p (make-in-order-node))
    (check-each-entry (left-send (nonce-manager (yielding-signer)) p) check-not-entered)
    (check-equal? (times-asked "eth_sendRawTransaction" (methods-asked p)) 0))

  (test-case "T23: a send left after the handing over raises with its hash at each entry, in any thread"
    (define p (yielding-node))
    (define enter-again (left-at 'sent (lambda () (send (nonce-manager signer0) p))))
    (match-define (list tx) (raw-transactions (mock-provider-calls p)))
    (check-each-entry enter-again (lambda (e) (check-sent-not-entered e 'send-transaction tx)))
    (check-equal? (sent-nonces p) '(0))))
