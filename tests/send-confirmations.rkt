#lang racket/base

;; #:confirmations, #:timeout and #:interval of the procedures that send and wait (#43): they wait as
;; wait-for-receipt does.  The chain is simulated, so nothing sleeps.

(module+ test
  (require (only-in racket/list count drop index-where last range)
           (only-in racket/math exact-floor)
           racket/match
           (only-in racket/string string-contains?)
           rackunit
           web3
           (only-in "canned-node.rkt" within)
           "helpers/entry-points.rkt"
           "helpers/mock.rkt"
           (only-in "helpers/signers.rkt" signer0)
           "helpers/waits.rkt"
           (only-in "util.rkt" anvil-bob check-blames-here raised))

  ;; Each procedure that waits: its label, whether it is given a signer, and a procedure of the
  ;; keywords to pass.
  (define senders
    (append
     (list (list "send-signed-transaction/receipt from a signer" #t
                 (lambda (fields)
                   (call-with-fields send-signed-transaction/receipt fields (cadr both) anvil-bob)))
           (list "send-transaction/receipt from an address" #f
                 (lambda (fields)
                   (call-with-fields send-transaction/receipt fields (car both) anvil-bob)))
           (list "send-transaction/receipt from a signer" #t
                 (lambda (fields)
                   (call-with-fields send-transaction/receipt fields (cadr both) anvil-bob))))
     (for*/list ([e (in-list contract-entries)]
                 #:when (memq (contract-entry-kind e) '(send deploy))
                 [from (in-list both)])
       (list (format "~a from ~a" (contract-entry-name e) from)
             (signer? from)
             (lambda (fields) ((contract-entry-run e) from fields))))))

  (define answers
    (hash-set (filling) "eth_sendTransaction" tx-hash))

  (define (send at run fields)
    ;; deploy-contract/receipt gives an address and the receipt
    (define (use node)
      (last (call-with-values (lambda () (run (list* '#:provider node fields))) list)))
    (simulate at use #:others answers))

  ;; The requests after the send, and those of the wait alone, by method.
  (define (after-send w)
    (define names (methods w))
    (define sent
      (index-where names
                   (lambda (name)
                     (and (member name '("eth_sendTransaction" "eth_sendRawTransaction")) #t))))
    (drop names (add1 sent)))

  ;; Mined in block 101 after 5 seconds, mined again in 102 after 15, and then a block each second.
  (define (moving #:status [status "0x1"])
    (lambda (t)
      (cond
        [(< t 5) (chain 100 #f)]
        [(< t 15) (chain 101 (included 101))]
        [else (define head (+ 87 (inexact->exact (floor t))))
              (chain head (included 102 #:fork #\2 #:status status)
                     #:safe (- head 32) #:finalized (- head 64))])))

  (define options
    '(() (#:confirmations 1) (#:confirmations 3) (#:confirmations "safe") (#:confirmations "finalized")
      (#:interval 0.5) (#:confirmations 4 #:interval 2 #:timeout 60) (#:timeout #f)))

  (define (address-or-receipt result)
    (match result
      [(? receipt?) 'receipt]
      [(or (? string?) (? contract-instance?)) 'deployed]
      [_ result]))

  (test-case "D1: each procedure that waits asks what wait-for-receipt asks with the same options"
    (for* ([row (in-list senders)]
           [fields (in-list options)])
      (match-define (list name _signed? run) row)
      (define label (format "~a ~s" name fields))
      (define w (send (moving) run fields))
      (define alone (apply simulate-wait (moving) fields))
      (check-not-false (memq (address-or-receipt (waited-result w)) '(receipt deployed)) label)
      (check-equal? (after-send w) (methods alone) label)
      (check-equal? (waited-slept w) (waited-slept alone) label)
      (when (receipt? (waited-result w))
        (check-equal? (receipt-block-hash (waited-result w))
                      (receipt-block-hash (waited-result alone))
                      label))))

  (test-case "D2: a wait that ends too soon: exn:fail:web3:sent, its cause what the wait raised"
    (define shallow (still 105 (included 101)))
    (define never (still 105 #f))
    (for* ([row (in-list senders)]
           [case (in-list (list (list shallow '(#:confirmations 9 #:timeout 20) 101)
                                (list shallow '(#:confirmations "safe") 101)
                                (list never '(#:timeout 7) #f)
                                (list never '() #f)))])
      (match-define (list name _signed? run) row)
      (match-define (list at fields block) case)
      (define label (format "~a ~s" name fields))
      (define e (waited-result (send at run fields)))
      (check-pred exn:fail:web3:sent? e label)
      (define cause (and (exn:fail:web3:sent? e) (exn:fail:web3:sent-cause e)))
      (check-pred exn:fail:web3:unconfirmed? cause label)
      (when (exn:fail:web3:unconfirmed? cause)
        (define receipt (exn:fail:web3:unconfirmed-receipt cause))
        (check-equal? (exn:fail:web3:unconfirmed-tx-hash cause) (exn:fail:web3:sent-tx-hash e) label)
        (check-equal? (and receipt (receipt-block-number receipt)) block label))))

  (test-case "D3: with no #:timeout a send waits 120 seconds for its receipt"
    (for ([row (in-list senders)])
      (match-define (list name _signed? run) row)
      (define w (send (still 100 #f) run '()))
      (check-true (<= 120 (waited-seconds w) 120.01) (format "~a: ~a" name (waited-seconds w)))))

  (test-case "D4: a failed transaction is raised once it is deep enough, replayed at its block"
    (for ([row (in-list senders)])
      (match-define (list name signed? run) row)
      (define w (send (moving #:status "0x0") run '(#:confirmations 3)))
      (define e (waited-result w))
      (check-pred exn:fail:web3:transaction? e name)
      (check-true (>= (waited-seconds w) 17) name)
      (when (exn:fail:web3:transaction? e)
        (check-equal? (receipt-block-number (exn:fail:web3:transaction-receipt e)) 102 name))
      (check-equal? (last (last (waited-calls w))) "0x66" name)))

  (define values-given
    '((#:confirmations 3) (#:timeout 5) (#:interval 1) (#:timeout #f) (#:interval #f)))

  (test-case "D5: a contract procedure that does not send and wait refuses the options, asking nothing"
    (for* ([e (in-list contract-entries)]
           #:unless (memq (contract-entry-kind e) '(send deploy))
           [from (in-list both)]
           [fields (in-list values-given)])
      (define-values (result calls)
        (run-mock (filling) (lambda () ((contract-entry-run e) from fields))))
      (define label (format "~a ~s" (contract-entry-name e) fields))
      (check-pred exn:fail:contract? result label)
      (check-equal? calls '() label)))

  (test-case "D6: web3/send's sends that do not wait, and its fill, call and estimate, take none"
    (for* ([procedure (in-list (list send-transaction send-signed-transaction fill-transaction
                                     call-transaction estimate-transaction))]
           [fields (in-list values-given)])
      (define-values (result calls)
        (run-mock (filling)
                  (lambda () (call-with-fields procedure fields (cadr both) anvil-bob))))
      (define label (format "~a ~s" procedure fields))
      (check-pred exn:fail:contract? result label)
      (check-regexp-match (keyword->string (car fields)) (exn-message result) label)
      (check-equal? calls '() label)))

  (test-case "D7: a refused option blames the caller of a send, before any request"
    (define node (mock-provider (hash)))
    (define-check (check-refused procedure from)
      (for ([confirmations (in-list '(0 -1 1.0 #f "latest"))])
        (check-blames-here (procedure from anvil-bob #:confirmations confirmations #:provider node)))
      (for ([timeout (in-list '(+nan.0 "1"))])
        (check-blames-here (procedure from anvil-bob #:timeout timeout #:provider node)))
      (for ([interval (in-list '(-1 +nan.0 "1"))])
        (check-blames-here (procedure from anvil-bob #:interval interval #:provider node))))
    (check-refused send-transaction/receipt (car both))
    (check-refused send-transaction/receipt (cadr both))
    (check-refused send-signed-transaction/receipt (cadr both))
    (check-equal? (mock-provider-calls node) '()))

  (test-case "D8: a send that waits for three confirmations holds up no other from its nonce manager"
    (define manager (nonce-manager signer0))
    ;; Sends once more from the manager, in another thread, before each answer with the height.
    (define (use node)
      (define crowded
        (mock-provider
         (lambda (method params)
           (when (equal? method "eth_blockNumber")
             (within 10 (lambda () (send-transaction manager anvil-bob #:provider crowded))))
           (rpc-call method params #:provider node))))
      (send-transaction/receipt manager anvil-bob #:confirmations 3 #:interval 4
                                #:provider crowded))
    (define w (simulate (moving) use))
    (check-pred receipt? (waited-result w))
    (define heights
      (count (lambda (method) (equal? method "eth_blockNumber")) (methods w)))
    (check-true (> heights 1))
    (check-equal? (map transaction-nonce (raw-transactions (waited-calls w)))
                  (range (add1 heights))))

  (test-case "D9: a send's refusal of an option shows what it accepts, and not the value given"
    (for* ([row (in-list senders)]
           [case (in-list '((#:confirmations -41 "an exact integer"
                                             "(or/c exact-positive-integer? \"safe\" \"finalized\")")
                            (#:timeout "-41" "a string of 3 characters"
                                       "(or/c #f (and/c real? (not/c nan?)))")))])
      (match-define (list name _signed? run) row)
      (match-define (list keyword value kind accepted) case)
      (define label (format "~a ~s" name keyword))
      (define node (mock-provider (hash)))
      (define e (raised (lambda () (run (list keyword value '#:provider node)))))
      (check-pred exn:fail:contract? e label)
      (define message (exn-message e))
      (check-true (string-contains? message (format "expected: ~a\n  given: ~a\n" accepted kind))
                  message)
      (check-false (string-contains? message "-41") message)
      (check-equal? (mock-provider-calls node) '() label)))

  (test-case "D10: after a wait that ended too soon, the same #:confirmations wait for the same depth"
    ;; Mined in the head block, 101, with no other until 60 seconds have passed.
    (define (at t)
      (chain (if (< t 60) 101 (+ 101 (exact-floor (/ (- t 60) 12)))) (included 101)))
    (for ([row (in-list senders)])
      (match-define (list name _signed? run) row)
      (define (receipt-after . fields)
        (define (use node)
          (define e (raised (lambda () (run (list '#:provider node '#:confirmations 3 '#:timeout 20)))))
          (check-pred exn:fail:web3:sent? e name)
          (call-with-fields wait-for-receipt (list* '#:provider node fields)
                            (exn:fail:web3:sent-tx-hash e)))
        (define w (simulate at use #:others answers))
        (check-pred receipt? (waited-result w) name)
        (waited-seconds w))
      (check-true (<= 84 (receipt-after '#:confirmations 3) 88.1) name)
      (check-true (<= 20 (receipt-after) 20.1) name))))
