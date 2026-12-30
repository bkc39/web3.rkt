#lang racket/base

;; #:check-replacement? of wait-for-receipt and of every send that waits (#43): what the wait asks to
;; learn that another transaction took the nonce, what it raises, and what it cannot learn.  The chain
;; is simulated, so nothing sleeps.

(module+ test
  (require (only-in racket/list count last make-list range)
           (only-in racket/math exact-floor)
           racket/match
           rackunit
           web3
           (only-in "canned-node.rkt" within)
           "helpers/entry-points.rkt"
           "helpers/ledger.rkt"
           "helpers/mock.rkt"
           "helpers/replacements.rkt"
           (only-in "helpers/signers.rkt" signer0)
           "helpers/waits.rkt"
           (only-in "util.rkt" anvil-alice anvil-bob anvil-carol check-blames-here pick seeded))

  (define receipts "eth_getTransactionReceipt")
  (define counts "eth_getTransactionCount")
  (define by-hash "eth_getTransactionByHash")
  (define height "eth_blockNumber")
  (define blocks "eth_getBlockByNumber")

  (define own (signed))
  (define own-hash (signed-transaction-hash own))
  (define faster (signed #:cap (* 12 gwei) #:priority (* 2 gwei)))
  (define cancel (signed #:to anvil-alice #:value 0 #:data #"" #:cap (* 12 gwei)))

  (define (requests w method)
    (count (lambda (name) (equal? name method)) (methods w)))

  ;; A block each `slot` seconds, the first at 101, with `stx` in block `number`; before it, or
  ;; forever when `number` is #f, `own` is pending.
  (define ((mining stx number #:slot [slot 12] #:head [head 100] #:fork [fork #\1]) t)
    (define now (+ head (exact-floor (/ t slot))))
    (if (and number (>= now number))
        (ledger now (list (mined-in number stx fork)) '() '())
        (ledger now '() (list own) '())))

  ;; A send of `own`: the wait after it knows the transaction, where one by hash asks for it.
  (define (wait-by-hash fields)
    (lambda (node) (call-with-fields wait-for-receipt (list* '#:provider node fields) own-hash)))
  (define own-fields
    `(#:nonce ,first-nonce #:value 5 #:data #"\1\2" #:gas-limit 60000 #:type 2
      #:max-fee-per-gas ,(* 10 gwei) #:max-priority-fee-per-gas ,gwei))
  (define (wait-of-send fields)
    (lambda (node)
      (call-with-fields send-transaction/receipt (append `(#:provider ,node) own-fields fields)
                        signer0 anvil-bob)))
  (define both-waits (list wait-by-hash wait-of-send))

  (define sent-first '("eth_chainId" "eth_sendRawTransaction"))
  (define (wait-methods w)
    (define names (methods w))
    (if (member "eth_sendRawTransaction" names) (list-tail names (length sent-first)) names))

  (define checking '(#:check-replacement? #t))

  (define (check-replaced w reason stx [label ""] #:who [who 'wait-for-receipt] #:of [of own-hash])
    (define e (waited-result w))
    (check-pred exn:fail:web3:replaced? e label)
    (when (exn:fail:web3:replaced? e)
      (define other (signed-transaction-hash stx))
      (define receipt (exn:fail:web3:replaced-receipt e))
      (check-equal? (exn:fail:web3:replaced-tx-hash e) of label)
      (check-equal? (exn:fail:web3:replaced-reason e) reason label)
      (check-pred receipt? receipt label)
      (check-equal? (receipt-transaction-hash receipt) other label)
      (check-equal? (exn-message e)
                    (format "~a: transaction ~a was ~a: ~a is in block ~a with its nonce"
                            who of reason other (receipt-block-number receipt))
                    label)))

  (define (check-timed-out w seconds [label ""])
    (define cause
      (match (waited-result w)
        [(? exn:fail:web3:sent? e) (exn:fail:web3:sent-cause e)]
        [e e]))
    (check-pred exn:fail:web3:unconfirmed? cause label)
    (when (exn? cause)
      (check-equal? (exn-message cause)
                    (format "wait-for-receipt: no receipt for ~a after ~as" own-hash seconds)
                    label))
    (check-true (<= seconds (waited-seconds w) (+ seconds 0.01)) label))

  ;;;; what a wait asks

  (test-case "W1: without the option a wait asks for the receipt alone, and never learns"
    (for* ([wait (in-list both-waits)]
           [fields (in-list '(() (#:check-replacement? #f)))])
      (define mined (simulate-ledger (mining own 101) (wait fields)))
      (check-pred receipt? (waited-result mined))
      (check-equal? (wait-methods mined) (make-list 55 receipts))
      (define replaced (simulate-ledger (mining cancel 101) (wait fields)))
      (check-timed-out replaced 120)
      (check-equal? (requests replaced receipts) (length (wait-methods replaced)))))

  (test-case "W2: with it, one count every 4 seconds until the receipt, and the hash read once"
    ;; blocks of 12 seconds: checks at 0, 4 and 8 seconds, then the receipt
    (define by-its-hash (simulate-ledger (mining own 101) (wait-by-hash checking)))
    (check-pred receipt? (waited-result by-its-hash))
    (check-equal? (requests by-its-hash receipts) 55)
    (check-equal? (requests by-its-hash counts) 3)
    (check-equal? (requests by-its-hash by-hash) 1)
    (check-equal? (length (methods by-its-hash)) 59)
    (define of-send (simulate-ledger (mining own 101) (wait-of-send checking)))
    (check-pred receipt? (waited-result of-send))
    (check-equal? (requests of-send receipts) 55)
    (check-equal? (requests of-send counts) 3)
    (check-equal? (length (wait-methods of-send)) 58)
    (check-equal? (params-of (waited-calls of-send) counts)
                  (make-list 3 (list anvil-alice "latest"))))

  (test-case "W3: a wait whose first poll finds the receipt asks nothing else"
    (for ([wait (in-list both-waits)])
      (define w (simulate-ledger (mining own 100) (wait checking)))
      (check-pred receipt? (waited-result w))
      (check-equal? (wait-methods w) (list receipts))))

  (test-case "W4: what is asked once the nonce is used"
    (define w (simulate-ledger (mining cancel 100) (wait-of-send checking)))
    (check-replaced w 'cancelled cancel #:who 'send-transaction/receipt)
    (match-define (list _ ... (list (== receipts) other)) (waited-calls w))
    (check-equal? other (signed-transaction-hash cancel))
    (check-equal? (wait-methods w)
                  (list receipts counts receipts height counts blocks receipts)))

  (test-case "W5: #:interval is the seconds between checks too"
    (for ([row (in-list '((1 1) (2.5 2.5) (30 30)))])
      (match-define (list interval seconds) row)
      (define w
        (simulate-ledger (mining own #f)
                         (wait-of-send (list* '#:interval interval '#:timeout 60 checking))))
      (check-equal? (requests w counts) (exact-floor (/ 60 seconds)) (format "~a" interval))
      (check-equal? (requests w counts) (sub1 (requests w receipts)) (format "~a" interval))))

  ;;;; what it raises

  (test-case "W6: repriced, cancelled or replaced, as ethers v6 names them"
    (define old-cancel (signed #:to anvil-alice #:value 0 #:data #""))
    (for* ([row (in-list
                 `((repriced ,own ,faster)
                   (repriced ,own ,(signed #:price (* 12 gwei)))
                   (repriced ,own ,(signed #:gas-limit 90000 #:cap (* 12 gwei)))
                   (cancelled ,own ,cancel)
                   (cancelled ,own ,(signed #:to anvil-alice #:value 0 #:data #"" #:price gwei))
                   (repriced ,old-cancel ,cancel)
                   (replaced ,own ,(signed #:to anvil-carol))
                   (replaced ,own ,(signed #:value 6))
                   (replaced ,own ,(signed #:data #"\1\3"))
                   (replaced ,own ,(signed #:to anvil-alice #:value 1 #:data #""))
                   (replaced ,own ,(signed #:to anvil-alice #:value 0 #:data #"\1"))
                   (replaced ,own ,(signed #:to anvil-carol #:value 0 #:data #""))
                   (replaced ,own ,(signed #:to #f))))]
           [number (in-list '(101 103))])
      (match-define (list reason old new) row)
      (define old-hash (signed-transaction-hash old))
      (define (at t)
        (match ((mining new number) t)
          [(ledger head mined '() _) (ledger head mined '() '())]
          [(ledger head mined _ _) (ledger head mined (list old) '())]))
      (define w
        (simulate-ledger at (lambda (node)
                              (wait-for-receipt old-hash #:check-replacement? #t #:provider node))))
      (check-replaced w reason new (format "~a ~a" old new) #:of old-hash)
      ;; seen by the first check after its block
      (check-true (<= (* 12 (- number 100)) (waited-seconds w) (+ 4.3 (* 12 (- number 100)))))))

  (test-case "W7: every send that waits raises it itself, not in exn:fail:web3:sent, in its own name"
    (define spent (signed #:to anvil-carol #:value 9 #:cap (* 90 gwei)))
    (define answers
      (hash-set* (filling #:count (number->hex-string first-nonce)) "eth_sendTransaction" own-hash))
    (define sends
      (append
       (for*/list ([e (in-list contract-entries)]
                   #:when (memq (contract-entry-kind e) '(send deploy))
                   [from (in-list both)])
         (list (contract-entry-who e) from (contract-entry-run e)))
       (for*/list ([row (in-list `((send-transaction/receipt ,send-transaction/receipt ,both)
                                   (send-signed-transaction/receipt ,send-signed-transaction/receipt
                                                                    (,signer0))))]
                   #:do [(match-define (list who procedure senders) row)]
                   [from (in-list senders)])
         (list who from (lambda (from fields) (call-with-fields procedure fields from anvil-bob))))))
    (for ([row (in-list sends)])
      (match-define (list who from run) row)
      (define label (format "~a from ~a" who from))
      (define w
        (simulate-ledger (mining spent 101) #:others answers
                         (lambda (node)
                           (run from (list* '#:provider node '#:nonce first-nonce checking)))))
      (define tx-hash
        (match (params-of (waited-calls w) "eth_sendRawTransaction")
          [(list (list raw)) (raw->hash raw)]
          [_ own-hash]))
      (check-replaced w 'replaced spent label #:who who #:of tx-hash)))

  ;;;; where it finds the other

  (test-case "W8: the block is found with counts, in about twice as many as its depth has binary digits"
    (for* ([depth (in-list '(0 1 2 3 5 8 13 50 99 100))]
           [wait (in-list both-waits)])
      (define head 100)
      (define number (- head depth))
      (define (at t)
        ;; the pool forgets a transaction that is replaced only after the first poll
        (if (< t 1)
            (ledger (sub1 number) '() (list own) '())
            (ledger head (list (mined-in number faster #\1)) '() '())))
      (define w
        (simulate-ledger at (wait (list* '#:interval 60 checking))))
      (define label (format "~a blocks below" depth))
      (check-replaced w 'repriced faster label
                      #:who (if (eq? wait wait-by-hash) 'wait-for-receipt 'send-transaction/receipt))
      (check-equal? (requests w blocks) 1 label)
      (check-true (<= (requests w counts) (+ 4 (* 2 (integer-length (add1 depth))))) label)))

  (test-case "W9: the sender's other transactions, and other senders', are not taken for it"
    (define other-sender
      (signed #:from (local-signer (hex-string->secret-key (string-append "0x" (make-string 64 #\1))))))
    (define (at t)
      (if (< t 12)
          (ledger 100 '() (list own) '())
          (ledger 101 (list (mined-in 101 other-sender #\1) (mined-in 101 faster #\1)) '() '())))
    (check-replaced (simulate-ledger at (wait-by-hash checking)) 'repriced faster)
    ;; the sender's earlier transaction in the block that has the replacement
    (define earlier (signed #:nonce (sub1 first-nonce) #:to anvil-carol))
    (define behind-it
      (simulate-ledger at (wait-by-hash checking)
                       blocks (lambda (_t _params usual)
                                (define block (usual))
                                (hash-set block 'transactions
                                          (cons (info-json earlier #:in 101)
                                                (hash-ref block 'transactions))))))
    (check-replaced behind-it 'repriced faster)
    ;; an earlier nonce of the sender's is used, and this one is not
    (define behind
      (simulate-ledger (mining own #f) (wait-by-hash checking)
                       counts (lambda (_t _params _usual) (number->hex-string first-nonce))))
    (check-timed-out behind 120)
    (check-equal? (requests behind blocks) 0))

  ;;;; what it cannot learn

  (test-case "W10: a hash the node never had is waited for as before, and asked for at each check"
    (define (at t) (ledger (+ 100 (exact-floor (/ t 12))) (list (mined-in 100 cancel #\1)) '() '()))
    (define w (simulate-ledger at (wait-by-hash checking)))
    (check-timed-out w 120)
    (check-equal? (requests w by-hash) 30)
    (check-equal? (requests w counts) 0)
    ;; known a little later, it is enough
    (define (later t)
      (if (< 5 t 20) (ledger 100 '() (list own) '()) (at t)))
    (check-replaced (simulate-ledger later (wait-by-hash checking)) 'cancelled cancel))

  (test-case "W11: a nonce no transaction in the block used ends no wait"
    (define (at t)
      (if (< t 12)
          (ledger 100 '() (list own) '())
          (ledger (+ 100 (exact-floor (/ t 12))) '() '() '(101))))
    (for ([wait (in-list both-waits)])
      (check-timed-out (simulate-ledger at (wait checking)) 120)))

  (test-case "W12: a JSON-RPC error in a check ends the check, and not the wait"
    (define ((failing method) _t _params _usual)
      (raise-rpc-error method -32000 "missing trie node"))
    (for* ([method (in-list (list counts height blocks))]
           [wait (in-list both-waits)])
      (define w (simulate-ledger (mining cancel 101) (wait checking) method (failing method)))
      (check-timed-out w 120 method)
      (define for-a-while
        (simulate-ledger (mining cancel 101) (wait checking)
                         method (lambda (t params usual)
                                  (if (< t 60) ((failing method) t params usual) (usual)))))
      (check-pred exn:fail:web3:replaced? (waited-result for-a-while) method))
    (define mined-meanwhile
      (simulate-ledger (mining own 101) (wait-by-hash checking) by-hash (failing by-hash)))
    (check-pred receipt? (waited-result mined-meanwhile)))

  (test-case "W13: a node with a count ahead of its receipts: the transaction is not its own replacement"
    ;; mined in 101, at 12 seconds; its receipt is there 10 seconds later
    (for ([wait (in-list both-waits)])
      (define w
        (simulate-ledger (mining own 101) (wait checking)
                         receipts (lambda (t _params usual) (if (< t 22) 'null (usual)))))
      (check-pred receipt? (waited-result w))
      (check-true (<= 22 (waited-seconds w) 22.5))
      ;; asked for again once the count has moved, the receipt ends the wait there
      (define raced
        (simulate-ledger (mining own 101) (wait checking)
                         receipts (let ([seen 0])
                                    (lambda (t _params usual)
                                      (cond
                                        [(< t 12) 'null]
                                        [else (set! seen (add1 seen))
                                              (if (= seen 1) 'null (usual))])))))
      (check-pred receipt? (waited-result raced))
      (check-equal? (requests raced blocks) 0)
      ;; there only once its block has been read, it is still the transaction's own
      (define read? #f)
      (define later
        (simulate-ledger (mining own 101) (wait checking)
                         receipts (lambda (_t _params usual) (if read? (usual) 'null))
                         blocks (lambda (_t _params usual) (set! read? #t) (usual))))
      (check-pred receipt? (waited-result later))))

  (test-case "W14: no exception without the other's receipt"
    (define (hiding t params usual)
      (if (and (< t 40) (equal? params (list (signed-transaction-hash cancel)))) 'null (usual)))
    (define w (simulate-ledger (mining cancel 101) (wait-by-hash checking) receipts hiding))
    (check-replaced w 'cancelled cancel)
    (check-true (<= 40 (waited-seconds w) 44.3)))

  ;;;; with #:confirmations

  (test-case "W15: the replacement needs the confirmations too"
    (for* ([wait (in-list both-waits)]
           [confirmations (in-list '(1 3))])
      (define w
        (simulate-ledger (mining cancel 101) (wait (list* '#:confirmations confirmations checking))))
      (check-pred exn:fail:web3:replaced? (waited-result w))
      (define from (* 12 confirmations))
      (check-true (<= from (waited-seconds w) (+ from 4.3)) (format "~a" (waited-seconds w)))))

  (test-case "W16: a wait that ends while the replacement is too shallow names it, with no receipt"
    (define w
      (simulate-ledger (mining cancel 101)
                       (wait-by-hash (list* '#:confirmations 3 '#:timeout 30 checking))))
    (define e (waited-result w))
    (check-pred exn:fail:web3:unconfirmed? e)
    (when (exn:fail:web3:unconfirmed? e)
      (check-false (exn:fail:web3:unconfirmed-receipt e))
      (check-equal? (exn-message e)
                    (format (string-append "wait-for-receipt: no receipt for ~a; with its nonce, ~a is "
                                           "in block 101, without 3 confirmations after 30s")
                            own-hash (signed-transaction-hash cancel)))))

  (test-case "W17: a reorg that takes the replacement out: the wait is for either again"
    (define ((then stx) t)
      (define head (+ 100 (exact-floor (/ t 12))))
      (cond
        [(< t 12) (ledger head '() (list own) '())]
        [(< t 30) (ledger head (list (mined-in 101 cancel #\1)) '() '())]
        [(< t 48) (ledger head '() (list stx) '())]
        [else (ledger head (list (mined-in 104 stx #\2)) '() '())]))
    (define fields (list* '#:confirmations 3 checking))
    (for ([wait (in-list both-waits)])
      (define ours (simulate-ledger (then own) (wait fields)))
      (check-pred receipt? (waited-result ours))
      (when (receipt? (waited-result ours))
        (check-equal? (receipt-transaction-hash (waited-result ours)) own-hash)
        (check-equal? (receipt-block-number (waited-result ours)) 104))
      (define theirs (simulate-ledger (then faster) (wait fields)))
      (check-pred exn:fail:web3:replaced? (waited-result theirs))
      (when (exn:fail:web3:replaced? (waited-result theirs))
        (check-equal? (exn:fail:web3:replaced-reason (waited-result theirs)) 'repriced))))

  (test-case "W18: on any chain, an outcome is true when it is given, and given when it is true"
    (define prng (seeded 5 43 9 1 6 5))
    (define others (list faster cancel (signed #:value 6)))
    (define timeout 100)
    (define late 4.5)
    (for ([_ (in-range 200)])
      ;; Three stretches of time: in each nothing is mined, or one transaction in one block.
      (define confirmations (add1 (random 4 prng)))
      (define slot (pick prng '(1 2 12)))
      (define cuts (sort (for/list ([_ (in-range 2)]) (random 90 prng)) <))
      (define stretches
        (for/list ([from (in-list (cons 0 cuts))]
                   [fork (in-list '(#\1 #\2 #\3))])
          (define stx (pick prng (list* #f #f own own others)))
          (list from (and stx (mined-in (+ 100 (exact-floor (/ from slot))) stx fork)))))
      (define (at t)
        (match-define (list _ mined)
          (last (filter (match-lambda [(list from _) (<= from t)]) stretches)))
        (ledger (+ 100 (exact-floor (/ t slot))) (if mined (list mined) '()) (list own) '()))
      (define (settled-at t)
        (match-define (ledger head mined _ _) (at t))
        (match mined
          [(list (mined-in block stx _))
           #:when (<= confirmations (add1 (- head block)))
           stx]
          [_ #f]))
      (define w
        (simulate-ledger at (wait-by-hash (list* '#:confirmations confirmations '#:timeout timeout
                                                 checking))))
      (define label (format "~s ~s ~s" confirmations slot stretches))
      (define end (waited-seconds w))
      (define given
        (match (waited-result w)
          [(? receipt? r) (receipt-transaction-hash r)]
          [(? exn:fail:web3:replaced? e) (receipt-transaction-hash (exn:fail:web3:replaced-receipt e))]
          [(? exn:fail:web3:unconfirmed?) #f]))
      (define (hash-at t)
        (define stx (settled-at t))
        (and stx (signed-transaction-hash stx)))
      (cond
        [given
         (check-equal? given (hash-at end) label)
         (check-equal? (receipt? (waited-result w)) (equal? given own-hash) label)]
        [else (check-true (<= timeout end (+ timeout 0.01)) label)])
      ;; true for as long as it takes to poll, it would have been given
      (for ([t (in-range 0 (floor end))])
        (check-false (for/and ([u (in-range t (+ t late) 0.5)])
                       (and (< (+ t late) end) (hash-at u) (equal? (hash-at u) (hash-at t))))
                     (format "~a, true from ~a and given at ~a" label t end)))))

  ;;;; contracts

  (test-case "W19: the option is a boolean, and a send that does not wait does not take it"
    (define node (mock-provider (hash)))
    (for ([value (in-list '(1 "yes" latest))])
      (check-blames-here (wait-for-receipt own-hash #:check-replacement? value #:provider node))
      (check-blames-here (send-transaction/receipt signer0 anvil-bob #:check-replacement? value
                                                   #:provider node)))
    (for ([procedure (in-list (list send-transaction send-signed-transaction fill-transaction))])
      (define-values (result calls)
        (run-mock (hash) (lambda ()
                           (keyword-apply procedure '(#:check-replacement?) '(#t)
                                          (list signer0 anvil-bob)))))
      (check-pred exn:fail:contract? result)
      (check-equal? calls '()))
    (check-equal? (mock-provider-calls node) '()))

  ;;;; what stays as it was

  (test-case "W20: what else ends the wait of a send is exn:fail:web3:sent or exn:break:web3:sent"
    (define another-replaced
      (waited-result (simulate-ledger (mining cancel 101) (wait-by-hash checking))))
    (check-pred exn:fail:web3:replaced? another-replaced)
    (define (break-here)
      (break-thread (current-thread))
      (sync/timeout 10 never-evt))
    (define lost (exn:fail:web3:transport "reset" (current-continuation-marks) counts "h" 1 'read #f))
    (define answers (hash-set (filling) "eth_sendTransaction" own-hash))
    (for* ([from (in-list both)]
           [method (in-list (list counts height blocks))]
           [ending (in-list (list (lambda () "0xzz")
                                  (lambda () (raise lost))
                                  (lambda () (raise another-replaced))
                                  break-here))])
      (define w
        (with-handlers ([exn:break? values])
          (simulate-ledger (mining cancel 101) #:others answers
                           (lambda (node)
                             (call-with-fields send-transaction/receipt
                                               (append `(#:provider ,node) own-fields checking)
                                               from anvil-bob))
                           method (lambda (_t _params _usual) (ending)))))
      (define label (format "~a, ~a, ~a" from method ending))
      (match w
        [(? waited?)
         (define e (waited-result w))
         (check-pred exn:fail:web3:sent? e label)
         (when (exn:fail:web3:sent? e)
           (check-equal? (exn:fail:web3:sent-tx-hash e) own-hash label))]
        [(? exn:break:web3:sent? e)
         (check-eq? ending break-here label)
         (check-equal? (exn:break:web3:sent-tx-hash e) own-hash label)]
        [other (fail (format "~a: ~e" label other))])))

  (test-case "W21: a send that waits and checks holds up no other from its nonce manager"
    (define manager (nonce-manager signer0))
    ;; Sends once more from the manager, in another thread, before each check's count.
    (define (use node)
      (define crowded
        (mock-provider
         (lambda (method params)
           (match* (method params)
             [((== counts) (list _ "latest"))
              (within 10 (lambda ()
                           (send-transaction manager anvil-bob #:nonce #f #:gas-limit 21000
                                             #:provider crowded)))]
             [(_ _) (void)])
           (rpc-call method params #:provider node))))
      (call-with-fields send-transaction/receipt (list* '#:provider crowded checking)
                        manager anvil-bob))
    (define pending-count (number->hex-string first-nonce))
    (define w
      (simulate-ledger (mining own 101) use
                       receipts (match-lambda**
                                 [(t _ _) #:when (< t 12) 'null]
                                 [(_ (list hash) _) (hash-set (included 101) 'transactionHash hash)])
                       counts (lambda (_t _params _usual) pending-count)))
    (check-pred receipt? (waited-result w))
    (check-equal? (map transaction-nonce (raw-transactions (waited-calls w)))
                  (range first-nonce (+ first-nonce 4))))

  (test-case "W22: what else the block holds is passed over, and an answer that is no block is malformed"
    (define others
      (list 'null "0x1" (hasheq) (hasheq 'from (string-downcase anvil-alice) 'nonce 7)
            ;; a rollup's own transaction, of a type this library does not know
            (hasheq 'from (string-downcase anvil-alice) 'nonce "0x6" 'type "0x7e")))
    (define ((with-others . changes) _t _params usual)
      (define block (usual))
      (hash-set block 'transactions
                (append others
                        (map (lambda (tx) (apply hash-set* tx changes))
                             (hash-ref block 'transactions)))))
    (for ([changes (in-list (list '() (list 'nonce "0x07") (list 'from anvil-alice)))])
      (check-replaced (simulate-ledger (mining faster 101) (wait-by-hash checking)
                                       blocks (apply with-others changes))
                      'repriced faster (format "~s" changes)))
    (for ([answer (in-list (list "0x1" (hasheq) (hasheq 'transactions "none")))])
      (define e
        (waited-result (simulate-ledger (mining faster 101) (wait-by-hash checking)
                                        blocks (lambda (_t _params _usual) answer))))
      (check-pred exn:fail:web3? e)
      (check-regexp-match #rx"^wait-for-receipt: malformed block from the node" (exn-message e))))

  ;;;; a block tag

  (test-case "W23: with \"safe\" or \"finalized\" the replacement is raised once the tag is at its block"
    ;; the cancel is in block 101 after 12 seconds, and the tag is there after `reached`, or never
    (define ((tagged tag reached) t params usual)
      (match params
        [(list (== tag) #f)
         (hasheq 'number (number->hex-string (if (and reached (>= t reached)) 101 100)))]
        [_ (usual)]))
    (define (run wait tag reached . fields)
      (simulate-ledger (mining cancel 101) (wait (list* '#:confirmations tag (append fields checking)))
                       blocks (tagged tag reached)))
    (for* ([wait (in-list both-waits)]
           [tag (in-list '("safe" "finalized"))])
      (define w (run wait tag 60))
      (check-pred exn:fail:web3:replaced? (waited-result w) tag)
      (check-true (<= 60 (waited-seconds w) 64.3) (format "~a at ~a" tag (waited-seconds w))))
    (define never (run wait-by-hash "finalized" #f '#:timeout 100))
    (check-pred exn:fail:web3:unconfirmed? (waited-result never))
    (check-equal? (exn-message (waited-result never))
                  (format (string-append "wait-for-receipt: no receipt for ~a; with its nonce, ~a is in "
                                         "block 101, which is not finalized after 100s")
                          own-hash (signed-transaction-hash cancel)))))
