#lang racket/base

;; Waiting until a receipt's block is confirmed (#43): what the wait asks, when it ends, and what it
;; does when the block is reorged out.  The chain is simulated, so nothing sleeps.

(module+ test
  (require (only-in racket/list count make-list splitf-at take)
           (only-in racket/math exact-floor)
           racket/match
           (only-in racket/string string-contains?)
           rackunit
           web3
           (only-in (submod web3/eth internal) current-receipt-clock)
           "helpers/mock.rkt"
           "helpers/waits.rkt"
           (only-in "util.rkt" check-blames-here filled-hash raised seeded))

  (define receipt-method "eth_getTransactionReceipt")

  ;; Blocks of 12 seconds.  The transaction is in block 101, the first one mined during the wait.
  (define (head-at t)
    (+ 100 (exact-floor (/ t 12))))
  (define (steady t)
    (define head (head-at t))
    (chain head (and (>= head 101) (included 101))
           #:safe (- head 40) #:finalized (- head 80)))
  (define nothing (still 100 #f))

  (define (requests w method)
    (count (lambda (name) (equal? name method)) (methods w)))
  (define (block-of w)
    (match (waited-result w)
      [(? receipt? r) (receipt-block-number r)]
      [e e]))
  (define (fork-of w)
    (match (waited-result w)
      [(? receipt? r) (string-ref (receipt-block-hash r) 2)]
      [e e]))

  (define (check-unconfirmed w message receipt-block [label message])
    (define e (waited-result w))
    (check-pred exn:fail:web3:unconfirmed? e label)
    (when (exn:fail:web3:unconfirmed? e)
      (check-equal? (exn-message e) (string-append "wait-for-receipt: " message) label)
      (check-equal? (exn:fail:web3:unconfirmed-tx-hash e) tx-hash label)
      (define receipt (exn:fail:web3:unconfirmed-receipt e))
      (check-equal? (and receipt (receipt-block-number receipt)) receipt-block label)))

  ;;;; what web3.py's wait_for_transaction_receipt does

  (test-case "C1: with no receipt the wait ends after #:timeout seconds, 120 when none is given"
    (for ([row (in-list '((() 120 "120") ((#:timeout 30.0) 30.0 "30.0") ((#:timeout 0) 0 "0")))])
      (match-define (list fields seconds text) row)
      (define w (apply simulate-wait nothing fields))
      (check-unconfirmed w (format "no receipt for ~a after ~as" tx-hash text) #f)
      (check-true (<= seconds (waited-seconds w) (+ seconds 0.01)) (format "~a" w))))

  (test-case "C2: with no #:confirmations, or 1, the wait asks for the receipt and nothing else"
    (for ([fields (in-list '(() (#:confirmations 1)))])
      (define w (apply simulate-wait steady fields))
      (check-equal? (block-of w) 101)
      (check-equal? (methods w) (make-list 55 receipt-method))))

  ;; Whether web3.py 7.16.0 goes on waiting after each message, or raises it.
  (define errors
    `((,indexing #t)
      ("transaction indexing in progress" #t)
      ("the index makes progress" #t)
      ("Transaction Index In Progress" #f)
      ("header not found" #f)
      ("indexing" #f)))

  (test-case "C3: the wait goes on, up to its limit, while the node is indexing, and raises other errors"
    (for* ([row (in-list errors)]
           [confirmations (in-list '(1 3))])
      (match-define (list message waits?) row)
      (define (at t) (if (< t 1) (chain 109 message) (chain 110 (included 101))))
      (define w (simulate-wait at '#:confirmations confirmations))
      (cond
        [waits? (check-equal? (block-of w) 101 message)]
        [else
         (check-pred exn:fail:web3:rpc? (waited-result w) message)
         (check-equal? (exn:fail:web3:rpc-rpc-message (waited-result w)) message)
         (check-equal? (methods w) (list receipt-method))]))
    (check-unconfirmed (simulate-wait (still 100 indexing) '#:timeout 5)
                       (format "no receipt for ~a after 5s" tx-hash) #f))

  (test-case "C4: #:timeout #f waits as long as it takes"
    (define (at t) (chain 100 (and (> t 600) (included 100))))
    (check-equal? (block-of (simulate-wait at '#:timeout #f)) 100))

  ;;;; depth

  (test-case "C5: n confirmations: the receipt's block and n - 1 blocks on top of it, no fewer"
    (for ([n (in-list '(1 2 3 12))])
      (define w (simulate-wait steady '#:confirmations n '#:timeout #f))
      (check-equal? (block-of w) 101)
      (define least (* 12 n))
      (check-true (<= least (waited-seconds w) (+ least 4)) (format "~a: ~a" n (waited-seconds w)))
      (for ([head (in-range 101 (+ 101 n 1))])
        (define ended (waited-result (simulate-wait (still head (included 101))
                                                    '#:confirmations n '#:timeout 0)))
        (check-equal? (receipt? ended) (>= (- head 101 -1) n) (format "~a at ~a" n head)))))

  (test-case "C6: a receipt already deep enough takes three requests, whatever the timeout"
    (for ([row (in-list '((3 "eth_blockNumber") ("safe" "eth_getBlockByNumber")
                          ("finalized" "eth_getBlockByNumber")))])
      (match-define (list confirmations method) row)
      (define w
        (simulate-wait (lambda (_t) (chain 200 (included 101) #:safe 101 #:finalized 101))
                       '#:confirmations confirmations '#:timeout 0))
      (check-equal? (block-of w) 101)
      (check-equal? (methods w) (list receipt-method method receipt-method))
      (check-equal? (waited-slept w) '())))

  (test-case "C7: \"safe\" and \"finalized\" end at the first look that finds the tag at the block"
    (for ([row (in-list '(("safe" 40) ("finalized" 80)))])
      (match-define (list tag behind) row)
      (define w (simulate-wait steady '#:confirmations tag '#:timeout #f))
      (check-equal? (block-of w) 101)
      (define least (* 12 (add1 behind)))
      (check-true (<= least (waited-seconds w) (+ least 4)) (format "~a: ~a" tag (waited-seconds w)))
      (check-not-false (member (list "eth_getBlockByNumber" tag #f) (waited-calls w)))
      (check-equal? (requests w "eth_blockNumber") 0)))

  (test-case "C8: a tag with no block yet goes on waiting; a node that refuses the tag ends the wait"
    (define (late t) (chain 200 (included 101) #:finalized (and (> t 50) 150)))
    (define w (simulate-wait late '#:confirmations "finalized"))
    (check-equal? (block-of w) 101)
    (check-true (> (waited-seconds w) 50))
    (define refused
      (simulate-wait (lambda (_t) (chain 200 (included 101) #:safe "invalid block tag"))
                     '#:confirmations "safe"))
    (check-pred exn:fail:web3:rpc? (waited-result refused))
    (check-equal? (exn:fail:web3:rpc-method (waited-result refused)) "eth_getBlockByNumber")
    (check-equal? (length (waited-calls refused)) 2))

  (test-case "C9: a height below the receipt's block, from a node that is behind, goes on waiting"
    (define (at t) (chain (if (< t 5) 90 103) (included 101)))
    (check-equal? (block-of (simulate-wait at '#:confirmations 3)) 101))

  ;;;; reorgs

  ;; In block 101 of fork 1 until `out`, in no block until `in`, and then in block `again` of fork 2.
  (define ((reorged #:out out #:in in #:again again) t)
    (chain (head-at t)
           (cond
             [(< t 12) #f]
             [(< t out) (included 101)]
             [(< t in) #f]
             [else (included again #:fork #\2)])))

  (test-case "C10: a receipt whose block was reorged out is not returned; the next one's depth counts"
    (for ([again (in-list '(101 102 103 105))])
      (define in (* 12 (- again 100)))
      (define w (simulate-wait (reorged #:out 14 #:in (max in 15) #:again again) '#:confirmations 4))
      (check-equal? (list (block-of w) (fork-of w)) (list again #\2))
      (define least (* 12 (- (+ again 3) 100)))
      (check-true (<= least (waited-seconds w) (+ least 4.5)) (format "~a" (waited-seconds w)))))

  (test-case "C11: a reorg between the last two requests of a wait is seen"
    ;; Each request takes a second; the receipt and the height that is deep enough are read first.
    (define (at t)
      (chain (if (< t 6) 103 104)
             (cond [(< t 3) (included 101)] [(< t 4) #f] [else (included 102 #:fork #\2)])))
    (define w (simulate-wait at '#:confirmations 3 '#:interval 0 #:latency 1))
    (check-equal? (list (block-of w) (fork-of w)) '(102 #\2)))

  (test-case "C12: mined again with another outcome: the receipt of the block that stayed is returned"
    (define (at t)
      (chain (head-at t)
             (cond
               [(< t 12) #f]
               [(< t 20) (included 101)]
               [else (included 101 #:fork #\2 #:status "0x0")])))
    (define w (simulate-wait at '#:confirmations 3))
    (check-equal? (fork-of w) #\2)
    (check-false (receipt-succeeded? (waited-result w))))

  (test-case "C13: reorged out for good, the wait ends #:timeout seconds after its start"
    (define w (simulate-wait (reorged #:out 50 #:in 1e9 #:again 0)
                             '#:confirmations 9 '#:timeout 200))
    (check-unconfirmed w (format "no receipt for ~a after 200s" tx-hash) #f)
    (check-true (<= 200 (waited-seconds w) 200.01)))

  (test-case "C14: seeded chains: the receipt returned is the chain's when the wait ends, and deep"
    (define prng (seeded 1 6 5 4 3 2))
    (for ([_ (in-range 200)])
      ;; A chain that grows and, one time in five, drops the transaction or mines it elsewhere.
      (define moves
        (for/fold ([t 0] [head 100] [receipt #f] [moves '()] #:result moves)
                  ([_ (in-range 40)])
          (define next
            (match (random 20 prng)
              [0 #f]
              [(or 1 2 3) (included (- head (random 4 prng))
                                    #:fork (string-ref "123456" (random 6 prng)))]
              [_ receipt]))
          (values (+ t (* 6.0 (random prng)))
                  (+ head (random 3 prng))
                  next
                  (cons (cons t (chain head next)) moves))))
      (define settled (chain 500 (included 100 #:fork #\7)))
      (define (at t)
        (cond
          [(> t 400) settled]
          [else
           (match-define (cons _since state)
             (findf (match-lambda [(cons since _state) (<= since t)]) moves))
           state]))
      (define n (add1 (random 6 prng)))
      (define w (simulate-wait at '#:confirmations n '#:timeout #f))
      (match-define (chain-state head receipt _ _) (at (waited-seconds w)))
      (check-equal? (hash-ref (receipt->jsexpr (waited-result w)) 'blockHash)
                    (hash-ref receipt 'blockHash))
      (check-true (>= (- head (block-of w) -1) n))))

  ;;;; what the wait gives and raises

  (test-case "C15: a transaction that failed is returned when it is deep enough, not before"
    (define (at t) (chain (head-at t) (included 100 #:status "0x0")))
    (define w (simulate-wait at '#:confirmations 3))
    (check-false (receipt-succeeded? (waited-result w)))
    (check-true (>= (waited-seconds w) 24)))

  (test-case "C16: a receipt not deep enough in time is in the exception"
    (for ([row (in-list `((12 "without 12 confirmations") ("safe" "which is not safe")
                          ("finalized" "which is not finalized")))])
      (match-define (list confirmations why) row)
      (check-unconfirmed
       (simulate-wait (still 105 (included 101)) '#:confirmations confirmations '#:timeout 9)
       (format "transaction ~a is in block 101, ~a after 9s" tx-hash why)
       101)))

  (test-case "C17: what a node answers wrongly raises exn:fail:web3 under the wait's name"
    (define (with-answer method answer confirmations)
      (define answers
        (hash-set (hash "eth_getTransactionReceipt" (included 101) "eth_blockNumber" "0x6e"
                        "eth_getBlockByNumber" (hasheq 'number "0x6e"))
                  method answer))
      (with-handlers ([exn:fail? exn-message])
        (wait-for-receipt tx-hash #:confirmations confirmations #:provider (mock-provider answers))))
    (for ([row (in-list
                `(("eth_blockNumber" "zz" 2 "block number from the node: \"zz\"")
                  ("eth_blockNumber" null 2 "block number from the node: 'null")
                  ("eth_getBlockByNumber" "0x5" "safe" "block from the node: \"0x5\"")
                  ("eth_getBlockByNumber" ,(hasheq 'number 'null) "safe"
                                          "block number from the node: 'null")
                  ("eth_getTransactionReceipt" ,(hash-remove (included 101) 'blockNumber) 2
                                               "receipt block number from the node: 'null")
                  ("eth_getTransactionReceipt" ,(hash-set mined 'transactionHash (filled-hash #\c)) 2
                   ,(format "receipt transaction hash from the node: ~s" (filled-hash #\c)))))])
      (match-define (list method answer confirmations message) row)
      (check-equal? (with-answer method answer confirmations)
                    (string-append "wait-for-receipt: malformed " message))))

  (test-case "C25: a node that is indexing when the receipt is asked for again has none yet"
    (define (at t) (chain 110 (if (< 2 t 4) indexing (included 101))))
    (check-equal? (block-of (simulate-wait at '#:confirmations 3 #:latency 1)) 101))

  (test-case "C26: an error for the height is raised, whatever its words"
    (define e
      (waited-result
       (simulate-wait (still indexing (included 101)) '#:confirmations 2 '#:timeout 0)))
    (check-pred exn:fail:web3:rpc? e)
    (check-equal? (exn:fail:web3:rpc-method e) "eth_blockNumber"))

  (test-case "C27: the receipt in the exception is the last one read, not one from before a move"
    ;; Each request takes a second: block 103 is deep enough, and the receipt read next is in 104.
    (define (at t)
      (chain 105 (if (< t 2.5) (included 103) (included 104 #:fork #\2))))
    (check-unconfirmed (simulate-wait at '#:confirmations 3 '#:timeout 0 #:latency 1)
                       (format "transaction ~a is in block 104, without 3 confirmations after 0s"
                               tx-hash)
                       104))

  (test-case "C28: with the transaction then in no block, a wait ends at its limit and holds no receipt"
    ;; Each request takes a second: block 103 is deep enough, and the receipt is then gone.
    (define (at t) (chain 105 (and (< t 2.5) (included 103))))
    (for ([row (in-list '((0 () 0) (5 (#:interval 15) 2.0)))])
      (match-define (list timeout fields slept) row)
      (define w
        (apply simulate-wait at '#:confirmations 3 '#:timeout timeout #:latency 1 fields))
      (check-unconfirmed w (format "no receipt for ~a after ~as" tx-hash timeout) #f)
      (check-equal? (apply + (waited-slept w)) slept)))

  ;;;; requests and sleeps

  (test-case "C18: what a wait costs on 12 second blocks"
    (define (costs confirmations)
      (define w (simulate-wait steady '#:confirmations confirmations '#:timeout #f))
      (list (requests w receipt-method)
            (requests w "eth_blockNumber")
            (requests w "eth_getBlockByNumber")))
    (check-equal? (costs 1) '(55 0 0))
    (check-equal? (costs 2) '(56 8 0))
    (check-equal? (costs 12) '(56 38 0))
    (check-equal? (costs "safe") '(56 0 125))
    (check-equal? (costs "finalized") '(56 0 245)))

  (test-case "C19: without an interval the pause between two polls for the depth doubles up to 4 s"
    (define w (simulate-wait (still 101 (included 101)) '#:confirmations 2 '#:timeout 60))
    (check-equal? (take (waited-slept w) 13)
                  '(0.002 0.004 0.008 0.016 0.032 0.064 0.128 0.256 0.512 1.024 2.048 4.0 4.0)))

  (test-case "C20: after a reorg the pauses until there is a receipt are at most a quarter second again"
    (define w (simulate-wait (reorged #:out 60 #:in 200 #:again 116)
                             '#:confirmations 9 '#:timeout #f))
    (check-equal? (list (block-of w) (fork-of w)) '(116 #\2))
    ;; the 24th pause of 4 seconds ends after block 109 is mined, and the poll then finds no receipt
    (define-values (deep after)
      (splitf-at (memv 4.0 (waited-slept w)) (lambda (s) (= s 4.0))))
    (check-equal? (length deep) 24)
    ;; the pauses of a quarter second go on until the transaction is mined again, after 200 seconds
    (define-values (_quarters later) (splitf-at after (lambda (s) (= s 0.25))))
    (check-true (>= (- (waited-seconds w) (apply + later)) 200) (format "~a" (take after 5))))

  (test-case "C21: an interval given is the pause between every two polls, after a reorg too"
    (for* ([interval (in-list '(0.5 1 15))]
           [row (in-list (list (list steady 101)
                               (list (reorged #:out 20 #:in 100 #:again 108) 108)))])
      (match-define (list at block) row)
      (define w (simulate-wait at '#:confirmations 3 '#:interval interval '#:timeout #f))
      (check-equal? (block-of w) block)
      (check-true (andmap (lambda (s) (= s interval)) (waited-slept w)))))

  (test-case "C23: a wait's clock is monotonic, so setting the wall clock does not change its limit"
    (check-eq? (current-receipt-clock) current-inexact-monotonic-milliseconds))

  ;;;; arguments

  (test-case "C22: refused options blame the caller"
    (define node (mock-provider (hash)))
    (for ([confirmations (in-list '(0 -1 1.5 2.0 #f "latest" "pending" "earliest" "Safe" safe))])
      (check-blames-here (wait-for-receipt tx-hash #:confirmations confirmations #:provider node)))
    (for ([timeout (in-list '(+nan.0 "1" 1+i))])
      (check-blames-here (wait-for-receipt tx-hash #:timeout timeout #:provider node)))
    (check-equal? (mock-provider-calls node) '()))

  (test-case "C24: a refusal shows what the option accepts"
    (define node (mock-provider (hash)))
    (for ([row (in-list '((#:confirmations 0 "(or/c exact-positive-integer? \"safe\" \"finalized\")")
                          (#:timeout "1" "(or/c #f (and/c real? (not/c nan?)))")))])
      (match-define (list keyword value accepted) row)
      (define e
        (raised (lambda ()
                  (call-with-fields wait-for-receipt (list keyword value '#:provider node) tx-hash))))
      (check-pred exn:fail:contract? e)
      (check-true (string-contains? (exn-message e) (string-append "expected: " accepted "\n"))
                  (exn-message e)))))
