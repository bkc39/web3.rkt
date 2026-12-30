#lang racket/base

(require (only-in racket/match match match* match-define match-lambda)
         "../eth/transaction-info.rkt"
         (only-in (submod "../eth/transaction-info.rkt" internal)
                  jsexpr->transaction-info-of
                  jsexpr->transaction-info/who)
         (only-in "../eth/receipt.rkt" receipt-block-number receipt-transaction-hash)
         (only-in "../rpc.rkt" number->hex-string rpc-call)
         "../transaction.rkt"
         "exn.rkt"
         (only-in "node.rkt"
                  node-natural
                  node-quantity->number
                  node-quantity?
                  raise-node-malformed))

(provide raise-replaced
         read-transaction-info
         replacement-check
         signed-transaction->intent)

;; What a transaction does, and the nonce of its sender it does it with.
(struct intent (from nonce to value data))

(define (transaction-info->intent info)
  (intent (transaction-info-from info) (transaction-info-nonce info) (transaction-info-to info)
          (transaction-info-value info) (transaction-info-data info)))

(define (signed-transaction->intent stx)
  (define tx (signed-transaction-transaction stx))
  (intent (signed-transaction-sender stx) (transaction-nonce tx) (transaction-to tx)
          (transaction-value tx) (transaction-data tx)))

;; #f when the node does not have the transaction.
(define (read-transaction-info who tx-hash provider)
  (match (rpc-call "eth_getTransactionByHash" (list tx-hash) #:provider provider)
    ['null #f]
    [raw (jsexpr->transaction-info-of who raw tx-hash)]))

(define (read-intent who tx-hash provider)
  (match (read-transaction-info who tx-hash provider)
    [#f #f]
    [info (transaction-info->intent info)]))

(define (nonce-used-at? who old block provider)
  (define count
    (rpc-call "eth_getTransactionCount" (list (intent-from old) block) #:provider provider))
  (> (node-natural who "transaction count" count 64) (intent-nonce old)))

(define (nonce-used? who old provider)
  (nonce-used-at? who old "latest" provider))

;; The first block of a chain with the last block `head` in which `used?`, which holds of `head` and
;; of every block after the first.
(define (first-block-used used? head)
  (define (between unused used)
    (define middle (quotient (+ unused used) 2))
    (cond
      [(= (add1 unused) used) used]
      [(used? middle) (between unused middle)]
      [else (between middle used)]))
  (let search-back ([used head] [step 1])
    (define back (- used step))
    (cond
      [(negative? back) (between -1 used)]
      [(used? back) (search-back back (* 2 step))]
      [else (between back used)])))

(define (transactions-in who number provider)
  (match (rpc-call "eth_getBlockByNumber" (list (number->hex-string number) #t) #:provider provider)
    ['null '()]
    [(hash-table ('transactions (? list? transactions)) _ ...) transactions]
    [raw (raise-node-malformed who "block" raw)]))

;; Judged by its JSON alone: a block may hold others that this library cannot read.
(define (with-nonce-of? who old)
  (match-define (intent from nonce _ _ _) old)
  (match-lambda
    [(hash-table ('from (? string? sender)) ('nonce (? node-quantity? raw)) _ ...)
     (and (string-ci=? sender from) (= (node-quantity->number who "transaction nonce" raw) nonce))]
    [_ #f]))

;; ethers v6's names.
(define (why-replaced old new)
  (match* (old new)
    [((intent _ _ to value data) (intent _ _ to value data)) 'repriced]
    [(_ (intent sender _ sender 0 #"")) 'cancelled]
    [(_ _) 'replaced]))

;; #f when no other transaction used the nonce: this one did, or an EIP-7702 authorization.
(define (find-replacement who tx-hash old ask provider)
  (define head
    (node-natural who "block number" (rpc-call "eth_blockNumber" '() #:provider provider) 64))
  (define (used? number)
    (nonce-used-at? who old (number->hex-string number) provider))
  (define transactions (transactions-in who (first-block-used used? head) provider))
  (match (findf (with-nonce-of? who old) transactions)
    [#f #f]
    [raw
     (define info (jsexpr->transaction-info/who who raw))
     (define other (transaction-info-hash info))
     (and (not (string-ci=? other tx-hash))
          (ask other (why-replaced old (transaction-info->intent info))))]))

;; A thunk that gives (ask hash reason) of the transaction that used the nonce: `reason` is #f for the
;; one waited for, which may have been mined since the wait last asked.  `known` is that one's intent,
;; or #f to have the node asked for it, once: a node forgets a transaction that is replaced.
(define (replacement-check who tx-hash known ask provider)
  (define old known)
  (define (look)
    (unless old
      (set! old (read-intent who tx-hash provider)))
    (and old
         (nonce-used? who old provider)
         (or (ask tx-hash #f)
             (find-replacement who tx-hash old ask provider))))
  (lambda ()
    (with-handlers ([exn:fail:web3:rpc? (lambda (_) #f)])
      (look))))

(define (raise-replaced who tx-hash reason receipt)
  (raise (exn:fail:web3:replaced
          (format "~a: transaction ~a was ~a: ~a is in block ~a with its nonce"
                  who tx-hash reason
                  (receipt-transaction-hash receipt) (receipt-block-number receipt))
          (current-continuation-marks)
          tx-hash
          reason
          receipt)))
