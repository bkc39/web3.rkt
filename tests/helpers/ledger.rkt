#lang racket/base

;; Shared by the tests of a wait that looks for a replacement (#43): a node whose blocks and pool are
;; a function of the time waited, on the clock of waits.rkt.

(require (only-in racket/list count)
         racket/match
         web3
         (only-in (submod web3/eth internal) current-receipt-clock)
         (only-in "mock.rkt" filling)
         (only-in "replacements.rkt" info-json)
         "waits.rkt")

(provide (struct-out ledger)
         (struct-out mined-in)
         first-nonce
         simulate-ledger)

;; The nonce of signer0's next transaction before any in a ledger.
(define first-nonce 7)

;; A transaction in a block of a fork, a hex digit.
(struct mined-in (block stx fork) #:transparent)

;; What a node has at a moment: its last block, what is mined, what is pending, and the blocks in which
;; a nonce was used by no transaction, as an EIP-7702 authorization uses one.
(struct ledger (head mined pool authorized) #:transparent)

(define (find-mined l hash)
  (for/first ([m (in-list (ledger-mined l))]
              #:when (string=? (signed-transaction-hash (mined-in-stx m)) (string-downcase hash)))
    m))

(define (ledger->chain l)
  (chain (ledger-head l)
         (lambda (hash)
           (match (find-mined l hash)
             [#f #f]
             [(mined-in block _ fork) (included block #:fork fork)]))))

(define (count-at l block)
  (define head (ledger-head l))
  (define last
    (match block
      ["latest" head]
      [(? string? hex) (hex-string->number hex)]))
  (when (> last head)
    (raise-rpc-error "eth_getTransactionCount" -32000 "header not found"))
  (define (at-or-before? number) (<= number last))
  (number->hex-string (+ first-nonce
                         (count at-or-before? (map mined-in-block (ledger-mined l)))
                         (count at-or-before? (ledger-authorized l)))))

(define (block-at l number)
  (define full
    (for/list ([m (in-list (ledger-mined l))]
               #:when (= (mined-in-block m) number))
      (info-json (mined-in-stx m) #:in number)))
  (if (<= number (ledger-head l))
      (hasheq 'number (number->hex-string number) 'transactions full)
      'null))

(define (transaction-at l hash)
  (match (find-mined l hash)
    [(mined-in block stx _) (info-json stx #:in block)]
    [#f
     (or (for/first ([stx (in-list (ledger-pool l))]
                     #:when (string=? (signed-transaction-hash stx) (string-downcase hash)))
           (info-json stx))
         'null)]))

;; simulate's result for a node whose ledger after `t` seconds is (at t).  The entries of `overrides`
;; answer in place of the ledger: from a method to a procedure of the seconds, the parameters and a
;; thunk that gives the ledger's answer.
(define (simulate-ledger at use #:latency [latency 0] #:others [others (filling)] . overrides)
  (define (seconds) (/ ((current-receipt-clock)) 1000.0))
  (define ((answering answer) params)
    (answer (at (seconds)) params))
  (define answers
    (hash-set* others
               "eth_getTransactionCount"
               (answering (match-lambda* [(list l (list _ block)) (count-at l block)]))
               "eth_getTransactionByHash"
               (answering (match-lambda* [(list l (list hash)) (transaction-at l hash)]))
               "eth_getBlockByNumber"
               (match-lambda
                 [(list number #t) (block-at (at (seconds)) (hex-string->number number))]
                 [_ (hash-ref others "eth_getBlockByNumber")])))
  (define changed (apply hash overrides))
  (define (use-changed node)
    (use (mock-provider
          (lambda (method params)
            (define (usual) (rpc-call method params #:provider node))
            (match (hash-ref changed method #f)
              [#f (usual)]
              [change (change (seconds) params usual)])))))
  (simulate (lambda (t) (ledger->chain (at t))) use-changed #:latency latency #:others answers))
