#lang racket/base

(require (for-syntax racket/base
                     syntax/parse)
         racket/contract/base
         (only-in racket/match match match-define struct*)
         (only-in racket/math nan?)
         (only-in racket/string string-contains?)
         syntax/parse/define
         (only-in "../eth/receipt.rkt" receipt-block-number receipt?)
         (only-in (submod "../eth/receipt.rkt" internal) jsexpr->receipt-of)
         (only-in "../rpc.rkt" current-provider provider? rpc-call)
         (only-in "argument.rkt" hash-argument/c)
         "exn.rkt"
         (only-in "node.rkt" node-natural raise-node-malformed))

(provide await-receipt
         contract-options->wait
         current-receipt-clock
         current-receipt-sleep
         wait-for-receipt
         wait-for-receipt/c
         wait-keywords
         wait-order
         (for-syntax wait-table))

(define default-wait-timeout 120)

(define confirmations/c
  (flat-named-contract 'confirmations/c (or/c exact-positive-integer? "safe" "finalized")))
(define wait-timeout/c
  (flat-named-contract 'wait-timeout/c (or/c #f (and/c real? (not/c nan?)))))
(define wait-interval/c (or/c #f (>=/c 0)))

(begin-for-syntax
  (struct keyword-table (rows))
  (define-syntax-class wait-table
    #:description "a table of a wait's keywords"
    (pattern (~var name (static keyword-table? #f))
             #:with ([kw:keyword field:id contract:expr default:expr] ...)
             (keyword-table-rows (attribute name.value)))))

(define-syntax wait-keywords
  (keyword-table #'([#:confirmations confirmations confirmations/c 1]
                    [#:timeout timeout wait-timeout/c default-wait-timeout]
                    [#:interval interval wait-interval/c #f])))

(define-syntax-parse-rule (define-wait-order order:id options->order:id row:wait-table)
  (begin
    (struct order (row.field ...))
    (define (options->order options)
      (order (hash-ref options 'row.kw (lambda () row.default)) ...))))

(define-wait-order wait-order contract-options->wait wait-keywords)

(define current-receipt-sleep (make-parameter sleep))
(define current-receipt-clock (make-parameter current-inexact-monotonic-milliseconds))

(define first-pause 0.002)
(define longest-receipt-pause 0.25)
(define longest-depth-pause 4.0)

;; web3.py's test of the message, which minds the case.
(define (indexing? e)
  (match e
    [(struct* exn:fail:web3:rpc ([rpc-message message]))
     (and (string-contains? message "index") (string-contains? message "progress"))]
    [_ #f]))

(define (ask-receipt who tx-hash read provider)
  (match (with-handlers ([indexing? (lambda (_) 'null)])
           (rpc-call "eth_getTransactionReceipt" (list tx-hash) #:provider provider))
    ['null #f]
    [raw (read who raw tx-hash)]))

(define (read-block-number who raw)
  (node-natural who "block number" raw 64))

;; The last block with the confirmations, -1 when there is none.
(define (last-confirmed-block who confirmations provider)
  (match confirmations
    [(? string? tag)
     (match (rpc-call "eth_getBlockByNumber" (list tag #f) #:provider provider)
       ['null -1]
       [(hash-table ('number number) _ ...) (read-block-number who number)]
       [raw (raise-node-malformed who "block" raw)])]
    [depth
     (define head (read-block-number who (rpc-call "eth_blockNumber" '() #:provider provider)))
     (- head (sub1 depth))]))

(define (raise-unconfirmed who tx-hash receipt confirmations timeout)
  (define problem
    (cond
      [(not receipt) (format "no receipt for ~a" tx-hash)]
      [else
       (format "transaction ~a is in block ~a, ~a"
               tx-hash
               (receipt-block-number receipt)
               (if (string? confirmations)
                   (format "which is not ~a" confirmations)
                   (format "without ~a confirmations" confirmations)))]))
  (raise (exn:fail:web3:unconfirmed (format "~a: ~a after ~as" who problem timeout)
                                    (current-continuation-marks)
                                    tx-hash
                                    receipt)))

(define (await-receipt who tx-hash read wait provider)
  (match-define (wait-order confirmations timeout interval) wait)
  (define deadline (if timeout (+ ((current-receipt-clock)) (* 1000 timeout)) +inf.0))
  (define (ask)
    (ask-receipt who tx-hash read provider))
  (define (pause seconds receipt)
    (define left (/ (- deadline ((current-receipt-clock))) 1000))
    (unless (positive? left)
      (raise-unconfirmed who tx-hash receipt confirmations timeout))
    ((current-receipt-sleep) (min seconds left)))
  (define (next-pause seconds longest)
    (or interval (min longest (* 2 seconds))))
  (define (await-mined seconds)
    (match (ask)
      [#f
       (pause seconds #f)
       (await-mined (next-pause seconds longest-receipt-pause))]
      [receipt (if (eqv? confirmations 1) receipt (await-depth receipt seconds))]))
  (define (await-depth receipt seconds)
    (define last-block (last-confirmed-block who confirmations provider))
    (define (deep-enough? receipt)
      (<= (receipt-block-number receipt) last-block))
    ;; Asked for after the height: the receipt above may be of a block reorged out before it.
    (match (if (deep-enough? receipt) (ask) receipt)
      [#f
       (pause (or interval (min seconds longest-receipt-pause)) #f)
       (await-mined (next-pause seconds longest-receipt-pause))]
      [(? deep-enough? confirmed) confirmed]
      [shallow
       (pause seconds shallow)
       (await-depth shallow (next-pause seconds longest-depth-pause))]))
  (await-mined (or interval first-pause)))

(define-syntax-parse-rule (define-receipt-wait name:id name/c:id row:wait-table)
  (begin
    (define (name tx-hash (~@ row.kw [row.field row.default]) ...
                  #:provider [provider (current-provider)])
      (await-receipt 'name tx-hash jsexpr->receipt-of (wait-order row.field ...) provider))
    (define name/c
      (->* (hash-argument/c)
           ((~@ row.kw row.contract) ... #:provider (or/c #f provider?))
           receipt?))))

(define-receipt-wait wait-for-receipt wait-for-receipt/c wait-keywords)
