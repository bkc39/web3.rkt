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
         (only-in "node.rkt" node-natural raise-node-malformed)
         (only-in "replacement.rkt" raise-replaced replacement-check))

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

(define confirmations/c (or/c exact-positive-integer? "safe" "finalized"))
(define wait-timeout/c (or/c #f (and/c real? (not/c nan?))))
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
                    [#:interval interval wait-interval/c #f]
                    [#:check-replacement? check-replacement? boolean? #f])))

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
(define replacement-check-interval 4.0)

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

;; A transaction a wait found in a block.  `reason` is why it is there in place of the one waited for,
;; or #f for that one.
(struct found (tx-hash receipt reason))

(define (raise-unconfirmed who tx-hash seen confirmations timeout)
  (define (too-shallow)
    (format "~a is in block ~a, ~a"
            (found-tx-hash seen)
            (receipt-block-number (found-receipt seen))
            (if (string? confirmations)
                (format "which is not ~a" confirmations)
                (format "without ~a confirmations" confirmations))))
  (define-values (problem receipt)
    (match seen
      [#f (values (format "no receipt for ~a" tx-hash) #f)]
      [(found _ receipt #f) (values (format "transaction ~a" (too-shallow)) receipt)]
      [_ (values (format "no receipt for ~a; with its nonce, ~a" tx-hash (too-shallow)) #f)]))
  (raise (exn:fail:web3:unconfirmed (format "~a: ~a after ~as" who problem timeout)
                                    (current-continuation-marks)
                                    tx-hash
                                    receipt)))

;; What `check` gives, or #f less than `seconds` after it was last called.
(define (at-most-every seconds check)
  (define next -inf.0)
  (lambda ()
    (define now ((current-receipt-clock)))
    (cond
      [(< now next) #f]
      [else
       (set! next (+ now (* 1000 seconds)))
       (check)])))

;; Two values: a receipt, and why it is another transaction's, or #f.  `known` is the intent of the
;; transaction, or #f to have the node asked for it.
(define (await-receipt who tx-hash read wait provider #:intent [known #f])
  (match-define (wait-order confirmations timeout interval check-replacement?) wait)
  (define deadline (if timeout (+ ((current-receipt-clock)) (* 1000 timeout)) +inf.0))
  (define (find-receipt hash reason)
    (match (ask-receipt who hash read provider)
      [#f #f]
      [receipt (found hash receipt reason)]))
  (define check-replacement
    (if check-replacement?
        (at-most-every (or interval replacement-check-interval)
                       (replacement-check who tx-hash known find-receipt provider))
        (lambda () #f)))
  (define (pause seconds seen)
    (define left (/ (- deadline ((current-receipt-clock))) 1000))
    (unless (positive? left)
      (raise-unconfirmed who tx-hash seen confirmations timeout))
    ((current-receipt-sleep) (min seconds left)))
  (define (next-pause seconds longest)
    (or interval (min longest (* 2 seconds))))
  (define (await-mined seconds)
    (match (or (find-receipt tx-hash #f) (check-replacement))
      [#f
       (pause seconds #f)
       (await-mined (next-pause seconds longest-receipt-pause))]
      [seen (if (eqv? confirmations 1) seen (await-depth seen seconds))]))
  (define (await-depth seen seconds)
    (define last-block (last-confirmed-block who confirmations provider))
    (define (deep-enough? seen)
      (<= (receipt-block-number (found-receipt seen)) last-block))
    ;; Asked for after the height: the receipt above may be of a block reorged out before it.
    (match (if (deep-enough? seen) (find-receipt (found-tx-hash seen) (found-reason seen)) seen)
      [#f
       (pause (or interval (min seconds longest-receipt-pause)) #f)
       (await-mined (next-pause seconds longest-receipt-pause))]
      [(? deep-enough? confirmed) confirmed]
      [shallow
       (pause seconds shallow)
       (await-depth shallow (next-pause seconds longest-depth-pause))]))
  (match-define (found _ receipt reason) (await-mined (or interval first-pause)))
  (values receipt reason))

(define-syntax-parse-rule (define-receipt-wait name:id name/c:id row:wait-table)
  (begin
    (define (name tx-hash (~@ row.kw [row.field row.default]) ...
                  #:provider [provider (current-provider)])
      (define-values (receipt reason)
        (await-receipt 'name tx-hash jsexpr->receipt-of (wait-order row.field ...) provider))
      (if reason (raise-replaced 'name tx-hash reason receipt) receipt))
    (define name/c
      (->* (hash-argument/c)
           ((~@ row.kw row.contract) ... #:provider (or/c #f provider?))
           receipt?))))

(define-receipt-wait wait-for-receipt wait-for-receipt/c wait-keywords)
