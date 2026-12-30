#lang racket/base

(require racket/contract/base
         (only-in racket/list first rest)
         (only-in racket/match match match-lambda)
         (only-in "../abi.rkt" rpc-exn->revert-exn)
         (only-in (submod "../abi.rkt" internal) check-error-signatures/who)
         (only-in "../address.rkt" address->checksum-string)
         (only-in (submod "../eth.rkt" internal)
                  call-with-priority-fee-fallback chain-id/who pending-nonce-reader)
         "../rpc.rkt"
         (only-in (submod "../signer.rkt" internal) signer-address/who)
         "../transaction.rkt"
         (only-in (submod "../transaction.rkt" internal) field->jsexpr field-json-key)
         (only-in "eth-params.rkt" block-param->string)
         "exn.rkt"
         "fill-keywords.rkt"
         "node.rkt"
         (only-in "nonce-manager.rkt" call-with-nonce next-nonce nonce-manager?)
         (only-in "signer.rkt" signer?))

(provide call-object
         call-raising-reverts
         call-with-filled
         check-order
         current-gas-price-strategy
         fee-cap-now
         fill
         fill-reason/c
         fill-reasons
         fill-transaction
         filled-gas-limit
         given-object
         node-chain-id
         node-fees
         node-gas-estimate
         order->call-object
         order-conflict
         order-object
         order/strategy
         priority-fee-now
         raise-fill
         rpc-gas-price-strategy
         sender-address
         settled-type)

(define current-gas-price-strategy (make-parameter #f))

(define transaction-gas-cap (expt 2 24))

(define field-types
  '((#:gas-price 0 1) (#:max-priority-fee-per-gas 2) (#:max-fee-per-gas 2) (#:access-list 1 2)))

(define fill-phrases
  (hasheq 'chain-id "wrong chain"
          'fee-cap "fee cap too low"
          'gas-price "gas price too low"
          'mined "already mined"
          'no-base-fee "no base fee"
          'nonce "wrong nonce"
          'sender "wrong sender"
          'type "wrong type"
          'unknown "no such transaction"))

(define fill-reasons (hash-keys fill-phrases #t))

(define fill-reason/c (flat-named-contract 'fill-reason/c (apply or/c fill-reasons)))

(define (raise-fill who reason fmt . args)
  (raise (exn:fail:web3:fill
          (format "~a: ~a: ~a" who (hash-ref fill-phrases reason) (apply format fmt args))
          (current-continuation-marks)
          reason)))

(define (sender-address who sender)
  (if (signer? sender)
      (signer-address/who who sender)
      (address->checksum-string sender)))

(define (fields-object from fields)
  (for/fold ([object (if from (hasheq 'from (address->checksum-string from)) (hasheq))])
            ([(name value) (in-hash fields)]
             #:when value)
    (hash-set object (field-json-key name) (field->jsexpr name value))))

(define (given-object from to order)
  (fields-object from (hash-set (fill-order->hash order) 'to to)))

(define (order-object from to order . fields)
  (fields-object from (apply hash-set* (fill-order->hash order)
                             'to to 'data (fill-order-data order) fields)))

(define (call-object #:to [to #f] #:from from #:data data #:value value #:gas gas
                     #:access-list [access-list #f])
  (order-object from to (fill-order #:data data #:value value #:gas-limit gas
                                    #:access-list (and (pair? access-list) access-list))))

(define (order->call-object order from to gas)
  (call-object #:from from #:to to #:data (fill-order-data order) #:value (fill-order-value order)
               #:gas gas #:access-list (fill-order-access-list order)))

(define (call-raising-reverts errors thunk)
  (with-handlers ([exn:fail:web3:rpc?
                   (lambda (e) (raise (or (rpc-exn->revert-exn e #:errors errors) e)))])
    (thunk)))

(define (node-gas-estimate who tx block provider)
  (define at (if block (list (block-param->string block)) '()))
  (define answer (rpc-call "eth_estimateGas" (cons tx at) #:provider provider))
  (match (node-natural who "gas estimate" answer 64)
    [0 (raise (exn:fail:web3 (format "~a: the node estimated 0 gas" who)
                             (current-continuation-marks)))]
    [gas gas]))

(define (given-rows order)
  (filter (match-lambda [(cons kw _) (fill-order-ref order kw)]) field-types))

(define (excluded-by type rows)
  (for/first ([row (in-list rows)]
              #:unless (memv type (rest row)))
    (first row)))

(define (shares-a-type? types row)
  (for/or ([type (in-list types)])
    (memv type (rest row))))

(define (first-disjoint rows)
  (match rows
    ['() #f]
    [(cons (cons kw types) more)
     (match (findf (lambda (row) (not (shares-a-type? types row))) more)
       [#f (first-disjoint more)]
       [(cons other _) (list kw other)])]))

;; What is wrong with the fields taken together, or #f.
(define (order-conflict order)
  (define rows (given-rows order))
  (define type (fill-order-type order))
  (define priority (fill-order-max-priority-fee-per-gas order))
  (define max-fee (fill-order-max-fee-per-gas order))
  (define excluded (and type (excluded-by type rows)))
  (cond
    [excluded (format "#:type ~a takes no ~a" type excluded)]
    [(first-disjoint rows)
     => (match-lambda
          [(list kw other) (format "~a and ~a are for different transaction types" kw other)])]
    [(and priority max-fee (> priority max-fee))
     "#:max-priority-fee-per-gas is more than #:max-fee-per-gas"]
    [else #f]))

(define (check-conflicts who order)
  (define conflict (order-conflict order))
  (when conflict
    (raise (exn:fail:contract (format "~a: ~a" who conflict) (current-continuation-marks)))))

(define (candidate-types order)
  (for/fold ([types '(0 1 2)]) ([row (in-list (given-rows order))])
    (filter (lambda (type) (memv type (rest row))) types)))

(define (fixed-type order candidates)
  (cond
    [(fill-order-type order)]
    [(equal? candidates '(2)) 2]
    [(memv 2 candidates) #f]
    [else (apply min candidates)]))

;; The type the fields given leave, or #f when they allow type 2 and another.
(define (settled-type order)
  (fixed-type order (candidate-types order)))

(define (block-needed? order fixed)
  (or (not fixed) (and (= fixed 2) (not (fill-order-max-fee-per-gas order)))))

(define (ask-wei who what provider method)
  (node-natural who what (rpc-call method '() #:provider provider) 256))

(define (node-chain-id who order provider)
  (define chain-id (chain-id/who who provider))
  (define wanted (fill-order-chain-id order))
  (cond
    [(or (not wanted) (= wanted chain-id)) chain-id]
    [else (raise-fill who 'chain-id "#:chain-id is ~a, but the node's chain is ~a"
                      wanted chain-id)]))

(define (filled-gas-limit who order margin estimated provider)
  (cond
    [(fill-order-gas-limit order)]
    [else
     (define estimate
       (call-raising-reverts (fill-order-errors order)
                             (lambda () (node-gas-estimate who estimated #f provider))))
     (max estimate (min transaction-gas-cap (+ estimate margin)))]))

(define (latest-base-fee who provider)
  (match (rpc-call "eth_getBlockByNumber" (list "latest" #f) #:provider provider)
    [(? hash? block)
     (match (hash-ref block 'baseFeePerGas 'null)
       ['null #f]
       [raw (cons (node-quantity->number who "base fee" raw) raw)])]
    [block (raise-node-malformed who "latest block" block)]))

(define (final-type who fixed candidates block? base-fee)
  (cond
    [(and (eqv? fixed 2) block? (not base-fee))
     (raise-fill who 'no-base-fee
                 (string-append "the latest block has no base fee, so a type 2 transaction "
                                "needs #:max-fee-per-gas"))]
    [fixed fixed]
    [base-fee 2]
    [else (apply min (remv 2 candidates))]))

(define (fee-cap who base-fee priority)
  (match base-fee
    [(cons base raw)
     (define cap (+ (* 2 base) priority))
     (if (< cap (expt 2 256)) cap (raise-node-malformed who "base fee" raw))]))

(define (priority-fee-now who provider)
  (call-with-priority-fee-fallback
   who
   provider
   (lambda () (ask-wei who "priority fee" provider "eth_maxPriorityFeePerGas"))))

;; #f on a chain without a base fee.
(define (fee-cap-now who priority provider)
  (match (latest-base-fee who provider)
    [#f #f]
    [base-fee (fee-cap who base-fee priority)]))

(define (eip1559-fees who order base-fee provider)
  (define priority
    (or (fill-order-max-priority-fee-per-gas order) (priority-fee-now who provider)))
  (define cap (or (fill-order-max-fee-per-gas order) (fee-cap who base-fee priority)))
  (cond
    [(< cap priority)
     (raise-fill who 'fee-cap "#:max-fee-per-gas is ~a wei, below the node's priority fee of ~a wei"
                 cap priority)]
    [else (values priority cap)]))

(define (rpc-gas-price-strategy _tx)
  (ask-wei 'rpc-gas-price-strategy "gas price" (current-provider) "eth_gasPrice"))

(define (takes-strategy-price? order)
  (not (or (fill-order-gas-price order)
           (eqv? (settled-type order) 2))))

(define (order/strategy address to order)
  (define strategy (current-gas-price-strategy))
  (define price
    (and strategy
         (takes-strategy-price? order)
         (parameterize ([current-provider (fill-order-provider order)]
                        [current-gas-price-strategy #f])
           (strategy (given-object address to order)))))
  (if price (fill-order-set order '#:gas-price price) order))

(define (gas-price who order provider)
  (or (fill-order-gas-price order) (ask-wei who "gas price" provider "eth_gasPrice")))

(define (node-fees who order)
  (define provider (fill-order-provider order))
  (match (settled-type order)
    [0 (list 'gas-price (gas-price who order provider))]
    [1 (list 'gas-price (gas-price who order provider)
             'access-list (or (fill-order-access-list order) '()))]
    [(or #f 2) '()]))

(define (transaction-maker who type order to chain-id gas-limit base-fee provider)
  (define value (fill-order-value order))
  (define data (fill-order-data order))
  (define access-list (or (fill-order-access-list order) '()))
  (match type
    [2
     (define-values (priority cap) (eip1559-fees who order base-fee provider))
     (lambda (nonce)
       (eip1559-transaction #:chain-id chain-id #:nonce nonce #:max-priority-fee-per-gas priority
                            #:max-fee-per-gas cap #:gas-limit gas-limit #:to to #:value value
                            #:data data #:access-list access-list))]
    [1
     (define price (gas-price who order provider))
     (lambda (nonce)
       (eip2930-transaction #:chain-id chain-id #:nonce nonce
                            #:gas-price price #:gas-limit gas-limit
                            #:to to #:value value #:data data #:access-list access-list))]
    [0
     (define price (gas-price who order provider))
     (lambda (nonce)
       (legacy-transaction #:chain-id chain-id #:nonce nonce
                           #:gas-price price #:gas-limit gas-limit
                           #:to to #:value value #:data data))]))

(define (check-order who order)
  (check-error-signatures/who who (fill-order-errors order))
  (check-conflicts who order))

(define (fill-all-but-nonce who from to given margin #:ask-nonce ask-nonce)
  (define provider (fill-order-provider given))
  (check-order who given)
  (define address (sender-address who from))
  (define chain-id (node-chain-id who given provider))
  (define order (order/strategy address to given))
  (define candidates (candidate-types order))
  (define fixed (fixed-type order candidates))
  (define gas-limit
    (filled-gas-limit who order margin (order->call-object order address to #f) provider))
  (define nonce (ask-nonce address chain-id))
  (define block? (block-needed? order fixed))
  (define base-fee (and block? (latest-base-fee who provider)))
  (define type (final-type who fixed candidates block? base-fee))
  (values address chain-id nonce
          (transaction-maker who type order to chain-id gas-limit base-fee provider)))

(define (fill who from to order margin)
  (define provider (fill-order-provider order))
  (define (ask-nonce address chain-id)
    (define read-count (pending-nonce-reader who address provider))
    (cond
      [(fill-order-nonce order)]
      [(nonce-manager? from) (next-nonce who from provider chain-id read-count)]
      [else (read-count)]))
  (define-values (address _chain-id nonce make-tx)
    (fill-all-but-nonce who from to order margin #:ask-nonce ask-nonce))
  (values address (make-tx nonce)))

(define (fill-managed who manager to order margin send)
  (define provider (fill-order-provider order))
  (define-values (address chain-id _nonce make-tx)
    (fill-all-but-nonce who manager to order margin #:ask-nonce void))
  (call-with-nonce who manager provider chain-id (fill-order-nonce order)
                   (pending-nonce-reader who address provider)
                   (lambda (nonce refuse-as!) (send address (make-tx nonce) refuse-as!))))

;; A manager's next send waits until `send` returns.  `send` gets the sender, the transaction and
;; `call-with-nonce`'s `refuse-as!`: without a manager no send is refused.
(define (call-with-filled who signer to order margin send)
  (cond
    [(nonce-manager? signer) (fill-managed who signer to order margin send)]
    [else
     (define-values (address tx) (fill who signer to order margin))
     (send address tx void)]))

(define/sending (fill-transaction who (from to) order margin)
  (define-values (_address tx) (fill who from to order margin))
  tx)
