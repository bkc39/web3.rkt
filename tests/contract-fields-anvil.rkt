#lang racket/base

(module+ test
  (require racket/list
           racket/match
           rackunit
           web3
           (only-in "helpers/accounts.rkt" anvil-keys)
           "helpers/entry-points.rkt"
           (only-in "util.rkt" anvil-alice anvil-carol))

  (define alice (local-signer (hex-string->secret-key (first anvil-keys))))

  (define (mined-info receipt)
    (eth-get-transaction-by-hash (receipt-transaction-hash receipt)))

  (define price (gwei->wei 3))
  (define tip (gwei->wei 1))
  (define cap (gwei->wei 9))
  (define listed (list (list anvil-carol (make-bytes 32 1))))

  (define fee-rows
    `((0 (#:gas-price ,price #:type 0))
      (1 (#:gas-price ,price #:access-list ,listed))
      (1 (#:gas-price ,price #:type 1 #:access-list ()))
      (2 (#:max-priority-fee-per-gas ,tip #:max-fee-per-gas ,cap))
      (2 (#:max-priority-fee-per-gas ,tip #:max-fee-per-gas ,cap #:type 2
          #:access-list ,listed))))

  (define field-readers
    (hasheq '#:gas-price transaction-info-gas-price
            '#:max-priority-fee-per-gas transaction-info-max-priority-fee-per-gas
            '#:max-fee-per-gas transaction-info-max-fee-per-gas
            '#:access-list transaction-info-access-list
            '#:nonce transaction-info-nonce
            '#:chain-id transaction-info-chain-id
            '#:gas transaction-info-gas-limit
            '#:type transaction-info-type))

  (define (send-with procedure from fields . positional)
    (define given (apply hasheq '#:from from fields))
    (define kws (sort (hash-keys given) keyword<?))
    (keyword-apply procedure kws (map (lambda (kw) (hash-ref given kw)) kws) positional))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping contract field anvil tests: anvil not found")]
    [else
     (with-anvil ()
       (define at (counter-deploy #:from anvil-alice))
       (define (next-nonce)
         (eth-get-transaction-count anvil-alice "pending"))
       (define (check-mined receipt type fields label)
         (define info (mined-info receipt))
         (check-true (receipt-succeeded? receipt) label)
         (check-equal? (transaction-info-type info) type label)
         (for ([(kw v) (in-hash (apply hasheq fields))])
           (check-equal? ((hash-ref field-readers kw) info) v (format "~a ~a" label kw)))
         (check-equal? (receipt-effective-gas-price receipt)
                       (match (hash-ref (apply hasheq fields) '#:gas-price #f)
                         [#f (+ tip (block-base-fee-per-gas
                                     (eth-get-block-by-number (receipt-block-number receipt))))]
                         [price price])
                       label))

       (test-case "N1: the transaction mined has the type and the fields given, and pays that fee"
         (for* ([from (in-list (list anvil-alice alice))]
                [row (in-list fee-rows)])
           (match-define (list type fee-fields) row)
           (define (fields)
             (append fee-fields (list '#:gas 200000 '#:chain-id 31337 '#:nonce (next-nonce))))
           (define label (format "~a ~s" (if (signer? from) "a signer" "an address") fee-fields))
           (for ([send (list (lambda (given) (send-with contract-send from given at "increment()"))
                             (lambda (given) (send-with counter-increment from given at)))])
             (define given (fields))
             (check-mined (send given) type given label))
           (define given (fields))
           (define-values (address deployed)
             (send-with deploy-contract/receipt from given (contract-abi-bytecode counter)))
           (check-mined deployed type given label)
           (check-equal? address (create-address anvil-alice (hash-ref (apply hasheq given) '#:nonce))
                         label)
           (check-equal? (counter-count address) 0)))

       (test-case "N2: a contract is deployed at the address of the nonce given; one used is refused"
         (for ([from (list anvil-alice alice)])
           (define nonce (next-nonce))
           (check-equal? (counter-deploy #:from from #:nonce nonce)
                         (create-address anvil-alice nonce))
           (for ([again (list (lambda () (counter-deploy #:from from #:nonce nonce))
                              (lambda () (counter-increment at #:from from #:nonce nonce)))])
             (define before (counter-count at))
             (check-exn exn:fail:web3:rpc? again)
             (check-equal? (next-nonce) (add1 nonce))
             (check-equal? (counter-count at) before))))

       (test-case "N3: an access list is charged for: 2400 for an address and 1900 for a key"
         (define (gas-used . fields)
           (receipt-gas-used (send-with counter-increment alice fields at)))
         (counter-increment at #:from alice)
         (check-equal? (- (gas-used '#:access-list listed) (gas-used)) 4300))

       (test-case "N4: a gas limit of 0 is sent, and refused by the node"
         (for ([from (list anvil-alice alice)])
           (define nonce (next-nonce))
           (check-exn exn:fail:web3:rpc? (lambda () (counter-increment at #:from from #:gas 0)))
           (check-equal? (next-nonce) nonce))
         (check-exn exn:fail:web3:rpc? (lambda () (counter-count at #:gas 0)))))]))
