#lang racket/base

(module+ test
  (require racket/list
           racket/match
           rackunit
           web3
           (only-in web3/private/send
                    [call-transaction unchecked-call]
                    [fill-transaction unchecked-fill]
                    [send-signed-transaction unchecked-send-signed]
                    [send-signed-transaction/receipt unchecked-send-signed/receipt]
                    [send-transaction unchecked-send]
                    [send-transaction/receipt unchecked-send/receipt])
           "helpers/mock.rkt"
           (only-in "helpers/signers.rkt" signer0)
           (only-in "helpers/transactions.rkt" random-partial random-u64)
           (only-in "util.rkt" anvil-alice anvil-bob check-blames-here insufficient-balance pick seeded))

  (define-contract token-binding #:file "../examples/contracts/out/Token.sol/Token.json")
  (define-contract counter #:file "../examples/contracts/out/Counter.sol/Counter.json")

  (define token-abi
    (file->contract-abi (collection-file-path "examples/contracts/out/Token.sol/Token.json" "web3")))
  (define counter-abi
    (file->contract-abi
     (collection-file-path "examples/contracts/out/Counter.sol/Counter.json" "web3")))

  (define default-margin 100000)
  (define cap 16777216)
  (define u64-max (sub1 (expt 2 64)))

  ;; The law, written out by cases, not as the library computes it.
  (define (expected-limit estimate margin)
    (cond
      [(>= estimate cap) estimate]
      [(> (+ estimate margin) cap) cap]
      [else (+ estimate margin)]))

  (define (node-estimating estimate #:receipt [receipt (hash-set mined 'contractAddress token)]
                           #:replay [replay "0x"])
    (hash-set (filling #:estimate (number->hex-string estimate) #:receipt receipt #:replay replay)
              "eth_sendTransaction" tx-hash))

  ;; The gas limit of the one transaction handed to the node.
  (define (sent-limit calls)
    (match (filter (lambda (call)
                     (member (first call) '("eth_sendTransaction" "eth_sendRawTransaction")))
                   calls)
      [(list (list "eth_sendTransaction" object)) (hex-string->number (hash-ref object 'gas))]
      [(list (list "eth_sendRawTransaction" _))
       (transaction-gas-limit (first (raw-transactions calls)))]))

  (define (result-limit result calls)
    (match result
      [(list (? transaction? tx)) (transaction-gas-limit tx)]
      [(list (? exn? e)) (raise e)]
      [_ (sent-limit calls)]))

  (define (run node thunk)
    (define-values (result calls) (run-mock node thunk))
    (when (exn? result) (raise result))
    (values result calls))

  ;; name, a procedure of the sender and the keywords, and the senders it takes
  (define (keyworded procedure . positional)
    (lambda (from fields)
      (apply call-with-fields procedure (list* '#:from from fields) positional)))
  (define (positioned procedure)
    (lambda (from fields) (call-with-fields procedure fields from anvil-bob)))

  (define both (list anvil-alice signer0))
  (define token-instance (contract-instance token-abi token))
  (define entry-points
    `((fill-transaction ,(positioned fill-transaction) ,both #:gas-limit)
      (send-signed-transaction ,(positioned send-signed-transaction) ,(list signer0) #:gas-limit)
      (send-signed-transaction/receipt ,(positioned send-signed-transaction/receipt)
                                       ,(list signer0) #:gas-limit)
      (send-transaction ,(positioned send-transaction) ,both #:gas-limit)
      (send-transaction/receipt ,(positioned send-transaction/receipt) ,both #:gas-limit)
      (contract-send ,(keyworded contract-send token "transfer(address,uint256)" anvil-bob 1)
                     ,both #:gas)
      (instance-send ,(keyworded contract-send token-instance 'transfer anvil-bob 1) ,both #:gas)
      (deploy-contract ,(keyworded deploy-contract #"\x60\x80") ,both #:gas)
      (deploy-contract/receipt ,(keyworded deploy-contract/receipt #"\x60\x80") ,both #:gas)
      (deploy-contract-instance ,(keyworded deploy-contract-instance counter-abi) ,both #:gas)
      (token-binding-transfer ,(keyworded token-binding-transfer token anvil-bob 1) ,both #:gas)
      (token-binding-deposit ,(keyworded token-binding-deposit token "memo") ,both #:gas)
      (counter-deploy ,(keyworded counter-deploy) ,both #:gas)))

  (define (for-each-entry check)
    (for* ([row (in-list entry-points)]
           [from (in-list (third row))])
      (match-define (list name procedure _ gas-keyword) row)
      (check (format "~a from ~a" name (if (signer? from) "a signer" "an address"))
             (lambda (fields) (procedure from fields))
             gas-keyword)))

  (define (limit-of node thunk)
    (define-values (result calls) (run node thunk))
    (result-limit result calls))

  (test-case "M1: every fill and send without a gas limit gets the estimate and 100000"
    (for-each-entry
     (lambda (name send _gas-keyword)
       (for ([estimate (list 21000 145397 1000000)])
         (check-equal? (limit-of (node-estimating estimate) (lambda () (send '())))
                       (+ estimate 100000)
                       name)))))

  (test-case "M2: #:gas-margin sets what is added, and 0 adds nothing"
    (for-each-entry
     (lambda (name send _gas-keyword)
       (for ([margin (list 0 1 50000 250000)])
         (check-equal? (limit-of (node-estimating 145397)
                                 (lambda () (send `(#:gas-margin ,margin))))
                       (+ 145397 margin)
                       (format "~a ~a" name margin))))))

  (define edges
    (list 1 21000 (- cap 100001) (- cap 100000) (- cap 99999) (sub1 cap) cap (add1 cap)
          (- u64-max 1) u64-max))
  (define margins (list 0 1 99999 100000 cap u64-max))

  (define (check-limit estimate margin)
    (define name (format "~a ~a" estimate margin))
    (for ([send (list (lambda () (fill-transaction signer0 anvil-bob #:gas-margin margin))
                      (lambda () (send-transaction signer0 anvil-bob #:gas-margin margin))
                      (lambda () (send-transaction anvil-alice anvil-bob #:gas-margin margin)))])
      (check-equal? (limit-of (node-estimating estimate) send)
                    (expected-limit estimate margin)
                    name)))

  (test-case "M3: a margin stops at 16777216, and an estimate from there on is the limit"
    (for* ([estimate (in-list edges)]
           [margin (in-list margins)])
      (check-limit estimate margin))
    (define prng (seeded 8 5 1 6 5 2))
    (for ([_ (in-range 200)])
      (check-limit (max 1 (if (zero? (random 2 prng)) (random (* 2 cap) prng) (random-u64 prng)))
                   (if (zero? (random 2 prng)) (random (* 2 cap) prng) (random-u64 prng)))))

  (test-case "M4: a gas limit given is sent as given, whatever the margin, and nothing is estimated"
    (for-each-entry
     (lambda (name send gas-keyword)
       (for ([margin (list '() '(#:gas-margin 0) '(#:gas-margin 7) `(#:gas-margin ,u64-max))])
         (define-values (result calls)
           (run (node-estimating 21000) (lambda () (send (list* gas-keyword 50000 margin)))))
         (check-equal? (result-limit result calls) 50000 name)
         (check-false (member "eth_estimateGas" (method-names calls)) name)))))

  (test-case "M5: a margin changes the gas limit and nothing else, neither requests nor fields"
    (define prng (seeded 1 6 5 8 5 4))
    (define (without-gas call)
      (match call
        [(list "eth_sendTransaction" object) (list "eth_sendTransaction" (hash-remove object 'gas))]
        [(list "eth_sendRawTransaction" _)
         (define tx (first (raw-transactions (list call))))
         (list "eth_sendRawTransaction" (hash-remove (transaction->jsexpr tx #:from anvil-alice) 'gas))]
        [_ call]))
    (for* ([_ (in-range 100)]
           [from (in-list both)])
      (define fields (random-partial prng))
      (define (calls-with margin)
        (define-values (_result calls)
          (run (node-estimating 21000)
               (lambda () (call-with-fields send-transaction (append margin fields) from anvil-bob))))
        calls)
      (define bare (calls-with '(#:gas-margin 0)))
      (define margined (calls-with '()))
      (define name (format "~s" fields))
      (check-equal? (map without-gas margined) (map without-gas bare) name)
      (check-equal? (- (sent-limit margined) (sent-limit bare))
                    (if (memq '#:gas-limit fields) 0 100000)
                    name)))

  (test-case "M6: with a margin of 0 a send is the recorded transaction, byte for byte"
    (for ([row (list (list base-block eip1559-raw eip1559-hash)
                     (list legacy-block legacy-raw legacy-hash))])
      (match-define (list block raw hash) row)
      (define-values (result calls)
        (run (filling #:block block)
             (lambda () (send-signed-transaction signer0 anvil-bob #:value (ether->wei "1.5")
                                                 #:gas-margin 0))))
      (check-equal? result (list hash))
      (check-equal? (last calls) (list "eth_sendRawTransaction" raw))))

  (test-case "M7: a failed send is replayed with the gas limit it was sent with"
    (for ([from (in-list both)])
      (define-values (e calls)
        (run-mock (node-estimating 30000 #:receipt failed #:replay (reverting "eth_call"))
                  (lambda () (send-transaction/receipt from anvil-bob
                                                       #:errors (list insufficient-balance)))))
      (check-pred exn:fail:web3:transaction? (if (pair? e) (first e) e))
      (match-define (list "eth_call" object _block) (last calls))
      (check-equal? (hash-ref object 'gas) (number->hex-string 130000))))

  (test-case "M8: an estimate is the node's, with no margin"
    (for ([estimate (list 1 21000 145397 cap)])
      (define node (node-estimating estimate))
      (for ([ask (list (lambda () (estimate-transaction anvil-alice anvil-bob))
                       (lambda () (contract-estimate-gas token "transfer(address,uint256)" anvil-bob 1
                                                         #:from anvil-alice))
                       (lambda () (eth-estimate-gas (hasheq 'from anvil-alice 'to anvil-bob))))])
        (define-values (result _calls) (run node ask))
        (check-equal? result (list estimate)))))

  (define (keywords-of procedure)
    (define-values (_required allowed) (procedure-keywords procedure))
    allowed)

  (test-case "M9: #:gas-margin is a keyword of the fills and sends, not of calls and estimates"
    (for ([procedure (list unchecked-fill unchecked-send unchecked-send/receipt
                           unchecked-send-signed unchecked-send-signed/receipt)])
      (check-not-false (memq '#:gas-margin (keywords-of procedure)) (format "~a" procedure)))
    (check-false (memq '#:gas-margin (keywords-of unchecked-call)))
    (define node (mock-provider (hash)))
    (for ([procedure (list call-transaction estimate-transaction call-transaction/trace)])
      (check-blames-here (procedure anvil-alice anvil-bob #:gas-margin 0 #:provider node)))
    (for ([procedure (list contract-call contract-estimate-gas)])
      (check-exn #rx"#:gas-margin"
                 (lambda () (keyword-apply procedure '(#:gas-margin) '(0)
                                           (list token "f()()")))))
    (check-equal? (mock-provider-calls node) '()))

  (test-case "M10: a margin that is not a natural below 2^64 blames the caller before any request"
    (define node (mock-provider (hash)))
    (parameterize ([current-provider node])
      (for ([bad (list -1 1.5 #f "100000" (expt 2 64))])
        (check-blames-here (fill-transaction signer0 anvil-bob #:gas-margin bad))
        (check-blames-here (send-transaction anvil-alice anvil-bob #:gas-margin bad))
        (check-blames-here (send-transaction/receipt anvil-alice anvil-bob #:gas-margin bad))
        (check-blames-here (send-signed-transaction signer0 anvil-bob #:gas-margin bad))
        (check-blames-here (send-signed-transaction/receipt signer0 anvil-bob #:gas-margin bad))
        (check-blames-here (contract-send token "f()" #:from anvil-alice #:gas-margin bad))
        (check-blames-here (deploy-contract #"\x60\x80" #:from anvil-alice #:gas-margin bad))
        (check-blames-here (deploy-contract/receipt #"\x60\x80" #:from anvil-alice #:gas-margin bad))
        (check-blames-here (deploy-contract-instance counter-abi #:from anvil-alice
                                                     #:gas-margin bad))
        (check-blames-here (token-binding-transfer token anvil-bob 1 #:from anvil-alice
                                                   #:gas-margin bad))
        (check-blames-here (counter-deploy #:from anvil-alice #:gas-margin bad))))
    (check-equal? (mock-provider-calls node) '())))
