#lang racket/base

(module first-setter racket/base
  (require (only-in web3 current-gas-price-strategy))
  (provide set-strategy!)
  (define (set-strategy! strategy)
    (current-gas-price-strategy strategy)))

(module+ test
  (require (only-in racket/contract exn:fail:contract:blame?)
           racket/list
           racket/match
           (only-in racket/string string-contains? string-prefix?)
           rackunit
           web3
           (submod ".." first-setter)
           (only-in "helpers/accounts.rkt" anvil-keys)
           "helpers/entry-points.rkt"
           "helpers/fees.rkt"
           "helpers/mock.rkt"
           (only-in "helpers/signers.rkt" signer0)
           (only-in "helpers/transactions.rkt" random-partial)
           (only-in "util.rkt" anvil-alice anvil-bob check-blames-here seeded))

  (define price 123456789)
  (define node-answers
    (hash-set* (filling #:receipt (hash-set mined 'contractAddress token))
               "eth_sendTransaction" tx-hash))

  (define (run strategy thunk [answers node-answers])
    (run-mock answers
              (lambda () (parameterize ([current-gas-price-strategy strategy]) (thunk)))))

  (define (giving v)
    (define asked (box '()))
    (values (lambda (tx) (set-box! asked (cons tx (unbox asked))) v)
            asked))

  (define (sent-object calls)
    (match (filter (lambda (call) (equal? (first call) "eth_sendTransaction")) calls)
      [(list (list _ object)) object]
      ['() #f]))

  (define (fees-of result calls)
    (define object (sent-object calls))
    (if object
        (list (list (hash-ref object 'gasPrice #f) (hash-ref object 'maxFeePerGas #f)
                    (hash-ref object 'maxPriorityFeePerGas #f)))
        (map fee-fields (append (filter transaction? (if (list? result) result '()))
                                (raw-transactions calls)))))

  (define json->keyword
    (hasheq 'type '#:type 'gasPrice '#:gas-price 'maxFeePerGas '#:max-fee-per-gas
            'maxPriorityFeePerGas '#:max-priority-fee-per-gas 'nonce '#:nonce 'gas '#:gas-limit
            'chainId '#:chain-id 'data '#:data 'accessList '#:access-list))

  (define (given->fields given)
    (append* '(#:value 1)
             (for/list ([(key v) (in-hash given)])
               (list (hash-ref json->keyword key)
                     (match key
                       ['data (hex-string->bytes v)]
                       ['accessList (for/list ([entry (in-list v)])
                                      (cons (hash-ref entry 'address)
                                            (hash-ref entry 'storageKeys)))]
                       [_ v])))))

  (test-case "G1: a send has the fees web3.py gives it, after the same fee requests"
    (define rows (fee-vectors 'fill))
    (check-equal? (length rows) 15)
    (define base
      (hash-set* node-answers
                 "eth_maxPriorityFeePerGas" (number->hex-string (gwei->wei 3))
                 "eth_feeHistory" (history-of (list 0 (gwei->wei "1.2") (gwei->wei "1.4")))))
    (for ([row (in-list rows)])
      (match-define (list name method? kind given requests fees seen) row)
      (define answers (if method? base (hash-remove base "eth_maxPriorityFeePerGas")))
      (define-values (strategy asked)
        (match kind
          ['none (values #f (box '()))]
          ['rpc (define asked (box '()))
                (values (lambda (tx) (set-box! asked (list tx)) (rpc-gas-price-strategy tx)) asked)]
          [(list 'price v) (giving v)]))
      (define-values (result calls)
        (run strategy
             (lambda ()
               (call-with-fields send-signed-transaction (given->fields given) signer0 anvil-bob))
             answers))
      (check-equal? (fees-of result calls) (list fees) name)
      ;; web3.py asks its strategy twice for each send
      (check-equal? (fee-requests calls) (remove-duplicates requests) name)
      ;; and asks it even when the gas price is given
      (unless (hash-has-key? given 'gasPrice)
        (check-equal? (map (lambda (tx) (hash-remove tx 'type)) (unbox asked))
                      (if seen (list (hash-remove seen 'type)) '())
                      name))))

  (test-case "G2: every fill and send has the strategy's gas price, and asks the node for no fee"
    (for-each-entry
     (lambda (name send _gas-keyword)
       (define-values (strategy asked) (giving price))
       (define-values (result calls) (run strategy (lambda () (send '()))))
       (when (exn? result) (raise result))
       (check-equal? (fees-of result calls)
                     (list (if (sent-object calls) (list (number->hex-string price) #f #f)
                               (list 0 price)))
                     name)
       (check-equal? (length (unbox asked)) 1 name)
       (check-equal? (fee-requests calls) '() name)
       (check-false (member "eth_getBlockByNumber" (method-names calls)) name))))

  (define (takes-gas-price? given)
    (not (or (hash-has-key? given '#:gas-price)
             (hash-has-key? given '#:max-fee-per-gas)
             (hash-has-key? given '#:max-priority-fee-per-gas)
             (eqv? (hash-ref given '#:type #f) 2))))

  (test-case "G3: a price is #:gas-price's; a send whose fields allow none is as without a strategy"
    (define prng (seeded 1 6 5 8 5 3))
    (define asked-count
      (for*/sum ([_ (in-range 300)]
                 [from (in-list both)])
        (define fields (random-partial prng))
        (define takes? (takes-gas-price? (apply hasheq fields)))
        (define name (format "~s" fields))
        (define (send fields)
          (lambda () (call-with-fields send-transaction fields from anvil-bob)))
        (define-values (strategy asked) (giving price))
        (define-values (result calls) (run strategy (send fields)))
        (define-values (expected expected-calls)
          (run #f (send (if takes? (list* '#:gas-price price fields) fields))))
        (check-equal? result expected name)
        (check-equal? calls expected-calls name)
        (check-equal? (length (unbox asked)) (if takes? 1 0) name)
        (length (unbox asked))))
    (check-true (< 100 asked-count 500)))

  (test-case "G4: a strategy that gives #f changes nothing"
    (define prng (seeded 2 6 5 8 5 3))
    (for* ([_ (in-range 200)]
           [from (in-list both)])
      (define fields (random-partial prng))
      (define (send) (call-with-fields send-transaction fields from anvil-bob))
      (define-values (strategy _asked) (giving #f))
      (define-values (result calls) (run strategy send))
      (define-values (expected expected-calls) (run #f send))
      (check-equal? result expected)
      (check-equal? calls expected-calls)))

  (test-case "G5: a strategy is given the object call-transaction sends for the same arguments"
    (define prng (seeded 3 6 5 8 5 3))
    (for* ([_ (in-range 200)]
           [from (in-list both)]
           [to (in-list (list anvil-bob (string-downcase anvil-bob) #f))])
      (define fields (random-partial prng))
      (define-values (strategy asked) (giving price))
      (run strategy (lambda () (call-with-fields fill-transaction fields from to)))
      (define-values (_called calls)
        (run #f (lambda () (call-with-fields call-transaction fields from to))))
      (for ([tx (in-list (unbox asked))])
        (check-equal? tx (second (last calls)) (format "~s" fields)))))

  (test-case "G5: a strategy's requests go to the send's provider"
    (define asked (box #f))
    (define inner (mock-provider node-answers))
    (define outer (mock-provider (hash)))
    (parameterize ([current-provider outer]
                   [current-gas-price-strategy
                    (lambda (_tx) (set-box! asked (current-provider)) (eth-gas-price))])
      (for ([from (in-list both)])
        (send-transaction from anvil-bob #:provider inner)
        (check-eq? (unbox asked) inner))
      (check-eq? (current-provider) outer))
    (check-equal? (mock-provider-calls outer) '()))

  (test-case "G6: calls, estimates and traces ask no strategy"
    (define-values (strategy asked) (giving price))
    (define answers
      (hash-set* node-answers "eth_call" (hex-word 1) "debug_traceCall" (hasheq)))
    (for ([row (in-list
                `(("eth_call" ,(lambda () (call-transaction anvil-alice anvil-bob)))
                  ("eth_estimateGas" ,(lambda () (estimate-transaction anvil-alice anvil-bob)))
                  ("debug_traceCall" ,(lambda () (call-transaction/trace anvil-alice anvil-bob)))
                  ("eth_call"
                   ,(lambda () (contract-call token "f()(uint256)" #:from anvil-alice)))
                  ("eth_estimateGas"
                   ,(lambda () (contract-estimate-gas token "f()" #:from anvil-alice)))
                  ("eth_gasPrice" ,eth-gas-price)))])
      (match-define (list method ask) row)
      (define-values (_result calls) (run strategy ask answers))
      (check-equal? (method-names calls) (list method)))
    (check-equal? (unbox asked) '()))

  (test-case "G7: a strategy is asked after the arguments and the chain id are checked, then the rest"
    (define-values (strategy asked) (giving price))
    (define node (mock-provider node-answers))
    (define (methods from . fields)
      (define-values (result calls)
        (run rpc-gas-price-strategy
             (lambda () (call-with-fields send-transaction fields from anvil-bob))))
      (when (exn? result) (raise result))
      (method-names calls))
    (check-equal? (methods signer0)
                  '("eth_chainId" "eth_gasPrice" "eth_estimateGas" "eth_getTransactionCount"
                    "eth_sendRawTransaction"))
    (check-equal? (methods anvil-alice) '("eth_gasPrice" "eth_estimateGas" "eth_sendTransaction"))
    (check-equal? (methods anvil-alice '#:chain-id 31337)
                  '("eth_chainId" "eth_gasPrice" "eth_estimateGas" "eth_sendTransaction"))
    (parameterize ([current-gas-price-strategy strategy])
      (for ([from (in-list both)])
        (check-exn exn:fail:web3:fill?
                   (lambda () (send-transaction from anvil-bob #:chain-id 1 #:provider node)))
        (check-exn exn:fail:contract?
                   (lambda ()
                     (send-transaction from anvil-bob #:type 0 #:access-list '()
                                       #:provider node)))))
    (check-equal? (unbox asked) '()))

  (test-case "G8: a strategy's own exception passes through, and nothing is sent"
    (define e (exn:fail "no price today" (current-continuation-marks)))
    (for-each-entry
     (lambda (name send _gas-keyword)
       (define-values (result calls) (run (lambda (_tx) (raise e)) (lambda () (send '()))))
       (check-eq? result e name)
       (check-equal? (remove "eth_chainId" (method-names calls)) '() name))))

  (test-case "G8: while a strategy runs none is set, so a fill inside it asks no strategy"
    (for-each-entry
     (lambda (name send _gas-keyword)
       (define asked (box 0))
       (define inner (box #f))
       (define (strategy _tx)
         (set-box! asked (add1 (unbox asked)))
         (when (> (unbox asked) 1)
           (error "asked again"))
         (check-false (current-gas-price-strategy))
         (set-box! inner (fill-transaction signer0 anvil-bob))
         price)
       (define-values (result calls) (run strategy (lambda () (send '()))))
       (when (exn? result) (raise result))
       (check-equal? (unbox asked) 1 name)
       (check-equal? (transaction-type (unbox inner)) 2 name)
       (check-equal? (fee-requests calls) '(("eth_maxPriorityFeePerGas")) name))))

  (define (fill) (fill-transaction signer0 anvil-bob))
  (define blames-here #rx"blaming: [^\n]*tests/send-gas-price-strategy")

  (test-case "G9: a price that is not a natural below 2^256 blames who set the strategy"
    (for* ([bad (in-list (list -1 1.5 1/2 "0x1" (expt 2 256) (void) #t))]
           [from (in-list both)])
      (define-values (strategy _asked) (giving bad))
      (define-values (e calls) (run strategy (lambda () (send-transaction from anvil-bob))))
      (check-pred exn:fail:contract:blame? e (format "~s" bad))
      (check-regexp-match #rx"^current-gas-price-strategy: contract violation" (exn-message e))
      (check-regexp-match blames-here (exn-message e))
      (check-equal? (remove "eth_chainId" (method-names calls)) '()))
    (for ([from (in-list both)])
      (define-values (e _calls)
        (run (lambda (_tx) (values 1 2)) (lambda () (send-transaction from anvil-bob))))
      (check-pred exn:fail:contract:blame? e)
      (check-regexp-match blames-here (exn-message e)))
    (for ([edge (in-list (list 0 (sub1 (expt 2 256))))])
      (define-values (strategy _asked) (giving edge))
      (define-values (result calls) (run strategy (lambda () (fill-transaction signer0 anvil-bob))))
      (check-equal? (fees-of result calls) (list (list 0 edge)))))

  (test-case "G9: what is not a strategy is refused when it is set, and the default is none"
    (check-false (current-gas-price-strategy))
    (for ([bad (in-list (list 5 'rpc (lambda () 1) (lambda (_a _b) 1)))])
      (check-blames-here (current-gas-price-strategy bad))
      (check-blames-here (parameterize ([current-gas-price-strategy bad]) (void))))
    (check-false (current-gas-price-strategy)))

  (test-case "G9: a refused strategy or price is described, never shown"
    (define key-text (first anvil-keys))
    (define (refusal strategy thunk)
      (define-values (e _calls) (run strategy thunk))
      (check-pred exn:fail:contract:blame? e)
      (exn-message e))
    (for ([message
           (in-list
            (list (refusal #f (lambda () (current-gas-price-strategy key-text)))
                  (refusal (lambda (_tx) key-text) fill)))])
      (check-true (string-prefix? message "current-gas-price-strategy: contract violation"))
      (check-true (string-contains? message "given: a string of 66 characters") message)
      (check-regexp-match blames-here message)
      (check-false (string-contains? message (substring key-text 2))))
    (for ([args (in-list (list (list key-text) (list key-text key-text)))]
          [given (in-list '("a string of 66 characters" "2 arguments"))])
      (define message
        (refusal (lambda (_tx) price) (lambda () (apply (current-gas-price-strategy) args))))
      (check-true (string-contains? message given) message)
      (check-false (string-contains? message (substring key-text 2)))))

  (struct named (run name)
    #:property prop:procedure 0
    #:property prop:object-name 1)

  (test-case "G9: a strategy whose name is not a symbol is a strategy, and its name is not shown"
    (define key-text (first anvil-keys))
    (define nameless
      (parameterize ([current-namespace (make-base-namespace)])
        (eval '(lambda (tx) 5))))
    (check-false (object-name nameless))
    (for ([strategy (in-list (list nameless (named (lambda (_tx) 5) key-text)))])
      (define (set-and-fill)
        (current-gas-price-strategy strategy)
        (fill))
      (for ([row (in-list (list (cons strategy fill) (cons #f set-and-fill)))])
        (define-values (result calls) (run (car row) (cdr row)))
        (when (exn? result) (raise result))
        (check-equal? (fees-of result calls) '((0 5)))))
    (define (give-key _tx) key-text)
    (define (give-keys _tx) (values key-text key-text))
    (define (call . args) (lambda () (apply (current-gas-price-strategy) args)))
    (for ([row (in-list (list (list give-key fill)
                              (list give-keys fill)
                              (list give-key (call key-text))
                              (list give-key (call key-text key-text))
                              (list (lambda () 5) fill)))])
      (match-define (list strategy thunk) row)
      (define-values (e _calls) (run (named strategy key-text) thunk))
      (check-pred exn:fail:contract:blame? e)
      (check-false (string-contains? (exn-message e) (substring key-text 2)) (exn-message e))))

  (test-case "G10: rpc-gas-price-strategy is the node's gas price, whatever the transaction"
    (define-values (result calls) (run #f (lambda () (rpc-gas-price-strategy (hasheq)))))
    (check-equal? result (list (gwei->wei 2)))
    (check-equal? calls '(("eth_gasPrice")))
    (for ([bad (in-list (list 'null #f "zz" 5 (number->hex-string (expt 2 256))))])
      (define answers (hash-set node-answers "eth_gasPrice" bad))
      (define-values (e _calls)
        (run rpc-gas-price-strategy (lambda () (fill-transaction signer0 anvil-bob)) answers))
      (check-pred exn:fail:web3? e)
      (check-equal? (exn-message e)
                    (format "rpc-gas-price-strategy: malformed gas price from the node: ~e" bad)))
    (check-blames-here (rpc-gas-price-strategy))
    (check-blames-here (rpc-gas-price-strategy 5)))

  (test-case "G11: a strategy read and set again is the same strategy"
    (define-values (strategy _asked) (giving price))
    (parameterize ([current-gas-price-strategy strategy])
      (define read (current-gas-price-strategy))
      (check-eq? (current-gas-price-strategy) read)
      (current-gas-price-strategy read)
      (check-eq? (current-gas-price-strategy) read)
      (parameterize ([current-gas-price-strategy read])
        (check-eq? (current-gas-price-strategy) read))
      (current-gas-price-strategy #f)
      (check-false (current-gas-price-strategy))
      (current-gas-price-strategy read)
      (check-eq? (current-gas-price-strategy) read)))

  (test-case "G11: a strategy set again hundreds of times is as it was, blaming who set it first"
    (parameterize ([current-gas-price-strategy #f])
      (set-strategy! (lambda (_tx) -1))
      (define read (current-gas-price-strategy))
      (for ([_ (in-range 300)])
        (current-gas-price-strategy (current-gas-price-strategy)))
      (check-eq? (current-gas-price-strategy) read)
      (define-values (e _calls) (run-mock node-answers fill))
      (check-pred exn:fail:contract:blame? e)
      (check-equal? (length (regexp-match* #rx"blaming:" (exn-message e))) 1)
      (check-regexp-match #rx"blaming: [^\n]*first-setter" (exn-message e))))

  (test-case "G11: a strategy the program dropped is not kept"
    (parameterize ([current-gas-price-strategy #f])
      (define read
        (for/list ([i (in-range 100)])
          (current-gas-price-strategy (lambda (_tx) i))
          (make-weak-box (current-gas-price-strategy))))
      (current-gas-price-strategy #f)
      (collect-garbage)
      (check-true (< (count weak-box-value read) 100))))

  (test-case "G11: a procedure around a strategy that was read is checked as any strategy"
    (define-values (strategy _asked) (giving price))
    (define (give-text _price) "0x1")
    (define give-text-instead
      (make-keyword-procedure
       (lambda (_kws kw-args . args) (apply values give-text kw-args args))
       (lambda args (apply values give-text args))))
    (define-values (e _calls)
      (run strategy
           (lambda ()
             (current-gas-price-strategy
              (impersonate-procedure (current-gas-price-strategy) give-text-instead))
             (fill))))
    (check-pred exn:fail:contract:blame? e)
    (check-regexp-match blames-here (exn-message e))))
