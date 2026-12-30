#lang racket/base

;; No node: tests/contract-fields-anvil.rkt has the laws that need one.

(module+ test
  (require (only-in racket/contract exn:fail:contract:blame?)
           racket/list
           racket/match
           (only-in racket/string string-prefix?)
           rackunit
           web3
           (only-in (submod web3/private/fill-keywords names) contract-fields)
           (only-in web3/private/keyword-rules all-keywords keywords-of)
           (only-in web3/private/fill [fill-transaction unchecked-fill])
           (only-in web3/private/send
                    [call-transaction unchecked-call]
                    [send-transaction unchecked-send])
           (only-in "helpers/call-objects.rkt" conflict-rows)
           (only-in "helpers/define-contract.rkt" fresh-namespace syntax-error-of)
           "helpers/entry-points.rkt"
           "helpers/fees.rkt"
           "helpers/mock.rkt"
           (only-in "helpers/secrets.rkt" check-no-leak marker marker-hex marker-integer)
           (only-in "helpers/signers.rkt" signer0)
           (only-in "helpers/transactions.rkt" random-partial)
           (only-in "util.rkt" anvil-alice anvil-bob anvil-carol insufficient-balance pick seeded))

  (define node
    (hash-set* (filling #:receipt (hash-set mined 'contractAddress token) #:replay (hex-word 5))
               "eth_sendTransaction" tx-hash
               "eth_blockNumber" "0x10"))

  (define (entry-label e from [detail ""])
    (format "~a from ~a ~s" (contract-entry-name e) (if (signer? from) "a signer" "an address")
            detail))

  ;;;; web3.py

  (define-contract payments
    "constructor(uint256) payable"
    "function pay(address,uint256) payable"
    #:bytecode #"\x60\x80")
  (define payments-at (contract-instance payments token))
  (define pay "pay(address,uint256)")

  (define pays
    (list (giving contract-send token pay anvil-bob 7)
          (giving contract-send payments-at 'pay anvil-bob 7)
          (giving payments-pay token anvil-bob 7)))
  (define deploys
    (list (giving deploy-contract #"\x60\x80" "constructor(uint256)" 7)
          (giving deploy-contract/receipt #"\x60\x80" "constructor(uint256)" 7)
          (giving deploy-contract-instance payments 7)
          (giving payments-deploy 7)))
  (define calls-of-pay
    (list (giving contract-call token (string-append pay "()") anvil-bob 7)
          (giving contract-call payments-at 'pay anvil-bob 7)
          (giving payments-pay/call token anvil-bob 7)))
  (define estimates
    (list (giving contract-estimate-gas token pay anvil-bob 7)
          (giving contract-estimate-gas payments-at 'pay anvil-bob 7)))

  (define python-node
    (hash-set node "eth_maxPriorityFeePerGas" (number->hex-string (gwei->wei 3))))

  (define (request-of calls method)
    (match (filter (lambda (call) (equal? (first call) method)) calls)
      [(list (list _ param _ ...)) param]
      [_ #f]))

  ;; What build_transaction gives that the transaction sent has too.  It names a type only when
  ;; given one, and gives a value of 0.
  (define (built-part calls built)
    (define sent
      (match (raw-transactions calls)
        [(list tx) (transaction->jsexpr tx #:from anvil-alice)]
        [_ (hasheq)]))
    (for/hasheq ([key (in-hash-keys built)])
      (values key (hash-ref sent key #f))))

  (define python-errors
    (hash "Web3ValidationError" exn:fail:web3:fill?
          "TransactionTypeMismatch" exn:fail:contract?
          "InvalidTransaction" exn:fail:contract?))

  (test-case "T1: web3.py's transact, build_transaction, call and estimate_gas make the same of a dict"
    (define rows (fee-vectors 'contract))
    (check-equal? (length rows) 160)
    (for ([row (in-list rows)])
      (match-define (list target way name given made) row)
      (define fields (json->fields given #:gas '#:gas))
      (define sends (if (eq? target 'function) pays deploys))
      (define-values (uses from extra)
        (match way
          ['transact-signer (values sends signer0 '())]
          ['transact-address (values sends anvil-alice '())]
          ['build_transaction (values sends signer0 '(#:gas-margin 0))]
          ['call (values calls-of-pay anvil-alice '())]
          ['estimate_gas (values estimates anvil-alice '())]))
      (for ([use (in-list uses)]
            [i (in-naturals)])
        (define label (format "~a ~a ~a ~a" target way name i))
        (define-values (result calls)
          (run-mock python-node (lambda () (use from (append extra fields)))))
        (match* (way made)
          [(_ (? (lambda (made) (hash-has-key? python-errors made))))
           (check-pred (hash-ref python-errors made) result label)
           (check-equal? (remove "eth_chainId" (method-names calls)) '() label)]
          [('transact-signer _)
           (check-equal? (request-of calls "eth_sendRawTransaction") made label)]
          [('build_transaction _) (check-equal? (built-part calls made) made label)]
          [('transact-address _)
           (define sent (without-chain-id (request-of calls "eth_sendTransaction")))
           ;; send-transaction gives type 1 an empty list, so anvil sends that type
           (define listless? (and (equal? (hash-ref given 'type #f) 1)
                                  (not (hash-has-key? given 'accessList))))
           (check-equal? (if (and sent listless?) (hash-remove sent 'accessList) sent) made label)]
          [('call _)
           (check-equal? (without-chain-id (request-of calls "eth_call")) made label)]
          [('estimate_gas _)
           (check-equal? (without-chain-id (request-of calls "eth_estimateGas")) made label)]))))

  ;;;; web3/send

  (define (without-who e)
    (list (object-name e) (regexp-replace #rx"^[^:]*: " (exn-message e) "")))

  ;; A send's receipt and a call's outputs are not web3/send's results; an estimate and a filled
  ;; transaction are.
  (define (outcome e results)
    (match results
      [(? exn? e) (without-who e)]
      [_ #:when (memq (contract-entry-kind e) '(estimate fill)) results]
      [_ 'done]))

  (define (web3/send-calls e from fields answers)
    (define procedure
      (match (contract-entry-kind e)
        [(or 'send 'deploy) send-transaction/receipt]
        ['fill fill-transaction]
        ['call call-transaction]
        ['estimate estimate-transaction]))
    (define-values (result calls)
      (run-mock answers
                (lambda ()
                  (call-with-fields procedure (list* '#:data (contract-entry-data e) fields)
                                    from (contract-entry-to e)))))
    (values result
            (if (and (eq? (contract-entry-kind e) 'estimate) (not (memq '#:block fields)))
                (map (lambda (call)
                       (match call
                         [(list "eth_estimateGas" object _block) (list "eth_estimateGas" object)]
                         [_ call]))
                     calls)
                calls)))

  (define nodes
    (hash 'mined node
          'before-1559 (hash-set node "eth_getBlockByNumber" legacy-block)
          'failed (hash-set* node
                             "eth_getTransactionReceipt"
                             (hash-ref (filling #:receipt (hash-set failed 'contractAddress token))
                                       "eth_getTransactionReceipt")
                             "eth_call" (reverting "eth_call"))
          'another-chain (hash-set node "eth_chainId" "0x1")
          'reverting (hash-set* node
                                "eth_call" (reverting "eth_call")
                                "eth_estimateGas" (reverting "eth_estimateGas"))))

  (define (random-fields prng e)
    (define fields (without (random-partial prng) '#:data))
    (define (sometimes . extra)
      (if (zero? (random 3 prng)) extra '()))
    ;; an instance's and a binding's errors are not web3/send's, so both are given
    (append (if (contract-entry-payable? e) fields (without fields '#:value))
            (list '#:errors (list insufficient-balance))
            (match (contract-entry-kind e)
              [(or 'send 'deploy)
               (append (sometimes '#:gas-margin (random 200000 prng))
                       (sometimes '#:confirmations (add1 (random 5 prng)))
                       (sometimes '#:timeout (pick prng '(#f 60)))
                       (sometimes '#:interval (pick prng '(#f 0 2))))]
              ['fill (sometimes '#:gas-margin (random 200000 prng))]
              [(or 'call 'estimate) (sometimes '#:block (pick prng '(5 "latest" "pending")))])))

  (test-case "T2: with any fields, the requests and the outcome are web3/send's for the same data"
    (define prng (seeded 1 9 2 8 5 3))
    (define reached (make-hash))
    (for* ([(name answers) (in-hash nodes)]
           [e (in-list contract-entries)]
           [from (in-list both)]
           [strategy (in-list (list #f (lambda (_tx) 123456789)))]
           [_ (in-range 12)])
      (define fields (random-fields prng e))
      (parameterize ([current-gas-price-strategy strategy])
        (define-values (result calls)
          (run-mock answers (lambda () ((contract-entry-run e) from (gas-limit->gas fields)))))
        (define-values (expected expected-calls) (web3/send-calls e from fields answers))
        (define label (entry-label e from (list name fields)))
        (hash-set! reached (cons name (exn? result)) #t)
        (check-equal? calls expected-calls label)
        (check-equal? (outcome e result) (outcome e expected) label)))
    (for ([reach (in-list '((mined . #f) (before-1559 . #t) (failed . #t) (another-chain . #t)
                            (reverting . #t)))])
      (check-true (hash-ref reached reach #f) (format "~a" reach))))

  (test-case "T3: a field given as #f is one not given"
    (for* ([e (in-list contract-entries)]
           [from (in-list both)])
      (define (calls-with fields)
        (define-values (result calls)
          (run-mock node (lambda () ((contract-entry-run e) from fields))))
        (check-false (exn? result) (entry-label e from result))
        calls)
      (define bare (calls-with '()))
      (for ([kw (in-list (remq '#:value contract-fields))])
        (check-equal? (calls-with (list kw #f)) bare (entry-label e from kw)))))

  ;;;; refusals

  (test-case "T4: conflicts are web3/send's, under the procedure's name, before any request"
    (for* ([e (in-list contract-entries)]
           [from (in-list both)]
           [row (in-list conflict-rows)])
      (match-define (list fields message) row)
      (define-values (result calls)
        (run-mock node (lambda () ((contract-entry-run e) from fields))))
      (define label (entry-label e from message))
      (check-pred exn:fail:contract? result label)
      (check-false (exn:fail:contract:blame? result) label)
      (check-equal? (and (exn? result) (exn-message result))
                    (format "~a: ~a" (contract-entry-who e) message)
                    label)
      (check-equal? calls '() label)))

  (test-case "T4: another chain id is refused under the procedure's name, before anything is sent"
    (for* ([e (in-list contract-entries)]
           [from (in-list both)])
      (define-values (result calls)
        (run-mock node (lambda () ((contract-entry-run e) from '(#:chain-id 1)))))
      (define label (entry-label e from))
      (check-pred exn:fail:web3:fill? result label)
      (check-regexp-match (string-append "^" (regexp-quote (symbol->string (contract-entry-who e)))
                                         ": ")
                          (exn-message result)
                          label)
      (check-equal? calls '(("eth_chainId")) label)))

  (define refused-values
    `((#:value ,marker-hex) (#:value ,(- marker-integer))
      (#:nonce ,marker-integer) (#:nonce ,marker)
      (#:gas ,marker-integer) (#:gas ,marker-hex)
      (#:chain-id ,marker-integer) (#:chain-id ,marker-hex)
      (#:type ,marker-integer) (#:type ,marker-hex)
      (#:gas-price ,(- marker-integer)) (#:gas-price ,marker-hex)
      (#:max-priority-fee-per-gas ,(- marker-integer)) (#:max-priority-fee-per-gas ,marker)
      (#:max-fee-per-gas ,(- marker-integer)) (#:max-fee-per-gas ,marker-hex)
      (#:access-list ,marker-hex) (#:access-list ((,anvil-carol ,marker-hex)))
      (#:errors ,marker-hex) (#:errors (,marker))
      (#:provider ,marker-hex)
      (#:block ,marker-hex) (#:block ,(- marker-integer))
      (#:gas-margin ,marker-integer) (#:gas-margin ,marker-hex)
      (#:confirmations ,(- marker-integer)) (#:confirmations ,marker-hex)
      (#:check-replacement? ,marker-hex)
      (#:timeout ,marker-hex)
      (#:interval ,(- marker-integer)) (#:interval ,marker-hex)))

  (define (takes? e kw)
    (case kw
      [(#:block) (and (memq (contract-entry-kind e) '(call estimate)) #t)]
      [(#:gas-margin) (and (memq (contract-entry-kind e) '(send deploy fill)) #t)]
      [(#:check-replacement? #:confirmations #:timeout #:interval)
       (and (memq (contract-entry-kind e) '(send deploy)) #t)]
      [else #t]))

  (define (check-described result calls kw label)
    (check-pred exn:fail:contract:blame? result label)
    (when (exn? result)
      (define message (exn-message result))
      (check-regexp-match #rx"blaming: [^\n]*tests/helpers/entry-points" message label)
      (check-regexp-match (format "the (?:#:)?~a argument of" (regexp-quote (keyword->string kw)))
                          message label)
      (check-regexp-match #rx"given: an? " message label)
      (check-no-leak message label))
    (check-equal? calls '() label))

  (test-case "T5: a refused value blames the caller, is described and never shown (#135)"
    (for ([kw (in-list (remq* '(#:from) all-keywords))])
      (check-not-false (assq kw refused-values) (format "~a has a row" kw)))
    (for* ([e (in-list contract-entries)]
           [from (in-list both)]
           [row (in-list refused-values)]
           #:when (takes? e (first row)))
      (define-values (result calls)
        (run-mock node (lambda () ((contract-entry-run e) from row))))
      (check-described result calls (first row) (entry-label e from (first row)))))

  (test-case "T5: a value for a constructor that is not payable is described and never shown (#135)"
    (define deploy
      (findf (lambda (e) (eq? (contract-entry-name e) 'deploy-contract-instance)) contract-entries))
    (for ([from (in-list both)])
      (define-values (result calls)
        (run-mock node (lambda () ((contract-entry-run deploy) from `(#:value ,marker-integer)))))
      (define label (entry-label deploy from))
      (check-described result calls '#:value label)
      (check-regexp-match
       #rx"the constructor is nonpayable; #:value must be 0\n *given: an exact integer"
       (exn-message result)
       label)))

  ;;;; one table

  (define (keywords procedure)
    (define-values (_required allowed) (procedure-keywords procedure))
    allowed)

  (define (contract-keywords procedure)
    (sort (cons '#:from (gas-limit->gas (remq '#:data (keywords procedure)))) keyword<?))

  (define waits '(#:check-replacement? #:confirmations #:interval #:timeout))

  (test-case "T6: the keywords are web3/send's, but for #:data, and #:gas for #:gas-limit"
    (define fills (contract-keywords unchecked-fill))
    (define calls (contract-keywords unchecked-call))
    (define sends (sort (append waits fills) keyword<?))
    (check-equal? (length fills) 13)
    (check-equal? (contract-keywords unchecked-send) fills)
    (for ([row (list (list sends contract-send deploy-contract deploy-contract/receipt
                           deploy-contract-instance)
                     (list fills contract-fill deploy-contract/fill))])
      (match-define (list* expected procedures) row)
      (for ([procedure (in-list procedures)])
        (check-equal? (keywords procedure) expected (format "~a" procedure))
        (define refusal (format "procedure: ~a\n  given keyword: #:data\n" (object-name procedure)))
        (check-exn (regexp refusal)
                   (lambda () (keyword-apply procedure '(#:data) '(#"") (list token "f()"))))))
    (for ([procedure (list contract-call contract-estimate-gas deploy-contract/estimate-gas)])
      (check-equal? (keywords procedure) calls (format "~a" procedure)))
    (define (sorted kws) (sort kws keyword<?))
    (check-equal? (sorted (keywords-of 'function 'payable)) sends)
    (check-equal? (sorted (keywords-of 'function 'nonpayable)) (remq '#:value sends))
    (check-equal? (sorted (keywords-of 'deploy 'payable)) sends)
    (check-equal? (sorted (keywords-of 'deploy 'nonpayable)) (remq '#:value sends))
    (check-equal? (sorted (keywords-of 'call 'payable)) calls)
    (check-equal? (sorted (keywords-of 'call 'nonpayable)) (remq '#:value calls))
    (for ([mutability '(view pure)])
      (check-equal? (sorted (keywords-of 'function mutability)) (remq '#:value calls)))
    (check-equal? (sorted (keywords-of 'estimate 'payable)) calls)
    (check-equal? (sorted (keywords-of 'fill 'payable)) fills)
    (for ([mutability '(nonpayable view pure)])
      (check-equal? (sorted (keywords-of 'estimate mutability)) (remq '#:value calls))
      (check-equal? (sorted (keywords-of 'fill mutability)) (remq '#:value fills)))
    (check-equal? (sorted all-keywords) (sorted (remove-duplicates (append sends calls)))))

  (define-contract kinds
    "constructor()"
    "function v(uint256) view returns (uint256)"
    "function p(uint256) pure returns (uint256)"
    "function n(uint256)"
    "function y(uint256) payable"
    "function m(uint256) view"
    "function m(uint256,uint256)"
    #:bytecode #"\x60\x80")

  (test-case "T7: a bound procedure refuses the same keywords where it is applied and when it runs"
    (define ns (fresh-namespace))
    (eval '(define-contract kinds
             "constructor()"
             "function v(uint256) view returns (uint256)"
             "function p(uint256) pure returns (uint256)"
             "function n(uint256)"
             "function y(uint256) payable"
             "function m(uint256) view"
             "function m(uint256,uint256)"
             #:bytecode #"\x60\x80")
          ns)
    (define refused
      (for*/list ([row (in-list `((kinds-v ,kinds-v ,token 1) (kinds-p ,kinds-p ,token 1)
                                  (kinds-n ,kinds-n ,token 1) (kinds-n/call ,kinds-n/call ,token 1)
                                  (kinds-y ,kinds-y ,token 1) (kinds-y/call ,kinds-y/call ,token 1)
                                  (kinds-deploy ,kinds-deploy)
                                  (kinds-n/estimate-gas ,kinds-n/estimate-gas ,token 1)
                                  (kinds-y/estimate-gas ,kinds-y/estimate-gas ,token 1)
                                  (kinds-m/estimate-gas ,kinds-m/estimate-gas ,token 1)
                                  (kinds-deploy/estimate-gas ,kinds-deploy/estimate-gas)
                                  (kinds-n/fill ,kinds-n/fill ,token 1)
                                  (kinds-y/fill ,kinds-y/fill ,token 1)
                                  (kinds-m/fill ,kinds-m/fill ,token 1)
                                  (kinds-deploy/fill ,kinds-deploy/fill)))]
                  [kw (in-list all-keywords)]
                  #:unless (memq kw '(#:from #:provider)))
        (match-define (list* name procedure positional) row)
        (define v
          (match kw
            [(or '#:errors '#:access-list) ''()]
            ['#:block "latest"]
            ['#:chain-id 31337]
            ['#:max-fee-per-gas (gwei->wei 100)]
            ['#:confirmations 1]
            ['#:check-replacement? #t]
            [_ 0]))
        (define at-expansion (syntax-error-of ns `(lambda () (,name ,@positional ,kw ,v))))
        (define-values (result calls)
          (run-mock node
                    (lambda ()
                      ((apply giving procedure positional)
                       anvil-alice
                       (list kw (if (pair? v) '() v))))))
        (define label (format "~a ~a" name kw))
        (cond
          [at-expansion
           (check-pred exn:fail:contract? result label)
           (check-equal? calls '() label)
           (check-true (string-prefix? (exn-message at-expansion) (exn-message result)) label)
           (list name kw)]
          [else
           (check-false (exn? result) label)
           #f])))
    (define (wait? row)
      (match row
        [(list _ kw) (memq kw waits)]))
    (check-equal? (remove-duplicates (map first (filter wait? (filter values refused))))
                  '(kinds-v kinds-p kinds-n/call kinds-y/call kinds-n/estimate-gas
                    kinds-y/estimate-gas kinds-m/estimate-gas kinds-deploy/estimate-gas
                    kinds-n/fill kinds-y/fill kinds-m/fill kinds-deploy/fill))
    (check-equal? (length (filter wait? (filter values refused))) (* 12 (length waits)))
    (check-equal? (filter-not wait? (filter values refused))
                  '((kinds-v #:value) (kinds-v #:gas-margin)
                    (kinds-p #:value) (kinds-p #:gas-margin)
                    (kinds-n #:value) (kinds-n #:block)
                    (kinds-n/call #:value) (kinds-n/call #:gas-margin)
                    (kinds-y #:block)
                    (kinds-y/call #:gas-margin)
                    (kinds-deploy #:value) (kinds-deploy #:block)
                    (kinds-n/estimate-gas #:value) (kinds-n/estimate-gas #:gas-margin)
                    (kinds-y/estimate-gas #:gas-margin)
                    (kinds-m/estimate-gas #:value) (kinds-m/estimate-gas #:gas-margin)
                    (kinds-deploy/estimate-gas #:value) (kinds-deploy/estimate-gas #:gas-margin)
                    (kinds-n/fill #:value) (kinds-n/fill #:block)
                    (kinds-y/fill #:block)
                    (kinds-m/fill #:value) (kinds-m/fill #:block)
                    (kinds-deploy/fill #:value) (kinds-deploy/fill #:block))))

  ;;;; what does not change

  (define requests-before
    (hash '(send signer) '("eth_chainId" "eth_estimateGas" "eth_getTransactionCount"
                           "eth_getBlockByNumber" "eth_maxPriorityFeePerGas" "eth_sendRawTransaction"
                           "eth_getTransactionReceipt")
          '(send address) '("eth_estimateGas" "eth_sendTransaction" "eth_getTransactionReceipt")
          '(call signer) '("eth_call")
          '(call address) '("eth_call")
          '(fill signer) '("eth_chainId" "eth_estimateGas" "eth_getTransactionCount"
                           "eth_getBlockByNumber" "eth_maxPriorityFeePerGas")
          '(fill address) '("eth_chainId" "eth_estimateGas" "eth_getTransactionCount"
                            "eth_getBlockByNumber" "eth_maxPriorityFeePerGas")
          '(estimate signer) '("eth_estimateGas")
          '(estimate address) '("eth_estimateGas")))

  (test-case "T8: with none of the new keywords the requests are those made before there were any"
    (for* ([e (in-list contract-entries)]
           [from (in-list both)])
      (define kind (match (contract-entry-kind e) ['deploy 'send] [kind kind]))
      (define expected
        (hash-ref requests-before (list kind (if (signer? from) 'signer 'address))))
      (define (calls-with fields)
        (define-values (_result calls)
          (run-mock node (lambda () ((contract-entry-run e) from fields))))
        calls)
      (check-equal? (method-names (calls-with '())) expected (entry-label e from))
      (check-equal? (method-names (calls-with '(#:errors ("E()")))) expected (entry-label e from))
      (define unaddressed
        (hasheq 'from anvil-alice 'data (bytes->hex-string (contract-entry-data e))))
      (define bare
        (if (contract-entry-to e) (hash-set unaddressed 'to (contract-entry-to e)) unaddressed))
      (define bare-calls (calls-with '()))
      (define request (or (assoc "eth_estimateGas" bare-calls) (assoc "eth_call" bare-calls)))
      (check-equal? (rest request)
                    (if (eq? kind 'call) (list bare "latest") (list bare))
                    (entry-label e from))
      (when (memq kind '(send fill))
        (check-equal? (method-names (calls-with '(#:gas 50000)))
                      (remove "eth_estimateGas" expected)
                      (entry-label e from)))))

  (test-case "T9: an instance's sender, provider and errors stand beside the fields given"
    (define abi
      (contract-abi (list "function transfer(address,uint256)"
                          (string-append "error " insufficient-balance))))
    (define-values (own other outer)
      (values (mock-provider node) (mock-provider node) (mock-provider (hash))))
    (define instance (contract-instance abi token #:provider own #:from signer0))
    (parameterize ([current-provider outer]
                   [current-account anvil-carol])
      (contract-send instance 'transfer anvil-bob 1 #:nonce 9)
      (check-equal? (map transaction-nonce (raw-transactions (mock-provider-calls own))) '(9))
      (define own-calls (length (mock-provider-calls own)))
      (contract-send instance 'transfer anvil-bob 1 #:nonce 9 #:from anvil-alice #:provider other)
      (check-equal? (hash-ref (request-of (mock-provider-calls other) "eth_sendTransaction") 'from)
                    anvil-alice)
      (check-equal? (length (mock-provider-calls own)) own-calls)
      (define refusing (mock-provider (hash-ref nodes 'reverting)))
      (for ([use (list contract-send contract-call contract-estimate-gas contract-fill)])
        (check-exn #rx"InsufficientBalance\\(0, 5000\\)"
                   (lambda ()
                     (use instance 'transfer anvil-bob 1 #:gas-price 7 #:errors '("Other()")
                          #:provider refusing)))))
    (check-equal? (mock-provider-calls outer) '()))

  (define-contract guarded
    "constructor()"
    "error InsufficientBalance(uint256,uint256)"
    #:bytecode #"\x60\x80")

  (test-case "T9: a deploy decodes a revert with the errors its ABI declares, beside those given"
    (for* ([deploy (list (giving guarded-deploy) (giving deploy-contract-instance guarded)
                         (giving guarded-deploy/estimate-gas) (giving guarded-deploy/fill))]
           [from (in-list both)]
           [fields (in-list '(() (#:errors ("Other()"))))])
      (define-values (result _calls)
        (run-mock (hash-ref nodes 'reverting) (lambda () (deploy from fields))))
      (define label (format "~a ~s" (if (signer? from) "a signer" "an address") fields))
      (check-pred exn:fail:web3:rpc:revert? result label)
      (check-regexp-match #rx"InsufficientBalance\\(0, 5000\\)" (exn-message result) label))))
