#lang racket/base

;; A contract send or deploy filled and not sent, and the gas estimates of both (#195).  No node:
;; tests/contract-fill-anvil.rkt has the laws that need one, and tests/contract-fields.rkt runs its
;; own laws over these procedures too.

(module+ test
  (require (only-in racket/contract exn:fail:contract:blame?)
           racket/list
           racket/match
           (only-in racket/set subset?)
           rackunit
           syntax/parse/define
           web3
           "helpers/entry-points.rkt"
           "helpers/fees.rkt"
           "helpers/mock.rkt"
           (only-in "helpers/signers.rkt" key0 signer0 watched watched-calls)
           (only-in "helpers/transactions.rkt" random-partial)
           (only-in "util.rkt" anvil-alice anvil-bob anvil-carol check-blames-here
                    insufficient-balance seeded))

  (define node
    (hash-set* (filling #:receipt (hash-set mined 'contractAddress token))
               "eth_sendTransaction" tx-hash))
  (define python-node
    (hash-set node "eth_maxPriorityFeePerGas" (number->hex-string (gwei->wei 3))))
  (define refusing
    (hash-set* node "eth_estimateGas" (reverting "eth_estimateGas")))

  (define-contract payments
    "constructor(uint256) payable"
    "function pay(address,uint256) payable"
    "function take(uint256)"
    "error InsufficientBalance(uint256,uint256)"
    #:bytecode #"\x60\x80")
  (define payments-at (contract-instance payments token))
  (define pay "pay(address,uint256)")
  (define constructor "constructor(uint256)")

  (define fills
    (hash 'function (list (giving contract-fill token pay anvil-bob 7)
                          (giving contract-fill payments-at 'pay anvil-bob 7)
                          (giving payments-pay/fill token anvil-bob 7))
          'constructor (list (giving deploy-contract/fill #"\x60\x80" constructor 7)
                             (giving payments-deploy/fill 7))))
  (define estimates
    (hash 'function (list (giving contract-estimate-gas token pay anvil-bob 7)
                          (giving contract-estimate-gas payments-at 'pay anvil-bob 7)
                          (giving payments-pay/estimate-gas token anvil-bob 7))
          'constructor (list (giving deploy-contract/estimate-gas #"\x60\x80" constructor 7)
                             (giving payments-deploy/estimate-gas 7))))

  (define (run-one answers thunk)
    (define-values (result calls) (run-mock answers thunk))
    (values (match result [(list v) v] [_ result]) calls))

  (define (without-chain-id object)
    (hash-remove object 'chainId))

  ;;;; web3.py

  ;; What a filled transaction has that build_transaction's dict lacks.
  (define filled-only '(nonce type accessList))

  (test-case "F1: a contract filled is what build_transaction gives, and the nonce and the type"
    (define rows
      (filter (lambda (row) (eq? (second row) 'build_transaction)) (fee-vectors 'contract)))
    (check-equal? (length rows) 40)
    (for* ([row (in-list rows)]
           [from (in-list both)]
           [fill (in-list (hash-ref fills (first row)))])
      (match-define (list target _way name given made) row)
      (define label (format "~a ~a ~a" target name (if (signer? from) "a signer" "an address")))
      (define-values (result calls)
        (run-one python-node
                 (lambda () (fill from (list* '#:gas-margin 0 (json->fields given #:gas '#:gas))))))
      (match made
        ["Web3ValidationError"
         (check-pred exn:fail:web3:fill? result label)
         (check-equal? calls '(("eth_chainId")) label)]
        [_
         (check-pred transaction? result label)
         (define filled (transaction->jsexpr result #:from anvil-alice))
         (check-equal? (for/hasheq ([key (in-hash-keys made)])
                         (values key (hash-ref filled key #f)))
                       made
                       label)
         (check-true (subset? (remq* (hash-keys made) (hash-keys filled)) filled-only) label)
         (check-equal? (transaction-nonce result) (hash-ref given 'nonce 0) label)])))

  (test-case "F2: an estimate asks what estimate_gas asks, and names a block only when given one"
    (define rows (fee-vectors 'estimate))
    (check-equal? (length rows) 68)
    (for* ([row (in-list rows)]
           [estimate (in-list (hash-ref estimates (first row)))])
      (match-define (list target name block given made) row)
      (define label (format "~a ~a at ~a" target name block))
      (define fields (json->fields given #:gas '#:gas))
      (define-values (result calls)
        (run-one python-node
                 (lambda () (estimate anvil-alice (if block (list* '#:block block fields) fields)))))
      (match made
        ["Web3ValidationError"
         (check-pred exn:fail:web3:fill? result label)
         (check-equal? calls '(("eth_chainId")) label)]
        [(list object named)
         (check-equal? result 21000 label)
         ;; web3.py names "latest" when it is given no block
         (match-define (list _method sent block-sent ...) (last calls))
         (check-equal? (without-chain-id sent) object label)
         (check-equal? block-sent (if block (list named) '()) label)
         (unless block
           (check-equal? named "latest" label))])))

  ;;;; web3/send

  (define (entries-of . kinds)
    (filter (lambda (e) (memq (contract-entry-kind e) kinds)) contract-entries))

  (test-case "F3: an estimate's #:block of #f is one not given; a call's is refused"
    (for* ([e (in-list (entries-of 'estimate))]
           [from (in-list both)])
      (define (calls-with fields)
        (define-values (result calls)
          (run-one node (lambda () ((contract-entry-run e) from fields))))
        (check-equal? result 21000 (format "~a" (contract-entry-name e)))
        calls)
      (check-equal? (calls-with '(#:block #f)) (calls-with '()) (format "~a" (contract-entry-name e)))
      (check-equal? (rest (rest (last (calls-with '(#:block 5))))) '("0x5")))
    (for ([e (in-list (entries-of 'call))])
      (define-values (result calls)
        (run-one node (lambda () ((contract-entry-run e) anvil-alice '(#:block #f)))))
      (check-pred exn:fail:contract:blame? result)
      (check-equal? calls '())))

  (define (raw-of tx)
    (bytes->hex-string (signed-transaction->bytes (signer-sign-transaction signer0 tx))))

  (define (raw-sent calls)
    (match (filter (lambda (call) (equal? (first call) "eth_sendRawTransaction")) calls)
      [(list (list _ raw)) raw]
      [_ #f]))

  (test-case "F4: a contract filled, then signed, is byte for byte what the same send signs"
    (define sends
      (list (list (giving contract-send token pay anvil-bob 7)
                  (giving contract-fill token pay anvil-bob 7))
            (list (giving contract-send payments-at 'pay anvil-bob 7)
                  (giving contract-fill payments-at 'pay anvil-bob 7))
            (list (giving payments-pay token anvil-bob 7)
                  (giving payments-pay/fill token anvil-bob 7))
            (list (giving deploy-contract #"\x60\x80" constructor 7)
                  (giving deploy-contract/fill #"\x60\x80" constructor 7))
            (list (giving payments-deploy 7)
                  (giving payments-deploy/fill 7))))
    (define prng (seeded 1 9 5 8 5 3))
    (define filled-count
      (for*/sum ([pair (in-list sends)]
                 [strategy (in-list (list #f (lambda (_tx) 123456789)))]
                 [_ (in-range 40)])
        (match-define (list send fill) pair)
        (define fields
          (for/list ([x (in-list (random-partial prng))])
            (if (eq? x '#:gas-limit) '#:gas x)))
        (define given
          (match (memq '#:data fields)
            [#f fields]
            [(list* _ v _) (remq '#:data (remq v fields))]))
        (parameterize ([current-gas-price-strategy strategy])
          (define-values (sent sent-calls) (run-one node (lambda () (send signer0 given))))
          (define-values (tx fill-calls) (run-one node (lambda () (fill signer0 given))))
          (define-values (from-address address-calls)
            (run-one node (lambda () (fill anvil-alice given))))
          (cond
            [(transaction? tx)
             (check-equal? (raw-of tx) (raw-sent sent-calls) (format "~s" given))
             (check-equal? from-address tx (format "~s" given))
             (check-equal? address-calls fill-calls)
             (check-equal? fill-calls
                           (takef sent-calls
                                  (lambda (call)
                                    (not (equal? (first call) "eth_sendRawTransaction"))))
                           (format "~s" given))
             1]
            [else
             (check-pred exn? tx)
             (check-false (raw-sent sent-calls))
             0]))))
    (check-true (> filled-count 100) (format "~a" filled-count)))

  (test-case "F5: a fill or an estimate from a signer asks for its address and signs nothing"
    (for ([e (in-list (entries-of 'fill 'estimate))])
      (define signer (watched key0))
      (define-values (result calls) (run-one node (lambda () ((contract-entry-run e) signer '()))))
      (define label (format "~a" (contract-entry-name e)))
      (check-false (exn? result) label)
      (check-equal? (remove-duplicates (watched-calls signer)) '(address) label)
      (check-false (ormap (lambda (method) (regexp-match? #rx"send|sign" method))
                          (method-names calls))
                   label)))

  (test-case "F6: a filled transaction has the contract's address and data; a deploy's has no address"
    (for* ([e (in-list (entries-of 'fill))]
           [from (in-list both)])
      (define-values (tx _calls) (run-one node (lambda () ((contract-entry-run e) from '()))))
      (define label (format "~a" (contract-entry-name e)))
      (check-equal? (transaction-to tx) (contract-entry-to e) label)
      (check-equal? (transaction-data tx) (contract-entry-data e) label)
      (check-equal? (transaction-gas-limit tx) 121000 label)))

  ;;;; the sender

  (define-syntax-parse-rule (thunks e:expr ...)
    (list (lambda () e) ...))

  (test-case "F7: with no sender a fill is refused before any request, and an estimate names none"
    (for ([fill (in-list (thunks (contract-fill token pay anvil-bob 7)
                                 (contract-fill payments-at 'pay anvil-bob 7)
                                 (payments-pay/fill token anvil-bob 7)
                                 (deploy-contract/fill #"\x60\x80" constructor 7)
                                 (payments-deploy/fill 7)))]
          [who (in-list '("contract-fill" "contract-fill" "payments-pay/fill" "deploy-contract/fill"
                          "payments-deploy/fill"))])
      (define-values (e calls) (run-one node fill))
      (check-pred exn:fail:web3? e who)
      (check-equal? (exn-message e)
                    (string-append who ": no sender; pass #:from or set current-account"))
      (check-equal? calls '() who)
      (parameterize ([current-account signer0])
        (define-values (tx _calls) (run-one node fill))
        (check-pred transaction? tx who)))
    (for ([estimate (in-list (thunks (contract-estimate-gas token pay anvil-bob 7)
                                     (payments-pay/estimate-gas token anvil-bob 7)
                                     (deploy-contract/estimate-gas #"\x60\x80" constructor 7)
                                     (payments-deploy/estimate-gas 7)))])
      (define-values (_result calls) (run-one node estimate))
      (check-false (hash-has-key? (second (first calls)) 'from))
      (parameterize ([current-account anvil-carol])
        (define-values (_result calls) (run-one node estimate))
        (check-equal? (hash-ref (second (first calls)) 'from) anvil-carol))))

  (test-case "F8: an instance's sender and provider are a fill's, and give way to those given"
    (define-values (own other) (values (mock-provider node) (mock-provider node)))
    (define instance (contract-instance payments token #:provider own #:from signer0))
    (parameterize ([current-provider (mock-provider (hash))]
                   [current-account anvil-carol])
      (check-pred transaction? (contract-fill instance 'pay anvil-bob 7))
      (check-equal? (hash-ref (second (assoc "eth_estimateGas" (mock-provider-calls own))) 'from)
                    anvil-alice)
      (check-pred transaction? (contract-fill instance 'pay anvil-bob 7 #:from anvil-bob
                                              #:provider other))
      (check-equal? (hash-ref (second (assoc "eth_estimateGas" (mock-provider-calls other))) 'from)
                    anvil-bob)))

  ;;;; refusals

  (define (check-refused thunk exn? message)
    (define-values (e calls) (run-one node thunk))
    (check-pred exn? e message)
    (check-equal? (and (exn? e) (exn-message e)) message)
    (check-equal? calls '() message))

  (test-case "F9: what a send refuses before any request a fill and an estimate refuse too"
    (define take payments-take/fill)
    (check-refused (lambda () (contract-fill payments-at 'take 1 #:from anvil-alice #:value 1))
                   exn:fail:web3:abi?
                   "contract-fill: take is nonpayable; #:value must be 0")
    (check-refused (lambda () (contract-fill payments-at 'nope #:from anvil-alice))
                   exn:fail:web3:abi?
                   "contract-fill: no function nope in this ABI")
    (check-refused (lambda () (apply take token '()))
                   exn:fail:contract:arity?
                   "payments-take/fill: take takes 1 argument after the address; given 0")
    (check-refused (lambda () (apply payments-deploy/estimate-gas '()))
                   exn:fail:contract:arity?
                   "payments-deploy/estimate-gas: takes 1 argument; given 0")
    (for ([use (in-list (list deploy-contract/fill deploy-contract/estimate-gas))]
          [who (in-list '("deploy-contract/fill" "deploy-contract/estimate-gas"))])
      (define-values (e calls)
        (run-one node (lambda () (use #"" "init(uint256)" 1 #:from anvil-alice))))
      (check-pred exn:fail:web3:abi:type? e who)
      (check-regexp-match (string-append "^" who ": a constructor signature is ") (exn-message e))
      (check-equal? calls '() who)))

  (test-case "F9: a bad argument blames the module that gave it"
    (check-blames-here (contract-fill "0x12" pay anvil-bob 7))
    (check-blames-here (contract-fill token 'pay anvil-bob 7))
    (check-blames-here (deploy-contract/fill "602a"))
    (check-blames-here (deploy-contract/estimate-gas "602a"))
    (check-blames-here (contract-estimate-gas token pay anvil-bob 7 #:block -1))
    (check-blames-here (payments-pay/fill 42 anvil-bob 7))
    (check-blames-here (payments-pay/estimate-gas token anvil-bob 7 #:block "now")))

  (test-case "F10: a deploy with no bytecode is refused under each procedure's name"
    (define-contract bare "constructor()" #:bytecode #f)
    (check-refused (lambda () (bare-deploy/fill #:from anvil-alice))
                   exn:fail:web3? "bare-deploy/fill: no bytecode")
    (check-refused (lambda () (bare-deploy/estimate-gas))
                   exn:fail:web3? "bare-deploy/estimate-gas: no bytecode"))

  (test-case "F11: an estimate that reverts, a fill's too, is decoded with the ABI's errors"
    (define (check-reverts thunk label)
      (define-values (e calls) (run-one refusing thunk))
      (check-pred exn:fail:web3:rpc:revert? e label)
      (check-equal? (exn:fail:web3:rpc-method e) "eth_estimateGas" label)
      (check-equal? (abi-revert-name (exn->abi-revert e)) "InsufficientBalance" label)
      (check-equal? (last (method-names calls)) "eth_estimateGas" label))
    (for* ([from (in-list both)]
           [errors (in-list '(() (#:errors ("Other()"))))])
      (for ([use (in-list (list (giving contract-fill payments-at 'pay anvil-bob 7)
                                (giving contract-estimate-gas payments-at 'pay anvil-bob 7)
                                (giving payments-pay/fill token anvil-bob 7)
                                (giving payments-pay/estimate-gas token anvil-bob 7)
                                (giving payments-deploy/fill 7)
                                (giving payments-deploy/estimate-gas 7)))])
        (check-reverts (lambda () (use from errors)) (format "~a ~s" use errors))))
    (for ([use (in-list (list (giving contract-fill token pay anvil-bob 7)
                              (giving deploy-contract/fill #"\x60\x80")
                              (giving deploy-contract/estimate-gas #"\x60\x80")))])
      (check-reverts (lambda () (use anvil-alice (list '#:errors (list insufficient-balance))))
                     (format "~a" use))))

  (test-case "F12: an estimate of 0 or one malformed is refused under the procedure's name"
    (for* ([e (in-list (entries-of 'fill 'estimate))]
           [row (in-list '(("0x0" "the node estimated 0 gas")
                           ("5208" "malformed gas estimate from the node: ")))])
      (define-values (result _calls)
        (run-one (hash-set node "eth_estimateGas" (first row))
                 (lambda () ((contract-entry-run e) anvil-alice '()))))
      (check-pred exn:fail:web3? result)
      (check-regexp-match
       (string-append "^" (regexp-quote (format "~a: ~a" (contract-entry-who e) (second row))))
       (exn-message result)))))
