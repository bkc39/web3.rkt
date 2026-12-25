#lang racket/base

;; The call procedures of define-contract (#116) on anvil: they answer from the contract's code and
;; change nothing on the chain.  Skipped without anvil.

(module+ test
  (require racket/list
           rackunit
           syntax/parse/define
           web3
           "helpers/struct-fields.rkt"
           "util.rkt")

  (define-contract swap #:file "../examples/contracts/out/Swap.sol/Swap.json")
  (define-contract gold #:file "../examples/contracts/out/Token.sol/Token.json")

  ;; Returns msg.sender and msg.value: CALLER PUSH0 MSTORE, CALLVALUE PUSH1 32 MSTORE,
  ;; PUSH1 64 PUSH0 RETURN, behind init code that returns these 11 bytes.
  (define-contract context
    "function context() payable returns (address sender, uint256 value)"
    #:bytecode "0x600b600a5f39600b5ff3335f523460205260405ff3")

  (define params (hasheq 'zeroForOne #t 'amountSpecified -1000 'sqrtPriceLimitX96 7))

  (define-syntax-parse-rule (values-of expr)
    (call-with-values (lambda () expr) list))

  ;; All of the chain that a transaction from these accounts would move.
  (define (chain-state)
    (cons (eth-block-number)
          (for*/list ([account (in-list (list anvil-alice anvil-bob anvil-carol))]
                      [read (in-list (list eth-get-transaction-count eth-get-balance))])
            (read account "latest"))))

  (define (check-revert e name arguments)
    (check-pred exn:fail:web3:rpc:revert? e)
    (check-equal? (abi-revert-name (exn->abi-revert e)) name)
    (check-equal? (abi-revert-arguments (exn->abi-revert e)) arguments))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping call procedure tests: anvil not found (set WEB3_ANVIL or use `nix develop`)")]
    [else
     (with-anvil ()
       (parameterize ([current-account anvil-alice])
         (define at (swap-deploy))
         (define token (gold-deploy "Gold" "GLD" 1000))

         (test-case "the quoter answers through its call procedure, and its count of quotes stays"
           (define before (chain-state))
           (for ([argument (in-list (list quote-arguments quote-struct))])
             (define quoted (values-of (swap-quote-exact-input-single/call at argument)))
             ;; amountIn * (1e6 - 500) / 1e6, the limit, quotes + 1 and a constant, from Swap.sol
             (check-equal? quoted (list 999500000000000000 0 1 21000))
             (check-equal? quoted
                           (values-of (contract-call (contract-instance swap at)
                                                     'quoteExactInputSingle argument))))
           (check-equal? (swap-quotes at) 0)
           (check-equal? (chain-state) before))

         (test-case "beside it, the procedure that sends changes the count, and the next call sees it"
           (define nonce (eth-get-transaction-count anvil-alice "latest"))
           (check-true (receipt-succeeded? (swap-quote-exact-input-single at quote-struct)))
           (check-equal? (eth-get-transaction-count anvil-alice "latest") (add1 nonce))
           (check-equal? (swap-quotes at) 1)
           (define (count-given #:block block)
             (third (values-of (swap-quote-exact-input-single/call at quote-struct #:block block))))
           (check-equal? (count-given #:block "latest") 2)
           (check-equal? (count-given #:block (sub1 (eth-block-number))) 1))

         (test-case "a call gives what the send of the same arguments then logs"
           (define called (swap-swap/call at swap-key-names params #"hi"))
           (check-equal? (contract-logs (contract-instance swap at) 'Filled #:from-block 0) '())
           (define logs (receipt-logs (swap-swap at swap-key-names params #"hi")
                                      #:events (contract-abi-events swap)))
           (check-equal? (event-log-ref (first logs) 'fill) called))

         (test-case "a call that reverts raises what the send raises, and sends nothing"
           (define before (chain-state))
           (define refused (hash-set params 'amountSpecified 0))
           (define called (raised (lambda () (swap-swap/call at swap-key refused #""))))
           (define sent (raised (lambda () (swap-swap at swap-key refused #""))))
           (check-revert called "Refused" '((#t 0 7)))
           (check-equal? (exn:fail:web3:rpc:revert-revert called)
                         (exn:fail:web3:rpc:revert-revert sent))
           (check-revert (raised (lambda () (gold-deposit/call token "hi"))) "Error" '("no value"))
           (check-equal? (chain-state) before))

         (test-case "the caller and the value are the call's own"
           (define at (context-deploy))
           (define before (chain-state))
           (check-equal? (values-of (context-context/call at)) (list anvil-alice 0))
           (check-equal? (values-of (context-context/call at #:from anvil-bob #:value 5))
                         (list anvil-bob 5))
           (parameterize ([current-account #f])
             (check-equal? (values-of (context-context/call at)) (list zero-address 0)))
           (check-equal? (gold-transfer/call token anvil-bob 1000) #t)
           (check-revert (raised (lambda () (gold-transfer/call token anvil-alice 1 #:from anvil-carol)))
                         "InsufficientBalance" '(0 1))
           (check-equal? (values-of (gold-deposit/call token "hi" #:value 7)) '())
           (check-equal? (gold-balance-of token anvil-bob) 0)
           (check-equal? (gold-deposits token anvil-alice) 0)
           (check-equal? (chain-state) before))))]))
