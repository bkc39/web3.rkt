#lang racket/base

;; examples/contracts/Swap.sol on anvil: its structs go in and come back by
;; name, and solc's code agrees with what they mean.  Skipped without anvil.

(module+ test
  (require racket/list
           rackunit
           web3
           "helpers/struct-fields.rkt"
           "util.rkt")

  (define-contract swap #:file "../examples/contracts/out/Swap.sol/Swap.json")

  (define key swap-key-names)
  (define params (hasheq 'zeroForOne #t 'amountSpecified -1000 'sqrtPriceLimitX96 7))
  (define fill (hasheq 'key key 'params params 'note "hi"))

  ;; The same as they come back: addresses in the decoder's case.
  (define key-type '(tuple address address uint24 int24 address))
  (define decoded-key (first (abi-decode (list key-type) (abi-encode (list key-type) (list swap-key)))))
  (define (decoded-fill note) (list decoded-key '(#t -1000 7) note))
  (define (named-fill note)
    (define named-key
      (hash-set* key 'currency0 (first decoded-key) 'currency1 (second decoded-key)
                 'hooks (last decoded-key)))
    (hasheq 'key named-key 'params params 'note note))

  (define (function-of name) (contract-abi-function swap name))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping struct tests: anvil not found (set WEB3_ANVIL or use `nix develop`)")]
    [else
     (with-anvil ()
       (parameterize ([current-account anvil-alice])
         (define at (swap-deploy))

         (test-case "the quoter's struct by name gives what it gives by position"
           (define (quoted argument)
             (call-with-values
              (lambda () (contract-call at (function-of 'quoteExactInputSingle) argument))
              list))
           (check-equal? (quoted quote-struct) (list 999500000000000000 0 1 21000))
           (check-equal? (quoted quote-struct) (quoted quote-arguments)))

         (test-case "structs round trip by name, nested and in an array"
           (define echoed (swap-echo at (list fill (hash-set fill 'note ""))))
           (check-equal? echoed (list (decoded-fill "hi") (decoded-fill "")))
           (check-equal? (abi-result->named (function-of 'echo) echoed)
                         (list (named-fill "hi") (named-fill "")))
           (check-equal? (swap-echo at (abi-result->named (function-of 'echo) echoed)) echoed))

         (test-case "an event's structs: found by the indexed one's fields, the other read by name"
           (define receipt (swap-swap at key params #"hi"))
           (define logs (receipt-logs receipt #:events (contract-abi-events swap)))
           (check-equal? (event-log-ref/named (first logs) 'fill) (named-fill "hi"))
           (define s (contract-instance swap at))
           (check-equal? (contract-logs s 'Filled #:where (hasheq 'key key) #:from-block 0) logs)
           (check-equal? (contract-logs s 'Filled #:where (hasheq 'key (hash-set key 'fee 501))
                                        #:from-block 0)
                         '()))

         (test-case "a custom error's struct is read by name"
           (define e (raised (lambda () (swap-swap at key (hash-set params 'amountSpecified 0) #""))))
           (check-pred exn:fail:web3? e)
           (define r (exn->abi-revert e))
           (check-equal? (abi-revert-arguments r) '((#t 0 7)))
           (check-equal? (map abi-value->named (abi-error-parameters (abi-revert-signature r))
                              (abi-revert-arguments r))
                         (list (hash-set params 'amountSpecified 0))))

         (test-case "a missing field sends nothing"
           (define nonce (eth-get-transaction-count anvil-alice "latest"))
           (define e (raised (lambda () (swap-swap at (hash-remove key 'fee) params #""))))
           (check-pred exn:fail:web3:abi:value? e)
           (check-regexp-match #rx"^swap-swap: missing field: fee\n" (exn-message e))
           (check-equal? (eth-get-transaction-count anvil-alice "latest") nonce))))])
)
