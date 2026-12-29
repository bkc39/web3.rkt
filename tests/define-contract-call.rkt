#lang racket/base

;; The call procedures of define-contract (#116): a function that is not view or pure is also bound
;; under its procedure's name followed by /call, which calls it as contract-call does and sends
;; nothing.  No node: tests/define-contract-call-anvil.rkt has the laws that need one.

(module+ test
  (require racket/list
           racket/match
           racket/string
           rackunit
           web3
           (only-in web3/private/define-contract solidity-name->racket-name)
           "../examples/common.rkt"
           "helpers/define-contract.rkt"
           "helpers/mock.rkt"
           "helpers/struct-fields.rkt"
           "util.rkt")

  (define-contract gold #:file "../examples/contracts/out/Token.sol/Token.json")
  (define-contract swap #:file "../examples/contracts/out/Swap.sol/Swap.json")
  (define-contract vault
    "function put(uint256 a) payable returns (uint256)"
    "function take(uint256 a) returns (uint256)"
    "function peek(uint256 a) view returns (uint256)"
    "function mix(uint256 a) view returns (uint256)"
    "function mix(uint256 a, uint256 b) returns (uint256)"
    "function mix(uint256 a, uint256 b, uint256 c) payable returns (uint256)"
    "function fee(uint256 a) pure returns (uint256)"
    "function fee(uint256 a, uint256 b) payable returns (uint256)")

  (define (contract-names . clauses)
    (module-exports `(module m racket/base
                       (require web3)
                       (provide (contract-bindings-out c))
                       (define-contract c ,@clauses))))

  (define (check-syntax-error e message at)
    (check-pred exn:fail:syntax? e message)
    (when e
      (check-equal? (first (string-split (exn-message e) "\n")) message)
      (check-equal? (syntax->datum (first (exn:fail:syntax-exprs e))) at message)))


  ;;;; names

  (test-case "in every fixture, the functions solc calls nonpayable or payable have a call procedure"
    (for ([contract (in-list '("Counter" "Events" "Mover" "Permit" "Swap" "Token"))])
      (define expected
        (for/list ([item (in-list (hash-ref (artifact contract) 'abi))]
                   #:when (equal? (hash-ref item 'type) "function")
                   #:unless (member (hash-ref item 'stateMutability) '("view" "pure")))
          (string->symbol (format "c-~a/call" (solidity-name->racket-name (hash-ref item 'name))))))
      (define names
        (contract-names '#:file (path->string (path->complete-path (artifact-path contract)))))
      (check-true (pair? expected) contract)
      (check-equal? (filter (lambda (name) (string-suffix? (symbol->string name) "/call")) names)
                    (sort expected symbol<?)
                    contract)))

  (test-case "a view or pure function, an event and the deployment have no call procedure"
    (check-equal? (contract-names "function a() view" "function b() pure" "event E()" "error R()"
                                  "constructor() payable" '#:bytecode #"\x60")
                  '(c c-a c-b c-deploy c-deploy/estimate-gas c-deploy/fill c-e-event)))

  (test-case "contract-bindings-out and all-defined-out export the call procedures"
    (define expected
      '(c c-f c-f/call c-f/estimate-gas c-f/fill c-g c-g/call c-g/estimate-gas c-g/fill c-v))
    (define items '("function f()" "function g() payable" "function v() view"))
    (check-equal? (apply contract-names items) expected)
    (check-equal? (module-exports `(module m racket/base
                                     (require web3)
                                     (provide (all-defined-out))
                                     (define-contract c ,@items)))
                  expected))

  (test-case "a renamed function's call procedure is the new name followed by /call"
    (check-equal? (contract-names "function f()" "function f(address)" "function v() view" "event E()"
                                  '#:rename '(["f(address)" to] ["v" w] ["event E" e]))
                  '(c c-f c-f/call c-f/estimate-gas c-f/fill e
                      to to/call to/estimate-gas to/fill w)))

  (test-case "a renamed function's call procedure is bound where the new name is"
    (define ns (fresh-namespace))
    (eval '(require syntax/parse/define) ns)
    (eval '(define-syntax-parse-rule (bind-f name:id)
             (define-contract hidden "function f()" #:rename (["f" name])))
          ns)
    (eval '(bind-f mine) ns)
    (check-pred procedure? (eval '(let () mine/call) ns)))

  (test-case "a call procedure prints its name"
    (check-equal? (format "~a" gold-transfer/call) "#<procedure:gold-transfer/call>"))


  ;;;; what it takes, sends and returns: contract-call's, on an instance of the same contract

  (struct sample (mutability inputs arguments outputs results))

  (define (random-sample prng mutability)
    (define-values (inputs arguments) (random-call prng))
    (define-values (outputs results) (random-call prng))
    (sample mutability inputs arguments outputs results))

  (define (sample->item s i)
    (define (parameters specs)
      (for/list ([spec (in-list specs)]) (list #f spec)))
    `(function ,(string->symbol (format "f~a" i)) ,(parameters (sample-inputs s))
               #:returns ,(parameters (sample-outputs s))
               ,@(if (eq? (sample-mutability s) 'payable) '(#:payable) '())))

  (define (random-keywords prng payable?)
    (define candidates
      (list (cons '#:block (pick prng '("latest" "pending" 0 17)))
            (cons '#:errors (list insufficient-balance))
            (cons '#:from (pick prng (list #f anvil-alice anvil-bob)))
            (cons '#:gas (pick prng '(#f 1 100000)))
            (cons '#:value (random 1000 prng))))
    (for/list ([candidate (in-list candidates)]
               #:unless (and (eq? (car candidate) '#:value) (not payable?))
               #:when (zero? (random 2 prng)))
      candidate))

  (define (apply-with procedure keywords arguments)
    (keyword-apply procedure (map car keywords) (map cdr keywords) arguments))

  (test-case "a call procedure asks the node what contract-call asks, and gives what it gives"
    (define prng (seeded 1 1 6 0 0 1))
    (define samples
      (for/list ([i (in-range 40)])
        (random-sample prng (if (even? i) 'nonpayable 'payable))))
    (define ns (fresh-namespace))
    (eval `(define-contract c ,@(for/list ([s (in-list samples)] [i (in-naturals)])
                                  (sample->item s i)))
          ns)
    (define instance (contract-instance (eval 'c ns) token))
    (for* ([(s i) (in-indexed samples)]
           [_ (in-range 5)])
      (define keywords (random-keywords prng (eq? (sample-mutability s) 'payable)))
      (define arguments
        (for/list ([spec (in-list (sample-inputs s))]
                   [argument (in-list (sample-arguments s))])
          (by-name spec argument #:hash? (lambda () (zero? (random 2 prng))))))
      (define handler
        (hash "eth_call"
              (bytes->hex-string (abi-encode (map nameless (sample-outputs s)) (sample-results s)))))
      (define name (format "f~a/call ~s" i keywords))
      (define-values (expected expected-calls)
        (run-mock handler
                  (lambda ()
                    (apply-with contract-call keywords
                                (list* instance (string->symbol (format "f~a" i)) arguments)))))
      (define-values (result calls)
        (run-mock handler
                  (lambda ()
                    (apply-with (eval (string->symbol (format "c-f~a/call" i)) ns) keywords
                                (cons token arguments)))))
      (check-equal? result expected name)
      (check-equal? calls expected-calls name)
      (check-equal? (method-names calls) '("eth_call") name)
      (check-equal? (length result) (length (sample-outputs s)) name)))

  (test-case "the quoter's struct, in order or by name, is the call data cast makes"
    (define handler
      (hash "eth_call"
            (bytes->hex-string (abi-encode '(uint256 uint160 uint32 uint256) '(9 8 7 6)))))
    (for ([argument (in-list (list quote-arguments quote-struct))])
      (define-values (result calls)
        (run-mock handler (lambda () (swap-quote-exact-input-single/call token argument))))
      (check-equal? result '(9 8 7 6))
      (check-equal? calls
                    (list (list "eth_call" (hasheq 'to token 'data quote-call-data) "latest")))))

  (test-case "a function with no outputs gives no values, and the keywords reach the node"
    (define-values (result calls)
      (run-mock (hash "eth_call" "0x")
                (lambda ()
                  (gold-deposit/call token "hi" #:from anvil-bob #:value 1000 #:gas 50000
                                     #:block 17))))
    (check-equal? result '())
    (check-equal? calls
                  (list (list "eth_call"
                              (hasheq 'from anvil-bob
                                      'to token
                                      'data (bytes->hex-string (encode-call "deposit(string)" "hi"))
                                      'value "0x3e8"
                                      'gas "0xc350")
                              "0x11"))))

  (test-case "the procedure without /call still sends"
    (define-values (result calls)
      (run-mock (sending)
                (lambda () (swap-quote-exact-input-single token quote-struct #:from anvil-alice))))
    (check-eq? (receipt->jsexpr (first result)) mined)
    (check-equal? (method-names calls)
                  '("eth_estimateGas" "eth_sendTransaction" "eth_getTransactionReceipt")))


  ;;;; senders

  (struct silent-signer ()
    #:methods gen:signer
    [(define (signer-address _signer) anvil-bob)
     (define (signer-sign-digest _signer _digest) (error "asked to sign"))
     (define (signer-sign-transaction _signer _tx) (error "asked to sign"))])

  (define (sender-asked thunk)
    (define-values (_result calls) (run-mock (sending #:replay (hex-word 1)) thunk))
    (match calls
      [(list (list "eth_call" object "latest")) (hash-ref object 'from #f)]))

  (test-case "a call needs no sender, takes current-account's, and asks a signer only its address"
    (define (called) (gold-transfer/call token anvil-alice 1))
    (check-equal? (sender-asked called) #f)
    (parameterize ([current-account anvil-alice])
      (check-equal? (sender-asked called) anvil-alice)
      (check-equal? (sender-asked (lambda () (gold-transfer/call token anvil-alice 1 #:from #f))) #f))
    (parameterize ([current-account (silent-signer)])
      (check-equal? (sender-asked called) anvil-bob))
    (check-equal? (sender-asked (lambda ()
                                  (gold-transfer/call token anvil-alice 1 #:from (silent-signer))))
                  anvil-bob))


  ;;;; overloads

  (define (selector-asked thunk)
    (define-values (_result calls) (run-mock (hash "eth_call" (hex-word 1)) thunk))
    (match calls
      [(list (list "eth_call" object "latest")) (substring (hash-ref object 'data) 0 10)]))

  (test-case "overloads share a call procedure, which calls every one of them, a view one too"
    (for ([entry (in-list `(("mix(uint256)" ,(lambda () (vault-mix/call token 1)))
                            ("mix(uint256,uint256)" ,(lambda () (vault-mix/call token 1 2)))
                            ("mix(uint256,uint256,uint256)"
                             ,(lambda () (vault-mix/call token 1 2 3 #:value 4)))))])
      (match-define (list signature thunk) entry)
      (check-equal? (selector-asked thunk) (bytes->hex-string (function-selector signature)))))

  (test-case "a renamed overload leaves its call procedure with it"
    (check-equal? (contract-names "function f() view" "function f(address)"
                                  '#:rename '(["f(address)" to]))
                  '(c c-f to to/call to/estimate-gas to/fill)))


  ;;;; two bindings with one name

  (struct collision (clauses message at) #:prefab)

  (define collisions
    '(#s(collision ("function f()" "function g()" #:rename (["g" c-f/call]))
                   "define-contract: two bindings are named c-f/call: f's call procedure and g; use #:rename"
                   "function g()")
      #s(collision ("function g()" "function f()" #:rename (["g" c-f/call]))
                   "define-contract: two bindings are named c-f/call: g and f's call procedure; use #:rename"
                   "function f()")
      #s(collision ("function f() payable" "event E()" #:rename (["event E" c-f/call]))
                   "define-contract: two bindings are named c-f/call: f's call procedure and event E; use #:rename"
                   "event E()")
      #s(collision ("function f()" "function f(uint256)" #:rename (["f()" h] ["f(uint256)" h/call]))
                   "define-contract: two bindings are named h/call: f's call procedure and f; use #:rename"
                   "function f(uint256)")
      #s(collision ("function burn()" "function _burn()")
                   "define-contract: two bindings are named c-burn: burn and _burn; use #:rename"
                   "function _burn()")))

  (test-case "a name that is also a call procedure's is a syntax error at the later item"
    (for ([row (in-list collisions)])
      (match-define (struct* collision ([clauses clauses] [message message] [at at])) row)
      (check-syntax-error (syntax-error-of (fresh-namespace) `(define-contract c ,@clauses))
                          message at)))

  (test-case "a view function leaves its /call name free"
    (check-equal? (contract-names "function f() view" "function g() view" '#:rename '(["g" c-f/call]))
                  '(c c-f c-f/call)))

  (test-case "a module that defines a call procedure's name itself is a syntax error at the name"
    (for ([body (in-list '(((define-contract c "function f()") (define (c-f/call) 1))
                           ((define (c-f/call) 1) (define-contract c "function f()"))))])
      (define e (syntax-error-of (fresh-namespace) `(module m racket/base (require web3) ,@body)))
      (check-pred exn:fail:syntax? e)
      (when e
        (check-regexp-match #rx"identifier already defined\n *at: c-f/call\n" (exn-message e)))))

  (test-case "a call procedure's name is located at the contract's, or at the new name after #:rename"
    (define (check-located text needle nth name)
      (define-values (e _text) (expand-text text))
      (check-srcloc e text needle nth (format "identifier already defined\n *at: ~a\n" name)))
    (check-located (string-append "(module m racket/base (require web3)\n  (define silver-f/call 1)\n"
                                  "  (define-contract silver \"function f()\"))")
                   "silver" 1 "silver-f/call")
    (check-located (string-append "(module m racket/base (require web3)\n  (define moved/call 1)\n"
                                  "  (define-contract c \"function f()\"\n    #:rename ([\"f\" moved])))")
                   "moved" 1 "moved/call"))


  ;;;; refusals

  (define field-keywords
    (string-append "#:nonce #:gas #:chain-id #:type #:gas-price #:max-priority-fee-per-gas "
                   "#:max-fee-per-gas #:access-list #:block #:errors #:provider"))

  (define refusal-rows
    `(((vault-take/call)
       "vault-take/call: the address is missing; take takes it, then 1 argument")
      ((vault-take/call ,token)
       "vault-take/call: take takes 1 argument after the address; given 0")
      ((vault-mix/call ,token 1 2 3 4)
       "vault-mix/call: mix takes 1, 2 or 3 arguments after the address; given 4")
      ((vault-take/call ,token 1 #:value 1)
       "vault-take/call: take is nonpayable; #:value is not allowed" #:value)
      ((vault-mix/call ,token 1 #:value 1)
       "vault-mix/call: mix is view; #:value is not allowed" #:value)
      ((vault-mix/call ,token 1 2 #:value 1)
       "vault-mix/call: mix is nonpayable; #:value is not allowed" #:value)
      ((vault-fee/call ,token 1 #:value 1)
       "vault-fee/call: fee is pure; #:value is not allowed" #:value)
      ((vault-take/call ,token 1 #:gas-margin 0)
       "vault-take/call: take is called, not sent; #:gas-margin is not allowed" #:gas-margin)
      ((vault-put/call ,token 1 #:gas-margin 0)
       "vault-put/call: put is called, not sent; #:gas-margin is not allowed" #:gas-margin)
      ((vault-fee ,token 1 #:gas-margin 0)
       "vault-fee: fee is called, not sent; #:gas-margin is not allowed" #:gas-margin)
      ((vault-take/call ,token 1 #:data #"")
       ,(string-append "vault-take/call: unknown keyword #:data; allowed: #:from " field-keywords)
       #:data)
      ((vault-put/call ,token 1 #:gas-limit 1)
       ,(string-append "vault-put/call: unknown keyword #:gas-limit; allowed: #:from #:value "
                       field-keywords)
       #:gas-limit)
      ((vault-take/call ,token . 5)
       "vault-take/call: bad syntax")
      ((set! vault-take/call 5)
       "vault-take/call: cannot mutate a bound procedure")
      ((vault-take ,token 1 #:block 5)
       "vault-take: take is nonpayable; #:block is not allowed" #:block)))

  (test-case "a mistake where a call procedure is applied is a syntax error there"
    (define ns (fresh-namespace))
    (eval `(define-contract vault ,@(map abi-item->sexp (contract-abi-items vault))) ns)
    (for ([row (in-list refusal-rows)])
      (match row
        [(list form message) (check-syntax-error (syntax-error-of ns form) message form)]
        [(list form message at) (check-syntax-error (syntax-error-of ns form) message at)])))

  (test-case "the same mistakes in a call procedure passed as a value are raised when it is applied"
    (define node (hash "eth_call" (hex-word 1)))
    (define (refused thunk)
      (define-values (result calls) (run-mock node thunk))
      (check-equal? calls '())
      (check-pred exn? result)
      result)
    (define arity (refused (lambda () (apply vault-take/call token '()))))
    (check-pred exn:fail:contract:arity? arity)
    (check-equal? (exn-message arity)
                  "vault-take/call: take takes 1 argument after the address; given 0")
    (for ([procedure (in-list (list vault-mix/call vault-fee/call vault-take/call))]
          [message (in-list '("vault-mix/call: mix is view; #:value is not allowed"
                              "vault-fee/call: fee is pure; #:value is not allowed"
                              "vault-take/call: take is nonpayable; #:value is not allowed"))])
      (define value (refused (lambda () (keyword-apply procedure '(#:value) '(4) (list token 1)))))
      (check-pred exn:fail:contract? value message)
      (check-equal? (exn-message value) message))
    (for ([procedure (in-list (list vault-take/call vault-put/call))])
      (define limit (refused (lambda ()
                               (keyword-apply procedure '(#:gas-limit) '(4) (list token 1)))))
      (check-pred exn:fail:contract? limit)
      (check-regexp-match #rx"^vault-(take|put)/call: contract violation\n.*#:gas-limit"
                          (exn-message limit)))
    (define (margin-refusal procedure)
      (define e (refused (lambda () (procedure token 1 #:gas-margin 0))))
      (check-pred exn:fail:contract? e)
      (exn-message e))
    (for ([procedure (in-list (list vault-mix vault-mix/call vault-peek))]
          [message (in-list '("vault-mix: mix is called" "vault-mix/call: mix is called"
                              "vault-peek: peek is called"))])
      (check-equal? (margin-refusal procedure)
                    (string-append message ", not sent; #:gas-margin is not allowed"))))

  (test-case "bad values given to a call procedure blame the module applying it"
    (check-blames-here (vault-take/call 42 1))
    (check-blames-here (vault-take/call "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAeD" 1))
    (check-blames-here (vault-take/call token 1 #:from "alice"))
    (check-blames-here (vault-take/call token 1 #:block -1))
    (check-blames-here (vault-take/call token 1 #:gas -1))
    (check-blames-here (vault-take/call token 1 #:errors "E()"))
    (check-blames-here (vault-take/call token 1 #:provider 5))
    (check-blames-here (vault-put/call token 1 #:value -1)))

  (test-case "an argument or an answer that is not of its type is refused under the call procedure's name"
    (define (outcome answer thunk)
      (define-values (result calls) (run-mock (hash "eth_call" answer) thunk))
      (values result (length calls)))
    (define-values (range range-calls)
      (outcome (hex-word 1) (lambda () (vault-take/call token -1))))
    (check-pred exn:fail:web3:abi:value? range)
    (check-regexp-match #rx"^vault-take/call: out of range" (exn-message range))
    (check-equal? range-calls 0)
    (define-values (missing missing-calls)
      (outcome "0x" (lambda () (swap-swap/call token (hash-remove swap-key-names 'fee) '(#t 1 7) #""))))
    (check-regexp-match #rx"^swap-swap/call: missing field: fee\n" (exn-message missing))
    (check-equal? missing-calls 0)
    (define-values (empty empty-calls)
      (outcome "0x" (lambda () (vault-take/call token 1))))
    (check-pred exn:fail:web3:abi:decode? empty)
    (check-regexp-match #rx"^vault-take/call: " (exn-message empty))
    (check-equal? empty-calls 1))


  ;;;; reverts and the node's errors

  ;; What a failed call says, without its caller's name.
  (define (failure thunk handler)
    (define-values (result calls) (run-mock handler thunk))
    (check-equal? (method-names calls) '("eth_call"))
    (match result
      [(? exn:fail:web3:rpc:revert? e)
       (list 'revert (exn-message e) (exn:fail:web3:rpc-code e) (exn:fail:web3:rpc:revert-revert e))]
      [(? exn:fail:web3:rpc? e)
       (list 'rpc (exn-message e) (exn:fail:web3:rpc-code e))]))

  (test-case "a revert is contract-call's, decoded with the ABI's errors and #:errors"
    (define instance (contract-instance gold token))
    (define custom (bytes->hex-string (encode-call "Mine(uint256)" 7)))
    (define plain (bytes->hex-string (encode-call "Error(string)" "no value")))
    (for ([data (in-list (list (bytes->hex-string insufficient-payload) custom plain "0x"))]
          [name (in-list '("InsufficientBalance" "Mine" "Error" #f))])
      (define handler (hash "eth_call" (reverting "eth_call" data)))
      (define called
        (failure (lambda () (gold-transfer/call token anvil-bob 1 #:errors '("Mine(uint256)"))) handler))
      (check-equal? called
                    (failure (lambda ()
                               (contract-call instance 'transfer anvil-bob 1
                                              #:errors '("Mine(uint256)")))
                             handler))
      (check-equal? (first called) 'revert)
      (check-equal? (abi-revert-name (fourth called)) name)))

  (test-case "an error of the node's that is no revert passes as it was"
    (define (out-of-gas _params)
      (raise-rpc-error "eth_call" -32003 "EVM error OutOfGas"))
    (check-equal? (failure (lambda () (gold-transfer/call token anvil-bob 1))
                           (hash "eth_call" out-of-gas))
                  '(rpc "eth_call: EVM error OutOfGas" -32003))))
