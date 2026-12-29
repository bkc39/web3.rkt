#lang racket/base

;; The names of the procedures define-contract binds for a send or a deploy filled and not sent, and
;; for its estimate: NAME/fill and NAME/estimate-gas (#195).  What they do is in
;; tests/contract-fill.rkt and tests/contract-fields.rkt.

(module+ test
  (require (only-in racket/list first)
           racket/match
           (only-in racket/string string-split)
           rackunit
           web3
           "helpers/define-contract.rkt")

  (define token "0x5FbDB2315678afecb367f032d93F642f64180aa3")

  (define (contract-names . clauses)
    (module-exports `(module m racket/base
                       (require web3)
                       (provide (contract-bindings-out c))
                       (define-contract c ,@clauses))))

  (test-case "D1: a function that is not view or pure, and the deployment, have both procedures"
    (check-equal? (contract-names "function f()" "function p() payable" "function v() view"
                                  "function u() pure" "event E()" "error R()"
                                  '#:bytecode #"\x60")
                  '(c c-deploy c-deploy/estimate-gas c-deploy/fill
                      c-e-event c-f c-f/call c-f/estimate-gas c-f/fill
                      c-p c-p/call c-p/estimate-gas c-p/fill c-u c-v))
    (check-equal? (contract-names "function v() view" "constructor()") '(c c-v)))

  (test-case "D2: one overload that sends gives the name both procedures, which take every overload"
    (check-equal? (contract-names "function f(uint256) view" "function f()")
                  '(c c-f c-f/call c-f/estimate-gas c-f/fill)))

  (test-case "D3: both names follow a #:rename"
    (check-equal? (contract-names "function f()" "function v() view"
                                  '#:rename '(["f" to] ["v" w]))
                  '(c to to/call to/estimate-gas to/fill w)))

  (define-contract vault "function take(uint256)" "constructor(uint256)" #:bytecode #"\x60")

  (test-case "D4: each procedure prints its name"
    (for ([procedure (in-list (list vault-take/fill vault-take/estimate-gas vault-deploy/fill
                                    vault-deploy/estimate-gas))]
          [name (in-list '(vault-take/fill vault-take/estimate-gas vault-deploy/fill
                                           vault-deploy/estimate-gas))])
      (check-equal? (object-name procedure) name)))

  (define (check-syntax-error e message at)
    (check-pred exn:fail:syntax? e message)
    (when e
      (check-equal? (first (string-split (exn-message e) "\n")) message)
      (check-equal? (syntax->datum (first (exn:fail:syntax-exprs e))) at message)))

  (define collision-rows
    '((("function f()" "function g()" #:rename (["g" c-f/fill]))
       "c-f/fill: f's fill procedure and g" "function g()")
      (("function g()" "function f()" #:rename (["g" c-f/estimate-gas]))
       "c-f/estimate-gas: g and f's estimate procedure" "function f()")
      (("event E()" #:rename (["event E" c-deploy/fill]) #:bytecode #"\x60")
       "c-deploy/fill: event E and the deployment's fill procedure" "event E()")
      (("event E()" #:rename (["event E" c-deploy/estimate-gas]) #:bytecode #"\x60")
       "c-deploy/estimate-gas: event E and the deployment's estimate procedure" "event E()")
      (("event E()" #:rename (["event E" c-deploy]) #:bytecode #"\x60")
       "c-deploy: event E and the deployment" "event E()")))

  (test-case "D5: two bindings with one name are a syntax error that says which"
    (for ([row (in-list collision-rows)])
      (match-define (list clauses names at) row)
      (check-syntax-error (syntax-error-of (fresh-namespace) `(define-contract c ,@clauses))
                          (format "define-contract: two bindings are named ~a; use #:rename" names)
                          at)))

  (test-case "D6: a module that defines one of the names itself is a syntax error at the name"
    (for ([name (in-list '(c-f/fill c-f/estimate-gas c-deploy/fill c-deploy/estimate-gas))])
      (define e
        (syntax-error-of (fresh-namespace)
                         `(module m racket/base
                            (require web3)
                            (define-contract c "function f()" #:bytecode #"\x60")
                            (define ,name 1))))
      (check-pred exn:fail:syntax? e)
      (when e
        (check-regexp-match (format "identifier already defined\n *at: ~a\n" name)
                            (exn-message e)))))

  (define refusal-rows
    `(((vault-take/fill)
       "vault-take/fill: the address is missing; take takes it, then 1 argument")
      ((vault-take/estimate-gas ,token)
       "vault-take/estimate-gas: take takes 1 argument after the address; given 0")
      ((vault-deploy/fill)
       "vault-deploy/fill: takes 1 argument; given 0")
      ((vault-deploy/estimate-gas 1 2)
       "vault-deploy/estimate-gas: takes 1 argument; given 2")
      ((vault-take/fill ,token 1 #:block 5)
       "vault-take/fill: take is nonpayable; #:block is not allowed" #:block)
      ((vault-take/estimate-gas ,token 1 #:gas-margin 0)
       "vault-take/estimate-gas: take is estimated, not sent; #:gas-margin is not allowed"
       #:gas-margin)
      ((vault-deploy/estimate-gas 1 #:gas-margin 0)
       ,(string-append "vault-deploy/estimate-gas: the constructor is estimated, not sent; "
                       "#:gas-margin is not allowed")
       #:gas-margin)
      ((vault-deploy/fill 1 #:value 1)
       "vault-deploy/fill: the constructor is not payable; #:value is not allowed" #:value)
      ((set! vault-take/fill 5)
       "vault-take/fill: cannot mutate a bound procedure")))

  (test-case "D7: a mistake where one is applied is a syntax error there"
    (define ns (fresh-namespace))
    (eval '(define-contract vault "function take(uint256)" "constructor(uint256)"
             #:bytecode #"\x60")
          ns)
    (for ([row (in-list refusal-rows)])
      (match row
        [(list form message) (check-syntax-error (syntax-error-of ns form) message form)]
        [(list form message at) (check-syntax-error (syntax-error-of ns form) message at)]))))
