#lang racket/base

;; The words in which a procedure define-contract binds refuses a keyword (#199): where it is
;; applied, a syntax error at the keyword, and when it runs as a value, exn:fail:contract.  Only
;; #:value is refused for a function's mutability.

(module+ test
  (require rackunit
           web3
           "helpers/define-contract.rkt"
           (only-in "helpers/mock.rkt" run-mock))

  (define token "0x5FbDB2315678afecb367f032d93F642f64180aa3")

  (define-contract vault
    "constructor() payable"
    "function pay() payable"
    "function take()"
    "function look() view"
    "function mix() view"
    "function mix(uint256)"
    #:bytecode #"\x60\x80")
  (define-contract plain "constructor()" #:bytecode #"\x60\x80")

  (define sent "is sent, not called; #:block is not allowed")
  (define filled "is filled, not called; #:block is not allowed")

  (define rows
    `((vault-pay ,vault-pay (,token) #:block ,(string-append "pay " sent))
      (vault-take ,vault-take (,token) #:block ,(string-append "take " sent))
      (vault-mix ,vault-mix (,token 1) #:block ,(string-append "mix " sent))
      (vault-deploy ,vault-deploy () #:block ,(string-append "the constructor " sent))
      (plain-deploy ,plain-deploy () #:block ,(string-append "the constructor " sent))
      (vault-pay/fill ,vault-pay/fill (,token) #:block ,(string-append "pay " filled))
      (vault-deploy/fill ,vault-deploy/fill () #:block
                         ,(string-append "the constructor " filled))
      (vault-take ,vault-take (,token) #:value "take is nonpayable; #:value is not allowed")
      (vault-look ,vault-look (,token) #:value "look is view; #:value is not allowed")
      (plain-deploy ,plain-deploy () #:value
                    "the constructor is not payable; #:value is not allowed")
      (vault-look ,vault-look (,token) #:gas-margin
                  "look is called, not sent; #:gas-margin is not allowed")))

  (define (message row)
    (format "~a: ~a" (car row) (list-ref row 4)))

  (test-case "K1: a keyword refused where the procedure is applied is a syntax error in these words"
    (define ns (fresh-namespace))
    (eval '(define-contract vault "constructor() payable" "function pay() payable"
             "function take()" "function look() view" "function mix() view"
             "function mix(uint256)" #:bytecode #"\x60\x80")
          ns)
    (eval '(define-contract plain "constructor()" #:bytecode #"\x60\x80") ns)
    (for ([row (in-list rows)])
      (define keyword (list-ref row 3))
      (check-syntax-error (syntax-error-of ns `(,(car row) ,@(caddr row) ,keyword 5))
                          (message row) keyword)))

  (test-case "K2: a keyword refused when the procedure runs is refused in the same words, unsent"
    (for ([row (in-list rows)])
      (define-values (e calls)
        (run-mock (hash)
                  (lambda () (keyword-apply (cadr row) (list (list-ref row 3)) '(5) (caddr row)))))
      (check-pred exn:fail:contract? e (message row))
      (check-equal? (exn-message e) (message row))
      (check-equal? calls '())))

  (test-case "K3: a procedure that calls or estimates takes #:block"
    (define node (hash "eth_call" "0x" "eth_estimateGas" "0x5208"))
    (for ([thunk (in-list (list (lambda () (vault-look token #:block 5))
                                (lambda () (vault-pay/call token #:block 5))
                                (lambda () (vault-pay/estimate-gas token #:block 5))
                                (lambda () (vault-deploy/estimate-gas #:block 5))))])
      (define-values (_result calls) (run-mock node thunk))
      (check-equal? (map (lambda (call) (list-ref call 2)) calls) '("0x5")))))
