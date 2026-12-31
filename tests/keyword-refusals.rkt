#lang racket/base

;; The words in which a procedure define-contract binds refuses a keyword (#199): where it is
;; applied, a syntax error at the keyword, and when it runs as a value, exn:fail:contract.  Only
;; #:value is refused for a function's mutability.

(module+ test
  (require racket/match
           rackunit
           syntax/parse/define
           web3
           "helpers/define-contract.rkt"
           (only-in "helpers/mock.rkt" run-mock token))

  (define-syntax-parse-rule (define-quoting quoted:id form:expr ...)
    (begin
      (define quoted '(form ...))
      form ...))

  (define-quoting contracts
    (define-contract vault
      "constructor() payable"
      "function pay() payable"
      "function take()"
      "function look() view"
      "function mix() view"
      "function mix(uint256)"
      #:bytecode #"\x60\x80")
    (define-contract plain "constructor()" #:bytecode #"\x60\x80"))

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
                  "look is called, not sent; #:gas-margin is not allowed")
      ,@(for*/list ([row (in-list `((vault-look ,vault-look (,token) "look is called, not sent")
                                    (vault-mix ,vault-mix (,token) "mix is called, not sent")
                                    (vault-pay/call ,vault-pay/call (,token)
                                                    "pay is called, not sent")
                                    (vault-pay/estimate-gas ,vault-pay/estimate-gas (,token)
                                                            "pay is estimated, not sent")
                                    (vault-pay/fill ,vault-pay/fill (,token)
                                                    "pay is filled, not sent")
                                    (vault-deploy/fill ,vault-deploy/fill ()
                                                       "the constructor is filled, not sent")))]
                    [keyword (in-list '(#:confirmations #:timeout #:interval #:check-replacement?))])
          (match-define (list name procedure arguments how) row)
          (list name procedure arguments keyword (format "~a; ~s is not allowed" how keyword)))))

  (define (message name reason)
    (format "~a: ~a" name reason))

  ;; One the keyword's own contract takes.
  (define (value-of keyword)
    (if (eq? keyword '#:check-replacement?) #t 5))

  (test-case "K1: a keyword refused where the procedure is applied is a syntax error in these words"
    (define ns (fresh-namespace))
    (for ([contract (in-list contracts)])
      (eval contract ns))
    (for ([row (in-list rows)])
      (match-define (list name _procedure arguments keyword reason) row)
      (check-syntax-error (syntax-error-of ns `(,name ,@arguments ,keyword 5))
                          (message name reason)
                          keyword)))

  (test-case "K2: a keyword refused when the procedure runs is refused in the same words, unsent"
    (for ([row (in-list rows)])
      (match-define (list name procedure arguments keyword reason) row)
      (define-values (e calls)
        (run-mock (hash) (lambda ()
                           (keyword-apply procedure (list keyword) (list (value-of keyword))
                                          arguments))))
      (check-pred exn:fail:contract? e (message name reason))
      (check-equal? (exn-message e) (message name reason))
      (check-equal? calls '())))

  (test-case "K3: a procedure that calls or estimates takes #:block"
    (define node (hash "eth_call" "0x" "eth_estimateGas" "0x5208"))
    (for ([thunk (in-list (list (lambda () (vault-look token #:block 5))
                                (lambda () (vault-pay/call token #:block 5))
                                (lambda () (vault-pay/estimate-gas token #:block 5))
                                (lambda () (vault-deploy/estimate-gas #:block 5))))])
      (define-values (_result calls) (run-mock node thunk))
      (check-equal? (map (match-lambda [(list _method _object block) block]) calls) '("0x5")))))
