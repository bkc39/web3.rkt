#lang racket/base

(module+ test
  (require rackunit
           (only-in "helpers/manual.rkt" manual-evaluator-files))

  (test-case "each of these Reference pages has an evaluator that no other page uses"
    (for ([evaluator (in-list '(account-eval rlp-eval send-eval signer-eval transaction-eval))]
          [page (in-list '("account" "rlp" "send" "signer" "transaction"))])
      (check-equal? (manual-evaluator-files evaluator)
                    (list (format "reference/~a.scrbl" page))
                    (symbol->string evaluator)))))
