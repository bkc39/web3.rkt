#lang racket/base

(module+ test
  (require rackunit
           (only-in "helpers/manual.rkt" manual-evaluator-files))

  (test-case "each of these Reference pages has an evaluator that no other page uses"
    (for ([page (in-list '("account" "rlp" "send" "signer" "transaction"))])
      (check-equal? (manual-evaluator-files (string->symbol (format "~a-eval" page)))
                    (list (format "reference/~a.scrbl" page))
                    page))))
