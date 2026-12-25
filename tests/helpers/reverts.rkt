#lang racket/base

(require rackunit
         (only-in web3 abi-revert-arguments abi-revert-name exn->abi-revert))

(provide check-revert)

(define (check-revert e pred name arguments)
  (check-pred pred e)
  (when (pred e)
    (check-equal? (abi-revert-name (exn->abi-revert e)) name)
    (check-equal? (abi-revert-arguments (exn->abi-revert e)) arguments)))
