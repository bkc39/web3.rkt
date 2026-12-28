#lang racket/base

;; Every procedure that fills or sends a transaction.

(require racket/match
         web3
         (only-in "../util.rkt" anvil-alice anvil-bob)
         (only-in "mock.rkt" call-with-fields token)
         (only-in "signers.rkt" signer0))

(provide (contract-bindings-out token-binding)
         (contract-bindings-out counter)
         (contract-bindings-out vault)
         both
         counter-abi
         for-each-entry)

(define-contract token-binding #:file "../../examples/contracts/out/Token.sol/Token.json")
(define-contract counter #:file "../../examples/contracts/out/Counter.sol/Counter.json")

(define-contract vault
  "constructor() payable"
  "function get(uint256) view returns (uint256)"
  "function get(uint256,uint256)"
  "function pay() payable"
  #:bytecode #"\x60\x80")

(define token-abi
  (file->contract-abi (collection-file-path "examples/contracts/out/Token.sol/Token.json" "web3")))
(define counter-abi
  (file->contract-abi
   (collection-file-path "examples/contracts/out/Counter.sol/Counter.json" "web3")))

(define (keyworded procedure . positional)
  (lambda (from fields)
    (apply call-with-fields procedure (list* '#:from from fields) positional)))
(define (positioned procedure)
  (lambda (from fields) (call-with-fields procedure fields from anvil-bob)))

(define both (list anvil-alice signer0))
(define token-instance (contract-instance token-abi token))
(define entry-points
  `((fill-transaction ,(positioned fill-transaction) ,both #:gas-limit)
    (send-signed-transaction ,(positioned send-signed-transaction) ,(list signer0) #:gas-limit)
    (send-signed-transaction/receipt ,(positioned send-signed-transaction/receipt)
                                     ,(list signer0) #:gas-limit)
    (send-transaction ,(positioned send-transaction) ,both #:gas-limit)
    (send-transaction/receipt ,(positioned send-transaction/receipt) ,both #:gas-limit)
    (contract-send ,(keyworded contract-send token "transfer(address,uint256)" anvil-bob 1)
                   ,both #:gas)
    (instance-send ,(keyworded contract-send token-instance 'transfer anvil-bob 1) ,both #:gas)
    (deploy-contract ,(keyworded deploy-contract #"\x60\x80") ,both #:gas)
    (deploy-contract/receipt ,(keyworded deploy-contract/receipt #"\x60\x80") ,both #:gas)
    (deploy-contract-instance ,(keyworded deploy-contract-instance counter-abi) ,both #:gas)
    (token-binding-transfer ,(keyworded token-binding-transfer token anvil-bob 1) ,both #:gas)
    (token-binding-deposit ,(keyworded token-binding-deposit token "memo") ,both #:gas)
    (counter-deploy ,(keyworded counter-deploy) ,both #:gas)
    (vault-deploy ,(keyworded vault-deploy) ,both #:gas)
    (vault-get ,(keyworded vault-get token 1 2) ,both #:gas)
    (vault-pay ,(keyworded vault-pay token) ,both #:gas)))

;; Calls check with a name, a procedure of the keywords to pass, and the keyword of a gas limit, for
;; each entry point and each kind of sender it takes.
(define (for-each-entry check)
  (for ([row (in-list entry-points)])
    (match-define (list name procedure senders gas-keyword) row)
    (for ([from (in-list senders)])
      (check (format "~a from ~a" name (if (signer? from) "a signer" "an address"))
             (lambda (fields) (procedure from fields))
             gas-keyword))))
