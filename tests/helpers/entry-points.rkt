#lang racket/base

(require racket/match
         web3
         (only-in "../util.rkt" anvil-alice anvil-bob)
         (only-in "mock.rkt" call-with-fields token)
         (only-in "signers.rkt" signer0))

(provide (contract-bindings-out token-binding)
         (contract-bindings-out counter)
         (contract-bindings-out vault)
         (struct-out contract-entry)
         both
         contract-entries
         counter-abi
         for-each-entry)

(define-contract token-binding #:file "../../examples/contracts/out/Token.sol/Token.json")
(define-contract counter #:file "../../examples/contracts/out/Counter.sol/Counter.json")

(define-contract vault
  "constructor() payable"
  "function get(uint256) view returns (uint256)"
  "function get(uint256,uint256)"
  "function pay() payable"
  "function pure(uint256) pure returns (uint256)"
  #:bytecode #"\x60\x80")

(define token-abi
  (file->contract-abi (collection-file-path "examples/contracts/out/Token.sol/Token.json" "web3")))
(define counter-abi
  (file->contract-abi
   (collection-file-path "examples/contracts/out/Counter.sol/Counter.json" "web3")))

(define both (list anvil-alice signer0))
(define token-instance (contract-instance token-abi token))
(define vault-instance (contract-instance vault token))
(define transfer "transfer(address,uint256)")
(define transfer-data (encode-call transfer anvil-bob 1))
(define init #"\x60\x80")

;; A procedure of web3/contract, or one define-contract bound, that sends, deploys, calls or
;; estimates.  Its `run` takes a sender and a list of keywords and values; its transaction goes to
;; `to` and has the data `data`.
(struct contract-entry (name who kind payable? run to data))

(define (entry name who kind procedure #:payable? [payable? #f] #:to [to token] #:data data
               . positional)
  (contract-entry name who kind payable?
                  (lambda (from fields)
                    (apply call-with-fields procedure (list* '#:from from fields) positional))
                  to data))

(define (deploy name who procedure #:payable? [payable? #f] #:data [data init] . positional)
  (apply entry name who 'deploy procedure #:payable? payable? #:to #f #:data data positional))

(define contract-entries
  (list
   (entry 'contract-send 'contract-send 'send contract-send #:payable? #t #:data transfer-data
          token transfer anvil-bob 1)
   (entry 'instance-send 'contract-send 'send contract-send #:data transfer-data
          token-instance 'transfer anvil-bob 1)
   (entry 'instance-pay 'contract-send 'send contract-send #:payable? #t #:data (encode-call "pay()")
          vault-instance 'pay)
   (deploy 'deploy-contract 'deploy-contract deploy-contract #:payable? #t init)
   (deploy 'deploy-contract/receipt 'deploy-contract/receipt deploy-contract/receipt #:payable? #t
           init)
   (deploy 'deploy-contract-instance 'deploy-contract-instance deploy-contract-instance
           #:data (contract-abi-bytecode counter-abi)
           counter-abi)
   (deploy 'deploy-vault-instance 'deploy-contract-instance deploy-contract-instance #:payable? #t
           vault)
   (entry 'token-binding-transfer 'token-binding-transfer 'send token-binding-transfer
          #:data transfer-data
          token anvil-bob 1)
   (entry 'token-binding-deposit 'token-binding-deposit 'send token-binding-deposit #:payable? #t
          #:data (encode-call "deposit(string)" "memo")
          token "memo")
   (deploy 'counter-deploy 'counter-deploy counter-deploy
           #:data (contract-abi-bytecode counter-abi))
   (deploy 'vault-deploy 'vault-deploy vault-deploy #:payable? #t)
   (entry 'vault-get 'vault-get 'send vault-get #:data (encode-call "get(uint256,uint256)" 1 2)
          token 1 2)
   (entry 'vault-pay 'vault-pay 'send vault-pay #:payable? #t #:data (encode-call "pay()") token)
   (entry 'contract-call 'contract-call 'call contract-call #:payable? #t
          #:data (encode-call "f(uint256)" 1)
          token "f(uint256)()" 1)
   (entry 'instance-call 'contract-call 'call contract-call #:data (encode-call "get(uint256)" 1)
          vault-instance 'get 1)
   (entry 'vault-get-view 'vault-get 'call vault-get #:data (encode-call "get(uint256)" 1) token 1)
   (entry 'vault-pure 'vault-pure 'call vault-pure #:data (encode-call "pure(uint256)" 1) token 1)
   (entry 'vault-get/call 'vault-get/call 'call vault-get/call
          #:data (encode-call "get(uint256,uint256)" 1 2)
          token 1 2)
   (entry 'vault-pay/call 'vault-pay/call 'call vault-pay/call #:payable? #t
          #:data (encode-call "pay()")
          token)
   (entry 'contract-estimate-gas 'contract-estimate-gas 'estimate contract-estimate-gas
          #:payable? #t #:data transfer-data
          token transfer anvil-bob 1)
   (entry 'instance-estimate 'contract-estimate-gas 'estimate contract-estimate-gas
          #:data transfer-data
          token-instance 'transfer anvil-bob 1)))

(define ((positioned procedure) from fields)
  (call-with-fields procedure fields from anvil-bob))

(define entry-points
  `((fill-transaction ,(positioned fill-transaction) ,both #:gas-limit)
    (send-signed-transaction ,(positioned send-signed-transaction) ,(list signer0) #:gas-limit)
    (send-signed-transaction/receipt ,(positioned send-signed-transaction/receipt)
                                     ,(list signer0) #:gas-limit)
    (send-transaction ,(positioned send-transaction) ,both #:gas-limit)
    (send-transaction/receipt ,(positioned send-transaction/receipt) ,both #:gas-limit)
    ,@(for/list ([e (in-list contract-entries)]
                 #:when (memq (contract-entry-kind e) '(send deploy)))
        (list (contract-entry-name e) (contract-entry-run e) both '#:gas))))

;; Calls check with a name, a procedure of the keywords to pass, and the keyword of a gas limit, for
;; each entry point and each kind of sender it takes.
(define (for-each-entry check)
  (for ([row (in-list entry-points)])
    (match-define (list name procedure senders gas-keyword) row)
    (for ([from (in-list senders)])
      (check (format "~a from ~a" name (if (signer? from) "a signer" "an address"))
             (lambda (fields) (procedure from fields))
             gas-keyword))))
