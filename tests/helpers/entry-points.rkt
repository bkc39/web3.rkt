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
         for-each-entry
         gas-limit->gas
         giving
         without
         without-chain-id)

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
(define counter-code (contract-abi-bytecode counter-abi))

(define ((giving procedure . positional) from fields)
  (apply call-with-fields procedure (list* '#:from from fields) positional))

(define (without fields kw)
  (match fields
    ['() '()]
    [(list* (== kw) _ rest) (without rest kw)]
    [(list* other v rest) (list* other v (without rest kw))]))

(define (gas-limit->gas fields)
  (map (lambda (x) (if (eq? x '#:gas-limit) '#:gas x)) fields))

(define (without-chain-id object)
  (and object (hash-remove object 'chainId)))

;; `run` takes a sender and a list of keywords and values.
(struct contract-entry (name who kind payable? run to data))

(define (entry name who kind procedure #:payable? [payable? #f] #:to [to token] #:data data
               . positional)
  (contract-entry name who kind payable? (apply giving procedure positional) to data))

(define (deploy name who procedure #:kind [kind 'deploy] #:payable? [payable? #f]
                #:data [data init] . positional)
  (apply entry name who kind procedure #:payable? payable? #:to #f #:data data positional))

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
           #:data counter-code
           counter-abi)
   (deploy 'deploy-vault-instance 'deploy-contract-instance deploy-contract-instance #:payable? #t
           vault)
   (entry 'token-binding-transfer 'token-binding-transfer 'send token-binding-transfer
          #:data transfer-data
          token anvil-bob 1)
   (entry 'token-binding-deposit 'token-binding-deposit 'send token-binding-deposit #:payable? #t
          #:data (encode-call "deposit(string)" "memo")
          token "memo")
   (deploy 'counter-deploy 'counter-deploy counter-deploy #:data counter-code)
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
          token-instance 'transfer anvil-bob 1)
   (deploy 'deploy-contract/estimate-gas 'deploy-contract/estimate-gas deploy-contract/estimate-gas
           #:kind 'estimate #:payable? #t
           init)
   (entry 'vault-get/estimate-gas 'vault-get/estimate-gas 'estimate vault-get/estimate-gas
          #:data (encode-call "get(uint256,uint256)" 1 2)
          token 1 2)
   (entry 'vault-get-view/estimate-gas 'vault-get/estimate-gas 'estimate vault-get/estimate-gas
          #:data (encode-call "get(uint256)" 1)
          token 1)
   (entry 'vault-pay/estimate-gas 'vault-pay/estimate-gas 'estimate vault-pay/estimate-gas
          #:payable? #t #:data (encode-call "pay()")
          token)
   (deploy 'counter-deploy/estimate-gas 'counter-deploy/estimate-gas counter-deploy/estimate-gas
           #:kind 'estimate #:data counter-code)
   (deploy 'vault-deploy/estimate-gas 'vault-deploy/estimate-gas vault-deploy/estimate-gas
           #:kind 'estimate #:payable? #t)
   (entry 'contract-fill 'contract-fill 'fill contract-fill #:payable? #t #:data transfer-data
          token transfer anvil-bob 1)
   (entry 'instance-fill 'contract-fill 'fill contract-fill #:data transfer-data
          token-instance 'transfer anvil-bob 1)
   (deploy 'deploy-contract/fill 'deploy-contract/fill deploy-contract/fill
           #:kind 'fill #:payable? #t
           init)
   (entry 'token-binding-transfer/fill 'token-binding-transfer/fill 'fill
          token-binding-transfer/fill #:data transfer-data
          token anvil-bob 1)
   (entry 'vault-get/fill 'vault-get/fill 'fill vault-get/fill
          #:data (encode-call "get(uint256,uint256)" 1 2)
          token 1 2)
   (entry 'vault-get-view/fill 'vault-get/fill 'fill vault-get/fill
          #:data (encode-call "get(uint256)" 1)
          token 1)
   (entry 'vault-pay/fill 'vault-pay/fill 'fill vault-pay/fill
          #:payable? #t #:data (encode-call "pay()")
          token)
   (deploy 'counter-deploy/fill 'counter-deploy/fill counter-deploy/fill
           #:kind 'fill #:data counter-code)
   (deploy 'vault-deploy/fill 'vault-deploy/fill vault-deploy/fill #:kind 'fill #:payable? #t)))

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
                 #:when (memq (contract-entry-kind e) '(send deploy fill)))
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
