(recorded-with "anvil/v1.8.4")
((define-contract token #:file "Permit.json") (values "") "" "")
((define key
   (hex-string->secret-key
    "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
 (values "")
 ""
 "")
((define alice (secret-key->address key)) (values "") "" "")
((match-define (list _ bob carol _ ...) (eth-accounts)) (values "") "" "")
((define gold (token-deploy "Gold" 1000 #:from alice)) (values "") "" "")
((define permit-types
   '((Permit
      (owner address)
      (spender address)
      (value uint256)
      (nonce uint256)
      (deadline uint256))))
 (values "")
 ""
 "")
((define deadline
   (+ (block-timestamp (eth-get-block-by-number "latest")) 3600))
 (values "")
 ""
 "")
((define (alice-permit spender value (until deadline))
   (typed-data
    permit-types
    'Permit
    (hash
     'name
     (token-name gold)
     'version
     "1"
     'chainId
     (eth-chain-id)
     'verifyingContract
     gold)
    (hash
     'owner
     alice
     'spender
     spender
     'value
     value
     'nonce
     (token-nonces gold alice)
     'deadline
     until)))
 (values "")
 ""
 "")
((define permit (alice-permit bob 250)) (values "") "" "")
((equal? (typed-data-domain-separator permit) (token-domain-separator gold))
 (values "#t\n")
 ""
 "")
((bytes->hex-string (hash-typed-data permit))
 (values
  "\"0xbe4b6b48b6c9ab4a02d0577e810102d5ca52d00ec81a766d44359842b531c53e\"\n")
 ""
 "")
((define sig (sign-typed-data key permit)) (values "") "" "")
((equal? (signer-sign-typed-data (node-signer alice) permit) sig)
 (values "#t\n")
 ""
 "")
((recover-typed-data-address sig permit)
 (values "\"0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266\"\n")
 ""
 "")
((typed-data-signed-by? sig permit alice) (values "#t\n") "" "")
((typed-data-signed-by? sig (alice-permit bob 1000) alice)
 (values "#f\n")
 ""
 "")
((define (submit data sig)
   (define (field name) (hash-ref (typed-data-message data) name))
   (token-permit
    gold
    (field 'owner)
    (field 'spender)
    (field 'value)
    (field 'deadline)
    (signature-v sig)
    (word->bytes (signature-r sig))
    (word->bytes (signature-s sig))
    #:from
    bob))
 (values "")
 ""
 "")
((receipt-succeeded? (submit permit sig)) (values "#t\n") "" "")
((token-allowance gold alice bob) (values "250\n") "" "")
((token-nonces gold alice) (values "1\n") "" "")
((eth-get-transaction-count alice) (values "1\n") "" "")
((receipt-succeeded? (token-transfer-from gold alice bob 250 #:from bob))
 (values "#t\n")
 ""
 "")
((token-balance-of gold bob) (values "250\n") "" "")
((with-handlers
  ((exn:fail:web3:rpc:revert? (compose abi-revert-name exn->abi-revert)))
  (submit permit sig))
 (values "\"WrongSigner\"\n")
 ""
 "")
((require json) (values "") "" "")
((define request
   (jsexpr->string
    (typed-data->jsexpr (alice-permit carol (sub1 (expt 2 256))))))
 (values "")
 ""
 "")
((define asked (jsexpr->typed-data (string->jsexpr request)))
 (values "")
 ""
 "")
((define (permit? data)
   (and (eq? (typed-data-primary-type data) 'Permit)
        (equal?
         (encode-type (typed-data-types data) 'Permit)
         (encode-type permit-types 'Permit))))
 (values "")
 ""
 "")
((define (refusal data)
   (define domain (typed-data-domain data))
   (define message (typed-data-message data))
   (cond
    ((not (permit? data)) "not a permit")
    ((not (equal? (hash-ref domain 'verifyingContract #f) gold))
     "another contract")
    ((not (equal? (hash-ref domain 'chainId #f) (eth-chain-id)))
     "another chain")
    ((not (equal? (hash-ref message 'spender) bob)) "another spender")
    ((> (hash-ref message 'value) 250) "too much")
    ((not (= (hash-ref message 'nonce) (token-nonces gold alice)))
     "another nonce")
    ((> (hash-ref message 'deadline) deadline) "too late")
    (else #f)))
 (values "")
 ""
 "")
((refusal asked) (values "\"another spender\"\n") "" "")
((refusal (alice-permit bob 1000)) (values "\"too much\"\n") "" "")
((refusal permit) (values "\"another nonce\"\n") "" "")
((refusal (alice-permit bob 250 (sub1 (expt 2 256))))
 (values "\"too late\"\n")
 ""
 "")
((refusal (alice-permit bob 250)) (values "#f\n") "" "")
