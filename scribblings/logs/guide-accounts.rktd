(recorded-with "anvil/v1.8.4")
((define key
   (hex-string->secret-key
    "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
 (values "")
 ""
 "")
(key (values "#<secret-key>\n") "" "")
((secret-key->address key)
 (values "\"0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266\"\n")
 ""
 "")
((define alice (local-signer key)) (values "") "" "")
(alice
 (values "#<local-signer 0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266>\n")
 ""
 "")
((define bob "0x70997970C51812dc3A010C7d01b50e0d17dc79C8") (values "") "" "")
((define receipt
   (send-signed-transaction/receipt alice bob #:value (ether->wei 1)))
 (values "")
 ""
 "")
((receipt-succeeded? receipt) (values "#t\n") "" "")
((wei->string (eth-get-balance bob)) (values "\"10001\"\n") "" "")
((define tx (fill-transaction alice bob #:value (ether->wei 1)))
 (values "")
 ""
 "")
((transaction-nonce tx) (values "1\n") "" "")
((transaction-gas-limit tx) (values "121000\n") "" "")
((wei->string (transaction-max-fee-per-gas tx) 'gwei) (values "\"3\"\n") "" "")
((wei->string (receipt-effective-gas-price receipt) 'gwei)
 (values "\"2\"\n")
 ""
 "")
((define (recent-fee)
   (define history (eth-fee-history 5 "latest" '(50)))
   (apply max (append* (fee-history-reward history))))
 (values "")
 ""
 "")
((define chosen
   (fill-transaction
    alice
    bob
    #:value
    (ether->wei 1)
    #:max-priority-fee-per-gas
    (recent-fee)))
 (values "")
 ""
 "")
((wei->string (transaction-max-priority-fee-per-gas chosen) 'gwei)
 (values "\"1\"\n")
 ""
 "")
((define (a-tenth-more tx) (quotient (* 11 (rpc-gas-price-strategy tx)) 10))
 (values "")
 ""
 "")
((define legacy
   (parameterize
    ((current-gas-price-strategy a-tenth-more))
    (fill-transaction alice bob #:value (ether->wei 1))))
 (values "")
 ""
 "")
((transaction-type legacy) (values "0\n") "" "")
((wei->string (transaction-gas-price legacy) 'gwei)
 (values "\"2.0626925\"\n")
 ""
 "")
((define-contract token #:file "Token.json") (values "") "" "")
((current-account alice) (values "") "" "")
((define gold (token-deploy "Gold" "GLD" 1000)) (values "") "" "")
((receipt-succeeded? (token-transfer gold bob 250)) (values "#t\n") "" "")
((token-balance-of gold bob) (values "250\n") "" "")
((define paid
   (token-transfer gold bob 250 #:max-priority-fee-per-gas (gwei->wei 2)))
 (values "")
 ""
 "")
((define mined (eth-get-transaction-by-hash (receipt-transaction-hash paid)))
 (values "")
 ""
 "")
((wei->string (transaction-info-max-priority-fee-per-gas mined) 'gwei)
 (values "\"2\"\n")
 ""
 "")
((define draft (token-transfer/fill gold bob 250)) (values "") "" "")
((transaction-nonce draft) (values "4\n") "" "")
((transaction-gas-limit draft) (values "135114\n") "" "")
((token-transfer/estimate-gas gold bob 250) (values "35114\n") "" "")
((token-balance-of gold bob) (values "500\n") "" "")
((define signed-draft (signer-sign-transaction alice draft)) (values "") "" "")
((define draft-hash
   (eth-send-raw-transaction (signed-transaction->bytes signed-draft)))
 (values "")
 ""
 "")
((receipt-succeeded? (wait-for-receipt draft-hash)) (values "#t\n") "" "")
((token-balance-of gold bob) (values "750\n") "" "")
((define silver (token-deploy/fill "Silver" "SLV" 500)) (values "") "" "")
((create-address (signer-address alice) (transaction-nonce silver))
 (values "\"0x5FC8d32690cc91D4c39d9d3abcBD16989F875707\"\n")
 ""
 "")
((define node (current-provider)) (values "") "" "")
((define (forward method params)
   (define answer (rpc-call method params #:provider node))
   (when (equal? method "eth_sendRawTransaction")
     (wait-for-receipt answer #:provider node)
     (error "the connection was lost"))
   answer)
 (values "")
 ""
 "")
((define lossy (mock-provider forward)) (values "") "" "")
((define lost
   (with-handlers
    ((exn:fail:web3:sent? values))
    (send-signed-transaction
     alice
     bob
     #:value
     (ether->wei 1)
     #:provider
     lossy)))
 (values "")
 ""
 "")
((exn:fail:web3:sent-tx-hash lost)
 (values
  "\"0x080cc8f5b7a5b716f84f400d32e3b08c9e90ef5f8349cd62f52833868b19fb4d\"\n")
 ""
 "")
((define signed (exn:fail:web3:sent-transaction lost)) (values "") "" "")
((with-handlers
  ((exn:fail:web3:rpc? exn:fail:web3:rpc-rpc-message))
  (eth-send-raw-transaction (signed-transaction->bytes signed)))
 (values "\"nonce too low\"\n")
 ""
 "")
((receipt-succeeded?
  (eth-get-transaction-receipt (signed-transaction-hash signed)))
 (values "#t\n")
 ""
 "")
((define next (eth-get-transaction-count (signer-address alice)))
 (values "")
 ""
 "")
((define (pay-with-nonce nonce)
   (thread
    (lambda ()
      (send-signed-transaction/receipt
       alice
       bob
       #:value
       (ether->wei 1)
       #:nonce
       nonce))))
 (values "")
 ""
 "")
((for-each
  thread-wait
  (list (pay-with-nonce next) (pay-with-nonce (add1 next))))
 (values "")
 ""
 "")
((- (eth-get-transaction-count (signer-address alice)) next)
 (values "2\n")
 ""
 "")
((define manager (nonce-manager alice)) (values "") "" "")
((current-account manager) (values "") "" "")
((define (transfer amount)
   (thread (lambda () (token-transfer gold bob amount))))
 (values "")
 ""
 "")
((define before (token-balance-of gold bob)) (values "") "" "")
((for-each thread-wait (map transfer '(1 2 3 4))) (values "") "" "")
((- (token-balance-of gold bob) before) (values "10\n") "" "")
((define sig (signer-sign-message alice "hello")) (values "") "" "")
((message-signed-by? sig "hello" (signer-address alice)) (values "#t\n") "" "")
((message-signed-by? sig "hello!" (signer-address alice))
 (values "#f\n")
 ""
 "")
((recover-message-address sig "hello")
 (values "\"0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266\"\n")
 ""
 "")
((define bob-signer (node-signer bob)) (values "") "" "")
((message-signed-by? (signer-sign-message bob-signer "hello") "hello" bob)
 (values "#t\n")
 ""
 "")
((struct
  remote
  (address sign)
  #:methods
  gen:signer
  ((define (signer-address r) (remote-address r))
   (define (signer-sign-digest r digest) ((remote-sign r) digest))))
 (values "")
 ""
 "")
((define impostor (remote bob (lambda (digest) (sign-digest key digest))))
 (values "")
 ""
 "")
((with-handlers
  ((exn:fail:web3:signer? exn:fail:web3:signer-reason))
  (signer-sign-message impostor "hello"))
 (values "'wrong-signer\n")
 ""
 "")
