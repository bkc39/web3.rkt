(recorded-with "anvil/v1.8.4")
((define-contract token #:file "Token.json") (values "") "" "")
((match-define (list alice bob _ ...) (eth-accounts)) (values "") "" "")
((current-account alice) (values "") "" "")
((define gold (token-deploy "Gold" "GLD" 1000)) (values "") "" "")
((token-symbol gold) (values "\"GLD\"\n") "" "")
((token-balance-of gold alice) (values "1000\n") "" "")
((token-balance-of gold bob) (values "0\n") "" "")
((define receipt (token-transfer gold bob 250)) (values "") "" "")
((receipt-succeeded? receipt) (values "#t\n") "" "")
((token-balance-of gold alice) (values "750\n") "" "")
((token-balance-of gold bob) (values "250\n") "" "")
((define revert
   (with-handlers
    ((exn:fail:web3:rpc:revert? exn->abi-revert))
    (token-transfer gold alice 1000 #:from bob)))
 (values "")
 ""
 "")
((abi-revert-name revert) (values "\"InsufficientBalance\"\n") "" "")
((abi-revert-arguments revert) (values "'(250 1000)\n") "" "")
((contract-call gold "balanceOf(address)(uint256)" bob) (values "250\n") "" "")
((receipt-succeeded? (contract-send gold "transfer(address,uint256)" bob 50))
 (values "#t\n")
 ""
 "")
((contract-call gold "balanceOf(address)(uint256)" bob) (values "300\n") "" "")
((define (refusal e) (abi-revert->string (exn->abi-revert e)))
 (values "")
 ""
 "")
((with-handlers
  ((exn:fail:web3:rpc:revert? refusal))
  (contract-send
   gold
   "transfer(address,uint256)"
   alice
   1000
   #:from
   bob
   #:errors
   '("InsufficientBalance(uint256,uint256)")))
 (values "\"InsufficientBalance(300, 1000)\"\n")
 ""
 "")
((deploy-contract
  (contract-abi-bytecode token)
  "constructor(string,string,uint256)"
  "Silver"
  "SLV"
  500)
 (values "\"0xCf7Ed3AccA5a467e9e704C703E8D87F634fB0Fc9\"\n")
 ""
 "")
((define gold-instance
   (contract-instance (file->contract-abi "Token.json") gold))
 (values "")
 ""
 "")
((contract-call gold-instance 'balanceOf bob) (values "300\n") "" "")
((define echo-code
   (bytes-append
    (hex-string->bytes "0x6000358060005260f81c60ff14601c57")
    (hex-string->bytes "0x602a60206000a160206000f3")
    (hex-string->bytes "0x5b60206000fd")))
 (values "")
 ""
 "")
((define echo-init
   (bytes-append (hex-string->bytes "0x602280600b6000396000f3") echo-code))
 (values "")
 ""
 "")
((define echo
   (receipt-contract-address
    (send-transaction/receipt alice #f #:data echo-init)))
 (values "")
 ""
 "")
((bytes->hex-string (call-transaction alice echo #:data (word->bytes 42)))
 (values
  "\"0x000000000000000000000000000000000000000000000000000000000000002a\"\n")
 ""
 "")
((define refused (bytes-append (bytes 255) (make-bytes 30 0) (bytes 42)))
 (values "")
 ""
 "")
((define echo-revert
   (with-handlers
    ((exn:fail:web3:rpc:revert? exn->abi-revert))
    (call-transaction alice echo #:data refused)))
 (values "")
 ""
 "")
((bytes->hex-string (abi-revert-data echo-revert))
 (values
  "\"0xff0000000000000000000000000000000000000000000000000000000000002a\"\n")
 ""
 "")
((define echoed (send-transaction/receipt alice echo #:data (word->bytes 42)))
 (values "")
 ""
 "")
((define trace (transaction-call-trace (receipt-transaction-hash echoed)))
 (values "")
 ""
 "")
((bytes->hex-string (call-trace-output trace))
 (values
  "\"0x000000000000000000000000000000000000000000000000000000000000002a\"\n")
 ""
 "")
