(recorded-with "anvil/v1.8.4")
((match-define (list alice bob _ ...) (eth-accounts)) (values "") "" "")
((define mock (mock-provider (hash "eth_chainId" "0x1"))) (values "") "" "")
((eth-chain-id) (values "31337\n") "" "")
((eth-chain-id #:provider mock) (values "1\n") "" "")
((with-provider mock (eth-chain-id)) (values "1\n") "" "")
((rpc-call "eth_chainId" '()) (values "\"0x7a69\"\n") "" "")
((define before (eth-block-number)) (values "") "" "")
((define receipt (send-transaction/receipt alice bob #:value (ether->wei 1)))
 (values "")
 ""
 "")
((eth-get-balance bob before) (values "10000000000000000000000\n") "" "")
((eth-get-balance bob) (values "10001000000000000000000\n") "" "")
((eth-get-balance bob "earliest") (values "10000000000000000000000\n") "" "")
(alice (values "\"0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266\"\n") "" "")
((eth-get-balance (string-downcase alice))
 (values "9998999958000000000000\n")
 ""
 "")
((define typo (string-append "0xF" (substring alice 3))) (values "") "" "")
((eth-get-balance typo)
 (raise
  "eth-get-balance: not an address: mixed case that is not its EIP-55 checksum\n  argument: 1st\n  given: \"0xF39Fd6e51aad88F6F4ce6aB8827279cffFb92266\"\n  blaming: top-level")
 ""
 "")
((receipt-transaction-hash receipt)
 (values
  "\"0x7d4c13ed95c0cee830d7457ec5a5976db1fc301cfa7a23fef0039a7ccf6aea87\"\n")
 ""
 "")
((define vault "0x000000000000000000000000000000000000beef") (values "") "" "")
((anvil-set-storage-at vault 0 42) (values "") "" "")
((eth-get-storage-at vault 0)
 (values
  "#\"\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0\\0*\"\n")
 ""
 "")
((bytes->natural (eth-get-storage-at vault 0)) (values "42\n") "" "")
((receipt-succeeded? receipt) (values "#t\n") "" "")
((receipt-from receipt)
 (values "\"0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266\"\n")
 ""
 "")
((receipt-gas-used receipt) (values "21000\n") "" "")
((hash-ref (receipt->jsexpr receipt) 'gasUsed) (values "\"0x5208\"\n") "" "")
((eth-get-transaction-receipt (string-append "0x" (make-string 64 #\0)))
 (values "#f\n")
 ""
 "")
((with-handlers
  ((exn:fail:web3:rpc? exn:fail:web3:rpc-code))
  (rpc-call "eth_noSuchMethod" '()))
 (values "-32601\n")
 ""
 "")
((define echo "0x0000000000000000000000000000000000000ec0") (values "") "" "")
((anvil-set-code echo "0x365f5f37365ffd") (values "") "" "")
((define reverted
   (with-handlers
    ((exn:fail:web3:rpc? values))
    (eth-call
     (hasheq 'to echo 'data (encode-call "Error(string)" "too late")))))
 (values "")
 ""
 "")
((exn-message reverted)
 (values "\"eth_call: execution reverted: too late\"\n")
 ""
 "")
((abi-revert->string (rpc-exn->revert reverted))
 (values "\"Error(\\\"too late\\\")\"\n")
 ""
 "")
