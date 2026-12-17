(recorded-with "anvil/v1.8.4")
((match-define (list alice bob _ ...) (eth-accounts)) (values "") "" "")
((eth-get-transaction-count alice) (values "0\n") "" "")
((wei->string (eth-get-balance bob)) (values "\"10000\"\n") "" "")
((define receipt (send-transaction/receipt alice bob #:value (ether->wei 1)))
 (values "")
 ""
 "")
((receipt-succeeded? receipt) (values "#t\n") "" "")
((receipt-block-number receipt) (values "1\n") "" "")
((receipt-gas-used receipt) (values "21000\n") "" "")
((eth-get-transaction-count alice) (values "1\n") "" "")
((wei->string (eth-get-balance bob)) (values "\"10001\"\n") "" "")
((define legacy-receipt
   (send-transaction/receipt alice bob #:value (ether->wei 1) #:type 0))
 (values "")
 ""
 "")
((define access-list-receipt
   (send-transaction/receipt alice bob #:value (ether->wei 2) #:type 1))
 (values "")
 ""
 "")
((define dynamic-fee-receipt
   (send-transaction/receipt
    alice
    bob
    #:value
    (ether->wei 3)
    #:max-priority-fee-per-gas
    (gwei->wei 2)
    #:max-fee-per-gas
    (gwei->wei 5)))
 (values "")
 ""
 "")
((map
  receipt-block-number
  (list legacy-receipt access-list-receipt dynamic-fee-receipt))
 (values "'(2 3 4)\n")
 ""
 "")
((define block
   (eth-get-block-by-number
    (receipt-block-number legacy-receipt)
    #:full-transactions?
    #t))
 (values "")
 ""
 "")
((block-timestamp block) (values "1767225602\n") "" "")
((block-base-fee-per-gas block) (values "875175000\n") "" "")
((define legacy-tx (first (block-transactions block))) (values "") "" "")
((transaction-info-type legacy-tx) (values "0\n") "" "")
((transaction-info-value legacy-tx) (values "1000000000000000000\n") "" "")
((block-transactions
  (eth-get-block-by-number (receipt-block-number legacy-receipt)))
 (values
  "'(\"0xc9b621cebb888165b37a29696b9265ba170ec5efb31004ebf41bf55a442b633b\")\n")
 ""
 "")
((signed-transaction-sender (transaction-info->signed-transaction legacy-tx))
 (values "\"0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266\"\n")
 ""
 "")
((define history (eth-fee-history 3 "latest" '(25 75))) (values "") "" "")
((fee-history-reward history)
 (values
  "'((1000000000 1000000000) (1000000000 1000000000) (2000000000 2000000000))\n")
 ""
 "")
((fee-history-base-fee-per-gas history)
 (values "'(875175000 765931281 670323909 586650728)\n")
 ""
 "")
