(recorded-with "anvil/v1.8.4")
((match-define (list alice bob _ ...) (eth-accounts)) (values "") "" "")
((eth-get-transaction-count alice) (values "0\n") "" "")
((wei->string (eth-get-balance bob)) (values "\"10000\"\n") "" "")
((define receipt (send-transaction/receipt alice bob #:value (ether->wei 1)))
 (values "")
 ""
 "")
(receipt
 (values
  "#<receipt 0x7d4c13ed95c0cee830d7457ec5a5976db1fc301cfa7a23fef0039a7ccf6aea87 block 1 index 0 status 1 gas used 21000>\n")
 ""
 "")
((receipt-succeeded? receipt) (values "#t\n") "" "")
((eth-get-transaction-count alice) (values "1\n") "" "")
((wei->string (eth-get-balance bob)) (values "\"10001\"\n") "" "")
((send-transaction/receipt alice bob #:value (ether->wei 1) #:type 0)
 (values
  "#<receipt 0xc9b621cebb888165b37a29696b9265ba170ec5efb31004ebf41bf55a442b633b block 2 index 0 status 1 gas used 21000>\n")
 ""
 "")
((send-transaction/receipt alice bob #:value (ether->wei 2) #:type 1)
 (values
  "#<receipt 0x93c60f2dd514435d9bcef84a82bcc099a04cdb3ecda519db75bdd71365138257 block 3 index 0 status 1 gas used 21000>\n")
 ""
 "")
((send-transaction/receipt
  alice
  bob
  #:value
  (ether->wei 3)
  #:max-priority-fee-per-gas
  (gwei->wei 2)
  #:max-fee-per-gas
  (gwei->wei 5))
 (values
  "#<receipt 0x633eb9112030470d97f50aed8cfaec58abfd010c2b03ccb5432e61e21be4adc5 block 4 index 0 status 1 gas used 21000>\n")
 ""
 "")
((define block (eth-get-block-by-number 2 #:full-transactions? #t))
 (values "")
 ""
 "")
(block
 (values
  "#<block 2 0x4f0e63101b73886c6a8c15e3236420818f9b61683506a0792b17b91c93951748 1 transaction>\n")
 ""
 "")
((block-transactions block)
 (values
  "(list\n #<transaction-info 0xc9b621cebb888165b37a29696b9265ba170ec5efb31004ebf41bf55a442b633b type 0 nonce 1 block 2 index 0>)\n")
 ""
 "")
((block-transactions (eth-get-block-by-number 2))
 (values
  "'(\"0xc9b621cebb888165b37a29696b9265ba170ec5efb31004ebf41bf55a442b633b\")\n")
 ""
 "")
((define legacy (first (block-transactions block))) (values "") "" "")
((signed-transaction-sender (transaction-info->signed-transaction legacy))
 (values "\"0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266\"\n")
 ""
 "")
((define history (eth-fee-history 3 "latest" '(25 75))) (values "") "" "")
(history (values "#<fee-history blocks 2 to 4>\n") "" "")
((fee-history-reward history)
 (values
  "'((1000000000 1000000000) (1000000000 1000000000) (2000000000 2000000000))\n")
 ""
 "")
((fee-history-base-fee-per-gas history)
 (values "'(875175000 765931281 670323909 586650728)\n")
 ""
 "")
