(recorded-with "anvil/v1.8.4")
((define-contract token #:file "Token.json") (values "") "" "")
((match-define (list alice bob _ ...) (eth-accounts)) (values "") "" "")
((current-account alice) (values "") "" "")
((define gold (token-deploy "Gold" "GLD" 1000)) (values "") "" "")
((receipt-succeeded? (token-transfer gold bob 250)) (values "#t\n") "" "")
((define receipt (token-transfer gold alice 100 #:from bob)) (values "") "" "")
((define transfers
   (contract-logs gold token-transfer-event #:from-block "earliest"))
 (values "")
 ""
 "")
((define (amounts logs)
   (map (lambda (entry) (event-log-ref entry 'value)) logs))
 (values "")
 ""
 "")
((amounts transfers) (values "'(1000 250 100)\n") "" "")
((event-log-ref (first transfers) 'from)
 (values "\"0x0000000000000000000000000000000000000000\"\n")
 ""
 "")
((amounts
  (contract-logs
   gold
   token-transfer-event
   #:where
   (hasheq 'to alice)
   #:from-block
   "earliest"))
 (values "'(1000 100)\n")
 ""
 "")
((match-define (list raw) (receipt-logs receipt)) (values "") "" "")
((define sent (decode-log token-transfer-event raw)) (values "") "" "")
((event-log-name sent) (values "\"Transfer\"\n") "" "")
((event-log-ref sent 'value) (values "100\n") "" "")
((define transfer-event
   (string->abi-event
    "Transfer(address indexed from, address indexed to, uint256 value)"))
 (values "")
 ""
 "")
((define from-bob
   (log-filter
    #:event
    transfer-event
    #:where
    (hasheq 'from bob)
    #:from-block
    "earliest"))
 (values "")
 ""
 "")
((amounts (get-logs from-bob)) (values "'(100)\n") "" "")
