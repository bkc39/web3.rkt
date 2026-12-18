(recorded-with "anvil/v1.8.4")
((with-anvil () (wei->string (eth-get-balance (first (eth-accounts)))))
 (values "\"10000\"\n")
 ""
 "")
((define store "0x00000000000000000000000000000000000c0de0") (values "") "" "")
((define stranger "0x000000000000000000000000000000000000beef")
 (values "")
 ""
 "")
((define store-calldata-code "0x5f355f5500") (values "") "" "")
((define (stored-value) (bytes->natural (eth-get-storage-at store 0)))
 (values "")
 ""
 "")
((anvil-set-code store store-calldata-code) (values "") "" "")
((stored-value) (values "0\n") "" "")
((anvil-set-balance stranger (ether->wei 1)) (values "") "" "")
((define snapshot (evm-snapshot)) (values "") "" "")
((anvil-impersonate-account stranger) (values "") "" "")
((receipt-succeeded?
  (send-transaction/receipt stranger store #:data (word->bytes 7)))
 (values "#t\n")
 ""
 "")
((anvil-stop-impersonating-account stranger) (values "") "" "")
((stored-value) (values "7\n") "" "")
((evm-revert snapshot) (values "#t\n") "" "")
((stored-value) (values "0\n") "" "")
