(recorded-with "anvil/v1.8.4")
((with-anvil () (wei->string (eth-get-balance (first (eth-accounts)))))
 (values "\"10000\"\n")
 ""
 "")
((define contract "0x00000000000000000000000000000000000c0de0")
 (values "")
 ""
 "")
((define stranger "0x000000000000000000000000000000000000beef")
 (values "")
 ""
 "")
((define store-calldata-code "0x5f355f5500") (values "") "" "")
((define (stored-value) (bytes->natural (eth-get-storage-at contract 0)))
 (values "")
 ""
 "")
((anvil-set-code contract store-calldata-code) (values "") "" "")
((anvil-set-balance stranger (ether->wei 1)) (values "") "" "")
((define snapshot (evm-snapshot)) (values "") "" "")
((anvil-impersonate-account stranger) (values "") "" "")
((send-transaction/receipt stranger contract #:data (word->bytes 7))
 (values
  "#<receipt 0xf43db77b96ac84e85716203881a730b9c74d601b9db53f430c68e44b086b063a block 1 index 0 status 1 gas used 43247>\n")
 ""
 "")
((anvil-stop-impersonating-account stranger) (values "") "" "")
((stored-value) (values "7\n") "" "")
((evm-revert snapshot) (values "#t\n") "" "")
((stored-value) (values "0\n") "" "")
