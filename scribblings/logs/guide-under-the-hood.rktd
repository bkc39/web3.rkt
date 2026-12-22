(recorded-with "anvil/v1.8.4")
((define-jsonrpc-endpoint
  eth_getUncleCountByBlockNumber
  (->
   (exact-nonnegative-integer? number->hex-string)
   exact-nonnegative-integer?)
  #:result-transform
  hex-string->number)
 (values "")
 ""
 "")
((eth-get-uncle-count-by-block-number 0) (values "0\n") "" "")
