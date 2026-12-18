#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "getting-started"]{Getting Started}

@racketblock[
(require web3)

(code:comment "a throwaway local chain, as the current provider")
(with-anvil ()
  (define me (car (eth-accounts)))
  (eth-get-balance me)
  (anvil-set-code "0x00000000000000000000000000000000000c0de0"
                  "0x602a60005260206000f3")
  (eth-call (hasheq 'to "0x00000000000000000000000000000000000c0de0" 'data "0x")))

(code:comment "any node")
(with-provider (url->http-provider "https://eth.llamarpc.com")
  (eth-block-number))
]
