#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-anvil"]{Testing with anvil}
@(define ev (make-anvil-eval "guide-anvil"))

@racket[with-anvil] runs its body against a fresh anvil and stops it afterwards.

@examples[#:eval ev
          (with-anvil ()
            (wei->string (eth-get-balance (first (eth-accounts)))))]

The other examples in this chapter run against a fresh anvil already started.  anvil's own
methods set up state directly: the code and balance of any address, its storage, sends from an
address whose key nobody holds, and snapshots of the whole chain to go back to.

Here the code @racket[store-calldata-code] stores its call data in slot 0.

@examples[#:eval ev
          (define contract "0x00000000000000000000000000000000000c0de0")
          (define stranger "0x000000000000000000000000000000000000beef")
          (define store-calldata-code "0x5f355f5500")
          (define (stored-value)
            (bytes->natural (eth-get-storage-at contract 0)))]

The stranger, funded and impersonated, sends 7 to the contract.

@examples[#:eval ev
          (anvil-set-code contract store-calldata-code)
          (anvil-set-balance stranger (ether->wei 1))
          (define snapshot (evm-snapshot))
          (anvil-impersonate-account stranger)
          (send-transaction/receipt stranger contract #:data (word->bytes 7))
          (anvil-stop-impersonating-account stranger)
          (stored-value)]

Reverting to the snapshot taken before undoes the send.

@examples[#:eval ev
          (evm-revert snapshot)
          (stored-value)]

@secref["anvil"] has the rest of anvil's methods.

See @filepath{examples/02-anvil.rkt}.

@(close-eval ev)
