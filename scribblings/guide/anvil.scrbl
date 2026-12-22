#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-anvil"]{Testing with anvil}
@(define ev (make-anvil-eval "guide-anvil"))

This chapter sets up state on a test node: a contract's code, an account's balance, a send from an
address nobody holds a key for, and a snapshot to go back to.

@racket[with-anvil] runs its body against a fresh anvil and stops it afterwards.

@examples[#:eval ev
          #:label #f
          (with-anvil ()
            (wei->string (eth-get-balance (first (eth-accounts)))))]

The other examples in this chapter run against one anvil.  Here the code
@racket[store-calldata-code] stores its call data in slot 0.

@examples[#:eval ev
          #:label #f
          (define store "0x00000000000000000000000000000000000c0de0")
          (define stranger "0x000000000000000000000000000000000000beef")
          (define store-calldata-code "0x5f355f5500")
          (define (stored-value)
            (bytes->natural (eth-get-storage-at store 0)))]

@racket[anvil-set-code] and @racket[anvil-set-balance] set an address's code and balance;
@racket[evm-snapshot] saves the chain's state.

@examples[#:eval ev
          #:label #f
          (anvil-set-code store store-calldata-code)
          (stored-value)
          (anvil-set-balance stranger (ether->wei 1))
          (define snapshot (evm-snapshot))]

Impersonated, the stranger sends 7 to @racket[store].

@examples[#:eval ev
          #:label #f
          (anvil-impersonate-account stranger)
          (receipt-succeeded?
           (send-transaction/receipt stranger store #:data (word->bytes 7)))
          (anvil-stop-impersonating-account stranger)
          (stored-value)]

Reverting to the snapshot undoes the send.

@examples[#:eval ev
          #:label #f
          (evm-revert snapshot)
          (stored-value)]

@secref["anvil"] in the Reference covers passing anvil arguments of your own and mining a block on
demand.

See @filepath{examples/02-anvil.rkt}.

@(close-eval ev)
