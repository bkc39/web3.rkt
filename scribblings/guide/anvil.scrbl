#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-anvil"]{Testing with anvil}

@racket[with-anvil] runs its body against a fresh anvil and stops it afterwards; its accounts
start with 10000 ether each.  anvil's own methods set up state directly: the code and balance of
any address, its storage, sends from an address whose key nobody holds, and snapshots of the
whole chain to go back to.

Here the code @racket[store-calldata-code] stores its call data in slot 0.

@racketblock[
(define contract "0x00000000000000000000000000000000000c0de0")
(define stranger "0x000000000000000000000000000000000000beef")
(define store-calldata-code "0x5f355f5500")

(define (stored-value)
  (bytes->natural (eth-get-storage-at contract 0)))]

The stranger, funded and impersonated, sends 7 to the contract, which stores it; reverting to the
snapshot taken before undoes the send, and slot 0 holds 0 again.

@racketblock[
(with-anvil ()
  (anvil-set-code contract store-calldata-code)
  (anvil-set-balance stranger (ether->wei 1))
  (define snapshot (evm-snapshot))
  (anvil-impersonate-account stranger)
  (define receipt (send-transaction/receipt stranger contract #:data (word->bytes 7)))
  (anvil-stop-impersonating-account stranger)
  (printf "sent from ~a, stored ~a\n" (receipt-from receipt) (stored-value))
  (evm-revert snapshot)
  (printf "reverted, stored ~a\n" (stored-value)))]

@secref["Local_Nodes_with_anvil"] has the rest of anvil's methods.

See @filepath{examples/02-anvil.rkt}.
