#lang scribble/manual
@(require "../utils.rkt")

@(define address-eval (make-base-eval '(require web3/address)))

@title[#:tag "addresses"]{Addresses}

@defmodule[web3/address]

@guide-introduction["guide-addresses"]

@defproc[(address? [v any/c]) boolean?]{
Whether @racket[v] is an address: @racket["0x"] and 40 hex digits, all lowercase, all uppercase,
or in mixed case matching their @hyperlink["https://eips.ethereum.org/EIPS/eip-55"]{EIP-55}
checksum.  Every procedure that takes an address takes an @racket[address?].

@examples[#:eval address-eval
          (address? "0x5aaeb6053f3e94c9b9a09f33669435e7ef1beaed")
          (address? "0x5AAEB6053F3E94C9B9A09F33669435E7EF1BEAED")
          (address? "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed")
          (address? "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAeD")]}

@defproc[(address->checksum-string [address address?]) string?]{
The @hyperlink["https://eips.ethereum.org/EIPS/eip-55"]{EIP-55} form of @racket[address].

@examples[#:eval address-eval
          (address->checksum-string "0x5aaeb6053f3e94c9b9a09f33669435e7ef1beaed")]}

@defproc[(checksum-address? [v any/c]) boolean?]{
Whether @racket[v] is an address string in its EIP-55 form.

@examples[#:eval address-eval
          (checksum-address? "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed")
          (checksum-address? "0x5aaeb6053f3e94c9b9a09f33669435e7ef1beaed")]}

@deftogether[(@defproc[(address->bytes [address address?]) bytes?]
              @defproc[(bytes->address
                        [address-bytes (and/c bytes? (property/c bytes-length (=/c 20)))])
                       checksum-address?])]{
An address as its 20 bytes, and 20 bytes as an address in its EIP-55 form.

@examples[#:eval address-eval
          (address->bytes "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed")
          (bytes->address (make-bytes 20 255))]}

@deftogether[(@defproc[(address->integer [address address?]) exact-nonnegative-integer?]
              @defproc[(integer->address [number (integer-in 0 (sub1 (expt 2 160)))])
                       checksum-address?])]{
An address as the number its 20 bytes are in big-endian order, and such a number as an address in
its EIP-55 form.

@examples[#:eval address-eval
          (address->integer "0x000000000000000000000000000000000000002A")
          (integer->address 1)
          (eval:error (integer->address (expt 2 160)))]}
