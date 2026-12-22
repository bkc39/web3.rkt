#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "transactions"]{Transactions}

@defmodule[web3/transaction]

@guide-introduction["guide-transactions"]

Legacy (with and without @hyperlink["https://eips.ethereum.org/EIPS/eip-155"]{EIP-155}),
@hyperlink["https://eips.ethereum.org/EIPS/eip-2930"]{EIP-2930} and
@hyperlink["https://eips.ethereum.org/EIPS/eip-1559"]{EIP-1559} transactions: built from their
fields, signed, written as the raw bytes nodes take, and read back.  Values are immutable.
Addresses are returned in their EIP-55 form, and an address given is an @racket[address?].

@section[#:tag "transaction-building"]{Building Transactions}

@deftogether[(@defthing[uint64/c flat-contract?]
              @defthing[uint256/c flat-contract?])]{
Integers from 0 below 2@superscript{64} and below 2@superscript{256}: the ranges of a
transaction's quantities.}

@defproc[(legacy-transaction [#:chain-id chain-id (or/c #f uint64/c)]
                             [#:nonce nonce uint64/c]
                             [#:gas-price gas-price uint256/c]
                             [#:gas-limit gas-limit uint64/c]
                             [#:to to (or/c #f address?)]
                             [#:value value uint256/c 0]
                             [#:data data bytes? #""])
         legacy-transaction?]{
A transaction of type 0.  @racket[to] is @racket[#f] for a contract creation.  @racket[chain-id]
is @racket[#f] for a transaction signed without replay protection, valid on every chain.

@examples[#:eval transaction-eval
          (define eip-155
            (legacy-transaction #:chain-id 1
                                #:nonce 9
                                #:gas-price (gwei->wei 20)
                                #:gas-limit 21000
                                #:to "0x3535353535353535353535353535353535353535"
                                #:value (ether->wei 1)))
          eip-155]}

@defproc[(eip2930-transaction [#:chain-id chain-id uint64/c]
                              [#:nonce nonce uint64/c]
                              [#:gas-price gas-price uint256/c]
                              [#:gas-limit gas-limit uint64/c]
                              [#:to to (or/c #f address?)]
                              [#:value value uint256/c 0]
                              [#:data data bytes? #""]
                              [#:access-list access-list access-list/c '()])
         eip2930-transaction?]{
A transaction of type 1, with an access list: the accounts and storage keys it will touch.}

@defproc[(eip1559-transaction [#:chain-id chain-id uint64/c]
                              [#:nonce nonce uint64/c]
                              [#:max-priority-fee-per-gas max-priority-fee-per-gas uint256/c]
                              [#:max-fee-per-gas max-fee-per-gas uint256/c]
                              [#:gas-limit gas-limit uint64/c]
                              [#:to to (or/c #f address?)]
                              [#:value value uint256/c 0]
                              [#:data data bytes? #""]
                              [#:access-list access-list access-list/c '()])
         eip1559-transaction?]{
A transaction of type 2, which pays at most @racket[max-fee-per-gas] per unit of gas, including at
most @racket[max-priority-fee-per-gas] to the block's producer.  The priority fee may not exceed
the maximum.

@examples[#:eval transaction-eval
          (eval:error (eip1559-transaction #:chain-id 1 #:nonce 0
                                           #:max-priority-fee-per-gas 2 #:max-fee-per-gas 1
                                           #:gas-limit 21000 #:to #f))]}

@defthing[access-list/c flat-contract?]{
Lists whose elements are an address followed by 32-byte storage keys, such as
@racket[(list (list "0x70997970C51812dc3A010C7d01b50e0d17dc79C8" (make-bytes 32 0)))].}

@deftogether[(@defproc[(transaction? [v any/c]) boolean?]
              @defproc[(legacy-transaction? [v any/c]) boolean?]
              @defproc[(eip2930-transaction? [v any/c]) boolean?]
              @defproc[(eip1559-transaction? [v any/c]) boolean?])]{
Whether @racket[v] is an unsigned transaction, or one of each kind.  A signed transaction is not
a @racket[transaction?].}

@deftogether[(@defproc[(transaction-type [tx transaction?]) (or/c 0 1 2)]
              @defproc[(transaction-chain-id [tx transaction?]) (or/c #f uint64/c)]
              @defproc[(transaction-nonce [tx transaction?]) uint64/c]
              @defproc[(transaction-gas-price
                        [tx (or/c legacy-transaction? eip2930-transaction?)])
                       uint256/c]
              @defproc[(transaction-max-priority-fee-per-gas [tx eip1559-transaction?])
                       uint256/c]
              @defproc[(transaction-max-fee-per-gas [tx eip1559-transaction?]) uint256/c]
              @defproc[(transaction-gas-limit [tx transaction?]) uint64/c]
              @defproc[(transaction-to [tx transaction?]) (or/c #f checksum-address?)]
              @defproc[(transaction-value [tx transaction?]) uint256/c]
              @defproc[(transaction-data [tx transaction?]) (and/c bytes? immutable?)]
              @defproc[(transaction-access-list
                        [tx (or/c eip2930-transaction? eip1559-transaction?)])
                       access-list/c])]{
The fields.  @racket[transaction-gas-price] applies to types 0 and 1, the two fee accessors to
type 2, and @racket[transaction-access-list] to types 1 and 2.

@examples[#:eval transaction-eval
          (transaction-to eip-155)
          (transaction-chain-id eip-155)]}

@section[#:tag "transaction-gas"]{Gas Before Execution}

@defproc[(intrinsic-gas [data bytes?]
                        [#:creation? creation? boolean? #f]
                        [#:access-list access-list access-list/c '()])
         exact-nonnegative-integer?]{
The gas a transaction with @racket[data] pays before any code runs: 21000; 4 for each zero byte of
@racket[data] and 16 for each other byte
(@hyperlink["https://eips.ethereum.org/EIPS/eip-2028"]{EIP-2028}); for a contract creation, 32000
more and 2 for each 32-byte word of @racket[data], rounded up
(@hyperlink["https://eips.ethereum.org/EIPS/eip-3860"]{EIP-3860}, from Shanghai); and 2400 for each
address of @racket[access-list] and 1900 for each of its storage keys
(@hyperlink["https://eips.ethereum.org/EIPS/eip-2930"]{EIP-2930}).  The per-byte figures are
Istanbul's and the per-word charge Shanghai's, so the count is right from Shanghai on; blob gas
and EIP-7702 authorizations are not counted.

@examples[#:eval transaction-eval
          (intrinsic-gas #"")
          (intrinsic-gas (bytes 0 1 2 3))
          (intrinsic-gas (make-bytes 33 1) #:creation? #t)
          (intrinsic-gas #"" #:access-list
                         (list (list "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"
                                     (make-bytes 32 0))))]}

@defproc[(floor-gas [data bytes?]) exact-nonnegative-integer?]{
The least gas a transaction with @racket[data] uses from Prague on
(@hyperlink["https://eips.ethereum.org/EIPS/eip-7623"]{EIP-7623}): 21000 and 10 for each token of
@racket[data], a zero byte being one token and any other byte four.  A transaction that would use
less pays this.

@examples[#:eval transaction-eval
          (floor-gas (bytes 0 1 2 3))
          (max (intrinsic-gas (bytes 0 1 2 3)) (floor-gas (bytes 0 1 2 3)))]}

@section[#:tag "transaction-signing"]{Signing}

@defproc[(transaction->bytes [tx transaction?]) bytes?]{
The bytes a signature of @racket[tx] covers: the EIP-2718 type byte and the RLP of the fields.
Type 0 has no type byte, and its fields are followed by the chain id and two zeros (EIP-155), or,
without a chain id, by nothing.

@examples[#:eval transaction-eval
          (bytes->hex-string (transaction->bytes eip-155))
          (bytes->hex-string
           (transaction->bytes
            (legacy-transaction #:chain-id #f #:nonce 9 #:gas-price (gwei->wei 20)
                                #:gas-limit 21000 #:to #f)))]}

@defproc[(transaction-signing-hash [tx transaction?]) digest/c]{
The Keccak-256 hash of @racket[(transaction->bytes tx)], the digest a signer signs.

@examples[#:eval transaction-eval
          (bytes->hex-string (transaction-signing-hash eip-155))]}

@defproc[(sign-transaction [key secret-key?] [tx transaction?]) signed-transaction?]{
@racket[tx] signed with @racket[key].  The signature's @racket[s] is always low (EIP-2) and the
same arguments always give the same bytes.  No error shows @racket[key].  The key below is the
published one of EIP-155's example, for tests only.

@examples[#:eval transaction-eval
          (define eip-155-key
            (hex-string->secret-key
             "0x4646464646464646464646464646464646464646464646464646464646464646"))
          (define eip-155-signed (sign-transaction eip-155-key eip-155))
          (signed-transaction-hash eip-155-signed)]}

@defproc[(signed-transaction [tx transaction?] [sig signature?]) signed-transaction?]{
@racket[tx] with a signature made elsewhere of @racket[(transaction-signing-hash tx)].  Raises
@racket[exn:fail:web3:signature] when @racket[sig]'s @racket[s] is high or it recovers no address.
Also a match pattern, @racket[(signed-transaction tx sig)].

@examples[#:eval transaction-eval
          (define eip-155-signature
            (sign-digest eip-155-key (transaction-signing-hash eip-155)))
          (equal? (signed-transaction eip-155 eip-155-signature) eip-155-signed)]}

@defproc[(signed-transaction? [v any/c]) boolean?]{
Whether @racket[v] is a signed transaction.}

@deftogether[(@defproc[(signed-transaction-transaction [stx signed-transaction?]) transaction?]
              @defproc[(signed-transaction-signature [stx signed-transaction?]) signature?]
              @defproc[(signed-transaction-sender [stx signed-transaction?]) checksum-address?]
              @defproc[(signed-transaction-hash [stx signed-transaction?])
                       #,hash-string-contract])]{
The transaction, its signature, the address that signed it, and its hash: the Keccak-256 hash of
its raw bytes, which identifies it to a node.}

@section[#:tag "transaction-raw"]{Raw Transactions}

@defproc[(signed-transaction->bytes [stx signed-transaction?]) bytes?]{
The raw bytes nodes take, a fresh byte string.}

@defproc[(bytes->signed-transaction [bs bytes?]) signed-transaction?]{
The signed transaction @racket[bs] encodes.  @racket[bs] is untrusted: it must be exactly one
canonical encoding of a type 0, 1 or 2 transaction whose fields are in range, whose @racket[s] is
low (EIP-2), and whose signature recovers a sender.  The first byte is read first: one that is
neither a type nor the start of an RLP list raises @racket[exn:fail:web3:raw-transaction] with
reason @racket['type].  After it, RLP that is not canonical raises @racket[exn:fail:web3:rlp], and
anything else @racket[exn:fail:web3:raw-transaction].

@examples[#:eval transaction-eval
          (define raw (signed-transaction->bytes eip-155-signed))
          (signed-transaction-sender (bytes->signed-transaction raw))
          (eval:error (bytes->signed-transaction (bytes)))
          (eval:error (bytes->signed-transaction (bytes #xb8)))
          (eval:error (bytes->signed-transaction (subbytes raw 0 100)))]}

@defstruct*[(exn:fail:web3:raw-transaction exn:fail:web3)
            ([field (or/c #f 'chain-id 'nonce 'gas-price 'max-priority-fee-per-gas
                          'max-fee-per-gas 'gas-limit 'to 'value 'data 'access-list
                          'v 'y-parity 'r 's)]
             [reason (or/c 'type 'shape 'leading-zero 'range 'length 'high-s 'no-sender)])]{
Raw bytes that are not a signed transaction, other than RLP that is not canonical.
@racket[field] names the field at fault, or is @racket[#f] when the fault is the whole
transaction's.}

@section[#:tag "transaction-json"]{Transactions as JSON}

@defproc[(transaction->jsexpr [tx transaction?] [#:from from address?]) hash?]{
@racket[tx] as the transaction object nodes take for @tt{eth_signTransaction} and
@tt{eth_sendTransaction}, sent from @racket[from]: a @racket[jsexpr?] whose numbers are hex
strings.  Every field is given: @racket['type],
@racket['nonce], @racket['gas], the fee fields of its type, @racket['value], @racket['data],
@racket['chainId] and, for types 1 and 2, @racket['accessList].  @racket['to] is left out for a
contract creation, and @racket['chainId] for a legacy transaction without one.

@examples[#:eval transaction-eval
          (transaction->jsexpr eip-155
                               #:from "0x9d8A62f656a8d1615C1294fd71e9CFb3E4855A4F")]}
