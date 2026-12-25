#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "accounts"]{Accounts and Signatures}

@defmodule[web3/account]

@guide-introduction["guide-keys"]

Secret keys, their addresses, and signatures of 32-byte digests, messages and typed data,
computed locally with @racketmodname[libsecp256k1], which reads keys from bytes and integers.  No
procedure here shows an argument in an error.

Re-exports @racket[secret-key?], @racket[generate-secret-key], @racket[secret-key->public-key],
@racket[public-key?] and @racket[secp256k1-order] from @racketmodname[libsecp256k1].

@section[#:tag "account-keys"]{Keys and Addresses}

@defproc[(hex-string->secret-key [s (and/c string? #px"^(?:0[xX])?[0-9a-fA-F]{64}$")])
         secret-key?]{
Reads a secret key written as 64 hexadecimal digits, with or without @racket["0x"].
Surrounding whitespace is not removed.  Raises @racket[exn:fail:web3:key] when the digits are
zero or not less than @racket[secp256k1-order].  The key below is the published key of anvil's
first account, for test chains only.

@examples[#:eval account-eval
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          (secret-key->address key)
          (secret-key->address
           (hex-string->secret-key
            "0000000000000000000000000000000000000000000000000000000000000001"))
          (eval:error (hex-string->secret-key (make-string 64 #\0)))]}

@defproc[(secret-key->address [key secret-key?]) checksum-address?]{
The address of the account @racket[key] signs for, in its EIP-55 form.}

@defproc[(public-key->address [key public-key?]) checksum-address?]{
The address of the account whose public key is @racket[key]: the last 20 bytes of the
Keccak-256 hash of the key's 64-byte uncompressed point.

@examples[#:eval account-eval
          (public-key->address (secret-key->public-key key))]}

@section[#:tag "account-signatures"]{Signatures}

@defstruct*[signature ([r (integer-in 1 (sub1 secp256k1-order))]
                       [s (integer-in 1 (sub1 secp256k1-order))]
                       [y-parity (or/c 0 1)])]{
An ECDSA signature as Ethereum uses it.  @racket[y-parity] is the parity of the @italic{y}
coordinate of the curve point whose @italic{x} is @racket[r]; it picks out the signer.

The structure is opaque.  Two signatures are @racket[equal?] when their fields are.}

@defproc[(sign-digest [key secret-key?]
                      [digest digest/c])
         signature?]{
Signs @racket[digest] as given, without hashing it.  The nonce is derived from the key and the
digest (RFC 6979), so the same arguments always give the same signature, and @racket[s] is at
most half of @racket[secp256k1-order].

@examples[#:eval account-eval
          (define digest (keccak256 #"hello"))
          (define sig (sign-digest key digest))
          (recover-address sig digest)]}

@defproc[(recover-address [sig signature?]
                          [digest digest/c])
         (or/c #f checksum-address?)]{
The address whose key signed @racket[digest] to give @racket[sig], as the @tt{ecrecover}
precompile computes it, or @racket[#f] when there is none.  Almost every signature recovers
some address, so compare the result with the address expected.  A high @racket[s] is accepted,
as by @tt{ecrecover}; see @racket[signature-low-s?].

@examples[#:eval account-eval
          (define high (signature (signature-r sig)
                                  (- secp256k1-order (signature-s sig))
                                  (- 1 (signature-y-parity sig))))
          (signature-low-s? high)
          (recover-address high digest)]}

@defproc[(signature-low-s? [sig signature?]) boolean?]{
Whether @racket[sig]'s @racket[s] is at most half of @racket[secp256k1-order].  Transactions
require it (EIP-2).}

@defproc[(signature-v [sig signature?]) (or/c 27 28)]{
27 plus @racket[sig]'s y-parity: the @italic{v} of @tt{ecrecover} and of
@racket[signature->bytes].}

@defproc[(signature->bytes [sig signature?])
         (and/c bytes? (property/c bytes-length (=/c 65)))]{
@racket[r] and @racket[s] as 32 big-endian bytes each, then @racket[(signature-v sig)].}

@defproc[(bytes->signature [bs (and/c bytes? (property/c bytes-length (=/c 65)))])
         signature?]{
Reads a signature written as by @racket[signature->bytes].  The last byte may also be the
y-parity itself, 0 or 1.  Raises @racket[exn:fail:web3:signature] for any other last byte, or
when @racket[r] or @racket[s] is zero or not less than @racket[secp256k1-order].

@examples[#:eval account-eval
          (define bs (signature->bytes sig))
          (equal? (bytes->signature (bytes-append (subbytes bs 0 64) (bytes 0)))
                  sig)
          (eval:error (bytes->signature (bytes-append (subbytes bs 0 64) (bytes 37))))]}

@section[#:tag "account-messages"]{Messages}

@defproc[(hash-message [message (or/c bytes? string?)]) digest/c]{
The @hyperlink["https://eips.ethereum.org/EIPS/eip-191"]{EIP-191} digest of @racket[message]
as a personal message (version @racket[#x45]): the Keccak-256 hash of the byte @racket[#x19],
@racket["Ethereum Signed Message:\n"], the length of @racket[message] in bytes written in decimal,
and @racket[message].  A string is hashed as its UTF-8 bytes and never read as hexadecimal.

@examples[#:eval account-eval
          (bytes->hex-string (hash-message "hello"))
          (equal? (hash-message "héllo")
                  (hash-message (string->bytes/utf-8 "héllo")))
          (equal? (hash-message "0xdeadbeef")
                  (hash-message (bytes #xde #xad #xbe #xef)))]}

@defproc[(sign-message [key secret-key?] [message (or/c bytes? string?)]) signature?]{
@racket[(sign-digest key (hash-message message))]: what wallets sign for @tt{personal_sign}.
No error shows @racket[key].}

@defproc[(recover-message-address [sig signature?] [message (or/c bytes? string?)])
         (or/c #f checksum-address?)]{
@racket[(recover-address sig (hash-message message))].}

@defproc[(message-signed-by? [sig signature?] [message (or/c bytes? string?)]
                             [address address?])
         boolean?]{
Whether @racket[sig] is @racket[address]'s signature of @racket[message].  A high @racket[s] is
accepted, as by @racket[recover-address].

@examples[#:eval account-eval
          (message-signed-by? (sign-message key "hello") "hello"
                              "0xf39fd6e51aad88f6f4ce6ab8827279cfffb92266")]}

@section[#:tag "account-typed-data"]{Signing Typed Data}

@defproc[(sign-typed-data [key secret-key?] [data typed-data?]) signature?]{
@racket[(sign-digest key (hash-typed-data data))]: what wallets sign for
@tt{eth_signTypedData_v4}.  The JSON of a wallet's request is read with
@racket[jsexpr->typed-data].

Whatever @racket[data] says is signed, and a signature can be worth all of an account's tokens.
Look at its @racket[typed-data-domain], its @racket[typed-data-primary-type] and its
@racket[typed-data-message] when another program wrote it.  In particular its
@racketresult[chainId], which wallets compare with the chain in use, is not compared with
anything here.

@examples[#:eval account-eval
          (define vote
            (typed-data '((Vote [id uint256] [support bool]))
                        'Vote
                        (hash 'name "Board" 'chainId 1)
                        (hash 'id 42 'support #t)))
          (define vote-sig (sign-typed-data key vote))
          (recover-typed-data-address vote-sig vote)]}

@defproc[(recover-typed-data-address [sig signature?] [data typed-data?])
         (or/c #f checksum-address?)]{
@racket[(recover-address sig (hash-typed-data data))].}

@defproc[(typed-data-signed-by? [sig signature?] [data typed-data?] [address address?])
         boolean?]{
Whether @racket[sig] is @racket[address]'s signature of @racket[data].  A high @racket[s] is
accepted, as by @racket[recover-address]; many contracts refuse one.

@examples[#:eval account-eval
          (define alice "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
          (typed-data-signed-by? vote-sig vote alice)
          (define other-vote
            (typed-data (typed-data-types vote)
                        'Vote
                        (typed-data-domain vote)
                        (hash 'id 42 'support #f)))
          (typed-data-signed-by? vote-sig other-vote alice)]}

@section[#:tag "account-errors"]{Errors}

@defstruct*[(exn:fail:web3:key exn:fail:web3) ()]{
Raised for a secret key that is zero or not less than @racket[secp256k1-order].}

@defstruct*[(exn:fail:web3:signature exn:fail:web3) ()]{
Raised for bytes that do not encode a signature, by @racket[sign-digest] for a signature
whose recovery id Ethereum cannot encode, by @racket[signed-transaction], and by
@racket[signer-sign-message] and @racket[signer-sign-typed-data] for a node's signature bytes.}
