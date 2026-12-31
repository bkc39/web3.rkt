#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "signers"]{Signers}

@defmodule[web3/signer]

@guide-introduction["guide-keys"]

Signing for an address without knowing how.  What every signer returns is checked: a signature
has a low @racket[s] and recovers the signer's address, and a signed transaction is the one asked
for.  No procedure here shows an argument in an error.

@defproc[(signer? [v any/c]) boolean?]{
Whether @racket[v] is an instance of a structure implementing @racket[gen:signer].}

@defproc[(signer-address [signer signer?]) checksum-address?]{
The address @racket[signer] signs for, respelled in its EIP-55 checksum whatever the case of the
address its method returns.}

@defproc[(signer-sign-digest [signer signer?] [digest digest/c]) signature?]{
@racket[digest] signed as given.  Raises @racket[exn:fail:web3:signer] for a signer that signs no
digests, such as a node signer.}

@defproc[(signer-sign-message [signer signer?] [message (or/c bytes? string?)]) signature?]{
@racket[message] signed as an EIP-191 personal message; see @racket[hash-message].}

@defproc[(signer-sign-transaction [signer signer?] [tx transaction?]) signed-transaction?]{
@racket[tx] signed by @racket[signer].}

@defproc[(signer-sign-typed-data [signer signer?] [data typed-data?]) signature?]{
@racket[data] signed as wallets sign typed data, EIP-712; see @racket[sign-typed-data].}

@section[#:tag "signer-local"]{Local Signers}

@defproc[(local-signer [key secret-key?]) local-signer?]{
A signer holding @racket[key].  It signs as @racket[sign-digest], @racket[sign-message],
@racket[sign-transaction] and @racket[sign-typed-data] do, and prints as its address.  The key
below is the published key of anvil's first account, for test chains only.

@examples[#:eval signer-eval
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          (define signer (local-signer key))
          signer
          (equal? (signer-sign-message signer "hello") (sign-message key "hello"))]}

@defproc[(local-signer? [v any/c]) boolean?]{
Whether @racket[v] is a signer made by @racket[local-signer].}

@section[#:tag "signer-node"]{Node Signers}

@defproc[(node-signer [address address?]
                      [#:provider provider (or/c #f provider?) #f])
         node-signer?]{
A signer for an account the node behind @racket[provider], or @racket[(current-provider)] when it
is @racket[#f], holds: messages through @racket[eth-sign], transactions through
@racket[eth-sign-transaction], typed data through @racket[eth-sign-typed-data-v4].  It sends
nothing until it signs, and cannot sign a digest.  The node's errors, such as for an account it
does not hold, raise @racket[exn:fail:web3:rpc].

A node computes the digest of typed data itself.  A signature of another digest than
@racket[hash-typed-data]'s raises @racket[exn:fail:web3:signer], with the reason
@racket['wrong-signer].  Anvil signs another digest when @racketresult[EIP712Domain] is declared in
another order than the EIP's; a @racket[local-signer] signs such typed data.

@examples[#:eval signer-eval
          (define node-account
            (node-signer "0xf39fd6e51aad88f6f4ce6ab8827279cfffb92266"))
          node-account
          (eval:error (signer-sign-digest node-account (hash-message "hello")))]}

@defproc[(node-signer? [v any/c]) boolean?]{
Whether @racket[v] is a signer made by @racket[node-signer].}

@section[#:tag "signer-nonces"]{Nonce Managers}

@defproc[(nonce-manager [signer signer?]) nonce-manager?]{
A signer that signs as @racket[signer] does and counts the nonces its sends use, so that sends from
several threads at once each get their own.  Give it to a send, to @racket[current-account] or to
@racket[#:from] in place of @racket[signer].

The first send reads the count from @tt{eth_getTransactionCount} of @racket["pending"], and each one
after it takes the next nonce without asking.  The manager asks again after a send given another
nonce than the next, and until the count is past the highest nonce it has sent; a reset does not
change that.

A manager's sends to one provider go one at a time, from taking the nonce, through signing and any
further attempts of the provider, until the node answers with the hash.  Estimating, asking for
fees and waiting for a receipt hold up no other send.

A send that ends without its hash is not made again with another nonce, and raises what it would
raise from @racket[signer].  The next send reads the count again, and takes the higher of the
node's count and the manager's own next nonce.  So a refused send leaves no gap, and after
@tt{nonce too low} the next send has a good nonce.  After @racket[exn:fail:web3:sent] the next send
may have the lost transaction's nonce, if the node says it is free; at most one of the two is
mined.

A send given @racket[#:nonce] uses it, and the manager's count moves only when it is the next one.
A nonce above the count whose send gave a hash is not given out again.  Its transaction waits at the
node until the nonces before it are sent, and if the node drops it, later sends wait behind it until
@racket[nonce-manager-reset!].

@racket[fill-transaction] and the other fills give the next nonce and do not take it, and the send
after a fill reads the count again.

A manager counts for each provider, by its identity, and for each chain id the provider gives.  Use
one manager for a key, through one provider.  Another manager, another program or the key's own
signer may take the same nonce.  The node then refuses one of the two transactions, or replaces a
pending one with one whose fees are high enough.  A manager is for the threads of one place.

While a send is under way, its signer and its provider must not send from the same manager.  In the
same thread that raises @racket[exn:fail:web3]; from another thread that the first waits for, both
wait for ever.  A send left by a continuation jump cannot be entered again: that raises
@racket[exn:fail:web3], or @racket[exn:fail:web3:sent] when its transaction may have been sent.

A transaction that is never mined holds up every later one; @racket[modify-transaction] and
@racket[replace-transaction] take the manager and send another in its place, which leaves the next
nonce as it was.  One that the node drops holds them up until @racket[nonce-manager-reset!].

A send from an address leaves the nonce to the node.  To manage an account the node holds, make the
manager from a @racket[node-signer].

@examples[#:eval signer-eval
          (define manager (nonce-manager signer))
          manager
          (define node
            (mock-provider
             (hash "eth_chainId" "0x7a69"
                   "eth_getTransactionCount" "0x5"
                   "eth_sendRawTransaction"
                   (match-lambda
                     [(list raw)
                      (signed-transaction-hash
                       (bytes->signed-transaction (hex-string->bytes raw)))]))))
          (define (pay)
            (send-transaction manager "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"
                              #:gas-limit 21000 #:max-fee-per-gas (gwei->wei 2)
                              #:max-priority-fee-per-gas (gwei->wei 1)
                              #:provider node))
          (pay)
          (pay)
          (map car (mock-provider-calls node))
          (nonce-manager-nonce manager #:provider node)]}

@defproc[(nonce-manager? [v any/c]) boolean?]{
Whether @racket[v] is a signer made by @racket[nonce-manager].}

@defproc[(nonce-manager-nonce [manager nonce-manager?]
                              [#:provider provider (or/c #f provider?) (current-provider)])
         uint64/c]{
The nonce the next send through @racket[provider] would use, after any send under way.  The nonce is
not taken, and the next send reads the count again, as after a fill.}

@defproc[(nonce-manager-reset! [manager nonce-manager?]) void?]{
Forgets every count, after the sends under way, so that the next send takes the node's count even
when it is lower.  Use it when the node has gone back: it dropped pending transactions, or a
development chain was reset or taken back with @racket[evm-revert].}

@section[#:tag "signer-writing"]{Writing a Signer}

@defthing[gen:signer any/c]{
A generic interface.  An implementation defines @racket[signer-address] and at least one of
@racket[signer-sign-digest], @racket[signer-sign-message], @racket[signer-sign-transaction] and
@racket[signer-sign-typed-data]; messages, transactions and typed data are signed through
@racket[signer-sign-digest] when their own method is not defined.  A method receives a fresh
mutable copy of the digest or of the message's bytes; changing it changes neither the caller's
bytes nor what the result is checked against.  Typed data is immutable, and a method receives it as
it is.

@examples[#:eval signer-eval
          (struct liar (key)
            #:methods gen:signer
            [(define (signer-address l)
               "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
             (define (signer-sign-digest l digest)
               (sign-digest (liar-key l) digest))])
          (eval:error (signer-sign-message (liar key) "hello"))]}

@section[#:tag "signer-errors"]{Errors}

@defstruct*[(exn:fail:web3:signer exn:fail:web3)
            ([reason (or/c 'unsupported 'malformed 'wrong-signer 'wrong-transaction 'high-s)])]{
A signer that cannot do what was asked, or that returned something other than a low-@racket[s]
signature by its address of what was asked.}
