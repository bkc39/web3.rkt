#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-accounts"]{Accounts and Sending}
@(define ev (make-anvil-eval "guide-accounts" #:directory token-directory))

This chapter signs in Racket instead of on the node: it sends ether, calls a contract and signs
text with a key the program holds.  The examples run against a fresh anvil, as in
@secref["reading"].

@section[#:tag "guide-keys"]{A Key and Its Address}

An account is a secret key and the address that comes from it, and whoever holds the key can
spend what the account holds.  @racket[hex-string->secret-key] reads a key written as 64
hexadecimal digits.  This key is alice's, anvil's first account.  anvil publishes the keys of its
accounts, so they are for test chains only.  A key never prints its digits.

@examples[#:eval ev
          #:label #f
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          key
          (secret-key->address key)]

A signer signs for one address.  @racket[local-signer] makes one that holds a key in the program,
and prints as its address, never its key.

@examples[#:eval ev
          #:label #f
          (define alice (local-signer key))
          alice]

A program reads its own key from the environment and never from its source:

@racketblock[
(define key (hex-string->secret-key (getenv "ALICE_KEY")))]

@racket[generate-secret-key] makes a new key at random.

@section[#:tag "guide-sending"]{Sending from a Signer}

@racket[send-signed-transaction/receipt] sends from a signer.  It asks the node for what the
transaction lacks, and the signer signs it.  Then it hands the node the signed bytes and waits for
the receipt.  Here alice sends one ether to bob, anvil's second account.

@examples[#:eval ev
          #:label #f
          (define bob "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
          (define receipt
            (send-signed-transaction/receipt alice bob #:value (ether->wei 1)))
          (receipt-succeeded? receipt)
          (wei->string (eth-get-balance bob))]

The fee cap is the most a unit of gas may pay in base fee and priority fee together.  When no cap is
given, web3 sets it to twice the latest base fee plus the priority fee, so the transaction is still
accepted if the base fee rises, up to about double.

@racket[fill-transaction] gives the transaction such a send would sign, and signs and sends
nothing.  The node supplied its chain id, alice's nonce, an estimate of the transfer's gas and the
fees.  To the estimate, 21,000, web3 adds a margin of 100,000, since a transaction can need more gas
by the time it is mined.  Ethereum charges for the gas used, not for the limit, though a transaction
that halts uses all of the limit.  Alice must still hold enough to pay for the limit.
@racket[#:gas-margin] sets the margin, and 0 removes it.

@examples[#:eval ev
          #:label #f
          (define tx (fill-transaction alice bob #:value (ether->wei 1)))
          (transaction-nonce tx)
          (transaction-gas-limit tx)
          (wei->string (transaction-max-fee-per-gas tx) 'gwei)]

The receipt gives what each unit of gas cost the transfer: the base fee of its block plus the
priority fee.

@examples[#:eval ev
          #:label #f
          (wei->string (receipt-effective-gas-price receipt) 'gwei)]

A field given, such as @racket[#:gas-limit], is kept, and the node is not asked for it.  A send
from a signer always asks the node for its chain id, which must match a @racket[#:chain-id] given.

@racket[send-transaction] takes an address or a signer.  From an address, the node signs, as in
@secref["reading"]; from a signer, the signer signs.  @secref["sending"] in the Reference says where
each field the node fills comes from.

@section[#:tag "guide-fees"]{Choosing the Fees}

The node suggests the priority fee.  When it cannot, web3 averages the priority fees paid in recent
blocks and keeps the result between 1 and 1.5 gwei.

A program can choose its own fee.  @racket[eth-fee-history] gives what was paid in recent blocks,
and here the priority fee is the largest of the medians of the last five blocks.

@examples[#:eval ev
          #:label #f
          (define (recent-fee)
            (define history (eth-fee-history 5 "latest" '(50)))
            (apply max (append* (fee-history-reward history))))
          (define chosen
            (fill-transaction alice bob #:value (ether->wei 1)
                              #:max-priority-fee-per-gas (recent-fee)))
          (wei->string (transaction-max-priority-fee-per-gas chosen) 'gwei)]

The sends take the same keywords.

A legacy transaction pays one gas price instead of the two fees, and some chains take no other.  A
legacy transaction pays its whole gas price even when the base fee is far below that price, so
prefer the two fees on a chain with base fees.

@racket[current-gas-price-strategy] is a procedure that gives the gas price of every transaction the
program sends, to contracts too.  @racket[rpc-gas-price-strategy] gives the node's price, and the
strategy below pays a tenth more.

@examples[#:eval ev
          #:label #f
          (define (a-tenth-more tx)
            (quotient (* 11 (rpc-gas-price-strategy tx)) 10))
          (define legacy
            (parameterize ([current-gas-price-strategy a-tenth-more])
              (fill-transaction alice bob #:value (ether->wei 1))))
          (transaction-type legacy)
          (wei->string (transaction-gas-price legacy) 'gwei)]

@section[#:tag "guide-signer-contracts"]{Contracts from a Signer}

A signer goes wherever a contract's procedures take an account.  With @racket[current-account]
set to alice's signer, the token of @secref["guide-contracts"] is deployed and sent to, and the
signer signs every transaction.  The code expects @filepath{Token.json} beside the program, as
there.

@examples[#:eval ev
          #:label #f
          (define-contract token #:file "Token.json")
          (current-account alice)
          (define gold (token-deploy "Gold" "GLD" 1000))
          (receipt-succeeded? (token-transfer gold bob 250))
          (token-balance-of gold bob)]

The token's procedures take a transaction's fee, nonce and access list too.

@examples[#:eval ev
          #:label #f
          (define paid
            (token-transfer gold bob 250 #:max-priority-fee-per-gas (gwei->wei 2)))
          (define mined
            (eth-get-transaction-by-hash (receipt-transaction-hash paid)))
          (wei->string (transaction-info-max-priority-fee-per-gas mined) 'gwei)]

A call signs nothing: it uses the signer's address.  @filepath{examples/14-sending.rkt} deploys a
contract and sends ether from a key anvil does not hold.

@section[#:tag "guide-build-sign-send"]{Build, Sign and Send}

The sends above build a transaction, sign it and send it in one call.  Each step is also a
procedure, so a transaction can be read before it is signed, signed on another machine or sent
later.  The name of a contract's procedure that sends, followed by @racketidfont{/fill}, gives the
transaction that procedure would send.

@examples[#:eval ev
          #:label #f
          (define draft (token-transfer/fill gold bob 250))
          (transaction-nonce draft)
          (transaction-gas-limit draft)
          (token-transfer/estimate-gas gold bob 250)
          (token-balance-of gold bob)]

Nothing was sent, and the gas limit is the estimate with the margin.  The transaction
holds alice's next nonce from when it was filled.  If she sends another first, fill this one again:
once the other is mined, the node refuses this one; while the other is pending, the node refuses
this one or, when its fees are high enough, replaces the other with it.

Alice signs the transaction, and @racket[eth-send-raw-transaction] hands its bytes to the node and
returns its hash.

@examples[#:eval ev
          #:label #f
          (define signed-draft (signer-sign-transaction alice draft))
          (define draft-hash
            (eth-send-raw-transaction (signed-transaction->bytes signed-draft)))
          (receipt-succeeded? (wait-for-receipt draft-hash))
          (token-balance-of gold bob)]

@racket[wait-for-receipt] returns the receipt of a failed transaction too, so check it with
@racket[receipt-succeeded?].

A deploy has a @racketidfont{/fill} as well, and its nonce tells where the contract will be.

@examples[#:eval ev
          #:label #f
          (define silver (token-deploy/fill "Silver" "SLV" 500))
          (create-address (signer-address alice) (transaction-nonce silver))]

@section[#:tag "guide-lost-sends"]{A Send Whose Answer Was Lost}

A send can reach the node and its answer be lost on the way back.  When the connection breaks or a
gateway is busy, an HTTP provider sends the same signed transaction again, in up to five attempts,
as @secref["guide-node-retries"] describes.  It does not after a timeout, nor when the node signs.
When every attempt fails, the send does not know whether the transaction is on its way, and raises
@racket[exn:fail:web3:sent].  Once the transaction is handed to the provider, a failure raises it
unless the failure shows what became of the transaction, as the node's refusal does.  The entry of
@racket[exn:fail:web3:sent] lists the cases.

@racket[mock-provider] makes a provider from a procedure of each request's method and params.
This one never tries again: it passes each request to the node, and loses the answer to a send once
its transaction is mined.  Alice sends bob one ether through it.

@examples[#:eval ev
          #:label #f
          (define node (current-provider))
          (define (forward method params)
            (define answer (rpc-call method params #:provider node))
            (when (equal? method "eth_sendRawTransaction")
              (wait-for-receipt answer #:provider node)
              (error "the connection was lost"))
            answer)
          (define lossy (mock-provider forward))
          (define lost
            (with-handlers ([exn:fail:web3:sent? values])
              (send-signed-transaction alice bob #:value (ether->wei 1)
                                       #:provider lossy)))
          (exn:fail:web3:sent-tx-hash lost)]

A chain mines one transaction for each nonce of an account.  Calling the send again would take
alice's next nonce, so both transactions could be mined and bob would get two ether.  The
exception holds the signed transaction, and sending it again cannot pay twice.

@examples[#:eval ev
          #:label #f
          (define signed (exn:fail:web3:sent-transaction lost))
          (with-handlers ([exn:fail:web3:rpc? exn:fail:web3:rpc-rpc-message])
            (eth-send-raw-transaction (signed-transaction->bytes signed)))]

A nonce is too low once a transaction with it has been mined, and the receipt of the hash shows
that this one was.  Had the first copy arrived and not been mined yet, the node would answer that
it already has it.

@examples[#:eval ev
          #:label #f
          (receipt-succeeded?
           (eth-get-transaction-receipt (signed-transaction-hash signed)))]

When the node signs, as for a send from an address, the exception holds no transaction.  Then
take the nonce before the send and give it as @racket[#:nonce].

@racketblock[
(define nonce (eth-get-transaction-count bob "pending"))
(define (pay-alice)
  (send-transaction bob (signer-address alice) #:value (ether->wei 1)
                    #:nonce nonce))]

If @racket[(pay-alice)] raises @racket[exn:fail:web3:sent], calling it again is safe: at most one
of the two is mined.  When the exception's @racket[exn:fail:web3:sent-tx-hash] is set, look for
the receipt of that hash.

@section[#:tag "guide-nonces"]{Several Sends at Once}

A send from a signer asks the node for the account's next nonce.  Two threads that ask before either
has sent get the same one, and the node refuses the second transaction or, when its fees are high
enough, replaces the first with it.  One way out is to ask once and count by hand.

@examples[#:eval ev
          #:label #f
          (define next (eth-get-transaction-count (signer-address alice)))
          (define (pay-with-nonce nonce)
            (thread
             (lambda ()
               (send-signed-transaction/receipt alice bob #:value (ether->wei 1)
                                                #:nonce nonce))))
          (for-each thread-wait
                    (list (pay-with-nonce next) (pay-with-nonce (add1 next))))
          (- (eth-get-transaction-count (signer-address alice)) next)]

If the first of the two is refused, the second waits behind a nonce that nothing uses.
@racket[nonce-manager] does the counting.  It makes a signer from a signer, and goes wherever one
does.

@examples[#:eval ev
          #:label #f
          (define manager (nonce-manager alice))
          (current-account manager)
          (define (transfer amount)
            (thread (lambda () (token-transfer gold bob amount))))
          (define before (token-balance-of gold bob))
          (for-each thread-wait (map transfer '(1 2 3 4)))
          (- (token-balance-of gold bob) before)]

The manager reads the count from the node at its first send, and again after a send that fails, so
the send after that has a good nonce.  It does not know of transactions sent without it, so make one
manager for a key and send everything from it.

A transaction that is never mined holds up the ones after it.  The entry of @racket[nonce-manager]
says more, and when to call @racket[nonce-manager-reset!].

@section[#:tag "guide-messages"]{Messages}

A signer also signs text, which proves who wrote it.  @racket[signer-sign-message] signs it as
wallets do, and @racket[message-signed-by?] checks a signature against a message and an address.

@examples[#:eval ev
          #:label #f
          (define sig (signer-sign-message alice "hello"))
          (message-signed-by? sig "hello" (signer-address alice))
          (message-signed-by? sig "hello!" (signer-address alice))
          (recover-message-address sig "hello")]

A fixed prefix, the message's length and the message are joined, and what is signed is a 32-byte
hash of them.  No transaction's signed bytes start with that prefix, so a signed message cannot be
sent as a transaction.  Nodes and contracts take a signature as 65 bytes, which
@racket[signature->bytes] gives.

Some contracts, such as tokens with a @tt{permit} function, take a signature of a message with
named and typed fields instead of text.  @racket[typed-data] builds one,
@racket[signer-sign-typed-data] signs it as wallets do, and @racket[typed-data-signed-by?] checks a
signature against it and an address.  Such a signature can spend the signer's tokens, so read what
another program asks to have signed.  @secref["guide-permit"] signs a permit and has a token accept
it.

@section[#:tag "guide-signers"]{Other Signers}

@racket[node-signer] signs with an account the node holds, as anvil holds bob's.

@examples[#:eval ev
          #:label #f
          (define bob-signer (node-signer bob))
          (message-signed-by? (signer-sign-message bob-signer "hello") "hello" bob)]

A key held elsewhere, such as in a hardware wallet, becomes a signer through @racket[gen:signer]:
a structure that gives its address and signs a 32-byte hash.  What any signer returns is
checked.  This one claims bob's address but signs with alice's key, and is refused.

@examples[#:eval ev
          #:label #f
          (struct remote (address sign)
            #:methods gen:signer
            [(define (signer-address r) (remote-address r))
             (define (signer-sign-digest r digest) ((remote-sign r) digest))])
          (define impostor
            (remote bob (lambda (digest) (sign-digest key digest))))
          (with-handlers ([exn:fail:web3:signer? exn:fail:web3:signer-reason])
            (signer-sign-message impostor "hello"))]

@filepath{examples/13-signers.rkt} signs with a key and with an account the node holds.

@(close-eval ev)
