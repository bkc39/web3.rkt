#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-accounts"]{Accounts and Sending}
@(define ev (make-anvil-eval "guide-accounts" #:directory token-directory))

This chapter signs in Racket: it sends ether and calls a contract with a key the node does not
need.  The examples run against a fresh anvil, as in @secref["reading"].

@section[#:tag "guide-keys"]{A Key and Its Address}

An account is a secret key, and whoever holds the key spends what the account holds.  The
account's address comes from the key.  anvil publishes the keys of its accounts, so this one,
alice's, is known to everyone and is for test chains only.  @racket[hex-string->secret-key] reads
a key written as 64 hexadecimal digits.  A key never prints its digits.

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

@racket[generate-secret-key] makes a new key at random.  @filepath{examples/09-accounts.rkt} makes
one and signs with it.

@section[#:tag "guide-sending"]{Sending from a Signer}

@racket[send-signed-transaction/receipt] sends from a signer.  It asks the node for what the
transaction lacks, signs it here, hands the node the signed bytes and waits for the receipt.  Here
alice sends one ether to bob, anvil's second account.

@examples[#:eval ev
          #:label #f
          (define bob "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
          (define receipt
            (send-signed-transaction/receipt alice bob #:value (ether->wei 1)))
          (receipt-succeeded? receipt)
          (wei->string (eth-get-balance bob))]

@racket[fill-transaction] gives the transaction such a send would sign, and signs and sends
nothing.  The node supplied its chain id, alice's nonce, which counts the transactions alice has
sent, an estimate of the gas the transfer uses, and the fees.

@examples[#:eval ev
          #:label #f
          (define tx (fill-transaction alice bob #:value (ether->wei 1)))
          (transaction-nonce tx)
          (transaction-gas-limit tx)
          (wei->string (transaction-max-fee-per-gas tx) 'gwei)]

Each unit of gas pays the base fee, which the chain sets for each block from how full blocks are,
and the priority fee, which goes to whoever makes the block, together never more than the fee cap.
The cap here is twice the latest base fee plus the priority fee, so the transaction is still
accepted if the base fee rises.  The receipt gives what the transfer paid per unit of gas.

@examples[#:eval ev
          #:label #f
          (wei->string (receipt-effective-gas-price receipt) 'gwei)]

A field given, such as @racket[#:gas-limit], is kept, and the node is not asked for it.  The node
is always asked for its chain id, which must match a @racket[#:chain-id] given.
@racket[send-transaction] takes an address or a signer: from an address, the node signs, as in
@secref["reading"]; from a signer, the transaction is signed here.

@section[#:tag "guide-signer-contracts"]{Contracts from a Signer}

A signer goes wherever a contract's procedures take an account.  With @racket[current-account]
set to alice's signer, the token of @secref["guide-contracts"] is deployed and sent to, and every
transaction is signed here.  The code expects @filepath{Token.json} beside the program, as there.

@examples[#:eval ev
          #:label #f
          (define-contract token #:file "Token.json")
          (current-account alice)
          (define gold (token-deploy "Gold" "GLD" 1000))
          (receipt-succeeded? (token-transfer gold bob 250))
          (token-balance-of gold bob)]

A call signs nothing: it uses the signer's address.  @filepath{examples/14-sending.rkt} deploys a
contract and sends ether from a key anvil does not hold.

@section[#:tag "guide-lost-sends"]{A Send Whose Answer Was Lost}

A send can reach the node and its answer be lost on the way back.  Then the send raises
@racket[exn:fail:web3:sent]: the transaction may be on its way, or may not.  Once the transaction
is handed to the provider, every failure is raised this way but those that show it was not sent,
such as the node's refusal or a connection that never opened.

@racket[mock-provider] makes a provider from a procedure of each request's method and params.
This one passes every request to the node, and loses the answer to a send once its transaction
is mined.

@examples[#:eval ev
          #:label #f
          (define node (current-provider))
          (define (forward method params)
            (define answer (rpc-call method params #:provider node))
            (when (equal? method "eth_sendRawTransaction")
              (wait-for-receipt answer #:provider node)
              (error "the connection was lost"))
            answer)
          (define lossy (mock-provider forward))]

Alice sends bob one ether through it.

@examples[#:eval ev
          #:label #f
          (define lost
            (with-handlers ([exn:fail:web3:sent? values])
              (send-signed-transaction alice bob #:value (ether->wei 1)
                                       #:provider lossy)))
          (exn:fail:web3:sent-tx-hash lost)]

Calling the send again would sign a second transaction, and both could be mined: bob would get
two ether.  Send the same transaction again instead, which the exception holds.  A chain mines a
transaction once, so this cannot pay twice.

@examples[#:eval ev
          #:label #f
          (define signed (exn:fail:web3:sent-transaction lost))
          (with-handlers ([exn:fail:web3:rpc? exn:fail:web3:rpc-rpc-message])
            (eth-send-raw-transaction (signed-transaction->bytes signed)))]

anvil refuses it because a transaction with its nonce was mined.  The receipt of its hash shows
that it was this one.  Had the first one arrived and not been mined yet, anvil would answer
@tt{transaction already imported}, and had it not arrived, this send would be the first.

@examples[#:eval ev
          #:label #f
          (receipt-succeeded?
           (eth-get-transaction-receipt (signed-transaction-hash signed)))]

When the node signed and sent the transaction, as for a send from an address, the exception holds
no transaction to send again: compare the account's nonce, from
@racket[eth-get-transaction-count], with the one you expect before sending anything.

@section[#:tag "guide-messages"]{Messages}

A signer also signs text, which proves who wrote it.  @racket[signer-sign-message] signs it as
wallets do, and @racket[message-signed-by?] checks a signature against a message and an address.

@examples[#:eval ev
          #:label #f
          (define sig (signer-sign-message alice "hello"))
          (message-signed-by? sig "hello" (signer-address alice))
          (message-signed-by? sig "hello!" (signer-address alice))
          (recover-message-address sig "hello")]

What is signed is the hash of a prefix, the message's length and the message.  No transaction's
signed bytes start with that prefix, so a signed message cannot be sent as a transaction.  Nodes
and contracts take a signature as 65 bytes, which @racket[signature->bytes] gives: see
@secref["account-signatures"].

@section[#:tag "guide-signers"]{Other Signers}

@racket[node-signer] signs with an account the node holds, as anvil holds bob's.

@examples[#:eval ev
          #:label #f
          (define bob-signer (node-signer bob))
          (message-signed-by? (signer-sign-message bob-signer "hello") "hello" bob)]

A key held elsewhere, such as in a hardware wallet, becomes a signer through @racket[gen:signer]:
a structure that gives its address and signs a 32-byte digest.  What any signer returns is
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

@secref["signers"] has the rest, and @filepath{examples/13-signers.rkt} signs with a key and with
an account the node holds.

@(close-eval ev)
