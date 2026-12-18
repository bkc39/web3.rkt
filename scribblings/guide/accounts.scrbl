#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-accounts-chapter"]{Accounts and Sending}

@section[#:tag "guide-accounts"]{Accounts and Signatures}

An account that signs locally is a secp256k1 secret key.  @racket[generate-secret-key] makes a
new one; @racket[hex-string->secret-key] reads one written as 64 hexadecimal digits, the form
wallets and @tt{anvil} print.  The account's address comes from the key.

@examples[#:eval account-eval
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          key
          (secret-key->address key)]

@racket[sign-digest] signs a 32-byte digest, usually a Keccak-256 hash, and does not hash it
again.  The same key and digest always give the same signature.  @racket[recover-address] gives
the address that signed a digest; for another digest it gives another address.

@examples[#:eval account-eval
          (define digest (keccak256 #"hello"))
          (define sig (sign-digest key digest))
          (recover-address sig digest)
          (equal? (recover-address sig (keccak256 #"hello!")) (secret-key->address key))]

Nodes, wallets and contracts pass a signature as 65 bytes.

@examples[#:eval account-eval
          (bytes->hex-string (signature->bytes sig))
          (equal? (bytes->signature (signature->bytes sig)) sig)]

See @filepath{examples/09-accounts.rkt}.

@section[#:tag "guide-rlp"]{Recursive Length Prefix}

Transactions, and the addresses of contracts created by @tt{CREATE}, are hashed and sent as RLP:
an item is a byte string or a list of items.  @racket[rlp-encode] writes an item and
@racket[rlp-decode] reads one back, accepting only its one encoding.

@examples[#:eval rlp-eval
          (bytes->hex-string (rlp-encode (list #"cat" #"dog")))
          (rlp-decode (hex-string->bytes "0xc88363617483646f67"))]

RLP has no integers.  A number is written as a scalar, its big-endian bytes without leading
zeros, so zero is the empty byte string.

@examples[#:eval rlp-eval
          (bytes->hex-string (rlp-encode (list (natural->rlp-scalar 0) (natural->rlp-scalar 1024))))]

A contract's address is the last 20 bytes of the Keccak-256 hash of the list of its creator's
address and nonce, which is what @racket[create-address] computes.

@examples[#:eval rlp-eval
          (define sender "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
          (define preimage (rlp-encode (list (hex-string->bytes sender) (natural->rlp-scalar 1))))
          (address->checksum-string (bytes->hex-string (subbytes (keccak256 preimage) 12)))
          (create-address sender 1)]

See @filepath{examples/10-rlp.rkt}.

@section[#:tag "guide-units"]{Units}

Amounts of ether are exact integers of wei: a gwei is 10@superscript{9} wei and an ether
10@superscript{18}.  @racket[ether->wei] and @racket[gwei->wei] read an amount written as a decimal
string or given as an exact number, and @racket[wei->string] writes one back.

@examples[#:eval units-eval
          (ether->wei "1.5")
          (gwei->wei 30)
          (wei->string (* 21000 (gwei->wei 30)))]

Nothing is rounded.  An amount finer than one wei is refused, and so is a flonum, which cannot
hold most decimal amounts exactly.

@examples[#:eval units-eval
          (ether->wei 3/2)
          (eval:error (ether->wei "0.0000000000000000001"))
          (eval:error (ether->wei 1.5))]

See @filepath{examples/11-units.rkt}.

@section[#:tag "guide-transactions"]{Transactions}

A transaction is built from its fields, signed with a secret key, and sent to a node as raw
bytes.  @racket[eip1559-transaction] builds the kind most chains expect.  Amounts are in wei.

@examples[#:eval transaction-eval
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          (define recipient "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
          (define tx
            (eip1559-transaction #:chain-id 31337
                                 #:nonce 0
                                 #:max-priority-fee-per-gas (gwei->wei 2)
                                 #:max-fee-per-gas (gwei->wei 30)
                                 #:gas-limit 21000
                                 #:to recipient
                                 #:value (ether->wei "1.5")))
          (define signed (sign-transaction key tx))
          (bytes->hex-string (signed-transaction->bytes signed))
          (signed-transaction-hash signed)]

@racket[eth-send-raw-transaction] takes the raw bytes and returns that hash.

@racketblock[
(eth-send-raw-transaction (signed-transaction->bytes signed))]

@racket[bytes->signed-transaction] reads raw bytes back.  It accepts only the one encoding of a
valid signed transaction, and recovers the sender.

@examples[#:eval transaction-eval
          (define parsed (bytes->signed-transaction (signed-transaction->bytes signed)))
          (signed-transaction-sender parsed)
          (equal? parsed signed)
          (transaction-value (signed-transaction-transaction parsed))
          (eval:error (bytes->signed-transaction (bytes 3)))]

See @filepath{examples/12-transactions.rkt}.

@section[#:tag "guide-signers"]{Signers and Messages}

A signer signs for an address: with a secret key held here, with an account a node holds, or
in any way a structure implementing @racket[gen:signer] chooses.  Code that takes a signer works
the same with each.  A local signer prints as its address, never its key.

@examples[#:eval signer-eval
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          (define signer (local-signer key))
          signer]

Wallets sign text as an EIP-191 personal message: the Keccak-256 hash of a prefix, the message's
length in bytes and the message, so that no signed message is also a transaction.  A string is
signed as its UTF-8 bytes.

@examples[#:eval signer-eval
          (bytes->hex-string (hash-message "hello"))
          (define sig (signer-sign-message signer "hello"))
          (bytes->hex-string (signature->bytes sig))
          (recover-message-address sig "hello")
          (message-signed-by? sig "hello" (signer-address signer))
          (message-signed-by? sig "hello!" (signer-address signer))]

A signer signs transactions too, with @racket[signer-sign-transaction].

@racket[node-signer] signs with an account the node holds, through @tt{eth_sign} and
@tt{eth_signTransaction}.  What it returns is checked as for any signer: a signature that does
not recover its address, or a transaction other than the one asked for, raises
@racket[exn:fail:web3:signer].

See @filepath{examples/13-signers.rkt}.

@section[#:tag "guide-sending"]{Sending Transactions}

@racket[fill-transaction] completes a transaction from what the caller gives.  The node supplies
the rest: its chain id, the sender's next nonce, a gas estimate, and fees.  A chain whose blocks
have a base fee gets a type 2 transaction; one without gets a legacy one.

@examples[#:eval send-eval
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          (define signer (local-signer key))
          (define recipient "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
          (define answers
            (hash "eth_chainId" "0x7a69"
                  "eth_estimateGas" "0x5208"
                  "eth_getTransactionCount" "0x0"
                  "eth_getBlockByNumber" (hasheq 'number "0x1" 'baseFeePerGas "0x3b9aca00")
                  "eth_maxPriorityFeePerGas" "0x3b9aca00"
                  "eth_sendRawTransaction"
                  "0x353911be23e52e6b62f32b2323be63d06541c4ab17382cde9ff87b3174c3c9f6"))
          (define node (mock-provider answers))
          (define tx (fill-transaction signer recipient #:value (ether->wei "1.5") #:provider node))
          tx
          (transaction-max-fee-per-gas tx)]

A field given is kept, and the node is not asked for it.

@racket[send-signed-transaction] fills a transaction, signs it with the signer, and sends the raw
bytes with @tt{eth_sendRawTransaction}.  @racket[send-signed-transaction/receipt] also waits for
the receipt.

@examples[#:eval send-eval
          (send-signed-transaction signer recipient #:value (ether->wei "1.5") #:provider node)]

Contracts take a signer wherever they take a sender: as @racket[#:from], as
@racket[current-account], or in a @racket[contract-instance].  A send from a signer is filled,
signed here and sent raw.  A send from an address is signed by the node, as with
@racket[send-transaction], which is how impersonated accounts send.  Calls and estimates use the
signer's address and sign nothing.

@racketblock[
(define-contract counter #:file "contracts/out/Counter.sol/Counter.json")
(parameterize ([current-account signer])
  (define address (counter-deploy))
  (counter-increment address)
  (counter-count address))]

See @filepath{examples/14-sending.rkt}.
