#lang scribble/manual
@(require "../utils.rkt")

@(define mainnet-guide-eval (make-base-eval '(require web3)))

@title[#:tag "guide-mainnet"]{Real Nodes}

This chapter connects a program to a hosted node, and shows its limits, its retries and its
errors.  The examples need no node: they use a port where nothing listens and mock providers.

@section[#:tag "guide-node-url"]{A Node's URL}

A hosted node is reached by a URL that usually carries a key to the service, so a program reads it
from the environment and keeps it out of its source.

@racketblock[
(current-provider (url->http-provider (getenv "ETH_RPC_URL")))]

A provider prints without its URL, and errors name the node's host and port, never the URL.  Here
the node is port 1 of this machine, where nothing listens.

@examples[#:eval mainnet-guide-eval
          #:label #f
          (define nowhere (url->http-provider "http://127.0.0.1:1/my-key"))
          nowhere
          (define (where e)
            (list (exn:fail:web3:transport-host e)
                  (exn:fail:web3:transport-port e)))
          (with-handlers ([exn:fail:web3:transport? where])
            (eth-block-number #:provider nowhere))]

An @tt{http} URL sends everything unencrypted, the key in it too.  web3 does not refuse one for
another machine: use @tt{https} for any node that is not on this machine or your own network.
@secref["provider-http"] in the Reference has the other options, such as headers.

@section[#:tag "guide-node-retries"]{Time Limits and Retries}

Each attempt at a request has 30 seconds, from its start to the last byte of the answer.
@racket[#:timeout] changes that, and @racket[#f] waits as long as it takes.

@racketblock[
(url->http-provider (getenv "ETH_RPC_URL") #:timeout 10)]

A read is tried up to five times when its failure may pass, such as a busy node or a connection
that broke during the request.  A refused connection and a timeout are not tried again.  The waits
between attempts grow, and a node can ask for a longer one.  @secref["retries"] in the Reference
has the statuses and the waits.

A signed transaction is sent again in the same way.  Every attempt sends the same bytes, which can
be mined only once.  After an attempt that may have arrived, a node that already has the transaction
counts as success.  A send from an address, which the node signs, is tried once: a second one could
pay twice.  @secref["guide-lost-sends"] says what to do when a send still fails.

@racket[#:retry] takes a @racket[retry-policy] of other attempts and waits, or @racket[#f] to try
every request once.

@racketblock[
(url->http-provider (getenv "ETH_RPC_URL")
                    #:retry (retry-policy #:attempts 3 #:max-delay 5))
(url->http-provider (getenv "ETH_RPC_URL") #:retry #f)]

@racket[(retry-policy #:retry-method? read-method?)] retries reads alone.

@racket[wait-for-receipt] asks for a receipt about four times a second.  Give it, or the send that
waits, an @racket[#:interval], the seconds between two polls, when the node limits requests.

@section[#:tag "guide-node-confirmations"]{Waiting Until a Transaction Stays}

A transaction is mined once it is in a block, but a chain can still replace its last blocks, which
is called a reorg.  The transaction may then be in another block, with another outcome, or in none.
Each block on top of its own makes that less likely.

@racket[#:confirmations] says how many blocks to wait for, the transaction's own included.  A send
that waits takes it too.

@racketblock[
(wait-for-receipt tx-hash #:confirmations 3)
(contract-send token "transfer(address,uint256)" bob 250
               #:from alice #:confirmations 3)]

A block that is @racket["finalized"] is not replaced.  On mainnet a block is finalized after about a
quarter of an hour, and each confirmation takes 12 seconds.  A wait has 120 seconds unless it is
given a @racket[#:timeout], so a longer wait needs one.

@racketblock[
(wait-for-receipt tx-hash #:confirmations 30 #:timeout 600)
(wait-for-receipt tx-hash #:confirmations "finalized" #:timeout 1800)]

A local anvil mines a block only when a transaction arrives, so a wait there for more than one
confirmation succeeds only when further blocks are mined.  @racket[anvil-mine] mines one, and an
anvil started with @racket[#:args '("--block-time" "1")] mines one every second.

A wait that ends too soon raises @racket[exn:fail:web3:unconfirmed], which holds the receipt if the
transaction is in a block.  From a send it is the cause of an @racket[exn:fail:web3:sent].  The
transaction can still be confirmed, so do not call the send again: wait for its hash.

@racketblock[
(define (wait-longer e)
  (wait-for-receipt (exn:fail:web3:sent-tx-hash e)
                    #:confirmations 3 #:timeout 600))]

@section[#:tag "guide-node-stuck"]{A Transaction That Is Stuck}

A transaction whose fees are too low waits at the nodes, and so does every later one from its
account.  A chain mines only one transaction of an account with a given nonce, so the way out is to
send another with the same nonce, at higher fees.  @racket[modify-transaction] sends the same
transaction again with its fees raised by an eighth.

@racketblock[
(define tx-hash (send-transaction alice bob #:value (gwei->wei 5)))
(modify-transaction tx-hash alice)]

A priority fee and a fee cap are raised further when the node asks for more now.  A gas price is not:
give a @racket[#:gas-price], or set @racket[current-gas-price-strategy] to
@racket[rpc-gas-price-strategy].

To cancel the transaction instead of speeding it up, send nothing to yourself in its place.  That
costs the gas of a transfer.

@racketblock[
(replace-transaction tx-hash alice (signer-address alice) #:gas-limit 21000)]

An account without code needs no more gas than that.  Without @racket[#:gas-limit] the limit is an
estimate and a margin, 121,000, and the node refuses a cancel whose whole limit the account cannot pay
for at the new fee.

After a speed-up or a cancel the node no longer has the old transaction, so a further replacement
names the new one's hash.

Either can come too late, since the old transaction may be mined first.  If it is already mined at the
call, @racket[modify-transaction] and @racket[replace-transaction] raise @racket[exn:fail:web3:fill]
and send nothing.  If it is mined after they read it, the node either refuses the new one, which
raises @racket[exn:fail:web3:rpc], or never mines it.  A send that waits for it raises
@racket[exn:fail:web3:sent] when its wait runs out of time.  With @racket[#:check-replacement?] it
raises @racket[exn:fail:web3:replaced] instead, which holds the receipt of the one that was mined.
The handler below catches only that exception.

To speed the transaction up and wait, run this instead of the first @racket[modify-transaction].

@racketblock[
(with-handlers ([exn:fail:web3:replaced? exn:fail:web3:replaced-receipt])
  (modify-transaction/receipt tx-hash alice #:check-replacement? #t
                              #:timeout 600))]

@racket[wait-for-receipt] takes @racket[#:check-replacement?] too, but a wait by hash alone cannot
tell once the node has dropped the transaction, as it may when the old one is mined before the wait
starts.

Replace a transaction by its hash.  A second @racket[send-transaction] takes the next nonce, and both
are mined.

@section[#:tag "guide-node-errors"]{Which Error Is Which}

@secref["guide-errors"] lists the exceptions a node's failures raise.  A timeout is a kind of
transport failure, and an HTTP error whose body is a JSON-RPC error is a kind of refusal, so a
handler tests the narrower kind first.

@examples[#:eval mainnet-guide-eval
          #:label #f
          (define (trouble e)
            (cond
              [(exn:fail:web3:timeout? e) "too slow"]
              [(exn:fail:web3:transport? e) "unreachable"]
              [(exn:fail:web3:http? e)
               (format "HTTP ~a" (exn:fail:web3:http-status e))]
              [(exn:fail:web3:rpc:http? e)
               (format "HTTP ~a" (exn:fail:web3:rpc:http-status e))]
              [(exn:fail:web3:rpc? e)
               (format "refused: ~a" (exn:fail:web3:rpc-rpc-message e))]
              [else (raise e)]))
          (define (block-number provider)
            (with-handlers ([exn:fail:web3? trouble])
              (eth-block-number #:provider provider)))
          (block-number nowhere)
          (block-number (mock-provider (hash)))]

@section[#:tag "guide-node-blocks"]{Reading Many Blocks}

A chain grows while a program reads it, by a block every 12 seconds on mainnet.  Reads that must
agree name the same block, as in @secref["guide-block-arguments"]: read its number once and pass
it to each.

@racketblock[
(define alice "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
(define bob "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
(define head (eth-block-number))
(define alice-balance (eth-get-balance alice head))
(define bob-balance (eth-get-balance bob head))]

Many public nodes keep balances, code and storage for recent blocks only, and refuse such a read
at an older block.  A node that keeps them for every block is called an archive node.

Most nodes limit the blocks one request for logs may cover.  @racket[get-logs] halves a request
the node refuses as too large, and @racket[#:chunk] splits a long range into requests of that many
blocks.  Here are the transfers to bob of USDC, a token, in the last 50000 blocks.

@racketblock[
(define usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")
(define transfer
  (string->abi-event
   "Transfer(address indexed from, address indexed to, uint256 value)"))
(get-logs (log-filter #:address usdc #:event transfer
                      #:where (hasheq 'to bob)
                      #:from-block (- head 50000) #:to-block head)
          #:chunk 1000)]

Name an indexed argument when you can: every transfer of a busy token in that range can be
millions of logs.

@(close-eval mainnet-guide-eval)
