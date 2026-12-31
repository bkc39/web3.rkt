#lang scribble/manual
@(require "../utils.rkt")

@(define eth-eval (make-base-eval '(require web3)))

@title[#:tag "endpoints"]{Ethereum Endpoints}

@defmodule[web3/eth]

@guide-introduction["reading"]

@defthing[block-param/c flat-contract?
          #:value (or/c exact-nonnegative-integer?
                        "latest" "earliest" "pending" "safe" "finalized")]{
A block to query: a block number or one of the named block tags.}

@defproc[(block-param->string [block block-param/c]) string?]{
Writes a block number as a hex quantity and passes tags through.}

@defthing[reward-percentiles/c flat-contract?]{
Percentiles for @racket[eth-fee-history]: a list of reals between 0 and 100, strictly increasing
once each non-integer is written as a flonum, as the node reads them.}

@defthing[storage-slot/c flat-contract?
          #:value (integer-in 0 (sub1 (expt 2 256)))]{
A storage slot: a 256-bit word.}

@section[#:tag "eth-chain"]{Node and Chain}

@deftogether[(
@defproc[(web3-client-version [#:provider provider (or/c #f provider?) (current-provider)])
         string?]
@defproc[(net-version [#:provider provider (or/c #f provider?) (current-provider)])
         string?]
@defproc[(net-listening [#:provider provider (or/c #f provider?) (current-provider)])
         boolean?]
@defproc[(net-peer-count [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?]
@defproc[(eth-chain-id [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?]
@defproc[(eth-syncing [#:provider provider (or/c #f provider?) (current-provider)])
         (or/c boolean? hash?)]
@defproc[(eth-gas-price [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?]
@defproc[(eth-blob-base-fee [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?]
@defproc[(eth-accounts [#:provider provider (or/c #f provider?) (current-provider)])
         (listof checksum-address?)]
@defproc[(eth-block-number [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?])]{

@tt{web3_clientVersion}, @tt{net_version}, @tt{net_listening},
@tt{net_peerCount}, @tt{eth_chainId}, @tt{eth_syncing},
@tt{eth_gasPrice} (in wei), @tt{eth_blobBaseFee} (in wei),
@tt{eth_accounts} and @tt{eth_blockNumber}.  @racket[net-version] returns the network id as
the node reports it, a decimal string.}

@defproc[(eth-max-priority-fee-per-gas [#:provider provider (or/c #f provider?)
                                                   (current-provider)])
         exact-nonnegative-integer?]{
The priority fee the node suggests, in wei: @tt{eth_maxPriorityFeePerGas}.  When the node answers
that method with a JSON-RPC error, a second request, @racket[(eth-fee-history 10 "pending" '(5.0))],
gives the fee: the average of the rewards that are not 0, to the nearest wei, but at least 1 gwei
and at most 1.5 gwei.  A warning, on the topic @racket['web3] of the current logger, says so.

@examples[#:eval eth-eval
          (define without-method
            (mock-provider
             (hash "eth_feeHistory"
                   (hasheq 'oldestBlock "0x10" 'baseFeePerGas '("0x7" "0x7" "0x7")
                           'gasUsedRatio '(0.5 0.5)
                           'reward '(("0x0") ("0x47868c00"))))))
          (eth-max-priority-fee-per-gas #:provider without-method)
          (mock-provider-calls without-method)]}

@defproc[(eth-fee-history [block-count exact-positive-integer?]
                          [newest-block block-param/c]
                          [reward-percentiles reward-percentiles/c]
                          [#:provider provider (or/c #f provider?) (current-provider)])
         fee-history?]{
Base fees and gas used ratios of the @racket[block-count] blocks ending at @racket[newest-block],
and the priority fee paid at each of @racket[reward-percentiles]; see @racket[fee-history?].  A
reward row without one fee per percentile raises @racket[exn:fail:web3].

@examples[#:eval eth-eval
          (define node
            (mock-provider
             (hash "eth_feeHistory"
                   (hasheq 'oldestBlock "0x10" 'baseFeePerGas '("0x7" "0x7")
                           'gasUsedRatio '(0.5) 'reward '(("0x1" "0x2"))))))
          (define history (eth-fee-history 1 16 '(1/2 25) #:provider node))
          history
          (fee-history-reward history)
          (mock-provider-calls node)]}

@deftogether[(
@defproc[(eth-protocol-version [#:provider provider (or/c #f provider?) (current-provider)])
         string?]
@defproc[(eth-coinbase [#:provider provider (or/c #f provider?) (current-provider)])
         checksum-address?]
@defproc[(eth-mining [#:provider provider (or/c #f provider?) (current-provider)])
         boolean?]
@defproc[(eth-hashrate [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?])]{

Legacy proof-of-work era methods.  Many clients no longer serve them
since the Merge and answer with an error.}

@defproc[(web3-sha3 [data #,data-argument-contract]
                    [#:provider provider (or/c #f provider?) (current-provider)])
         #,hash-string-contract]{
Keccak-256 of @racket[data], computed by the node.  To hash locally, use
@racketidfont{keccak256}, which @racketmodname[web3] provides.}

@section[#:tag "eth-state"]{State}

@defproc[(eth-get-balance [address address?]
                          [block block-param/c "latest"]
                          [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?]{
The balance of @racket[address] in wei at @racket[block].}

@defproc[(eth-get-transaction-count [address address?]
                                    [block block-param/c "latest"]
                                    [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?]{
The number of transactions sent from @racket[address] at @racket[block]: its next nonce.}

@defproc[(eth-get-storage-at [address address?]
                             [slot storage-slot/c]
                             [block block-param/c "latest"]
                             [#:provider provider (or/c #f provider?) (current-provider)])
         (and/c bytes? (property/c bytes-length (=/c 32)))]{
The 32-byte word at storage @racket[slot] of @racket[address] at @racket[block];
@racket[bytes->natural] reads it as a number.  A word the node sends without its leading zeros
gets them back; more than 64 hex digits raises @racket[exn:fail:web3].

@examples[#:eval eth-eval
          (define node (mock-provider (hash "eth_getStorageAt" "0x2a")))
          (define word
            (eth-get-storage-at "0x00000000000000000000000000000000000c0de0" 0
                                #:provider node))
          (bytes-length word)
          (bytes->natural word)]}

@defproc[(eth-get-proof [address address?]
                        [slots (listof storage-slot/c)]
                        [block block-param/c "latest"]
                        [#:provider provider (or/c #f provider?) (current-provider)])
         account-proof?]{
The Merkle proof of @racket[address] and of its storage @racket[slots] at @racket[block].  The
slots are sent as 32-byte words.  An answer for another address, or without one storage proof per
slot in order, raises @racket[exn:fail:web3]; the proof itself is not verified.

@examples[#:eval results-eval
          (define node (mock-provider (hash "eth_getProof" proof-json)))
          (define account (hash-ref proof-json 'address))
          (define proof (eth-get-proof account '(3) #:provider node))
          proof
          (map storage-proof-value (account-proof-storage-proofs proof))
          (eval:error (eth-get-proof account '(4) #:provider node))]}

@defproc[(eth-get-code [address address?]
                       [block block-param/c "latest"]
                       [#:provider provider (or/c #f provider?) (current-provider)])
         bytes?]{
The code deployed at @racket[address] at @racket[block], or @racket[#""] for an account without
code.}

@section[#:tag "eth-block-reads"]{Blocks}

@deftogether[(
@defproc[(eth-get-block-by-number [block block-param/c]
                                  [#:full-transactions? full-transactions? boolean? #f]
                                  [#:provider provider (or/c #f provider?) (current-provider)])
         (or/c #f block?)]
@defproc[(eth-get-block-by-hash [block-hash #,hash-argument-contract]
                                [#:full-transactions? full-transactions? boolean? #f]
                                [#:provider provider (or/c #f provider?) (current-provider)])
         (or/c #f block?)])]{
The block, or @racket[#f] for an unknown one.  Its @racket[block-transactions] are
@racket[transaction-info?] values when @racket[full-transactions?] is true and hashes otherwise; a
node that answers with the other form, or with a block whose number or hash is not the one asked
for, raises @racket[exn:fail:web3].}

@defproc[(eth-get-block-receipts [block block-param/c]
                                 [#:provider provider (or/c #f provider?) (current-provider)])
         (or/c #f (listof receipt?))]{
The receipts of the block's transactions, in order, or @racket[#f] for an unknown block.  A
receipt the node gets wrong raises @racket[exn:fail:web3] naming its index and the field.}

@deftogether[(
@defproc[(eth-get-transaction-by-block-hash-and-index
          [block-hash #,hash-argument-contract]
          [index exact-nonnegative-integer?]
          [#:provider provider (or/c #f provider?) (current-provider)])
         (or/c #f transaction-info?)]
@defproc[(eth-get-transaction-by-block-number-and-index
          [block block-param/c]
          [index exact-nonnegative-integer?]
          [#:provider provider (or/c #f provider?) (current-provider)])
         (or/c #f transaction-info?)])]{
The transaction at @racket[index] in a block, or @racket[#f].  A transaction whose block hash,
block number or index is not the one asked for raises @racket[exn:fail:web3].}

@deftogether[(
@defproc[(eth-get-block-transaction-count-by-hash
          [block-hash #,hash-argument-contract]
          [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?]
@defproc[(eth-get-block-transaction-count-by-number
          [block block-param/c]
          [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?])]{
The number of transactions in a block; @racket[0] for an unknown block.}

@section[#:tag "eth-calls"]{Calls and Transactions}

@defproc[(eth-call [tx hash?]
                   [block block-param/c "latest"]
                   [#:provider provider (or/c #f provider?) (current-provider)])
         bytes?]{
Executes the call @racket[tx] against the state at @racket[block] without creating a transaction,
and returns its return data.  A revert raises @racket[exn:fail:web3:rpc] with the revert payload
in its @racket[data] field.

@examples[#:eval eth-eval
          (define node
            (mock-provider (hash "eth_call" (bytes->hex-string (word->bytes 42)))))
          (bytes->natural
           (eth-call (hasheq 'to "0x00000000000000000000000000000000000c0de0"
                             'data (function-selector "answer()"))
                     #:provider node))
          (mock-provider-calls node)]}

@defproc[(eth-estimate-gas [tx hash?]
                           [#:provider provider (or/c #f provider?) (current-provider)])
         exact-nonnegative-integer?]{
The gas limit the node estimates @racket[tx] needs.}

@defproc[(eth-create-access-list [tx hash?]
                                 [block block-param/c "latest"]
                                 [#:provider provider (or/c #f provider?) (current-provider)])
         hash?]{
The access list and gas used of @racket[tx] at @racket[block], as the node's JSON; a reverting
@racket[tx] gives an @racket['error] field, not an exception.}

@defproc[(eth-send-transaction [tx hash?]
                               [#:provider provider (or/c #f provider?) (current-provider)])
         #,hash-string-contract]{
Asks the node to sign and send @racket[tx] from an account it manages,
such as one of anvil's development accounts, and returns the
transaction hash, in lowercase.  An answer that is not a hash raises @racket[exn:fail:web3].
@racket[send-transaction] sends from keywords.}

@defproc[(eth-send-raw-transaction [signed-tx #,data-argument-contract]
                                   [#:provider provider (or/c #f provider?) (current-provider)])
         #,hash-string-contract]{
Submits an already signed, serialized transaction, such as
@racket[(signed-transaction->bytes stx)], and returns its hash; see @racket[sign-transaction].
An HTTP provider sends it again after a failure that may pass, as @racket[retryable-method?] says.}

@defproc[(eth-sign [address address?] [data #,data-argument-contract]
                   [#:provider provider (or/c #f provider?) (current-provider)])
         bytes?]{
The node's EIP-191 signature of @racket[data] with an account it holds.  @racket[node-signer]
requires 65 bytes.}

@defproc[(eth-sign-transaction [tx hash?]
                               [#:provider provider (or/c #f provider?) (current-provider)])
         bytes?]{
The raw bytes of @racket[tx] signed by the account the node holds for its @racket['from]; a node
that answers with an object gives its @racket['raw].  See @racket[transaction->jsexpr].}

@defproc[(eth-sign-typed-data-v4 [address address?] [data typed-data?]
                                 [#:provider provider (or/c #f provider?) (current-provider)])
         bytes?]{
The node's EIP-712 signature of @racket[data], sent as @racket[typed-data->jsexpr] writes it, with
an account it holds.  The node computes the digest: @racket[signer-sign-typed-data] with a
@racket[node-signer] requires 65 bytes and checks them against @racket[hash-typed-data].}

@defproc[(eth-get-transaction-by-hash
          [tx-hash #,hash-argument-contract]
          [#:provider provider (or/c #f provider?) (current-provider)])
         (or/c #f transaction-info?)]{
A transaction, or @racket[#f] for an unknown one.  A transaction whose hash is not
@racket[tx-hash], in any case, raises @racket[exn:fail:web3].}

@defproc[(eth-get-transaction-receipt
          [tx-hash #,hash-argument-contract]
          [#:provider provider (or/c #f provider?) (current-provider)])
         (or/c #f receipt?)]{
The receipt of a mined transaction, or @racket[#f] before it is mined.  A receipt the node gets
wrong raises @racket[exn:fail:web3] naming the method and the field, and so does a receipt of
another transaction than @racket[tx-hash].

@examples[#:eval results-eval
          (eth-get-transaction-receipt
           (hash-ref receipt-json 'transactionHash)
           #:provider
           (mock-provider (hash "eth_getTransactionReceipt" receipt-json)))
          (eval:error
           (eth-get-transaction-receipt
            (hash-ref receipt-json 'transactionHash)
            #:provider (mock-provider
                        (hash "eth_getTransactionReceipt"
                              (hash-set receipt-json 'gasUsed "zz")))))]}

@defproc[(eth-get-raw-transaction-by-hash
          [tx-hash #,hash-argument-contract]
          [#:provider provider (or/c #f provider?) (current-provider)])
         (or/c #f bytes?)]{
The signed, serialized transaction, or @racket[#f] for an unknown one; see
@racket[bytes->signed-transaction].}

@defproc[(eth-get-logs [filter (and/c hash? jsexpr?)]
                       [#:provider provider (or/c #f provider?) (current-provider)])
         (listof hash?)]{
The logs matching @racket[filter], a hash table with keys such as
@racket['address], @racket['topics], @racket['fromBlock] and
@racket['toBlock], as the node's JSON.  @racket[get-logs] and @racket[receipt-logs] give
@racket[log?] values.}

@defproc[(wait-for-receipt [tx-hash #,hash-argument-contract]
                           [#:confirmations confirmations
                                            (or/c exact-positive-integer? "safe" "finalized") 1]
                           [#:timeout timeout (or/c #f (and/c real? (not/c nan?))) 120]
                           [#:interval interval (or/c #f (>=/c 0)) #f]
                           [#:check-replacement? check-replacement? boolean? #f]
                           [#:provider provider (or/c #f provider?) (current-provider)])
         receipt?]{
Waits until @racket[tx-hash] is mined and its block has @racket[confirmations], and returns the
receipt, a failed transaction's too.  @racket[1] is the block itself, and @racket[n] is that block
and @racket[(- n 1)] blocks on top of it.  @racket["safe"] and @racket["finalized"] wait until the
node's block of that name is the receipt's or a later one.  @racket[eth-get-transaction-receipt]
reads a receipt without waiting.

A chain can replace its last blocks, so the receipt is read again once its block is deep enough.  If
the transaction is no longer in a block that deep, the wait goes on in the time left.

Raises @racket[exn:fail:web3:unconfirmed] when the wait has taken @racket[timeout] seconds; with
@racket[#f] it has no limit.  Its last requests are reads like any other, so their retries may run
past @racket[timeout].  A node that answers that it is still indexing transactions has no receipt
yet; its other errors are raised as they are, one for a @racket["safe"] or @racket["finalized"] it
does not know included.

@racket[interval] is the seconds between two polls.  With @racket[#f] the first pause is 2
milliseconds and each is twice the one before, up to a quarter second while there is no receipt and
4 seconds while there is one.  The sends that wait for a receipt take the same four options.

With @racket[check-replacement?] the wait also asks, at its first poll without a receipt and then
every 4 seconds, or every @racket[interval], for the sender's transaction count.  Once another
transaction has used the nonce, @racket[tx-hash] is not mined on that chain, and the wait raises
@racket[exn:fail:web3:replaced] when the other has its @racket[confirmations].  A check the node
answers with a JSON-RPC error is passed over.

A wait by hash learns the sender and the nonce from the node, so it finds no replacement if the node
had already dropped @racket[tx-hash]; a send from a signer knows them.

@examples[#:eval results-eval
          (define tx-hash (hash-ref receipt-json 'transactionHash))
          (define node
            (mock-provider
             (hash "eth_getTransactionReceipt" receipt-json
                   "eth_blockNumber" "0x4")))
          (receipt-block-number
           (wait-for-receipt tx-hash #:confirmations 3 #:provider node))
          (eval:error
           (wait-for-receipt tx-hash #:confirmations 4 #:timeout 0.1 #:provider node))]}

@defstruct*[(exn:fail:web3:unconfirmed exn:fail:web3)
            ([tx-hash #,hash-argument-contract] [receipt (or/c #f receipt?)])]{
A wait that ended before @racket[tx-hash] had the confirmations asked for.  The transaction may
still be mined.  @racket[receipt] is the last receipt the wait read, or @racket[#f] when the
transaction was in no block.  From a send it is the @racket[exn:fail:web3:sent-cause] of an
@racket[exn:fail:web3:sent].

@examples[#:eval results-eval
          (define e
            (with-handlers ([exn:fail:web3:unconfirmed? values])
              (wait-for-receipt tx-hash #:confirmations "finalized" #:timeout 0
                                #:provider
                                (mock-provider
                                 (hash "eth_getTransactionReceipt" receipt-json
                                       "eth_getBlockByNumber" 'null)))))
          (receipt-succeeded? (exn:fail:web3:unconfirmed-receipt e))]}

@defstruct*[(exn:fail:web3:replaced exn:fail:web3)
            ([tx-hash #,hash-argument-contract]
             [reason (or/c 'repriced 'cancelled 'replaced)]
             [receipt receipt?])]{
Another transaction with the sender and the nonce of @racket[tx-hash] was mined, and @racket[receipt]
is its receipt, a failed one's too.  @racket['repriced] is the same recipient, value and data at other
fees, so what @racket[tx-hash] was for is done unless the receipt says it failed.
@racket['cancelled] is nothing sent to the sender itself, and @racket['replaced] is anything else.  A
send that waits raises it as it is, not in an @racket[exn:fail:web3:sent].

@examples[#:eval results-eval
          (define alice "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
          (define slow
            (hasheq 'hash tx-hash 'from alice 'nonce "0x7" 'value "0x5"
                    'to "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"
                    'input "0x" 'gas "0x5208"))
          (define cancel-hash (string-append "0x" (make-string 64 #\c)))
          (define cancel (hash-set* slow 'hash cancel-hash 'to alice 'value "0x0"))
          (define busy
            (mock-provider
             (hash "eth_getTransactionReceipt"
                   (lambda (params)
                     (if (equal? params (list cancel-hash))
                         (hash-set receipt-json 'transactionHash cancel-hash)
                         'null))
                   "eth_getTransactionByHash" slow
                   "eth_getTransactionCount"
                   (lambda (params)
                     (if (equal? params (list alice "0x1")) "0x7" "0x8"))
                   "eth_blockNumber" "0x2"
                   "eth_getBlockByNumber" (hasheq 'transactions (list cancel)))))
          (define e
            (with-handlers ([exn:fail:web3:replaced? values])
              (wait-for-receipt tx-hash #:check-replacement? #t #:provider busy)))
          (exn:fail:web3:replaced-reason e)
          (receipt-transaction-hash (exn:fail:web3:replaced-receipt e))]}

@section[#:tag "eth-filters"]{Filters}

@defproc[(eth-new-filter [filter (and/c hash? jsexpr?)]
                         [#:provider provider (or/c #f provider?) (current-provider)])
         hex-string?]{
Installs a log filter on the node and returns its id, which the other filter endpoints take as
the node wrote it.  @racket[filter] is as for @racket[eth-get-logs], such as
@racket[(log-filter->jsexpr f)].

@examples[#:eval eth-eval
          (define node (mock-provider (hash "eth_newFilter" "0x1f")))
          (eth-new-filter
           (log-filter->jsexpr
            (log-filter #:address "0x5FbDB2315678afecb367f032d93F642f64180aa3"))
           #:provider node)
          (mock-provider-calls node)]}

@deftogether[(
@defproc[(eth-new-block-filter [#:provider provider (or/c #f provider?) (current-provider)])
         hex-string?]
@defproc[(eth-new-pending-transaction-filter
          [#:provider provider (or/c #f provider?) (current-provider)])
         hex-string?])]{
Install a filter for new block hashes, or for new pending transaction hashes.}

@defproc[(eth-get-filter-changes [filter-id hex-string?]
                                 [#:provider provider (or/c #f provider?) (current-provider)])
         (listof (or/c hex-string? hash?))]{
What the filter has matched since it was last polled: logs for a log filter, hashes otherwise.}

@defproc[(eth-get-filter-logs [filter-id hex-string?]
                              [#:provider provider (or/c #f provider?) (current-provider)])
         (listof hash?)]{
Every log a log filter matches.}

@defproc[(eth-uninstall-filter [filter-id hex-string?]
                               [#:provider provider (or/c #f provider?) (current-provider)])
         boolean?]{
Removes the filter; @racket[#f] if the node had none with that id.}

@section[#:tag "eth-receipt"]{Receipts}

@defmodule[web3/eth/receipt]

A receipt is the outcome of a mined transaction.  @racketmodname[web3/eth] provides everything
here.  In the examples, @racket[receipt-json] is a token transfer's receipt as anvil sent it.

@defproc[(receipt? [v any/c]) boolean?]{
Recognizes receipts.  A receipt prints with its transaction hash, place, status and gas used.}

@deftogether[(@defproc[(receipt-transaction-hash [r receipt?])
                       #,hash-string-contract]
              @defproc[(receipt-transaction-index [r receipt?]) uint64/c]
              @defproc[(receipt-block-hash [r receipt?]) #,hash-string-contract]
              @defproc[(receipt-block-number [r receipt?]) uint64/c]
              @defproc[(receipt-from [r receipt?]) checksum-address?]
              @defproc[(receipt-to [r receipt?]) (or/c #f checksum-address?)]
              @defproc[(receipt-type [r receipt?]) (or/c #f byte?)]
              @defproc[(receipt-status [r receipt?]) (or/c #f 0 1)]
              @defproc[(receipt-root [r receipt?]) (or/c #f #,hash-string-contract)]
              @defproc[(receipt-cumulative-gas-used [r receipt?]) uint64/c]
              @defproc[(receipt-gas-used [r receipt?]) uint64/c]
              @defproc[(receipt-effective-gas-price [r receipt?]) (or/c #f uint256/c)]
              @defproc[(receipt-contract-address [r receipt?]) (or/c #f checksum-address?)]
              @defproc[(receipt-logs-bloom [r receipt?])
                       (and/c bytes? (property/c bytes-length (=/c 256)))]
              @defproc[(receipt-blob-gas-used [r receipt?]) (or/c #f uint64/c)]
              @defproc[(receipt-blob-gas-price [r receipt?]) (or/c #f uint256/c)])]{
The fields of a receipt, each the node's field of the same name in camelCase.  @racket[#f] is a
field the node leaves out or sends as @tt{null}: @racket[receipt-to] for a contract creation,
@racket[receipt-contract-address] for anything else, the blob fields for other transactions,
@racket[receipt-type] from nodes before Berlin, @racket[receipt-effective-gas-price] from nodes
before London, @racket[receipt-root] after Byzantium and @racket[receipt-status] before it.  The
logs are @racket[receipt-logs].}

@defproc[(receipt-succeeded? [r receipt?]) boolean?]{
Whether @racket[(receipt-status r)] is @racket[1].  A receipt with only a root raises
@racket[exn:fail:web3].}

@defproc[(jsexpr->receipt [v any/c]) receipt?]{
A receipt from the node's JSON.  Raises @racket[exn:fail:web3], naming the field, for anything
else.  Unknown fields are kept in @racket[receipt->jsexpr].

@examples[#:eval results-eval
          (define receipt (jsexpr->receipt receipt-json))
          receipt
          (receipt-gas-used receipt)
          (receipt-succeeded? receipt)
          (eval:error (jsexpr->receipt (hash-set receipt-json 'gasUsed "zz")))]}

@defproc[(receipt->jsexpr [r receipt?]) hash?]{
The node's object @racket[r] was read from.}

@section[#:tag "eth-transaction-info"]{Transactions on Chain}

@defmodule[web3/eth/transaction-info]

A transaction as a node describes it: its fields, its signature and where it was mined.
@racketmodname[web3/eth] provides everything here.  In the examples,
@racket[transaction-info-json] is a mined legacy transaction as anvil sent it.

@defproc[(transaction-info? [v any/c]) boolean?]{
Recognizes transactions read from a node.  One prints with its hash, type, nonce and place.}

@deftogether[(@defproc[(transaction-info-hash [t transaction-info?]) #,hash-string-contract]
              @defproc[(transaction-info-block-hash [t transaction-info?])
                       (or/c #f #,hash-string-contract)]
              @defproc[(transaction-info-block-number [t transaction-info?]) (or/c #f uint64/c)]
              @defproc[(transaction-info-block-timestamp [t transaction-info?])
                       (or/c #f uint64/c)]
              @defproc[(transaction-info-transaction-index [t transaction-info?])
                       (or/c #f uint64/c)]
              @defproc[(transaction-info-from [t transaction-info?]) checksum-address?]
              @defproc[(transaction-info-type [t transaction-info?]) (or/c #f byte?)]
              @defproc[(transaction-info-chain-id [t transaction-info?]) (or/c #f uint64/c)]
              @defproc[(transaction-info-nonce [t transaction-info?]) uint64/c]
              @defproc[(transaction-info-to [t transaction-info?]) (or/c #f checksum-address?)]
              @defproc[(transaction-info-value [t transaction-info?]) uint256/c]
              @defproc[(transaction-info-data [t transaction-info?]) bytes?]
              @defproc[(transaction-info-gas-limit [t transaction-info?]) uint64/c]
              @defproc[(transaction-info-gas-price [t transaction-info?]) (or/c #f uint256/c)]
              @defproc[(transaction-info-max-priority-fee-per-gas [t transaction-info?])
                       (or/c #f uint256/c)]
              @defproc[(transaction-info-max-fee-per-gas [t transaction-info?])
                       (or/c #f uint256/c)]
              @defproc[(transaction-info-max-fee-per-blob-gas [t transaction-info?])
                       (or/c #f uint256/c)]
              @defproc[(transaction-info-access-list [t transaction-info?])
                       (or/c #f access-list/c)]
              @defproc[(transaction-info-blob-versioned-hashes [t transaction-info?])
                       (or/c #f (listof #,hash-string-contract))]
              @defproc[(transaction-info-v [t transaction-info?]) (or/c #f uint256/c)]
              @defproc[(transaction-info-y-parity [t transaction-info?]) (or/c #f 0 1)]
              @defproc[(transaction-info-r [t transaction-info?]) (or/c #f uint256/c)]
              @defproc[(transaction-info-s [t transaction-info?]) (or/c #f uint256/c)])]{
The fields of a transaction, each the node's field of the same name in camelCase, except
@racket[transaction-info-data], which reads @tt{input}, and @racket[transaction-info-gas-limit],
which reads @tt{gas}.  @racket[#f] is a field the node leaves out or sends as @tt{null}: the
block fields while the transaction is pending, @racket[transaction-info-to] for a contract
creation, the fields other types of transaction lack, and the type and signature from nodes that
send none.}

@defproc[(transaction-info->signed-transaction [t transaction-info?]) signed-transaction?]{
The signed transaction @racket[t] describes, for types 0, 1 and 2.  A transaction without a type
is legacy unless it has a field only typed transactions have.  A legacy transaction's chain id
comes from @tt{v}, and must agree with @tt{chainId} when the node sends both.  Raises
@racket[exn:fail:web3] for another type, for a field the type needs that is missing or out of
range, and when the transaction's hash is not @racket[(transaction-info-hash t)] or its
signature's sender is not @racket[(transaction-info-from t)]; a high @racket[s] or a signature
that recovers no address raises @racket[exn:fail:web3:signature].

@examples[#:eval results-eval
          (define stx
            (transaction-info->signed-transaction
             (jsexpr->transaction-info transaction-info-json)))
          stx
          (signed-transaction-sender stx)
          (eval:error
           (transaction-info->signed-transaction
            (jsexpr->transaction-info (hash-set transaction-info-json 'type "0x3"))))]}

@defproc[(jsexpr->transaction-info [v any/c]) transaction-info?]{
A transaction from the node's JSON.  Raises @racket[exn:fail:web3], naming the field, for
anything else.  Unknown fields are kept in @racket[transaction-info->jsexpr].

@examples[#:eval results-eval
          (define info (jsexpr->transaction-info transaction-info-json))
          info
          (transaction-info-gas-limit info)
          (eval:error (jsexpr->transaction-info (hash-set transaction-info-json 'gas "zz")))]}

@defproc[(transaction-info->jsexpr [t transaction-info?]) hash?]{
The node's object @racket[t] was read from.}

@section[#:tag "eth-block"]{Blocks}

@defmodule[web3/eth/block]

Blocks, the withdrawals they hold, and fee histories.  @racketmodname[web3/eth] provides
everything here.  In the examples, @racket[block-json] is a block as anvil sent it.

@defproc[(block? [v any/c]) boolean?]{
Recognizes blocks.  A block prints with its number, hash and number of transactions.}

@deftogether[(@defproc[(block-hash [b block?]) (or/c #f #,hash-string-contract)]
              @defproc[(block-parent-hash [b block?]) #,hash-string-contract]
              @defproc[(block-sha3-uncles [b block?]) (or/c #f #,hash-string-contract)]
              @defproc[(block-miner [b block?]) (or/c #f checksum-address?)]
              @defproc[(block-state-root [b block?]) #,hash-string-contract]
              @defproc[(block-transactions-root [b block?]) #,hash-string-contract]
              @defproc[(block-receipts-root [b block?]) #,hash-string-contract]
              @defproc[(block-logs-bloom [b block?])
                       (or/c #f (and/c bytes? (property/c bytes-length (=/c 256))))]
              @defproc[(block-difficulty [b block?]) (or/c #f uint256/c)]
              @defproc[(block-number [b block?]) uint64/c]
              @defproc[(block-gas-limit [b block?]) uint64/c]
              @defproc[(block-gas-used [b block?]) uint64/c]
              @defproc[(block-timestamp [b block?]) uint64/c]
              @defproc[(block-extra-data [b block?]) (or/c #f bytes?)]
              @defproc[(block-mix-hash [b block?]) (or/c #f #,hash-string-contract)]
              @defproc[(block-nonce [b block?])
                       (or/c #f (and/c bytes? (property/c bytes-length (=/c 8))))]
              @defproc[(block-size [b block?]) (or/c #f uint64/c)]
              @defproc[(block-base-fee-per-gas [b block?]) (or/c #f uint256/c)]
              @defproc[(block-withdrawals-root [b block?]) (or/c #f #,hash-string-contract)]
              @defproc[(block-withdrawals [b block?]) (or/c #f (listof withdrawal?))]
              @defproc[(block-blob-gas-used [b block?]) (or/c #f uint64/c)]
              @defproc[(block-excess-blob-gas [b block?]) (or/c #f uint64/c)]
              @defproc[(block-parent-beacon-block-root [b block?])
                       (or/c #f #,hash-string-contract)]
              @defproc[(block-requests-hash [b block?]) (or/c #f #,hash-string-contract)]
              @defproc[(block-uncles [b block?]) (or/c #f (listof #,hash-string-contract))]
              @defproc[(block-transactions [b block?])
                       (or/c (listof #,hash-string-contract) (listof transaction-info?))])]{
The fields of a block, each the node's field of the same name in camelCase.  @racket[#f] is a
field the node leaves out or sends as @tt{null}: the hash, miner, nonce and logs bloom of a pending
block, the fields of forks after the block's, and fields some nodes do not send.  A block without a
number is refused.  The transactions are hashes or @racket[transaction-info?] values, never both.}

@defproc[(block-transaction-hashes [b block?]) (listof #,hash-string-contract)]{
The hashes of the block's transactions, in either form.}

@defproc[(jsexpr->block [v any/c]) block?]{
A block from the node's JSON.  Raises @racket[exn:fail:web3], naming the field, for anything
else.  Unknown fields are kept in @racket[block->jsexpr].

@examples[#:eval results-eval
          (define block (jsexpr->block block-json))
          block
          (block-base-fee-per-gas block)
          (block-transaction-hashes block)
          (eval:error (jsexpr->block (hash-set block-json 'transactions (list 42))))]}

@defproc[(block->jsexpr [b block?]) hash?]{
The node's object @racket[b] was read from.}

@defproc[(withdrawal? [v any/c]) boolean?]{
Recognizes a validator's withdrawal from the beacon chain.  One prints with its index, validator,
address and amount.}

@deftogether[(@defproc[(withdrawal-index [w withdrawal?]) uint64/c]
              @defproc[(withdrawal-validator-index [w withdrawal?]) uint64/c]
              @defproc[(withdrawal-address [w withdrawal?]) checksum-address?]
              @defproc[(withdrawal-amount [w withdrawal?]) uint256/c])]{
The fields of a withdrawal, each the node's field of the same name in camelCase.  The amount is in
gwei.}

@defproc[(jsexpr->withdrawal [v any/c]) withdrawal?]{
A withdrawal from the node's JSON.  Raises @racket[exn:fail:web3], naming the field, for
anything else.

@examples[#:eval results-eval
          (jsexpr->withdrawal withdrawal-json)]}

@defproc[(withdrawal->jsexpr [w withdrawal?]) hash?]{
The node's object @racket[w] was read from.}

@defproc[(fee-history? [v any/c]) boolean?]{
Recognizes a fee history, the answer to @racket[eth-fee-history].  One prints with the blocks it
covers.}

@deftogether[(@defproc[(fee-history-oldest-block [h fee-history?]) uint64/c]
              @defproc[(fee-history-base-fee-per-gas [h fee-history?]) (listof uint256/c)]
              @defproc[(fee-history-gas-used-ratio [h fee-history?]) (listof (real-in 0 1))]
              @defproc[(fee-history-reward [h fee-history?])
                       (or/c #f (listof (listof uint256/c)))]
              @defproc[(fee-history-base-fee-per-blob-gas [h fee-history?])
                       (or/c #f (listof uint256/c))]
              @defproc[(fee-history-blob-gas-used-ratio [h fee-history?])
                       (or/c #f (listof (real-in 0 1)))])]{
The fields of a fee history, each the node's field of the same name in camelCase: per block from
the oldest, with one more base fee, for the block after the newest.  The rewards are the
priority fees at each percentile asked for.  With no percentiles they are @racket['()] from anvil
and @racket[#f] from a node that leaves them out; the blob fields are @racket[#f] from nodes
without blobs.}

@defproc[(jsexpr->fee-history [v any/c]) fee-history?]{
A fee history from the node's JSON.  Raises @racket[exn:fail:web3], naming the field, for
anything else, and for lists of the wrong length: one more base fee and blob base fee than there
are blocks, and one reward row and blob gas ratio per block, or no rewards.}

@defproc[(fee-history->jsexpr [h fee-history?]) hash?]{
The node's object @racket[h] was read from.}

@section[#:tag "eth-proof"]{Account Proofs}

@defmodule[web3/eth/proof]

Account proofs, the answer to @racket[eth-get-proof], and the storage proofs they hold.
@racketmodname[web3/eth] provides everything here.  In the examples, @racket[proof-json] is a proof
as anvil sent it.

@defproc[(account-proof? [v any/c]) boolean?]{
Recognizes account proofs.  One prints with its address, nonce, balance and number of storage
proofs.}

@deftogether[(@defproc[(account-proof-address [p account-proof?]) checksum-address?]
              @defproc[(account-proof-balance [p account-proof?]) uint256/c]
              @defproc[(account-proof-nonce [p account-proof?]) uint64/c]
              @defproc[(account-proof-code-hash [p account-proof?]) #,hash-string-contract]
              @defproc[(account-proof-storage-hash [p account-proof?]) #,hash-string-contract]
              @defproc[(account-proof-nodes [p account-proof?]) (listof bytes?)]
              @defproc[(account-proof-storage-proofs [p account-proof?]) (listof storage-proof?)])]{
The node's fields, in camelCase.  The nodes, RLP from the state root down, are its
@tt{accountProof}, and the storage proofs its @tt{storageProof}.}

@defproc[(jsexpr->account-proof [v any/c]) account-proof?]{
An account proof from the node's JSON.  Raises @racket[exn:fail:web3], naming the field, for
anything else.  It does not check the proof against a request; @racket[eth-get-proof] does.

@examples[#:eval results-eval
          (jsexpr->account-proof proof-json)
          (eval:error (jsexpr->account-proof (hash-set proof-json 'nonce "zz")))]}

@defproc[(account-proof->jsexpr [p account-proof?]) hash?]{
The node's object @racket[p] was read from.}

@defproc[(storage-proof? [v any/c]) boolean?]{
Recognizes the proof of one storage slot.  One prints with its slot and value.}

@deftogether[(@defproc[(storage-proof-slot [p storage-proof?]) uint256/c]
              @defproc[(storage-proof-value [p storage-proof?]) uint256/c]
              @defproc[(storage-proof-nodes [p storage-proof?]) (listof bytes?)])]{
The slot, the node's @tt{key}, which it may send as a 32-byte word or as a quantity; the value, a
number; and the nodes, its @tt{proof}, from the storage root down.}

@defproc[(jsexpr->storage-proof [v any/c]) storage-proof?]{
A storage proof from the node's JSON.  Raises @racket[exn:fail:web3], naming the field, for
anything else.}

@defproc[(storage-proof->jsexpr [p storage-proof?]) hash?]{
The node's object @racket[p] was read from.}
