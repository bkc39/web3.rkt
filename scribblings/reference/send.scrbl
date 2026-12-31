#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "sending"]{Sending Transactions}

@defmodule[web3/send]

@guide-introduction["guide-sending"]

Completing transactions from a node, signing them with a signer, sending them, and calling with
them.  No error here shows a signer or a key.

@defproc/filling[(fill-transaction [from (or/c address? signer?)]
                                   [to (or/c #f address?)])
                 #:more ([#:gas-margin gas-margin uint64/c 100000])
                 transaction?]{
A transaction from @racket[from], an address or a signer, to @racket[to] (@racket[#f] creates a
contract).  It has the fields given; each field given as @racket[#f] comes from the node behind
@racket[provider]:
@itemlist[
 @item{the nonce, from @tt{eth_getTransactionCount} of @racket["pending"], or the next one of a
       @racket[nonce-manager];}
 @item{the gas limit, from @tt{eth_estimateGas}, with @racket[gas-margin] added;}
 @item{for type 2, the priority fee from @racket[eth-max-priority-fee-per-gas], and a fee cap of
       twice the latest block's base fee plus the priority fee;}
 @item{for types 0 and 1, the gas price from @racket[current-gas-price-strategy], or from
       @tt{eth_gasPrice} when that gives none.}]
The node is always asked for its chain id.  A @racket[chain-id] other than the node's raises
@racket[exn:fail:web3:fill].

An estimate is the gas limit the transaction would need now; once the chain has changed it may need
more.  @racket[gas-margin] allows for that.  With the margin the gas limit is at most 16,777,216,
the most EIP-7825 allows a transaction; an estimate of that or more is the gas limit as it is.  A
@racket[gas-limit] given is kept, with no margin.

No send checks a @racket[gas-limit] it is given.  A node should refuse one below the transaction's
@racket[intrinsic-gas], or its @racket[floor-gas] on a chain with EIP-7623.  Of those, anvil refuses
only one below 21000.  It answers the rest with a hash and never mines them, so a send that waits for
its receipt raises @racket[exn:fail:web3:sent].

Ethereum charges for the gas a transaction uses, not for its gas limit, so the margin costs nothing
unless the transaction, or a call it makes, spends all the gas it is given, as one that halts does.
A chain that charges for the gas limit charges for the margin.  A node takes a transaction only when
the sender holds the gas limit times the fee cap, or gas price, and @racket[value], and only when
the gas limit is at most the block's: a send of nearly a whole balance, or on a chain with small
blocks, needs a smaller @racket[gas-margin], or 0.

The type is @racket[type] when given, else the one the fee fields given allow.  When those allow
type 2 and another, the latest block decides: 2 when it has a base fee, else 0, or 1 with an
@racket[access-list].  A gas price from @racket[current-gas-price-strategy] counts as one given.
Fields of a type other than @racket[type], or of two types, raise @racket[exn:fail:contract] before
any request.  An estimate that reverts raises @racket[exn:fail:web3:rpc:revert], decoded against
@racket[errors].

@racket[contract-fill] fills a call of a contract's function, and @racket[deploy-contract/fill] a
deploy.  The key below is the published key of anvil's first account, for test chains only.

@examples[#:eval send-eval
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          (define signer (local-signer key))
          (define recipient "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
          (define sent
            "0x160f33532ea19ed394a539d14f3283627485718a567e5bb25a3cae976b5de2b9")
          (define answers
            (hash "eth_chainId" "0x7a69"
                  "eth_estimateGas" "0x5208"
                  "eth_getTransactionCount" "0x0"
                  "eth_getBlockByNumber"
                  (hasheq 'number "0x1" 'baseFeePerGas "0x3b9aca00")
                  "eth_maxPriorityFeePerGas" "0x3b9aca00"
                  "eth_sendRawTransaction" sent))
          (define node (mock-provider answers))
          (define tx
            (fill-transaction signer recipient #:value (ether->wei "1.5")
                              #:provider node))
          tx
          (transaction-max-fee-per-gas tx)
          (eval:error (fill-transaction signer recipient #:chain-id 1 #:provider node))
          (eval:error
           (fill-transaction signer recipient #:type 0 #:access-list '()
                             #:provider node))
          (define legacy-node
            (mock-provider
             (hash-set answers "eth_getBlockByNumber" (hasheq 'number "0x1"))))
          (eval:error (fill-transaction signer recipient #:type 2 #:provider legacy-node))]}

@deftogether[(@defproc/filling[(send-signed-transaction [signer signer?]
                                                        [to (or/c #f address?)])
                               #:more ([#:gas-margin gas-margin uint64/c 100000])
                               #,hash-string-contract]
              @defproc/filling[(send-signed-transaction/receipt
                                [signer signer?]
                                [to (or/c #f address?)])
                               #:more ([#:gas-margin gas-margin uint64/c 100000])
                               #:waiting
                               receipt?])]{
@racket[(fill-transaction signer to ....)] signed by @racket[signer] and sent with
@tt{eth_sendRawTransaction}, returning its hash, or with @racket[send-signed-transaction/receipt]
its receipt once mined.  While @racket[signer] signs, @racket[current-provider] is
@racket[provider].  When filling or signing fails, or the transaction signed is not from the
address it was filled for, nothing is sent.  The node's refusals, such as @tt{nonce too low},
raise @racket[exn:fail:web3:rpc], with a revert decoded against @racket[errors].  A send whose
outcome is unknown, such as one the node answers with another hash, raises
@racket[exn:fail:web3:sent].  Waiting and failures are as for @racket[contract-send]: status 0
raises @racket[exn:fail:web3:transaction], and @racket[confirmations], @racket[timeout],
@racket[interval] and @racket[check-replacement?] are those of @racket[wait-for-receipt].

Each call reads the pending nonce, so sends in a row from one signer get consecutive nonces.
Sends from one signer in several threads at once may get the same one, and only one transaction with
a nonce is mined.  From a @racket[nonce-manager] each gets its own.

@examples[#:eval send-eval
          (send-signed-transaction signer recipient #:value (ether->wei "1.5")
                                   #:provider node)]}

@deftogether[(@defproc/filling[(send-transaction [from (or/c address? signer?)]
                                                 [to (or/c #f address?)])
                               #:more ([#:gas-margin gas-margin uint64/c 100000])
                               #,hash-string-contract]
              @defproc/filling[(send-transaction/receipt
                                [from (or/c address? signer?)]
                                [to (or/c #f address?)])
                               #:more ([#:gas-margin gas-margin uint64/c 100000])
                               #:waiting
                               receipt?])]{
From a signer, these are @racket[send-signed-transaction] and
@racket[send-signed-transaction/receipt] with the same arguments: a @racket[node-signer] too signs
with @tt{eth_signTransaction}, and the transaction is sent raw.

From an address, an account the node holds, the transaction to @racket[to] (@racket[#f] creates a
contract) is signed and sent by the node with @tt{eth_sendTransaction}, returning its hash, or with
@racket[send-transaction/receipt] its receipt once mined.  The fields given are sent, with
@racket[from] and @racket[to] checksummed.  A nonce not given is left to the node, and so are fees
not given, unless @racket[current-gas-price-strategy] gives a gas price.  When @racket[type], or
the fee fields given, make the transaction type 0 or 1, as for @racket[fill-transaction], a gas
price not given is the strategy's, or @tt{eth_gasPrice}, and type 1 sends an empty access list when
none is given, so the node sends that type.  A
@racket[gas-limit] not given is @tt{eth_estimateGas} of the transaction without its type, nonce and
fees, with @racket[gas-margin] added, as for @racket[fill-transaction]; an estimate that reverts
raises @racket[exn:fail:web3:rpc:revert], decoded against @racket[errors].  The node is asked for its
chain id only when @racket[chain-id] is given, and one other than the node's raises
@racket[exn:fail:web3:fill].  Fields of a type other than @racket[type], or of two types, raise
@racket[exn:fail:contract] before any request.  An answer that is not a hash raises
@racket[exn:fail:web3:sent].  Waiting and failures are as for
@racket[send-signed-transaction/receipt]; a replay of a failed transaction leaves out its nonce and
fees.

@examples[#:eval send-eval
          (define tx-hash
            "0x160f33532ea19ed394a539d14f3283627485718a567e5bb25a3cae976b5de2b9")
          (define node-account
            (mock-provider (hash "eth_estimateGas" "0x5208"
                                 "eth_sendTransaction" tx-hash)))
          (send-transaction "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266" recipient
                            #:value (ether->wei "1.5") #:provider node-account)
          (mock-provider-calls node-account)]}

@deftogether[(@defproc/filling[(replace-transaction [tx-hash #,hash-argument-contract]
                                                    [from (or/c address? signer?)]
                                                    [to (or/c #f address?)])
                               #:more ([#:gas-margin gas-margin uint64/c 100000])
                               #,hash-string-contract]
              @defproc/filling[(replace-transaction/receipt
                                [tx-hash #,hash-argument-contract]
                                [from (or/c address? signer?)]
                                [to (or/c #f address?)])
                               #:more ([#:gas-margin gas-margin uint64/c 100000])
                               #:waiting
                               receipt?])]{
@racket[send-transaction] and @racket[send-transaction/receipt] with the nonce of the pending
transaction @racket[tx-hash].  A chain mines only one transaction of an account with that nonce.  From
a signer the chain id too is the old one's, when it has one and @racket[chain-id] is not given.  A
legacy transaction signed without a chain id is replaced by one for the node's chain.  Nothing else
is kept of the old transaction.  To cancel it, send nothing to yourself.

The old transaction is read first.  One the node does not have, one already mined, one that is not
from @racket[from], and a @racket[nonce] that is not its own raise @racket[exn:fail:web3:fill], and
nothing is sent.  The old one can still be mined after it is read: then the node refuses the new one,
with @tt{nonce too low}, or never mines it.

From a signer, an old transaction of type 0, 1 or 2 must match its own hash and signature; otherwise
@racket[exn:fail:web3] is raised and nothing is signed.

The type itself is the node's word.  An old transaction that the node says is of another type, such as
3 or 4, cannot be checked: its nonce, chain id and fees are then what the node says.  If that nonce
is false, both transactions can be mined.  Give @racket[nonce] to have a false one refused.

A node takes a replacement only at higher fees; go-ethereum asks for a tenth more of each.  A fee
not given is an eighth more than the old one's, rounded up, and 1 wei where the old one is 0.  A gas
price is the one @racket[current-gas-price-strategy] gives when that is more; @tt{eth_gasPrice} is not
asked.  A priority fee and a fee cap are those a fill gives now when they are more; no strategy is
asked for them.

An old transaction with fee caps, as types 2, 3 and 4 have, is replaced by one of type 2, and any
other by one at a gas price, unless @racket[type] or the fees given say otherwise.  In place of a blob
transaction, type 3, go-ethereum takes only another blob transaction, and these do not send one.

A @racket[gas-price] given must be above the old gas price, or the old fee cap.

A fee cap given that is below the priority fee is refused, and nothing is sent.  The refusal is
@racket[exn:fail:web3:fill] when the priority fee is chosen as above, and
@racket[exn:fail:contract], as for any send, when it is given too.  Any other fee cap or priority fee
that is too low is left to the node, which refuses it with @racket[exn:fail:web3:rpc].

Below, @racket[slow-hash] is the hash of a pending transfer of 5 wei from @racket[signer] at a gas
price of 10 gwei, and @racket[pool] is a @racket[mock-provider] that answers for a node that has it.
@secref["guide-node-stuck"] has programs for a real node.

@examples[#:eval send-eval
          (replace-transaction slow-hash signer (signer-address signer)
                               #:provider pool)
          (map car (mock-provider-calls pool))
          (eval:error (replace-transaction slow-hash recipient recipient #:provider pool))]}

@deftogether[(@defproc/changing[(modify-transaction [tx-hash #,hash-argument-contract]
                                                    [from (or/c address? signer?)])
                                #,hash-string-contract]
              @defproc/changing[(modify-transaction/receipt
                                 [tx-hash #,hash-argument-contract]
                                 [from (or/c address? signer?)])
                                #:waiting
                                receipt?])]{
The pending transaction @racket[tx-hash] again, with the fields given changed and every other field
kept, its gas limit too; nothing is estimated.  With no field given it is the same transaction at
higher fees, which speeds it up.  Refusals and fees are as for @racket[replace-transaction]; fees not
given are raised, never kept.

The type is kept unless @racket[type] is given, and a field that type does not have raises
@racket[exn:fail:web3:fill].  So does an old transaction of another type than 0, 1 or 2.  One of
type 4 can be replaced instead.

@examples[#:eval send-eval
          (modify-transaction slow-hash signer #:provider pool)
          (define (last-sent node)
            (match (mock-provider-calls node)
              [(list _ ... (list _ raw))
               (signed-transaction-transaction
                (bytes->signed-transaction (hex-string->bytes raw)))]))
          (transaction-gas-price (last-sent pool))
          (transaction-value (last-sent pool))]}

@defparam[current-gas-price-strategy strategy (or/c #f (-> hash? (or/c #f uint256/c)))
          #:value #f]{
A procedure that gives the gas price, in wei, of each transaction filled or sent, those of
contracts included.  Such a transaction is type 0, or type 1 with an access list or @racket[#:type]
1.  With @racket[#f], or when the procedure gives @racket[#f], the fees are filled as
@racket[fill-transaction] and @racket[send-transaction] say.

The procedure takes the transaction's fields as given, in the object @racket[call-transaction]
sends.  It is called once for a transaction, before its gas is estimated, with
@racket[current-provider] set to the send's provider and no strategy set, so a fill or send inside
it asks no strategy.  An exception it raises ends the send.

It is not called for a transaction given @racket[#:gas-price], @racket[#:max-fee-per-gas],
@racket[#:max-priority-fee-per-gas] or @racket[#:type] 2, nor for calls and estimates.

A transaction of type 0 or 1 pays the whole of its gas price.  One of type 2 pays the base fee and
the priority fee, which may be less than its fee cap, so on a chain with base fees give
@racket[#:max-priority-fee-per-gas] rather than set a strategy.

@examples[#:eval send-eval
          (define (ten-gwei tx) (gwei->wei 10))
          (define priced
            (parameterize ([current-gas-price-strategy ten-gwei])
              (fill-transaction signer recipient #:provider node)))
          (transaction-type priced)
          (transaction-gas-price priced)]}

@defproc[(rpc-gas-price-strategy [tx hash?]) uint256/c]{
A strategy for @racket[current-gas-price-strategy] that gives @tt{eth_gasPrice} from
@racket[(current-provider)], whatever @racket[tx].  With it a transaction given no fees is type 0 or
1, at the node's gas price.}

@defproc/filling[(call-transaction [from (or/c #f address? signer?)]
                                   [to (or/c #f address?)])
                 #:more ([#:block block block-param/c "latest"])
                 bytes?]{
The return data of @tt{eth_call} of the transaction from @racket[from] to @racket[to]
(@racket[#f] runs @racket[data] as creation code) at @racket[block].  A signer gives its address
and signs nothing; @racket[#f] sends no sender.  The call carries only the fields given, less a
@racket[value] of 0 and empty @racket[data]; nothing is estimated or looked up, but a
@racket[chain-id] given is checked against the node's.  Fields of a type other than
@racket[type], or of two types, raise @racket[exn:fail:contract] before any request.  A revert
raises @racket[exn:fail:web3:rpc:revert] decoded against @racket[errors], as for
@racket[contract-call]; other errors from the node pass through unchanged, and
@racket[exn->halt] reads the halt of one that names a halt.

@examples[#:eval send-eval
          (define echo
            (mock-provider
             (hash "eth_call" (bytes->hex-string (word->bytes 42)))))
          (call-transaction #f recipient #:data (word->bytes 42) #:provider echo)
          (mock-provider-calls echo)
          (define reverting
            (mock-provider
             (lambda (method params)
               (raise-rpc-error method 3 "execution reverted" "0xdeadbeef"))))
          (define e
            (with-handlers ([exn:fail:web3:rpc:revert? values])
              (call-transaction signer recipient #:provider reverting)))
          (abi-revert-data (exn->abi-revert e))]}

@defproc/filling[(estimate-transaction [from (or/c #f address? signer?)]
                                       [to (or/c #f address?)])
                 #:more ([#:block block block-param/c "latest"])
                 exact-nonnegative-integer?]{
The gas the node estimates for the call @racket[call-transaction] makes with the same arguments:
@tt{eth_estimateGas} of the same transaction object at @racket[block], with no margin.  Arguments
are checked as @racket[call-transaction] checks them; a signer gives its address and nothing is
signed.  A @racket[gas-limit] given is the most the estimate may use.  A revert raises
@racket[exn:fail:web3:rpc:revert] decoded against @racket[errors]; other errors from the node
pass through unchanged, and @racket[exn->halt] reads the halt of one that names a halt.  An
answer of 0, or one that is not a quantity below 2@superscript{64}, raises
@racket[exn:fail:web3].

@examples[#:eval send-eval
          (define estimating (mock-provider (hash "eth_estimateGas" "0x5830")))
          (estimate-transaction signer recipient #:data (word->bytes 42)
                                #:provider estimating)
          (mock-provider-calls estimating)]}

@defstruct*[(exn:fail:web3:fill exn:fail:web3) ([reason (or/c 'chain-id 'no-base-fee 'fee-cap
                                                              'unknown 'mined 'sender 'nonce
                                                              'gas-price 'type)])]{
A transaction the node's answers cannot complete: a @racket[#:chain-id] other than the node's
(@racket['chain-id]), a type 2 transaction on a chain without a base fee (@racket['no-base-fee]), or a
@racket[#:max-fee-per-gas] below the priority fee, the node's or the one a replacement raises
(@racket['fee-cap]).  Nothing has been signed or sent.

A replacement from a signer without a @racket[#:chain-id] also raises @racket['chain-id], when the old
transaction's chain id is not the node's.

The other reasons are why a transaction cannot be replaced: the node does not have it
(@racket['unknown]), it is @racket['mined], it is from another @racket['sender], its @racket['nonce]
is not the one given, the @racket['gas-price] given is not above its own, or it is of a @racket['type]
that cannot be modified or has no such field.}

@defstruct*[(exn:fail:web3:sent exn:fail:web3)
            ([tx-hash (or/c #f string?)]
             [transaction (or/c #f signed-transaction?)]
             [cause (or/c #f exn?)])]{
Raised by a send when the transaction may have been sent and its outcome is unknown, after the
last attempt when the provider sends it again (see @secref["retries"]).  Do not call the send
again: that makes a new transaction, and both can be mined.  Send the same @racket[transaction]
again, as below: it can only be mined once.  If the node answers that it already knows it, an
earlier copy arrived.  If it answers that the nonce is too low, a transaction with that nonce has
been mined: look for the receipt of @racket[tx-hash].

@racket[transaction] is @racket[#f] when the node signed the transaction, and @racket[tx-hash]
is too when its answer was lost.  A chain mines one transaction for each nonce of an account, so a
send given a @racket[#:nonce] read before it, with
@racket[(eth-get-transaction-count address "pending")], can be made again with the same
@racket[#:nonce]: at most one of the two is mined.  When @racket[tx-hash] is set, look for its
receipt.

@racket[cause] is the error, or @racket[#f] when the node answered something other than the
hash.  When the wait ended too soon it is an @racket[exn:fail:web3:unconfirmed].  Then
@racket[wait-for-receipt] with @racket[tx-hash] and the same @racket[#:confirmations] goes on
waiting.

Failures that mean nothing was sent are raised unchanged when no earlier attempt may have arrived:
the node's refusals (@racket[exn:fail:web3:rpc]) and 4xx answers (@racket[exn:fail:web3:http]), and
transport failures at stage @racket['pool], @racket['connect] or @racket['tls], timeouts included.
A JSON-RPC error with status 502, 503 or 504 comes from a gateway, not the node, and is not one of
them.  After an earlier attempt that may have arrived, such a failure is the cause of this exception
instead, unless it is the node's refusal and the node turns out to have the transaction: then the
send succeeds, as @secref["retries"] describes.  For such a cause it is the provider that raises
this exception, so @racket[eth-send-raw-transaction] and @racket[rpc-call] can raise it too, with
@racket[transaction] @racket[#f].
An interrupted send raises @racket[exn:break:web3:sent].  A transaction mined with status 0
raises @racket[exn:fail:web3:transaction].  @racket[exn->halt] and @racket[exn->abi-revert]
return @racket[#f] for this.  A wait that learns that another transaction took the nonce raises
@racket[exn:fail:web3:replaced] itself, since the outcome is then known.

The sends are @racket[send-signed-transaction], @racket[send-signed-transaction/receipt],
@racket[send-transaction], @racket[send-transaction/receipt], @racket[replace-transaction],
@racket[replace-transaction/receipt], @racket[modify-transaction],
@racket[modify-transaction/receipt], @racket[contract-send], @racket[deploy-contract],
@racket[deploy-contract/receipt], @racket[deploy-contract-instance] and the procedures
@racket[define-contract] binds that send.

@examples[#:eval send-eval
          (define lost (box #t))
          (define flaky
            (mock-provider
             (lambda (method params)
               (when (and (equal? method "eth_sendRawTransaction")
                          (box-cas! lost #t #f))
                 (raise (exn:fail:web3:transport
                         "eth_sendRawTransaction: the connection to node:8545 ended"
                         (current-continuation-marks)
                         method "node" 8545 'response #f)))
               (hash-ref answers method))))
          (define e
            (with-handlers ([exn:fail:web3:sent? values])
              (send-signed-transaction signer recipient #:value (ether->wei "1.5")
                                       #:provider flaky)))
          (exn-message e)
          (eth-send-raw-transaction
           (bytes->hex-string
            (signed-transaction->bytes (exn:fail:web3:sent-transaction e)))
           #:provider flaky)]}

@defstruct*[(exn:break:web3:sent exn:break)
            ([tx-hash (or/c #f string?)]
             [transaction (or/c #f signed-transaction?)])]{
Raised by a send when a break, such as Ctrl-C, interrupts it and the transaction may have been
sent.  The message gives the hash, or the sender when the node signs and has not answered.  The
fields, and what to do next, are as for @racket[exn:fail:web3:sent].

Handlers for @racket[exn:break?] catch it, and those for @racket[exn:fail?] do not.  A break
before the transaction is handed to the provider is raised unchanged, and so are
@racket[exn:break:hang-up] and @racket[exn:break:terminate] at any time.}
