#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "reading"]{Reading the Chain}
@(define ev (make-anvil-eval "guide-reading"))

The examples in this chapter run against a fresh anvil; @racket[(with-anvil () ....)] or
@racket[start-anvil] gives you one.

@section[#:tag "guide-chain-state"]{Chain State}

Quantities are exact integers: balances in wei, nonces, gas and block numbers.  Receipts, blocks
and transactions are values with accessors such as @racket[receipt-block-number], as in
@secref["concepts"]; @racket[eth-call] and the other endpoints take hash tables whose data may
be bytes.

A node such as anvil holds keys for its accounts and signs for them.

@examples[#:eval ev
          (match-define (list alice bob _ ...) (eth-accounts))
          (eth-get-transaction-count alice)
          (wei->string (eth-get-balance bob))]

@racket[send-transaction/receipt] sends a transaction from one of them, its fields given as
keywords, and returns its receipt once it is mined; @racket[send-transaction] returns its hash at
once.  The node gives each transaction a sender sends its next nonce.  Here alice sends bob one
ether.

@examples[#:eval ev
          (define receipt (send-transaction/receipt alice bob #:value (ether->wei 1)))
          receipt
          (receipt-succeeded? receipt)
          (eth-get-transaction-count alice)
          (wei->string (eth-get-balance bob))]

Blocks and transactions are read as in @secref["guide-blocks"], and code and storage the same
way; @secref["endpoints"] lists the endpoints.  A transaction signed here, not by the node, is
sent as in @secref["guide-sending"].

See @filepath{examples/01-chain-state.rkt}.

@section[#:tag "guide-blocks"]{Blocks and Transactions}

A block read with @racket[#:full-transactions? #t] holds its transactions as
@racket[transaction-info?] values, with accessors such as @racket[transaction-info-type] and
@racket[transaction-info-value]; without, it holds their hashes.

Here alice sends a legacy, an EIP-2930 and an EIP-1559 transfer, each mined in a block of its own.

@examples[#:eval ev
          (send-transaction/receipt alice bob #:value (ether->wei 1) #:type 0)
          (send-transaction/receipt alice bob #:value (ether->wei 2) #:type 1)
          (send-transaction/receipt alice bob #:value (ether->wei 3)
                                    #:max-priority-fee-per-gas (gwei->wei 2)
                                    #:max-fee-per-gas (gwei->wei 5))
          (define block (eth-get-block-by-number 2 #:full-transactions? #t))
          block
          (block-transactions block)
          (block-transactions (eth-get-block-by-number 2))]

@racket[transaction-info->signed-transaction] rebuilds a transaction as it was signed and recovers
its sender.

@examples[#:eval ev
          (define legacy (first (block-transactions block)))
          (signed-transaction-sender (transaction-info->signed-transaction legacy))]

@racket[eth-fee-history] gives, for each block, the priority fee paid at the 25th and 75th
percentiles of gas.  Its base fees have one entry more than its blocks: the last is the next
block's.

@examples[#:eval ev
          (define history (eth-fee-history 3 "latest" '(25 75)))
          history
          (fee-history-reward history)
          (fee-history-base-fee-per-gas history)]

@secref["eth-transaction-info"] and @secref["eth-block"] list every field of a transaction, a
block and a fee history.

@(close-eval ev)
