#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "reading"]{Reading the Chain}
@(define ev (make-anvil-eval "guide-reading"))

This chapter reads a chain: an account's nonce and balance, the receipt of a transfer, the blocks
and transactions it lands in, and the fees they paid.  The examples run against a fresh anvil;
@racket[with-anvil] starts one in your own programs.

@section[#:tag "guide-chain-state"]{Chain State}

alice and bob are anvil's first two accounts.  An account's nonce counts the transactions it has
sent.

@examples[#:eval ev
          #:label #f
          (match-define (list alice bob _ ...) (eth-accounts))
          (eth-get-transaction-count alice)
          (wei->string (eth-get-balance bob))]

@racket[send-transaction/receipt] sends a transaction from one of them, its fields given as
keywords, and returns its receipt once it is mined; @racket[send-transaction] returns its hash at
once.  The node signs with alice's key and gives the transaction alice's next nonce.  Here alice
sends bob one ether.

@examples[#:eval ev
          #:label #f
          (define receipt
            (send-transaction/receipt alice bob #:value (ether->wei 1)))
          (receipt-succeeded? receipt)
          (receipt-block-number receipt)
          (receipt-gas-used receipt)
          (eth-get-transaction-count alice)
          (wei->string (eth-get-balance bob))]

@secref["endpoints"] in the Reference lists the endpoints; @secref["guide-sending"] signs in
Racket, not on the node.

See @filepath{examples/01-chain-state.rkt}.

@section[#:tag "guide-blocks"]{Blocks and Transactions}

A block read with @racket[#:full-transactions? #t] holds its transactions as
@racket[transaction-info?] values; without, it holds their hashes.

A transaction has one of three types, named after the proposals that added them.  Here alice sends
a legacy, an EIP-2930 and an EIP-1559 transfer.

@examples[#:eval ev
          #:label #f
          (define legacy-receipt
            (send-transaction/receipt alice bob #:value (ether->wei 1) #:type 0))
          (define access-list-receipt
            (send-transaction/receipt alice bob #:value (ether->wei 2) #:type 1))
          (define dynamic-fee-receipt
            (send-transaction/receipt alice bob #:value (ether->wei 3)
                                      #:max-priority-fee-per-gas (gwei->wei 2)
                                      #:max-fee-per-gas (gwei->wei 5)))
          (map receipt-block-number
               (list legacy-receipt access-list-receipt dynamic-fee-receipt))
          (define number (receipt-block-number legacy-receipt))
          (define block (eth-get-block-by-number number #:full-transactions? #t))
          (block-timestamp block)
          (block-base-fee-per-gas block)
          (define legacy-tx (first (block-transactions block)))
          (transaction-info-type legacy-tx)
          (transaction-info-value legacy-tx)
          (block-transactions (eth-get-block-by-number number))]

See @filepath{examples/15-blocks.rkt}, where the three share a block.

@racket[transaction-info->signed-transaction] rebuilds a transaction as it was signed and recovers
its sender.

@examples[#:eval ev
          #:label #f
          (signed-transaction-sender
           (transaction-info->signed-transaction legacy-tx))]

Gas measures the work a transaction asks of the chain, and each unit of it pays two fees.  The base
fee is set by the chain for each block, from how full the blocks before it were.  The priority fee
goes to whoever makes the block.  @racket[eth-fee-history] gives, for each block, the priority fee
paid at the 25th and 75th percentiles of gas.  Its base fees have one entry more than its blocks:
the last is the next block's.

@examples[#:eval ev
          #:label #f
          (define history (eth-fee-history 3 "latest" '(25 75)))
          (fee-history-reward history)
          (fee-history-base-fee-per-gas history)]

@secref["eth-transaction-info"] and @secref["eth-block"] in the Reference list every field of a
transaction, a block and a fee history.

@(close-eval ev)
