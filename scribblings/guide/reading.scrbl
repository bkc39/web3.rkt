#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "reading"]{Reading the Chain}

@section[#:tag "guide-chain-state"]{Chain State}

Quantities are exact integers: balances in wei, nonces, gas and block numbers.  Receipts, blocks
and transactions are values with accessors such as @racket[receipt-block-number], as in
@secref["concepts"]; @racket[eth-call] and the other endpoints take hash tables whose data may
be bytes.

A node such as anvil holds keys for its accounts and signs for them.
@racket[send-transaction/receipt] sends a transaction from one of them, its fields given as
keywords, and returns its receipt once it is mined; @racket[send-transaction] returns its hash at
once.  The node gives each transaction a sender sends its next nonce.

@racketblock[
(define (print-accounts alice bob)
  (printf "alice nonce ~a, bob ~a ether\n"
          (eth-get-transaction-count alice)
          (wei->string (eth-get-balance bob))))]

Here alice sends bob one ether: bob's balance goes from 10000 to 10001 ether, and alice's nonce
from 0 to 1.

@racketblock[
(with-anvil ()
  (match-define (list alice bob _ ...) (eth-accounts))
  (print-accounts alice bob)
  (define receipt (send-transaction/receipt alice bob #:value (ether->wei 1)))
  (printf "block ~a, gas used ~a, succeeded ~a\n"
          (receipt-block-number receipt)
          (receipt-gas-used receipt)
          (receipt-succeeded? receipt))
  (print-accounts alice bob))]

Blocks and transactions are read as in @secref["guide-blocks"], and code and storage the same
way; @secref["Ethereum_Endpoints"] lists the endpoints.  A transaction signed here, not by the node, is sent as in
@secref["guide-sending"].

See @filepath{examples/01-chain-state.rkt}.

@section[#:tag "guide-blocks"]{Blocks and Transactions}

A block read with @racket[#:full-transactions? #t] holds its transactions as
@racket[transaction-info?] values, with accessors such as @racket[transaction-info-type] and
@racket[transaction-info-value]; without, it holds their hashes.  Quantities are exact integers in wei, as everywhere.

@racketblock[
(define (print-transaction tx)
  (printf "  type ~a nonce ~a, ~a ether from ~a\n"
          (transaction-info-type tx)
          (transaction-info-nonce tx)
          (wei->string (transaction-info-value tx))
          (transaction-info-from tx)))]

Started with @tt{--no-mining}, anvil holds what it is sent until @racket[anvil-mine], so alice's
legacy, EIP-2930 and EIP-1559 transfers land in one block.
@racket[transaction-info->signed-transaction] rebuilds the legacy one as it was signed and
recovers alice as its sender.  @racket[eth-fee-history] gives, for each block, the priority fee
paid at the 25th and 75th percentiles of gas: none in the empty block 0, 1 and 2 gwei in block 1.
Its base fees have one entry more than its blocks: the last is the next block's.

@racketblock[
(with-anvil (#:args '("--no-mining"))
  (match-define (list alice bob _ ...) (eth-accounts))
  (send-transaction alice bob #:value (ether->wei 1) #:type 0)
  (send-transaction alice bob #:value (ether->wei 2) #:type 1)
  (send-transaction alice bob #:value (ether->wei 3)
                    #:max-priority-fee-per-gas (gwei->wei 2) #:max-fee-per-gas (gwei->wei 5))
  (anvil-mine)
  (define block (eth-get-block-by-number "latest" #:full-transactions? #t))
  (define transactions (block-transactions block))
  (printf "block ~a, gas used ~a, base fee ~a gwei, ~a transactions\n"
          (block-number block)
          (block-gas-used block)
          (wei->string (block-base-fee-per-gas block) 'gwei)
          (length transactions))
  (for-each print-transaction transactions)
  (match-define (list legacy _ _) transactions)
  (printf "legacy transaction rebuilt, signed by ~a\n"
          (signed-transaction-sender (transaction-info->signed-transaction legacy)))
  (define history (eth-fee-history 2 "latest" '(25 75)))
  (for ([height (in-naturals (fee-history-oldest-block history))]
        [rewards (in-list (fee-history-reward history))])
    (match-define (list low high) rewards)
    (printf "fee history, block ~a: priority fees ~a and ~a gwei\n"
            height (wei->string low 'gwei) (wei->string high 'gwei)))
  (printf "next base fee ~a gwei\n"
          (wei->string (last (fee-history-base-fee-per-gas history)) 'gwei)))]

@secref["Transactions_on_Chain"] and @secref["eth-block"] list every field of a transaction, a
block and a fee history.

See @filepath{examples/15-blocks.rkt}.
