#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-uniswap"]{Reading Uniswap}
@(define ev (make-mainnet-eval))

This chapter reads a Uniswap pair on mainnet with contracts bound by hand, asks version 3 for a
quote, then tries a swap on a local copy.

@section[#:tag "guide-uniswap-contracts"]{The Contracts}

Uniswap is an exchange made of contracts on mainnet.  In its version 2, which most of this chapter
uses, a pair is a contract that holds two tokens and trades one for the other, at a price set by
how much of each it holds.  The router is the contract a program asks for a price or a swap.

A program needs only the functions it uses, written as Solidity declares them.  A token's
@tt{balanceOf} reads an address's balance.

@examples[#:eval ev
          #:label #f
          (define-contract token
            "function balanceOf(address owner) view returns (uint256)")]

A declaration in a string may be split over lines, and its parameter names are optional.  It can
also be written as an s-expression, whose grammar @secref["abi-descriptions"] in the Reference
gives: a parameter is its name and its type, and @tt{address[]} is @racket[(array address)].  The router
quotes a trade with @tt{getAmountsOut} and makes one with @tt{swapExactETHForTokens}, which the
last section uses.

@examples[#:eval ev
          #:label #f
          (define-contract router
            "function getAmountsOut(uint256, address[]) view returns (uint256[])"
            (function swapExactETHForTokens
                      ([amountOutMin uint256] [path (array address)]
                       [to address] [deadline uint256])
                      #:payable))]

A pair logs a @tt{Swap} event for each trade, with the amount of each token that went in and came
out.

@examples[#:eval ev
          #:label #f
          (define-contract pair
            (event Swap ([sender address #:indexed]
                         [amount0In uint256]
                         [amount1In uint256]
                         [amount0Out uint256]
                         [amount1Out uint256]
                         [to address #:indexed])))]

A pair trades tokens, and ether is not one.  WETH, wrapped ether, is a token worth one ether each,
and USDC a token worth about one US dollar each.  These are the addresses of both tokens, the
router and their pair.

@examples[#:eval ev
          #:label #f
          (define weth "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2")
          (define usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")
          (define uniswap-router "0x7a250d5630B4cF539739dF2C5dAcb4c659F2488D")
          (define usdc/weth "0xB4e16d0168e52d35CaCD2c6185b44281Ec28C9Dc")]

@section[#:tag "guide-uniswap-pool"]{What the Pair Holds}

A program reads mainnet through a node, here a public one made the current provider.

@examples[#:eval ev
          #:label #f
          (define mainnet "https://ethereum-rpc.publicnode.com")
          (eval:alts (current-provider (url->http-provider mainnet)) (void))]

The answers here were recorded from mainnet at block 26641957, on 16 December 2026.  Your run gives
other numbers.  The reads name one block, read once, as in @secref["guide-node-blocks"].

@examples[#:eval ev
          #:label #f
          (define head (eth-block-number))
          head]

A balance is an integer of the token's smallest unit.  USDC has 6 decimals, so
@racket[wei->string] with 6 writes it in whole USDC.  WETH has 18, as ether does.

@examples[#:eval ev
          #:label #f
          (wei->string (token-balance-of usdc usdc/weth #:block head) 6)
          (wei->string (token-balance-of weth usdc/weth #:block head))]

@tt{getAmountsOut} quotes a trade along a path of tokens: the amount of each, from the amount paid
in to the amount bought, after each pair's fee.  Here one WETH buys USDC.

@examples[#:eval ev
          #:label #f
          (define amounts
            (router-get-amounts-out uniswap-router (ether->wei 1) (list weth usdc)
                                    #:block head))
          (wei->string (second amounts) 6)]

@section[#:tag "guide-uniswap-swaps"]{The Latest Swaps}

@racket[contract-logs] reads the pair's swaps in the last hundred blocks.  The recording holds four
of the 26.

@examples[#:eval ev
          #:label #f
          (define swaps
            (contract-logs usdc/weth pair-swap-event
                           #:from-block (- head 99) #:to-block head))]

@tt{amount0In} is the USDC a swap paid in, since USDC is the pair's first token and WETH its
second.  @racket[pair-gain] is what the pair gained of one token: what came in less what went out.

@examples[#:eval ev
          #:label #f
          (define (pair-gain swap in out)
            (- (event-log-ref swap in) (event-log-ref swap out)))
          (for ([swap (in-list swaps)])
            (printf "~a USDC, ~a WETH\n"
                    (wei->string (pair-gain swap 'amount0In 'amount0Out) 6)
                    (wei->string (pair-gain swap 'amount1In 'amount1Out))))]

@filepath{examples/17-mainnet.rkt} is the whole program.  It reads from the node
@envvar{ETH_RPC_URL} names, or from this public one when that is not set.

@section[#:tag "guide-uniswap-v3"]{A Quote from Version 3}

In version 3 two tokens have a pool for each fee, and the contract QuoterV2 quotes a trade.  Its
@tt{quoteExactInputSingle} takes one struct, whose fields the binding names.

@examples[#:eval ev
          #:label #f
          (define-contract quoter
            (function quoteExactInputSingle
                      ([params (struct [tokenIn address]
                                       [tokenOut address]
                                       [amountIn uint256]
                                       [fee uint24]
                                       [sqrtPriceLimitX96 uint160])])
                      #:returns ([amountOut uint256]
                                 [sqrtPriceX96After uint160]
                                 [initializedTicksCrossed uint32]
                                 [gasEstimate uint256])))
          (define quoter-v2 "0x61fFE014bA17989E743c5F6cB21bF9697530B21e")]

The function is not @tt{view}, so @racketidfont{quoter-quote-exact-input-single} sends a
transaction, whose receipt holds no quote.  The same name followed by @racketidfont{/call} calls it
and gives its results.  The struct is a hash by field name.  This is the trade quoted above, one
WETH for USDC, in the pool whose fee is 500 millionths, 0.05%, with no limit on the price.

@examples[#:eval ev
          #:label #f
          (define-values (bought price-after ticks-crossed gas)
            (quoter-quote-exact-input-single/call
             quoter-v2
             (hash 'tokenIn weth
                   'tokenOut usdc
                   'amountIn (ether->wei 1)
                   'fee 500
                   'sqrtPriceLimitX96 0)
             #:block head))
          (wei->string bought 6)]

@section[#:tag "guide-uniswap-swap"]{Trying a Swap}

A send on mainnet costs real ether.  anvil started with @DFlag{fork-url} and a node's URL is a
local copy of mainnet instead: it fetches mainnet's state from the node as it needs it, and keeps
its own changes to itself.  Its accounts hold test ether, so a send costs nothing.

The copy keeps mainnet's chain id, 1, so what is signed for it is valid on mainnet too.  The sends
here are from anvil's accounts, whose keys are public anyway.  A program that signs with a key of
its own gives anvil @DFlag{chain-id} and another id, or uses a key that holds nothing on mainnet.

@tt{swapExactETHForTokens} pays the ether sent with it into the path's first pair, as WETH, and
sends what it buys to an address.  The swap reverts if it would buy less than its minimum, as when
the price has moved before it is mined; here the minimum is 1% under the quote.  It also reverts
after its deadline, a time in seconds since 1970 as a block's timestamp is; here ten minutes after
the latest block.

The swap is given its gas, not an estimate.  A pair does more work in its first trade at a new time
than in the next at the same time, so an estimate made at the time of a block in which the pair
traded is too low for a swap in a later one.  Gas that is not used is not paid for.

@racketblock[
(with-anvil (#:args (list "--fork-url" mainnet))
  (define alice (first (eth-accounts)))
  (define path (list weth usdc))
  (define quoted
    (second (router-get-amounts-out uniswap-router (ether->wei 1) path)))
  (define minimum (quotient (* quoted 99) 100))
  (define deadline
    (+ (block-timestamp (eth-get-block-by-number "latest")) 600))
  (router-swap-exact-eth-for-tokens uniswap-router
                                    minimum path alice deadline
                                    #:from alice #:value (ether->wei 1)
                                    #:gas 300000)
  (wei->string (token-balance-of usdc alice) 6))]

@exec{anvil --help} lists its other options.

@(close-eval ev)
