#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-uniswap"]{Reading Uniswap}
@(define ev (make-mainnet-eval))

This chapter reads a Uniswap pool on mainnet with contracts bound by hand, then tries a swap on a
local copy.

@section[#:tag "guide-uniswap-contracts"]{The Contracts}

Uniswap is an exchange made of contracts on mainnet, the public Ethereum chain.  A token is a
contract that keeps a balance for each address.  A pool holds two tokens and trades one for the
other, at a price set by how much of each it holds.  In version 2 of Uniswap, used here, a pool is
called a pair.  The router is the contract a program asks for a price or a swap.

A program needs only the functions it uses, written as Solidity declares them.  A token's
@tt{balanceOf} reads an address's balance.

@examples[#:eval ev
          #:label #f
          (define-contract token
            "function balanceOf(address owner) view returns (uint256)")]

A declaration in a string is one line, and its parameter names are optional.  A longer one is
written as an s-expression, in which a parameter is its name and its type, and @tt{address[]} is
@racket[(array address)].  The router quotes a trade with @tt{getAmountsOut} and makes one with
@tt{swapExactETHForTokens}, which the last section uses.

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

A pool trades tokens, and ether is not one.  WETH, wrapped ether, is a token worth one ether each,
and USDC a token worth about one US dollar each.  These are the addresses of both tokens, the
router and their pair.

@examples[#:eval ev
          #:label #f
          (define weth "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2")
          (define usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")
          (define uniswap-router "0x7a250d5630B4cF539739dF2C5dAcb4c659F2488D")
          (define usdc/weth "0xB4e16d0168e52d35CaCD2c6185b44281Ec28C9Dc")]

@secref["abi-descriptions"] in the Reference gives the s-expression form of every declaration.

@section[#:tag "guide-uniswap-pool"]{What the Pool Holds}

The answers here were recorded from mainnet at block 26641957, on 16 December 2026.  A run of your
own gives other numbers.  The reads name one block, read once, as in @secref["guide-node-blocks"].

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
in to the amount bought, after the pool's fee.  Here one ether's worth of WETH buys USDC.

@examples[#:eval ev
          #:label #f
          (define amounts
            (router-get-amounts-out uniswap-router (ether->wei 1) (list weth usdc)
                                    #:block head))
          (wei->string (second amounts) 6)]

@section[#:tag "guide-uniswap-swaps"]{The Latest Swaps}

@racket[contract-logs] reads the pair's swaps in the last hundred blocks.  Those blocks hold 26
swaps, and the recording kept four of them.

@examples[#:eval ev
          #:label #f
          (define swaps
            (contract-logs usdc/weth pair-swap-event
                           #:from-block (- head 99) #:to-block head))]

USDC is the pair's first token and WETH its second, so @tt{amount0In} is the USDC a swap paid in.
@racket[event-log-ref] reads each amount, and @racket[pool-gain] is what the pool gained of one
token: what came in less what went out.

@examples[#:eval ev
          #:label #f
          (define (pool-gain swap in out)
            (- (event-log-ref swap in) (event-log-ref swap out)))
          (for ([swap (in-list swaps)])
            (printf "~a USDC, ~a ether\n"
                    (wei->string (pool-gain swap 'amount0In 'amount0Out) 6)
                    (wei->string (pool-gain swap 'amount1In 'amount1Out))))]

@filepath{examples/17-mainnet.rkt} is the whole program, and reads from a node of your choice.

@section[#:tag "guide-uniswap-swap"]{Trying a Swap}

A send on mainnet costs real ether.  anvil started with @DFlag{fork-url} and a node's URL is a
local copy of mainnet instead: it fetches mainnet's state from the node as it needs it, and keeps
its own changes to itself.  Its accounts hold test ether, so a send costs nothing.  Give it
@DFlag{chain-id} @tt{31337} as well, since a fork keeps mainnet's chain id, 1, and a transaction
signed for chain 1 is valid on mainnet too.

@tt{swapExactETHForTokens} pays the ether sent with it into the path's first pool, as WETH, and
sends what it buys to an address.  Its minimum is the least it may buy: if the price moves against
the trade before it is mined, the swap reverts.  Its deadline is a time, in seconds since 1970 as a
block's timestamp is, after which the router refuses the swap: a transaction that waits too long
is not mined at a stale price.  Here alice, anvil's first account, takes a minimum 1% under the
quote and a deadline ten minutes after the latest block.

@racketblock[
(define mainnet "https://ethereum-rpc.publicnode.com")

(with-anvil (#:args (list "--fork-url" mainnet "--chain-id" "31337"))
  (define alice (first (eth-accounts)))
  (define path (list weth usdc))
  (define quoted
    (second (router-get-amounts-out uniswap-router (ether->wei 1) path)))
  (define minimum (quotient (* quoted 99) 100))
  (define deadline
    (+ (block-timestamp (eth-get-block-by-number "latest")) 600))
  (router-swap-exact-eth-for-tokens uniswap-router
                                    minimum path alice deadline
                                    #:from alice #:value (ether->wei 1))
  (wei->string (token-balance-of usdc alice) 6))]

@secref["anvil"] in the Reference lists anvil's other options.

@(close-eval ev)
