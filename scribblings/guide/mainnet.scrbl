#lang scribble/manual
@(require "../utils.rkt")

@(define mainnet-guide-eval (make-base-eval '(require web3)))

@title[#:tag "guide-mainnet"]{Real Nodes}

This program reads Ethereum mainnet from a public node, with no key and no account: what a
Uniswap pool of USDC and ether holds, what one ether buys there, and the pool's latest swaps.

@racketblock[
(define-contract token
  "function balanceOf(address owner) view returns (uint256)")

(define-contract router
  "function getAmountsOut(uint256 amountIn, address[] path) view returns (uint256[] amounts)")

(define-contract pair
  "event Swap(address indexed sender, uint256 amount0In, uint256 amount1In, uint256 amount0Out, uint256 amount1Out, address indexed to)")

(define weth "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2")
(define usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")
(define uniswap-router "0x7a250d5630B4cF539739dF2C5dAcb4c659F2488D")
(define usdc/weth "0xB4e16d0168e52d35CaCD2c6185b44281Ec28C9Dc")]

A swap pays one token in and takes the other out.  The pool's first token is USDC, which has 6
decimals.

@racketblock[
(define (pool-gain swap in out)
  (- (event-log-ref swap in) (event-log-ref swap out)))

(define (print-swap swap)
  (printf "  ~a USDC, ~a ether\n"
          (wei->string (pool-gain swap 'amount0In 'amount0Out) 6)
          (wei->string (pool-gain swap 'amount1In 'amount1Out))))]

A hosted node's URL usually carries a key, so keep it out of the source, for example in
@tt{ETH_RPC_URL}.  Every read here names the same block, so they all see the same state.

@racketblock[
(define node
  (url->http-provider (or (getenv "ETH_RPC_URL") "https://ethereum-rpc.publicnode.com")))
(with-provider node
  (define head (eth-block-number))
  (printf "chain ~a, block ~a\n" (eth-chain-id) head)
  (printf "in the pool: ~a USDC and ~a ether\n"
          (wei->string (token-balance-of usdc usdc/weth #:block head) 6)
          (wei->string (token-balance-of weth usdc/weth #:block head)))
  (match-define (list _ bought)
    (router-get-amounts-out uniswap-router (ether->wei 1) (list weth usdc) #:block head))
  (printf "1 ether buys ~a USDC\n" (wei->string bought 6))
  (define start (- head 99))
  (printf "what the pool gained in each swap since block ~a\n" start)
  (for ([swap (in-list (contract-logs usdc/weth pair-swap-event
                                      #:from-block start #:to-block head))])
    (print-swap swap)))]

Many public nodes serve only recent blocks without a key, and most limit the blocks in one
request for logs.  @racket[#:chunk] splits a long range into requests of that many blocks.

A hosted node can be out of reach, slow, busy or unwilling, and each raises an exception of its
own.  A timeout is also a transport failure, and a refusal with an HTTP status also a refusal, so
the narrower kind is tested first.

@examples[#:eval mainnet-guide-eval
          (define (trouble e)
            (cond
              [(exn:fail:web3:timeout? e) "too slow"]
              [(exn:fail:web3:transport? e) "unreachable"]
              [(exn:fail:web3:http? e) (format "HTTP ~a" (exn:fail:web3:http-status e))]
              [(exn:fail:web3:rpc:http? e) (format "HTTP ~a" (exn:fail:web3:rpc:http-status e))]
              [(exn:fail:web3:rpc? e) (format "refused: ~a" (exn:fail:web3:rpc-rpc-message e))]
              [else (raise e)]))
          (with-handlers ([exn:fail:web3? trouble])
            (eth-block-number #:provider (url->http-provider "http://127.0.0.1:1")))
          (with-handlers ([exn:fail:web3? trouble])
            (eth-block-number #:provider (mock-provider (hash))))]

Reads are tried again by themselves when the node is busy: see @secref["retries"].

See @filepath{examples/17-mainnet.rkt}.
