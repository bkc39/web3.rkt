#lang racket/base

(require racket/match
         web3)

(define-contract token
  "function balanceOf(address owner) view returns (uint256)")

(define-contract router
  "function getAmountsOut(uint256 amountIn, address[] path) view returns (uint256[] amounts)")

(define-contract pair
  "event Swap(address indexed sender, uint256 amount0In, uint256 amount1In, uint256 amount0Out, uint256 amount1Out, address indexed to)")

(define weth "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2")
(define usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")
(define uniswap-router "0x7a250d5630B4cF539739dF2C5dAcb4c659F2488D")
(define usdc/weth "0xB4e16d0168e52d35CaCD2c6185b44281Ec28C9Dc")

(define (print-swap swap)
  (match (map (lambda (name) (event-log-ref swap name))
              '(amount0In amount1In amount0Out amount1Out))
    [(list usdc-in 0 0 weth-out)
     (printf "  ~a USDC for ~a ether\n" (wei->string usdc-in 6) (wei->string weth-out))]
    [(list 0 weth-in usdc-out 0)
     (printf "  ~a ether for ~a USDC\n" (wei->string weth-in) (wei->string usdc-out 6))]
    [(list usdc-in weth-in usdc-out weth-out)
     (printf "  ~a USDC and ~a ether for ~a USDC and ~a ether\n"
             (wei->string usdc-in 6) (wei->string weth-in)
             (wei->string usdc-out 6) (wei->string weth-out))]))

(module+ main
  (with-provider (url->http-provider (or (getenv "ETH_RPC_URL") "https://ethereum-rpc.publicnode.com"))
    (define head (eth-block-number))
    (printf "chain ~a, block ~a\n" (eth-chain-id) head)
    (printf "in the pool: ~a USDC and ~a ether\n"
            (wei->string (token-balance-of usdc usdc/weth #:block head) 6)
            (wei->string (token-balance-of weth usdc/weth #:block head)))
    (match-define (list _ bought)
      (router-get-amounts-out uniswap-router (ether->wei 1) (list weth usdc) #:block head))
    (printf "1 ether buys ~a USDC\n" (wei->string bought 6))
    (printf "swaps in the last 100 blocks\n")
    (for-each print-swap
              (contract-logs usdc/weth pair-swap-event #:from-block (- head 99) #:to-block head))))
