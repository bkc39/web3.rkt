#lang racket/base

;; Structs by field name: descriptions with field names over random types, and
;; the by-name value of a positional one, worked out from the s-expression
;; alone, so it does not depend on the code under test.

(require (only-in racket/list check-duplicates)
         racket/match
         web3
         "../abi-gen.rkt"
         "../util.rkt")

(provide by-name
         nameless
         quote-arguments
         quote-call-data
         quote-struct
         quoter-items
         random-call
         swap-key
         swap-key-names
         usdc
         weth)

(define weth "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2")
(define usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")

;; Uniswap's V3 QuoterV2, on mainnet at 0x61fFE014bA17989E743c5F6cB21bF9697530B21e.
(define quoter-items
  '((function quoteExactInputSingle
              ([params (struct [tokenIn address] [tokenOut address] [amountIn uint256]
                               [fee uint24] [sqrtPriceLimitX96 uint160])])
              #:returns ([amountOut uint256] [sqrtPriceX96After uint160]
                         [initializedTicksCrossed uint32] [gasEstimate uint256]))))

(define quote-arguments (list weth usdc (ether->wei 1) 500 0))
(define quote-struct
  (hasheq 'tokenIn weth 'tokenOut usdc 'amountIn (ether->wei 1) 'fee 500 'sqrtPriceLimitX96 0))

;; cast 1.8.4 calldata "quoteExactInputSingle((address,address,uint256,uint24,uint160))"
;;   "(0xC02a...,0xA0b8...,1000000000000000000,500,0)"
(define quote-call-data
  (string-append
   "0xc6a5026a"
   "000000000000000000000000c02aaa39b223fe8d0a0e5c4f27ead9083c756cc2"
   "000000000000000000000000a0b86991c6218b36c1d19d4a2e9eb0ce3606eb48"
   "0000000000000000000000000000000000000000000000000de0b6b3a7640000"
   "00000000000000000000000000000000000000000000000000000000000001f4"
   "0000000000000000000000000000000000000000000000000000000000000000"))

(define swap-key (list usdc weth 500 10 zero-address))
(define swap-key-names
  (hasheq 'currency0 usdc 'currency1 weth 'fee 500 'tickSpacing 10 'hooks zero-address))

(define (nameless spec)
  (match spec
    [(list-rest 'array e k) (list* 'array (nameless e) k)]
    [(cons 'tuple cs) (cons 'tuple (map nameless cs))]
    [(cons 'struct (list (list _ ts) ...)) (cons 'tuple (map nameless ts))]
    [_ spec]))

;; v, positional, with every struct of distinctly named fields that hash? picks as a hash.
(define (by-name spec v #:hash? [hash? (lambda () #t)])
  (let loop ([spec spec] [v v])
    (match spec
      [(list-rest 'array e _) (map (lambda (x) (loop e x)) v)]
      [(cons 'tuple cs) (map loop cs v)]
      [(cons 'struct (list (list names ts) ...))
       (define vs (map loop ts v))
       (if (and (andmap values names) (not (check-duplicates names eq?)) (hash?))
           (make-immutable-hasheq (map cons names vs))
           vs)]
      [_ v])))

;; (values specs positional): types with field names, and values of them.
(define (random-call prng #:all? [all? #f])
  (define types (random-abi-types prng #:min-count 1))
  (values (map (lambda (t) (name-fields prng t #:all? all?)) types)
          (map (lambda (t) (random-abi-value prng t #:cast-safe? #t)) types)))
