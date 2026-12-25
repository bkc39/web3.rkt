#lang racket/base

(require (only-in racket/list second)
         web3)

(define-contract token #:file "contracts/out/Permit.sol/Permit.json")

(define key
  (hex-string->secret-key "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
(define alice (secret-key->address key))

(define permit-types
  '((Permit [owner address]
            [spender address]
            [value uint256]
            [nonce uint256]
            [deadline uint256])))

(define (alice-permit gold spender value deadline)
  (typed-data permit-types
              'Permit
              (hash 'name (token-name gold)
                    'version "1"
                    'chainId (eth-chain-id)
                    'verifyingContract gold)
              (hash 'owner alice
                    'spender spender
                    'value value
                    'nonce (token-nonces gold alice)
                    'deadline deadline)))

(define (submit gold permit sig from)
  (define (field name)
    (hash-ref (typed-data-message permit) name))
  (token-permit gold (field 'owner) (field 'spender) (field 'value) (field 'deadline)
                (signature-v sig) (word->bytes (signature-r sig)) (word->bytes (signature-s sig))
                #:from from))

(module+ main
  (with-anvil ()
    (define bob (second (eth-accounts)))
    (define gold (token-deploy "Gold" 1000 #:from alice))
    (define deadline (+ (block-timestamp (eth-get-block-by-number "latest")) 3600))
    (define permit (alice-permit gold bob 250 deadline))
    (printf "domain separator is the token's: ~a\n"
            (equal? (typed-data-domain-separator permit) (token-domain-separator gold)))
    (define sig (sign-typed-data key permit))
    (printf "signed by ~a, nonce ~a\n"
            (recover-typed-data-address sig permit) (token-nonces gold alice))
    (submit gold permit sig bob)
    (printf "bob may spend ~a, nonce ~a\n"
            (token-allowance gold alice bob) (token-nonces gold alice))
    (token-transfer-from gold alice bob 250 #:from bob)
    (printf "bob holds ~a, alice ~a\n" (token-balance-of gold bob) (token-balance-of gold alice))
    (printf "transactions alice has sent, with the deployment: ~a\n"
            (eth-get-transaction-count alice))
    (with-handlers ([exn:fail:web3:rpc:revert?
                     (lambda (e)
                       (printf "the same permit again: ~a\n"
                               (abi-revert-name (exn->abi-revert e))))])
      (submit gold permit sig bob))))
