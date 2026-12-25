#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-permit"]{Permits}
@(define ev (make-anvil-eval "guide-permit" #:directory permit-directory))

A permit, @hyperlink["https://eips.ethereum.org/EIPS/eip-2612"]{ERC-2612}, is an allowance given by
signature: the owner of some tokens signs who may spend how many of them, and until when.  Anyone
can hand the signature to the token, so the owner sends no transaction and pays no fee.

The examples run against a fresh anvil.  The token is web3's example
@filepath{examples/contracts/Permit.sol}, and the code expects its artifact beside the program, as
@filepath{Permit.json}.  The key is alice's, as in @secref["guide-keys"], and alice owns the
token's supply.

@examples[#:eval ev
          #:label #f
          (define-contract token #:file "Permit.json")
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          (define alice (secret-key->address key))
          (match-define (list _ bob carol _ ...) (eth-accounts))
          (define gold (token-deploy "Gold" 1000 #:from alice))]

@section[#:tag "guide-permit-data"]{The Typed Data}

What is signed is typed data: a message with named and typed fields.  ERC-2612 gives a permit's
fields and their order.

@examples[#:eval ev
          #:label #f
          (define permit-types
            '((Permit [owner address]
                      [spender address]
                      [value uint256]
                      [nonce uint256]
                      [deadline uint256])))]

A domain goes with the message and says which token on which chain it is for, so the signature is
good nowhere else.  The nonce is the number of alice's permits the token has accepted, read from
the token.  The deadline is in seconds since 1970, as a block's timestamp is; here it is an hour
after the latest block.

@examples[#:eval ev
          #:label #f
          (define deadline
            (+ (block-timestamp (eth-get-block-by-number "latest")) 3600))
          (define (alice-permit spender value [until deadline])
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
                              'deadline until)))
          (define permit (alice-permit bob 250))]

A token gives the hash of its domain as @tt{DOMAIN_SEPARATOR}.  If the typed data's differs, a field
of the domain is wrong, and the token would refuse the permit.

@examples[#:eval ev
          #:label #f
          (equal? (typed-data-domain-separator permit)
                  (token-domain-separator gold))]

@section[#:tag "guide-permit-signing"]{Signing It}

@racket[sign-typed-data] signs typed data with a key, as wallets do.

@examples[#:eval ev
          #:label #f
          (bytes->hex-string (hash-typed-data permit))
          (define sig (sign-typed-data key permit))]

@racket[signer-sign-typed-data] signs with a signer.  The node holds alice's key too, and its
signature is the same.

@examples[#:eval ev
          #:label #f
          (equal? (signer-sign-typed-data (node-signer alice) permit) sig)]

@racket[recover-typed-data-address] gives the address that signed this data.
@racket[typed-data-signed-by?] checks against one address.  Alice did not sign a permit giving bob
1000.

@examples[#:eval ev
          #:label #f
          (recover-typed-data-address sig permit)
          (typed-data-signed-by? sig permit alice)
          (typed-data-signed-by? sig (alice-permit bob 1000) alice)]

@secref["typed-data"] in the Reference lists the types a field can have, and
@secref["account-typed-data"] covers signing with a key and checking.

@section[#:tag "guide-permit-submitting"]{The Token Accepts It}

The token's @tt{permit} takes the message's fields but the nonce, which it knows, and the
signature as @tt{v}, @tt{r} and @tt{s}, the last two as 32 bytes each.  Bob submits the permit and
pays the fee.

@examples[#:eval ev
          #:label #f
          (define (submit data sig)
            (define (field name)
              (hash-ref (typed-data-message data) name))
            (token-permit gold (field 'owner) (field 'spender)
                          (field 'value) (field 'deadline)
                          (signature-v sig)
                          (word->bytes (signature-r sig))
                          (word->bytes (signature-s sig))
                          #:from bob))
          (receipt-succeeded? (submit permit sig))
          (token-allowance gold alice bob)
          (token-nonces gold alice)]

Alice has sent one transaction, the deployment.

@examples[#:eval ev
          #:label #f
          (eth-get-transaction-count alice)]

Now bob moves the tokens.

@examples[#:eval ev
          #:label #f
          (receipt-succeeded?
           (token-transfer-from gold alice bob 250 #:from bob))
          (token-balance-of gold bob)]

A permit is good once.  The token now expects a permit with nonce 1, and the signature is not
alice's for that one.

@examples[#:eval ev
          #:label #f
          (with-handlers ([exn:fail:web3:rpc:revert?
                           (compose abi-revert-name exn->abi-revert)])
            (submit permit sig))]

@filepath{examples/18-permit.rkt} is the whole program.

@section[#:tag "guide-permit-request"]{A Dapp's Request}

A web page asks a wallet to sign with @tt{eth_signTypedData_v4}, whose typed data is JSON.
@racket[jsexpr->typed-data] reads it once @racketmodname[json] has parsed the text.  This request
would let carol spend all the gold alice will ever have.

@examples[#:eval ev
          #:label #f
          (require json)
          (define request
            (jsexpr->string
             (typed-data->jsexpr (alice-permit carol (sub1 (expt 2 256))))))
          (define asked (jsexpr->typed-data (string->jsexpr request)))]

web3 signs any typed data it is given, and compares the domain's @tt{chainId} with nothing.  So a
program that signs what another one wrote first checks that it is what the program means to sign:
a permit, for its token on its chain, with a spender and an amount it accepts, the nonce the token
expects and a deadline no later than its own.  Typed data holds addresses in checksum form, as
@racket[eth-accounts] and the deployment gave them, so @racket[equal?] compares them.

@examples[#:eval ev
          #:label #f
          (define (permit? data)
            (and (eq? (typed-data-primary-type data) 'Permit)
                 (equal? (encode-type (typed-data-types data) 'Permit)
                         (encode-type permit-types 'Permit))))
          (define (refusal data)
            (define domain (typed-data-domain data))
            (define message (typed-data-message data))
            (cond
              [(not (permit? data)) "not a permit"]
              [(not (equal? (hash-ref domain 'verifyingContract #f) gold))
               "another contract"]
              [(not (equal? (hash-ref domain 'chainId #f) (eth-chain-id)))
               "another chain"]
              [(not (equal? (hash-ref message 'spender) bob))
               "another spender"]
              [(> (hash-ref message 'value) 250) "too much"]
              [(not (= (hash-ref message 'nonce) (token-nonces gold alice)))
               "another nonce"]
              [(> (hash-ref message 'deadline) deadline) "too late"]
              [else #f]))
          (refusal asked)
          (refusal (alice-permit bob 1000))
          (refusal permit)
          (refusal (alice-permit bob 250 (sub1 (expt 2 256))))
          (refusal (alice-permit bob 250))]

@section[#:tag "guide-permit-usdc"]{USDC on a Copy of Mainnet}

USDC takes permits too.  This program buys 100 USDC for a new key, has USDC accept the key's permit
and moves the tokens, on a local copy of mainnet made as in @secref["guide-uniswap-swap"].
The router quotes their cost with @tt{getAmountsIn}, and @tt{swapETHForExactTokens} buys them for
exactly that, its gas given for the reason in that section.  @racket[permit-types] is as above.

@racketblock[
(define mainnet "https://ethereum-rpc.publicnode.com")
(define weth "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2")
(define usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")
(define uniswap-router "0x7a250d5630B4cF539739dF2C5dAcb4c659F2488D")
(define-contract router
  "function getAmountsIn(uint256, address[]) view returns (uint256[])"
  (function swapETHForExactTokens
            ([amountOut uint256] [path (array address)]
             [to address] [deadline uint256])
            #:payable))
(define-contract usdc-token
  "function name() view returns (string)"
  "function version() view returns (string)"
  "function balanceOf(address) view returns (uint256)"
  "function nonces(address owner) view returns (uint256)"
  "function allowance(address, address) view returns (uint256)"
  "function DOMAIN_SEPARATOR() view returns (bytes32)"
  "function transferFrom(address, address, uint256) returns (bool)"
  (function permit ([owner address] [spender address] [value uint256]
                    [deadline uint256] [v uint8] [r bytes32] [s bytes32])))
(define key (generate-secret-key))
(define owner (secret-key->address key))
(define value (units->wei "100" 6))
(with-anvil (#:args (list "--fork-url" mainnet))
  (match-define (list buyer spender _ ...) (eth-accounts))
  (define (print-state step)
    (printf "~a: balance ~a, allowance ~a, nonce ~a\n" step
            (wei->string (usdc-token-balance-of usdc owner) 6)
            (wei->string (usdc-token-allowance usdc owner spender) 6)
            (usdc-token-nonces usdc owner)))
  (define deadline
    (+ (block-timestamp (eth-get-block-by-number "latest")) 3600))
  (define path (list weth usdc))
  (define cost (first (router-get-amounts-in uniswap-router value path)))
  (router-swap-eth-for-exact-tokens uniswap-router
                                    value path owner deadline
                                    #:from buyer #:value cost #:gas 300000)
  (define permit
    (typed-data permit-types
                'Permit
                (hash 'name (usdc-token-name usdc)
                      'version (usdc-token-version usdc)
                      'chainId (eth-chain-id)
                      'verifyingContract usdc)
                (hash 'owner owner
                      'spender spender
                      'value value
                      'nonce (usdc-token-nonces usdc owner)
                      'deadline deadline)))
  (printf "chain ~a, the domain is USDC's: ~a\n" (eth-chain-id)
          (equal? (typed-data-domain-separator permit)
                  (usdc-token-domain-separator usdc)))
  (print-state "bought")
  (define sig (sign-typed-data key permit))
  (usdc-token-permit usdc owner spender value deadline
                     (signature-v sig)
                     (word->bytes (signature-r sig))
                     (word->bytes (signature-s sig))
                     #:from spender)
  (print-state "permitted")
  (usdc-token-transfer-from usdc owner spender value #:from spender)
  (print-state "moved"))]

It prints the owner's state after each step:

@verbatim[#:indent 2]{
chain 1, the domain is USDC's: #t
bought: balance 100, allowance 0, nonce 0
permitted: balance 100, allowance 100, nonce 1
moved: balance 0, allowance 0, nonce 1
}

The domain is read from USDC and the node.  Compare it with @tt{DOMAIN_SEPARATOR} before signing: a
token answers a permit for a wrong domain only with @tt{invalid signature}.

The owner holds no ether and sends nothing; the spender pays for the permit and the transfer.

The copy keeps mainnet's chain id, and the contract and the nonce are mainnet's too, so USDC on
mainnet would accept this signature as well.  That is harmless for a key that holds nothing there,
and the reason to make one for the run instead of signing with a key that holds funds.  Nor would
anvil's accounts do as owners: their keys are public, and when this was written their accounts on
mainnet had code (EIP-7702), which USDC asks about a signature instead of recovering the signer.

@(close-eval ev)
