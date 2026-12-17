#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "getting-started"]{Getting Started}
@(define ev (make-anvil-eval "guide-getting-started"))

From installing the package to a Racket program that sends a transaction and reads its receipt.

@section[#:tag "gs-requirements"]{What you need}

@itemlist[
 @item{@bold{Racket 8.8} or later.}
 @item{@bold{anvil}, from @hyperlink["https://getfoundry.sh"]{Foundry}, for the examples: it runs
       a chain on your machine.  It is found on @envvar{PATH}, or where @envvar{WEB3_ANVIL} says
       (@racket[current-anvil-path]).  Programs that only talk to other nodes do not need it.}
 @item{@bold{The URL of a node}, for a real chain.}]

@section[#:tag "gs-installing"]{Installing}

@commandline{raco pkg install web3}

Signatures come from the @tt{libsecp256k1} package, which ships the native library for x86_64
Linux and Apple-silicon macOS.  Elsewhere it needs the system's libsecp256k1, 0.2 or later with
the recovery module, as @racket[libsecp256k1-origin] explains.

@section[#:tag "gs-first-program"]{A first program}

Put this in @filepath{first.rkt} and run it with @exec{racket first.rkt}.

@module-example[#:eval ev
(require racket/match web3)

(with-anvil ()
  (match-define (list alice bob _ ...) (eth-accounts))
  (define receipt
    (send-transaction/receipt alice bob #:value (ether->wei 1)))
  (printf "block ~a\n" (receipt-block-number receipt))
  (printf "succeeded ~a\n" (receipt-succeeded? receipt))
  (printf "alice ~a ether\n" (wei->string (eth-get-balance alice)))
  (printf "bob ~a ether\n" (wei->string (eth-get-balance bob))))]

@racket[with-anvil] started a chain and made it the @tech{provider} every call used until its body
returned.  The node holds the keys of the accounts @racket[eth-accounts] lists and signed for
alice.  Amounts are exact integers of @tech{wei}: @racket[ether->wei] and @racket[wei->string]
convert, and alice paid the fee as well as the ether.

@section[#:tag "gs-real-node"]{A real node}

@racket[url->http-provider] connects to a node by its URL, and @racket[with-provider] makes it the
current provider.  The answers change with every block, so only the code is shown.

@racketblock[
(with-provider (url->http-provider "https://ethereum-rpc.publicnode.com")
  (define weth "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2")
  (printf "chain ~a\n" (eth-chain-id))
  (printf "block ~a\n" (eth-block-number))
  (printf "weth holds ~a ether\n" (wei->string (eth-get-balance weth))))]

A real node holds no keys of yours: @secref["guide-sending"] signs in Racket.
@secref["guide-mainnet"] reads contracts on mainnet.

@section[#:tag "gs-missing"]{What is not there yet}

@itemlist[
 @item{EIP-712 typed data.}
 @item{Subscriptions over WebSocket.}
 @item{ENS names.}
 @item{A nonce manager: two sends from one account at the same moment can take the same nonce.}
 @item{Sending has been tested on anvil only, not on a public network.}]

@secref["concepts"] names what the rest of the Guide assumes, and @secref["conventions"] the rules
every procedure follows.

@(close-eval ev)
