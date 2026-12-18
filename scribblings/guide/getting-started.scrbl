#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "getting-started"]{Getting Started}
@(define ev (make-anvil-eval "guide-getting-started"))

From installing the package to a Racket program that sends a transaction and reads its receipt.

@section[#:tag "gs-requirements"]{What You Need}

@itemlist[
 @item{@bold{Racket 8.8} or later.}
 @item{@bold{anvil}, from @hyperlink["https://getfoundry.sh"]{Foundry}, for the examples: it runs
       a chain on your machine.  It is found where @envvar{WEB3_ANVIL} says, and otherwise on
       @envvar{PATH}.}
 @item{@bold{The URL of a node}, for a real chain.}]

@section[#:tag "gs-installing"]{Installing}

@commandline{raco pkg install web3}

The native library for signatures comes with it on x86_64 Linux and Apple-silicon macOS.
Elsewhere install libsecp256k1 0.2 or later with its recovery module, as
@racket[libsecp256k1-origin] explains.

@section[#:tag "gs-first-program"]{A First Program}

Run this with @exec{racket first.rkt}.

@module-example[#:eval ev
                #:file "first.rkt"
(require racket/match web3)

(with-anvil ()
  (match-define (list alice bob _ ...) (eth-accounts))
  (define receipt
    (send-transaction/receipt alice bob #:value (ether->wei 1)))
  (printf "succeeded ~a\n" (receipt-succeeded? receipt))
  (printf "alice ~a ether\n" (wei->string (eth-get-balance alice)))
  (printf "bob ~a ether\n" (wei->string (eth-get-balance bob))))]

@racket[with-anvil] starts a local chain and makes it the current @tech{provider}, the connection
every call in its body uses.  anvil holds the keys of the accounts @racket[eth-accounts] lists, so
it signs for alice, who paid the fee as well as the ether.

@section[#:tag "gs-real-node"]{A Real Node}

@racket[url->http-provider] connects to a node by its URL, and @racket[with-provider] makes it the
current provider.  This program reads mainnet, the public Ethereum chain: the number of its latest
block, and the ether held by the wrapped-ether contract, a program on the chain.  The answers
change with every block, so only the code is shown.

@racketblock[
(with-provider (url->http-provider "https://ethereum-rpc.publicnode.com")
  (define weth "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2")
  (printf "block ~a\n" (eth-block-number))
  (printf "weth holds ~a ether\n" (wei->string (eth-get-balance weth))))]

A real node holds no keys of yours: @secref["guide-sending"] signs in Racket.
@secref["guide-uniswap"] reads contracts on mainnet.

@section[#:tag "gs-missing"]{What Is Not There Yet}

@itemlist[
 @item{EIP-712 typed data.}
 @item{Subscriptions over WebSocket.}
 @item{ENS names.}
 @item{A nonce manager.  An account's nonce counts the transactions it has sent, and two sends
       signed in Racket from one account at the same moment can take the same one.}]

Sending has been tested on anvil only, not on a public network.

@secref["concepts"] names what the rest of the Guide assumes.

@(close-eval ev)
