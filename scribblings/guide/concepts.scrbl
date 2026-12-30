#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "concepts"]{Concepts}
@(define ev (make-anvil-eval "guide-concepts"))
@(define units-guide-eval (make-base-eval '(require web3)))

This chapter covers what the later ones assume: providers, units, blocks, addresses, records and
errors.

@itemlist[
 @item{A @deftech{provider} is a connection to a node.  @racket[url->http-provider] makes one from
       a URL, and @racket[with-anvil] starts a local node and makes one for it.}
 @item{An @deftech{endpoint} is a procedure that sends one JSON-RPC method to a provider and
       decodes its answer.}
 @item{@deftech{Wei} is the smallest unit of ether: an ether is 10@superscript{18} wei.}
 @item{A @deftech{word} is 32 bytes, the unit in which a contract stores data and takes
       arguments.}]

@secref["conventions"] in the Reference lists the rules every procedure follows.  The examples
here run against one anvil, with its first two accounts as alice and bob.  From here on, the
Guide's examples require @racketmodname[racket/list], @racketmodname[racket/match] and
@racketmodname[web3].

@examples[#:eval ev
          #:label #f
          (match-define (list alice bob _ ...) (eth-accounts))]

@section[#:tag "guide-providers"]{Providers and Endpoints}

An endpoint is named after its method: @tt{eth_getBalance} is @racket[eth-get-balance].  It sends
to @racket[current-provider], here the anvil.

@examples[#:eval ev
          #:label #f
          (eth-chain-id)]

Given @racket[#:provider], an endpoint sends there instead, and @racket[with-provider] makes
another provider current while its body runs.  @racket[mock] is a @racket[mock-provider], which
answers from a table.

@examples[#:eval ev
          #:label #f
          (define mock (mock-provider (hash "eth_chainId" "0x1")))
          (eth-chain-id #:provider mock)
          (with-provider mock
            (eth-chain-id))]

@racket[rpc-call] sends any method and gives the node's own JSON.

@examples[#:eval ev
          #:label #f
          (rpc-call "eth_chainId" '())]

See @filepath{examples/00-provider.rkt}.

@section[#:tag "guide-units"]{Numbers and Units}

Amounts of ether are exact integers of @tech{wei}, and a gwei is 10@superscript{9} wei.
@racket[ether->wei] and @racket[gwei->wei] read an amount written as a decimal string or given as
an exact number, and @racket[wei->string] writes one back.

@examples[#:eval units-guide-eval
          #:label #f
          (ether->wei "1.5")
          (gwei->wei 30)
          (wei->string (* 21000 (gwei->wei 30)))]

Nothing is rounded.  An amount finer than one wei is refused, and so is a flonum, which cannot
hold most decimal amounts exactly.

@examples[#:eval units-guide-eval
          #:label #f
          (ether->wei 3/2)
          (eval:error (ether->wei "0.0000000000000000001"))
          (eval:error (ether->wei 1.5))]

@secref["units"] in the Reference covers units of any number of decimals.  See
@filepath{examples/11-units.rkt}.

@section[#:tag "guide-block-arguments"]{Reading at a Block}

A chain is a list of blocks, numbered from 0.  Each block holds transactions, and each transaction
changes the chain's state, such as a balance.  A read of state takes its block last,
@racket["latest"] when it is left out.  A block is a number or a tag such as @racket["earliest"] or
@racket["pending"].  After alice sends bob one ether, bob's balance is read at the block before the
transfer, at the latest block and at the first.

@examples[#:eval ev
          #:label #f
          (define before (eth-block-number))
          (define receipt
            (send-transaction/receipt alice bob #:value (ether->wei 1)))
          (eth-get-balance bob before)
          (eth-get-balance bob)
          (eth-get-balance bob "earliest")]

@section[#:tag "guide-addresses"]{Addresses, Hashes and Bytes}

@racket[eth-accounts] and records give addresses in their EIP-55 checksum.  Any valid spelling
goes in: all lowercase, all uppercase or the checksum.

@examples[#:eval ev
          #:label #f
          alice
          (eth-get-balance (string-downcase alice))]

A mixed-case address whose checksum is wrong is refused, since it is likely a typo.  This one is
alice's with its first @tt{F} in lowercase.

@examples[#:eval ev
          #:label #f
          (eval:error (eth-get-balance "0xf39fd6e51aad88F6F4ce6aB8827279cffFb92266"))]

Hashes are strings, such as the hash of alice's transfer to bob.

@examples[#:eval ev
          #:label #f
          (receipt-transaction-hash receipt)]

Data is bytes, and a storage @tech{word} is read as a number with @racket[bytes->natural].

@examples[#:eval ev
          #:label #f
          (define vault "0x000000000000000000000000000000000000beef")
          (anvil-set-storage-at vault 0 42)
          (eth-get-storage-at vault 0)
          (bytes->natural (eth-get-storage-at vault 0))]

@secref["addresses"] in the Reference covers converting addresses to bytes and numbers.

@section[#:tag "guide-records"]{Records and JSON}

The receipt of that transfer is a record, read through accessors, as are blocks and transactions
on chain.  Gas measures the work a transaction asks of the chain, and a transfer of ether uses
21000.

@examples[#:eval ev
          #:label #f
          (receipt-succeeded? receipt)
          (receipt-from receipt)
          (receipt-gas-used receipt)]

@racket[receipt->jsexpr] gives the node's own object.  A receipt that does not exist yet is
@racket[#f].

@examples[#:eval ev
          #:label #f
          (hash-ref (receipt->jsexpr receipt) 'gasUsed)
          (eth-get-transaction-receipt (string-append "0x" (make-string 64 #\0)))]

@secref["eth-receipt"] in the Reference lists every field of a receipt.

@section[#:tag "guide-errors"]{Errors}

A failed request raises an @racket[exn:fail:web3], and its subtypes say what happened.

@tabular[#:style 'boxed
         #:sep @hspace[2]
         (list (list @bold{What happened} @bold{Raised})
               (list "The node refused the request, or a call or gas estimate reverted"
                     @racket[exn:fail:web3:rpc])
               (list "A mined transaction failed"
                     @racket[exn:fail:web3:transaction])
               (list "A wait ended before the transaction was confirmed"
                     @racket[exn:fail:web3:unconfirmed])
               (list "Another transaction with the same nonce was mined instead"
                     @racket[exn:fail:web3:replaced])
               (list "The exchange with the node failed"
                     @racket[exn:fail:web3:transport])
               (list "The node answered with an HTTP error"
                     @racket[exn:fail:web3:http])
               (list "A send was handed over and its outcome is not known"
                     @racket[exn:fail:web3:sent]))]

An HTTP error whose body is a JSON-RPC error is an @racket[exn:fail:web3:rpc:http], a kind of
@racket[exn:fail:web3:rpc].  An argument is refused before anything is sent, with
@racket[exn:fail:contract] (its @racket[exn:fail:contract:blame] subtype from a contract) or the
module's own exception, such as @racket[exn:fail:web3:units] above.

A node refuses a method it lacks with code @racket[-32601].

@examples[#:eval ev
          #:label #f
          (with-handlers ([exn:fail:web3:rpc? exn:fail:web3:rpc-code])
            (rpc-call "eth_noSuchMethod" '()))]

@secref["guide-reverts"] decodes a revert.

@(close-eval units-guide-eval)
@(close-eval ev)
