#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "concepts"]{Concepts}
@(define ev (make-anvil-eval "guide-concepts"))

This chapter covers what every later chapter assumes: how a program reaches a node, which block
it reads, and what amounts, addresses, records and errors look like in Racket.

@itemlist[
 @item{A @deftech{provider} is a connection to a node.  @racket[url->http-provider] makes one from
       a URL, and @racket[with-anvil] starts a local node and makes one for it.}
 @item{An @deftech{endpoint} is a procedure that sends one JSON-RPC method to a provider and
       decodes its answer.}
 @item{@deftech{Wei} is the unit of every amount: an ether is 10@superscript{18} wei, and an
       amount is an exact integer of them.}
 @item{A @deftech{word} is 32 bytes, the unit of contract storage and of the ABI.}]

@secref["conventions"] lists the rules every procedure follows.  The examples here run against
one anvil, with its first two accounts as alice and bob.

@section[#:tag "guide-providers"]{Providers and Endpoints}

An endpoint is named after its method: @tt{eth_getBalance} is @racket[eth-get-balance].  It sends
to @racket[current-provider], here the anvil, unless given @racket[#:provider];
@racket[with-provider] makes another provider current while its body runs.  @racket[mock] is a
@racket[mock-provider], which answers from a table.

@examples[#:eval ev
          #:label #f
          (match-define (list alice bob _ ...) (eth-accounts))
          (define mock (mock-provider (hash "eth_chainId" "0x1")))
          (eth-chain-id)
          (eth-chain-id #:provider mock)
          (with-provider mock
            (eth-chain-id))]

@racket[rpc-call] sends any method and gives the node's own JSON.

@examples[#:eval ev
          #:label #f
          (rpc-call "eth_chainId" '())]

See @filepath{examples/00-provider.rkt}.

@section[#:tag "guide-block-arguments"]{Blocks}

A read of state takes its block last, @racket["latest"] when it is left out.  A block is a number
or a tag such as @racket["earliest"] or @racket["pending"].

@examples[#:eval ev
          #:label #f
          (define before (eth-block-number))
          (define receipt
            (send-transaction/receipt alice bob #:value (ether->wei 1)))
          (eth-get-balance bob before)
          (eth-get-balance bob)
          (eth-get-balance bob "earliest")]

@section[#:tag "guide-units"]{Numbers and Units}

Amounts of ether are exact integers of wei: a gwei is 10@superscript{9} wei and an ether
10@superscript{18}.  @racket[ether->wei] and @racket[gwei->wei] read an amount written as a decimal
string or given as an exact number, and @racket[wei->string] writes one back.

@examples[#:eval units-eval
          #:label #f
          (ether->wei "1.5")
          (gwei->wei 30)
          (wei->string (* 21000 (gwei->wei 30)))]

Nothing is rounded.  An amount finer than one wei is refused, and so is a flonum, which cannot
hold most decimal amounts exactly.

@examples[#:eval units-eval
          #:label #f
          (ether->wei 3/2)
          (eval:error (ether->wei "0.0000000000000000001"))
          (eval:error (ether->wei 1.5))]

See @filepath{examples/11-units.rkt}.

@section[#:tag "guide-addresses"]{Addresses, Hashes and Bytes}

Addresses come back in their EIP-55 checksum.  Any valid spelling goes in: all lowercase, all
uppercase or the checksum.

@examples[#:eval ev
          #:label #f
          alice
          (eth-get-balance (string-downcase alice))]

A mixed-case address whose checksum is wrong is refused, since it is likely a typo.

@examples[#:eval ev
          #:label #f
          (define typo (string-append "0xF" (substring alice 3)))
          (eval:error (eth-get-balance typo))]

Hashes are strings.  Data is bytes, and a storage word is read as a number with
@racket[bytes->natural].

@examples[#:eval ev
          #:label #f
          (receipt-transaction-hash receipt)
          (define vault "0x000000000000000000000000000000000000beef")
          (anvil-set-storage-at vault 0 42)
          (eth-get-storage-at vault 0)
          (bytes->natural (eth-get-storage-at vault 0))]

@section[#:tag "guide-records"]{Records and JSON}

A receipt, a block or a transaction on chain is a value read through accessors.

@examples[#:eval ev
          #:label #f
          (receipt-succeeded? receipt)
          (receipt-from receipt)
          (receipt-gas-used receipt)]

@racket[receipt->jsexpr] gives the node's own object, which must not be mutated.  A receipt that
does not exist yet is @racket[#f].

@examples[#:eval ev
          #:label #f
          (hash-ref (receipt->jsexpr receipt) 'gasUsed)
          (eth-get-transaction-receipt (string-append "0x" (make-string 64 #\0)))]

Results with no record of their own, such as access lists and filter changes, stay hash tables
as @racketmodname[json] reads them.

@section[#:tag "guide-errors"]{Errors}

@tabular[#:style 'boxed
         #:sep @hspace[2]
         (list (list @bold{What happened} @bold{Raised})
               (list "The node refused the request"
                     @racket[exn:fail:web3:rpc])
               (list "A call or transaction reverted"
                     @racket[exn:fail:web3:rpc])
               (list "The exchange with the node failed"
                     @racket[exn:fail:web3:transport])
               (list "The node answered with an HTTP error"
                     @racket[exn:fail:web3:http])
               (list "An argument was refused before anything was sent"
                     @racket[exn:fail:contract:blame]))]

A node refuses a method it lacks with code @racket[-32601].

@examples[#:eval ev
          #:label #f
          (with-handlers ([exn:fail:web3:rpc? exn:fail:web3:rpc-code])
            (rpc-call "eth_noSuchMethod" '()))]

The code at @racket[echo] reverts with whatever data it is called with.  A revert's payload is in
@racket[exn:fail:web3:rpc-data], and @racket[rpc-exn->revert] decodes it.

@examples[#:eval ev
          #:label #f
          (define echo "0x0000000000000000000000000000000000000ec0")
          (anvil-set-code echo "0x365f5f37365ffd")
          (define reverted
            (with-handlers ([exn:fail:web3:rpc? values])
              (eth-call (hasheq 'to echo
                                'data (encode-call "Error(string)" "too late")))))
          (exn-message reverted)
          (abi-revert->string (rpc-exn->revert reverted))]

@secref["provider-errors"] has the fields of each.

@(close-eval ev)
