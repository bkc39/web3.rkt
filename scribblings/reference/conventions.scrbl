#lang scribble/manual
@(require "../utils.rkt")

@(define conventions-eval (make-base-eval '(require web3)))

@title[#:tag "conventions"]{Conventions}

@guide-introduction["concepts"]

The rules every endpoint and procedure in this library follows, unless its entry says otherwise.

@section[#:tag "conventions-arguments"]{Arguments}

@itemlist[
 @item{An endpoint is named after its JSON-RPC method in kebab-case: @tt{eth_getBalance} is
       @racket[eth-get-balance].}
 @item{An endpoint takes @racket[#:provider], by default @racket[(current-provider)].}
 @item{A read of state takes its block last, a @racket[block-param/c], @racket["latest"] when it
       is left out.}
 @item{An address is an @racket[address?].}
 @item{A transaction or block hash is @racket["0x"] and 64 hex digits in either case.}
 @item{Transaction, call and filter objects go to @tt{eth_*} endpoints as the node expects them,
       as hash tables such as @racket[(hasheq 'from sender 'to contract 'data "0x...")].}
 @item{Their @racket['from], @racket['to] and @racket['address] fields and the @racket['address]
       of each @racket['accessList] entry are @racket[address?] values.}
 @item{A filter's @racket['address] may be a list of addresses.}
 @item{A transaction's @racket['to] may be @racket['null].}
 @item{Data is bytes, or a string of @racket["0x"] and an even number of hex digits: the
       @racket['data] and @racket['input] of those objects, and the data arguments of
       @racket[eth-sign], @racket[eth-send-raw-transaction], @racket[web3-sha3] and
       @racket[anvil-set-code].}
 @item{Bytes are sent as lowercase hex.}
 @item{@racket[send-transaction] and the other procedures of @secref["sending"] take a
       transaction's fields as keywords, quantities as exact integers and data as bytes.}]

@section[#:tag "conventions-results"]{Results}

Results come back as Racket values; those without a reader stay as the node's JSON.

@itemlist[
 @item{Quantities (balances, gas, block numbers, counts) are exact nonnegative integers.}
 @item{Data (return data, code, storage words, signatures, raw transactions) is bytes.}
 @item{Receipts, blocks, transactions on chain, fee histories, logs and account proofs are values
       with accessors, such as @racket[receipt?] and @racket[block?].}
 @item{A record's hashes are lowercase @racket["0x..."] strings, and its data is bytes.}
 @item{The addresses in a record's fields, from @racket[eth-accounts] and @racket[eth-coinbase],
       and in decoded ABI values are in their EIP-55 checksum, whatever the node's spelling.}
 @item{@racket[receipt->jsexpr], @racket[block->jsexpr] and the other @racket[->jsexpr]
       procedures of records give the node's own object, not a copy, so it must not be mutated.}
 @item{Results without a record, such as those of @racket[eth-get-logs], the filter endpoints,
       @racket[eth-create-access-list] and @racket[rpc-call], are @racket[jsexpr?] values as
       read by @racketmodname[json], with symbol keys.}
 @item{The data, hashes and addresses in those are @racket["0x..."] strings, spelt as the node
       spelt them.}
 @item{A receipt, block, transaction or raw transaction that does not exist yet is @racket[#f].}]

@section[#:tag "conventions-refused"]{Refused Arguments}

A refused address, hash, transaction or filter object, or list of topics, raises
@racket[exn:fail:contract:blame].  Its message names the procedure, the argument (and the field of
an object), the value and why it is refused.

The value is shown only when it is a string of @racket["0x"] and at most 40 hex digits.  Any other
value is described by its kind, such as @tt{a string of 65 characters}, or @tt{a secret key} once
@racketmodname[web3/account] is loaded.

@examples[#:eval conventions-eval
          (eval:error (eth-get-balance "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAeD"))]

@section[#:tag "conventions-errors"]{Errors}

@itemlist[
 @item{An error response from the node raises @racket[exn:fail:web3:rpc].}
 @item{A revert's payload is in @racket[exn:fail:web3:rpc-data], which @racket[rpc-exn->revert]
       decodes.}
 @item{A failed exchange with the node raises @racket[exn:fail:web3:transport].}
 @item{An HTTP status other than 2xx raises @racket[exn:fail:web3:http], or
       @racket[exn:fail:web3:rpc:http] when the answer is a JSON-RPC error.}
 @item{A result that does not decode as documented raises @racket[exn:fail:web3].}
 @item{A transaction that is mined and fails raises @racket[exn:fail:web3:transaction].}
 @item{A failure after a send has handed its transaction to the provider raises
       @racket[exn:fail:web3:sent], unless the transaction certainly was not sent.}
 @item{A module raises its own subtype of @racket[exn:fail:web3] for what it refuses, such as
       @racket[exn:fail:web3:units] and @racket[exn:fail:web3:fill].}
 @item{@racket[exn:fail:libsecp256k1:load], from loading the native library, passes through
       unchanged.}]
