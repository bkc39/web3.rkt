#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "conventions"]{Conventions}

The rules every endpoint and procedure in this library follows, unless its entry says otherwise.

@section[#:tag "conventions-arguments"]{Arguments}

@itemlist[
 @item{An endpoint is named after its JSON-RPC method in kebab-case: @tt{eth_getBalance} is
       @racket[eth-get-balance].  It takes @racket[#:provider], by default
       @racket[(current-provider)].}
 @item{A read of state takes its block last, a @racket[block-param/c], @racket["latest"] when it
       is left out.}
 @item{An address is an @racket[address?].  A hash is @racket["0x"] and 64 hex digits in either
       case.}
 @item{Transaction, call and filter objects go to @tt{eth_*} endpoints as the node expects them,
       as hash tables such as @racket[(hasheq 'from sender 'to contract 'data "0x...")].  Their
       @racket['from], @racket['to] and @racket['address] fields and the @racket['address] of
       each @racket['accessList] entry are @racket[address?] values; a filter's
       @racket['address] may be a list of them, and @racket['to] may be @racket['null].}
 @item{Data is bytes, or a string of @racket["0x"] and an even number of hex digits: the
       @racket['data] and @racket['input] of those objects, and the data arguments of
       @racket[eth-sign], @racket[eth-send-raw-transaction], @racket[web3-sha3] and
       @racket[anvil-set-code].  Bytes are sent as lowercase hex.}
 @item{@racket[send-transaction] and the other procedures of @secref["sending"] take a
       transaction's fields as keywords, quantities as exact integers and data as bytes.}]

@section[#:tag "conventions-results"]{Results}

Results come back decoded where the encoding is unambiguous.

@itemlist[
 @item{Quantities (balances, gas, block numbers, counts) are exact nonnegative integers.}
 @item{Data (return data, code, storage words, signatures, raw transactions) is bytes.}
 @item{Receipts, blocks, transactions on chain, fee histories, logs and account proofs are values
       with accessors, such as @racket[receipt?] and @racket[block?].  Their addresses are
       checksummed, their hashes lowercase @racket["0x..."] strings and their data bytes.
       @racket[receipt->jsexpr], @racket[block->jsexpr] and the like give the node's own object,
       not a copy, so it must not be mutated.}
 @item{Addresses a node returns are respelled in their EIP-55 checksum, not checked against it.}
 @item{Other results, such as access lists and filter changes, are @racket[jsexpr?] hash tables
       with symbol keys, as read by @racketmodname[json], whose data, hashes and addresses are
       @racket["0x..."] strings.}
 @item{A receipt, block, transaction or raw transaction that does not exist yet is @racket[#f].}]

@section[#:tag "conventions-refused"]{Refused Arguments}

A refused address, hash, transaction or filter object, or list of topics, raises
@racket[exn:fail:contract:blame].  Its message names the procedure, the argument (and the field of
an object), the value and why it is refused.

The value is shown only when it is a string of @racket["0x"] and at most 40 hex digits.  Any other
value, which could be a secret key or the text one was read from, is described by its kind as far
as the modules loaded so far know it, such as @tt{a string of 65 characters}, or @tt{a secret key}
once @racketmodname[web3/account] is loaded.

@examples[#:eval contract-eval
          (eval:error (eth-get-balance "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAeD"))]

@section[#:tag "conventions-errors"]{Errors}

@itemlist[
 @item{An error response from the node raises @racket[exn:fail:web3:rpc].  A revert's payload is
       in @racket[exn:fail:web3:rpc-data], which @racket[rpc-exn->revert] decodes.}
 @item{A failed exchange with the node raises @racket[exn:fail:web3:transport].}
 @item{An HTTP status other than 2xx raises @racket[exn:fail:web3:http], or
       @racket[exn:fail:web3:rpc:http] when the answer is a JSON-RPC error.}
 @item{A result that does not decode as documented raises @racket[exn:fail:web3].}]
