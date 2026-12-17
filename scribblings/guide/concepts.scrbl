#lang scribble/manual
@(require "../utils.rkt")

@(define provider-guide-eval (make-base-eval '(require racket/generic racket/match web3)))

@title[#:tag "concepts"]{Concepts}

Each endpoint is named after its JSON-RPC method in kebab-case, so
@tt{eth_getBalance} becomes @racket[eth-get-balance].  Every endpoint
takes an optional @racket[#:provider] argument that defaults to
@racket[(current-provider)].  The reads of state take their block last, @racket["latest"] when
it is left out.

Results come back decoded where the encoding is unambiguous:

@itemlist[
 @item{quantities (balances, gas, block numbers, counts) are exact
       nonnegative integers;}
 @item{the addresses of @racket[eth-accounts] and @racket[eth-coinbase] are checksummed;}
 @item{data (return data, code, storage words, signatures, raw transactions) is bytes; a storage
       word is 32 bytes, which @racket[bytes->natural] reads as a number;}
 @item{receipts, blocks, transactions on chain, fee histories, logs and account proofs are
       values with accessors, @racket[receipt?], @racket[block?], @racket[transaction-info?],
       @racket[fee-history?], @racket[log?] and @racket[account-proof?]: their addresses are
       checksummed, their hashes lowercase @racket["0x..."] strings and their data bytes, and the
       node's object is kept, not copied, in @racket[receipt->jsexpr], @racket[block->jsexpr] and
       the like, so it must not be mutated;}
 @item{logs from @racket[get-logs] and @racket[receipt-logs] are @racket[log?] values;
       @racket[eth-get-logs] returns the node's JSON;}
 @item{other results, such as access lists and filter changes, are @racket[jsexpr?]
       hash tables with symbol keys, as read by @racketmodname[json], whose data, hashes and
       addresses are @racket["0x..."] strings;}
 @item{a missing receipt, block, transaction or raw transaction (one that does not exist yet) is
       @racket[#f].}]

An address argument is an @racket[address?]: @racket["0x"] and 40 hex digits, all lowercase,
all uppercase or in their EIP-55 checksum, so a mixed-case address with a wrong checksum is a
contract violation.  A hash argument is @racket["0x"] and 64 hex digits in either case.
A refused address, hash, transaction or filter object, or list of topics raises
@racket[exn:fail:contract:blame] whose message names the procedure, the argument (and the field
of an object), the value and why it is refused.  The value is shown only when it is a string of
@racket["0x"] and at most 40 hex digits; any other value, which could be a secret key or the text
one was read from, is described by its kind as far as the modules loaded so far know it, such as
@tt{a string of 65 characters}, or @tt{a secret key} once @racketmodname[web3/account] is
loaded:

@examples[#:eval contract-eval #:label #f
(eval:error (eth-get-balance "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAeD"))]

Addresses a node returns are respelled in their EIP-55 checksum, not checked against it.
Transaction, call and filter objects are passed to @tt{eth_*} endpoints as the node expects them,
as hash tables such as @racket[(hasheq 'from sender 'to contract 'data "0x...")]; their
@racket['from], @racket['to] and @racket['address] fields and the @racket['address] of each
@racket['accessList] entry are @racket[address?] values (a filter's @racket['address] may be a list
of them, and @racket['to] may be @racket['null]).  Their @racket['data] and @racket['input], and
the data arguments of @racket[eth-sign], @racket[eth-send-raw-transaction], @racket[web3-sha3] and
@racket[anvil-set-code], are bytes, or strings of @racket["0x"] and an even number of hex digits;
bytes are sent as lowercase hex.
@racket[send-transaction] and the other procedures of @secref["sending"] take a transaction's
fields as keywords, quantities as exact integers and data as bytes.

A JSON-RPC error response raises @racket[exn:fail:web3:rpc]; contract
reverts carry their payload in @racket[exn:fail:web3:rpc-data], which
@racket[rpc-exn->revert] decodes.  A failed exchange with the node
raises @racket[exn:fail:web3:transport], and an HTTP answer with a
status other than 2xx @racket[exn:fail:web3:http] or, with a JSON-RPC
error, @racket[exn:fail:web3:rpc:http].  A result that does not decode
as documented raises @racket[exn:fail:web3].

@section[#:tag "guide-providers"]{Providers and Calls}

A provider is a connection to a node: @racket[url->http-provider] makes one from the node's URL,
and @racket[with-anvil] starts a local node and makes its provider the @racket[current-provider]
while its body runs.  Every endpoint takes a @racket[#:provider] argument and otherwise uses the
current one.  An @tt{https} provider checks the node's certificate and host name unless given
another context.

@racket[define-jsonrpc-endpoint] defines an endpoint for a method this library lacks, with
contracts on its arguments and a conversion of its result.  An error response raises
@racket[exn:fail:web3:rpc], which holds the node's code, message and data.

@racketblock[
(define-jsonrpc-endpoint eth_getUncleCountByBlockNumber
  (-> [exact-nonnegative-integer? number->hex-string] exact-nonnegative-integer?)
  #:result-transform hex-string->number)

(define (print-rpc-error e)
  (printf "refused ~a: ~a\n" (exn:fail:web3:rpc-code e) (exn:fail:web3:rpc-rpc-message e)))]

Endpoints return decoded values, and @racket[rpc-call] sends any method and returns its result as
the node wrote it, here @racket["0x7a69"].  A method the node lacks is refused with code
@racket[-32601].

@racketblock[
(with-anvil ()
  (printf "chain id ~a\n" (eth-chain-id))
  (printf "block ~a\n" (eth-block-number))
  (printf "eth_chainId ~s\n" (rpc-call "eth_chainId" '()))
  (printf "uncles in block 0: ~a\n" (eth-get-uncle-count-by-block-number 0))
  (with-handlers ([exn:fail:web3:rpc? print-rpc-error])
    (rpc-call "eth_noSuchMethod" '())))]

See @filepath{examples/00-provider.rkt}.

@section[#:tag "guide-custom-providers"]{Writing a Provider}

Anything implementing @racket[gen:provider] is a provider, so one can wrap another to log, cache
or retry its requests.  @racket[mock-provider] answers from a table instead of a node, which tests
code that calls a node without one.  An entry is a result, or a procedure of the request's params;
@racket[raise-rpc-error] answers with an error, as a node does.

@examples[#:eval provider-guide-eval
          (struct logging (inner)
            #:methods gen:provider
            [(define/generic inner-request provider-request)
             (define/generic inner-close provider-close)
             (define (provider-request provider method params)
               (printf "request ~a\n" method)
               (inner-request (logging-inner provider) method params))
             (define (provider-close provider)
               (inner-close (logging-inner provider)))])]

The mock holds one balance and refuses every call.  A method its table lacks raises
@racket[exn:fail:web3:rpc] with code @racket[-32601].

@examples[#:eval provider-guide-eval
          (define alice "0x00000000000000000000000000000000000a11ce")
          (define token "0x00000000000000000000000000000000000c0de0")
          (define balances (hash alice "0xde0b6b3a7640000"))
          (define node
            (mock-provider
             (hash "eth_chainId" "0x7a69"
                   "eth_getBalance" (match-lambda
                                      [(list address _block) (hash-ref balances address "0x0")])
                   "eth_call" (match-lambda
                                [(list _call _block)
                                 (raise-rpc-error "eth_call" 3 "execution reverted" "0x")]))))]

Every request through the wrapper is logged, then answered by the mock, which records it.

@examples[#:eval provider-guide-eval
          (with-provider (logging node)
            (printf "chain id ~a\n" (eth-chain-id))
            (printf "balance ~a ether\n" (wei->string (eth-get-balance alice)))
            (with-handlers ([exn:fail:web3:rpc?
                             (lambda (e) (printf "refused: ~a\n" (exn-message e)))])
              (eth-call (hasheq 'to token 'data "0x"))))
          (printf "the mock answered ~a requests\n" (length (mock-provider-calls node)))]

See @filepath{examples/03-custom-providers.rkt}.
