#lang scribble/manual
@(require "../utils.rkt")

@(define instance-eval (make-base-eval '(require web3)))

@title[#:tag "contracts"]{Contracts}

@defmodule[web3/contract]

@guide-introduction["guide-contracts"]

Deploying contracts and calling their functions from accounts the node
manages or from signers.  Signatures are written as for @racket[encode-call]; a call's
outputs follow its inputs, as in @racket["balanceOf(address)(uint256)"].
Arguments and results are as in @secref["abi-values"], and an argument that is a struct may be
given by field name (@secref["abi-structs"]).  A revert raises
@racket[exn:fail:web3:rpc:revert], decoded against @racket[errors] and the
built-in @tt{Error} and @tt{Panic}.

@defparam[current-account account (or/c #f address? signer?) #:value #f]{
The sender when no @racket[#:from] is given: an address the node sends from, or a signer.
Sending or filling with no sender raises @racket[exn:fail:web3]; a call or an estimate with none
has no @tt{from}.}

@defproc/contract[(contract-call [target (or/c address? contract-instance?)]
                                 [function (or/c string? symbol? abi-signature?)]
                                 [arg any/c] ...)
                  #:more ([#:block block block-param/c "latest"])
                  any]{
Calls @racket[function] at @racket[target] with @racket[eth-call] and
returns its outputs as multiple values: one value per output, none for
@tt{()}.  @racket[function] must give its outputs.  Nothing is sent.  With
a @racket[contract-instance], @racket[function] may be a name, resolved by
its number of arguments, and the instance's ABI errors, provider and sender
are the defaults.  With an address, @racket[function] must be a signature,
with its parentheses; a name is a contract violation.  An instance looks
up names and signature strings in its ABI, and one it does not hold raises
@racket[exn:fail:web3:abi]; an @racket[abi-signature] or
@racket[abi-function] value is used as given.  A @racket[value] above 0
for an @racket[abi-function], or a function looked up, that is not
@tt{payable} raises @racket[exn:fail:web3:abi].

A transaction's fields, when given, go with the call and are checked as by
@racket[call-transaction], with @racket[#:gas] for its @racket[#:gas-limit].  Those not given are
not filled.

@examples[#:eval contract-eval
          (define token "0x5FbDB2315678afecb367f032d93F642f64180aa3")
          (define node
            (mock-provider
             (hash "eth_call"
                   (bytes->hex-string (abi-encode '(string uint8) '("Token" 18))))))
          (contract-call token "meta()(string,uint8)" #:provider node)
          (define refusing
            (mock-provider
             (lambda (method params)
               (raise-rpc-error
                method 3 "execution reverted"
                (bytes->hex-string
                 (encode-call "InsufficientBalance(uint256,uint256)" 0 5))))))
          (eval:error
           (contract-call token "transfer(address,uint256)(bool)" token 5
                          #:errors '("InsufficientBalance(uint256,uint256)")
                          #:provider refusing))]}

@defproc/contract[(contract-send [target (or/c address? contract-instance?)]
                                 [function (or/c string? symbol? abi-signature?)]
                                 [arg any/c] ...)
                  #:more ([#:gas-margin gas-margin uint64/c 100000])
                  #:waiting
                  receipt?]{
Sends a transaction calling @racket[function] from @racket[from], and
returns its receipt once mined.  Outputs in
@racket[function] are ignored.  With a @racket[contract-instance],
@racket[function] may be a name, resolved by its number of arguments, and
the instance's ABI errors, provider and sender are the defaults; names,
signatures and @racket[value] are checked as for @racket[contract-call].
Without @racket[gas] the gas is estimated first, so a transaction that would revert raises
@racket[exn:fail:web3:rpc:revert] and is not sent, and one that would halt raises
@racket[exn:fail:web3:rpc], whose halt @racket[exn->halt] reads.  @racket[gas-margin] is added to
the estimate as by @racket[fill-transaction].  A transaction mined with
status 0 raises @racket[exn:fail:web3:transaction], with the revert or the halt it ended in.  A
malformed or zero estimate raises @racket[exn:fail:web3] and nothing is sent.

Once the transaction is sent, the receipt is awaited as by @racket[wait-for-receipt] with
@racket[confirmations], @racket[timeout], @racket[interval] and @racket[check-replacement?]; a failed
transaction is raised once its block has @racket[confirmations].
The node's refusals are raised unchanged; a send whose outcome is unknown,
such as one not confirmed in time, raises @racket[exn:fail:web3:sent].

The transaction is the one @racket[send-transaction] sends with the same fields, with
@racket[#:gas] for its @racket[#:gas-limit]: a signer signs it and it is sent raw, or the node
signs it for an address, and the fields not given are filled in the same way.  Fields of two
transaction types, such as a @racket[gas-price] and a @racket[max-fee-per-gas], raise
@racket[exn:fail:contract] before any request, and a @racket[chain-id] other than the node's raises
@racket[exn:fail:web3:fill].  Calls and estimates from a signer use its address.

@racketblock[
(define receipt
  (contract-send token "transfer(address,uint256)" bob 250 #:from alice))
(receipt-succeeded? receipt)
(contract-send token "transfer(address,uint256)" bob 250
               #:from (local-signer key)
               #:max-priority-fee-per-gas (gwei->wei 2)
               #:confirmations 3
               #:timeout 300)
]

@examples[#:eval contract-eval
          #:label #f
          (eval:error
           (contract-send token "transfer(address,uint256)" token 5
                          #:from token #:gas-price 7 #:max-fee-per-gas 9))]}

@defproc/contract[(contract-fill [target (or/c address? contract-instance?)]
                                 [function (or/c string? symbol? abi-signature?)]
                                 [arg any/c] ...)
                  #:more ([#:gas-margin gas-margin uint64/c 100000])
                  transaction?]{
Fills the transaction @racket[contract-send] would send from a signer with the same arguments, as
@racket[fill-transaction] does, and returns it unsigned.  @racket[from] is an address or a signer;
nothing is signed, so an address need not be an account of the node.  Arguments are checked as for
@racket[contract-send], and an estimate that reverts raises @racket[exn:fail:web3:rpc:revert],
decoded against the same errors.

Sign it with @racket[sign-transaction] or @racket[signer-sign-transaction], and pass the
@racket[signed-transaction->bytes] of the result to @racket[eth-send-raw-transaction].  The nonce is
fixed when the transaction is filled, and only one of the sender's transactions with that nonce is
mined.  Once another is mined, the node refuses this one; while another is pending, the node refuses
this one or, when its fees are high enough, replaces the other with it.

@examples[#:eval contract-eval
          (define alice "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
          (define filling
            (mock-provider
             (hash "eth_chainId" "0x7a69"
                   "eth_estimateGas" "0xc8d7"
                   "eth_getTransactionCount" "0x5"
                   "eth_getBlockByNumber"
                   (hasheq 'number "0x1" 'baseFeePerGas "0x3b9aca00")
                   "eth_maxPriorityFeePerGas" "0x3b9aca00")))
          (define tx
            (contract-fill token "transfer(address,uint256)" alice 250
                           #:from alice #:provider filling))
          (transaction-nonce tx)
          (transaction-gas-limit tx)
          (decode-call "transfer(address,uint256)" (transaction-data tx))]}

@deftogether[(
@defproc/contract[(deploy-contract
                   [init-code (or/c bytes? (and/c string? #px"^0x(?:[0-9a-fA-F]{2})*$"))]
                   [constructor (or/c string? abi-signature?) "constructor()"]
                   [arg any/c] ...)
                  #:more ([#:gas-margin gas-margin uint64/c 100000])
                  #:waiting
                  checksum-address?]
@defproc/contract[(deploy-contract/receipt
                   [init-code (or/c bytes? (and/c string? #px"^0x(?:[0-9a-fA-F]{2})*$"))]
                   [constructor (or/c string? abi-signature?) "constructor()"]
                   [arg any/c] ...)
                  #:more ([#:gas-margin gas-margin uint64/c 100000])
                  #:waiting
                  (values checksum-address? receipt?)])]{
Deploys @racket[init-code] with the @racket[arg]s encoded as the inputs of
@racket[constructor], a signature named @tt{constructor}, and returns the
new contract's address, and with @racket[deploy-contract/receipt] its
receipt.  Senders, the transaction's fields, waiting and failures are as for
@racket[contract-send].

@racketblock[
(define token
  (deploy-contract token-code "constructor(string,string,uint256)"
                   "Token" "TOK" 1000000))
]}

@deftogether[(
@defproc/contract[(deploy-contract/fill
                   [init-code (or/c bytes? (and/c string? #px"^0x(?:[0-9a-fA-F]{2})*$"))]
                   [constructor (or/c string? abi-signature?) "constructor()"]
                   [arg any/c] ...)
                  #:more ([#:gas-margin gas-margin uint64/c 100000])
                  transaction?]
@defproc/contract[(deploy-contract/estimate-gas
                   [init-code (or/c bytes? (and/c string? #px"^0x(?:[0-9a-fA-F]{2})*$"))]
                   [constructor (or/c string? abi-signature?) "constructor()"]
                   [arg any/c] ...)
                  #:more ([#:block block (or/c #f block-param/c) #f])
                  exact-nonnegative-integer?])]{
@racket[deploy-contract/fill] returns the unsigned transaction of the same @racket[deploy-contract],
as @racket[contract-fill] does, and @racket[deploy-contract/estimate-gas] returns its gas, as
@racket[contract-estimate-gas] does.  Neither deploys.  Once the filled transaction is mined and
has succeeded, the contract is at @racket[create-address] of the sender and the nonce.

For an ABI read while the program runs, pass its @racket[contract-abi-bytecode], its
@racket[contract-abi-constructor] unless that is @racket[#f], and its @racket[contract-abi-errors]
as @racket[#:errors].

@examples[#:eval contract-eval
          (define deploy
            (deploy-contract/fill "0x6080" "constructor(uint256)" 7
                                  #:from alice #:provider filling))
          (transaction-to deploy)
          (create-address alice (transaction-nonce deploy))
          (deploy-contract/estimate-gas "0x6080" "constructor(uint256)" 7
                                        #:from alice #:provider filling)]}

@defproc[(create-address [sender address?]
                         [nonce (integer-in 0 (- (expt 2 64) 2))])
         checksum-address?]{
The address of the contract @racket[sender] creates with @racket[nonce].  That is the last 20
bytes of the Keccak-256 hash of the RLP list of @racket[sender]'s bytes and
@racket[(natural->rlp-scalar nonce)]; see @secref["guide-rlp"] in the Guide.

@examples[#:eval contract-eval
          (create-address "0xf39fd6e51aad88f6f4ce6ab8827279cfffb92266" 0)]}

@defproc[(create2-address [deployer address?]
                          [salt (or/c (and/c bytes? (property/c bytes-length (=/c 32)))
                                      (integer-in 0 (sub1 (expt 2 256))))]
                          [init-code (or/c bytes? (and/c string? #px"^0x(?:[0-9a-fA-F]{2})*$"))])
         checksum-address?]{
The address @tt{CREATE2} gives @racket[init-code] deployed by
@racket[deployer] with @racket[salt], 32 bytes or an integer.

@examples[#:eval contract-eval
          (create2-address "0x0000000000000000000000000000000000000000" 0 #"\0")]}

@defstruct*[(exn:fail:web3:transaction exn:fail:web3)
            ([receipt receipt?] [revert (or/c #f abi-revert?)] [halt (or/c #f halt/c)])]{
A transaction that was mined and failed: @racket[revert] is what it reverted with, and
@racket[halt] the halt it ended in (see @secref["halts"]).  They are read from its trace, by
@tt{debug_traceTransaction} with the call tracer.  After a revert the message ends with
@litchar{reverted with} and the revert, and after a halt with the tracer's words.

When the node gives no trace, or one that names neither, the transaction is replayed with
@racket[eth-call] at its block.  The message then ends in the same way after a revert, with the
node's words after a halt, and with @litchar{replaying it did not fail} when the replay passes.
Both fields are @racket[#f] when the replay did not fail, could not be made, or failed in words that
name neither.
The replay runs after the whole block, so other transactions in the block may change its outcome.  A
creation is replayed from the sender's next nonce, so at another address, and an address collision
is not reproduced.}

@section[#:tag "contract-instances"]{Contract Instances}

@defproc[(contract-instance [abi contract-abi?] [address address?]
                            [#:provider provider (or/c #f provider?) #f]
                            [#:from from (or/c #f address? signer?) #f])
         contract-instance?]{
A contract at @racket[address] described by @racket[abi]:
@racket[contract-call], @racket[contract-send], @racket[contract-fill],
@racket[contract-estimate-gas] and @racket[contract-logs] take it with a
function or event name.  Its errors decode every revert; @racket[provider]
and @racket[from], when given, replace @racket[current-provider] and
@racket[current-account].

@examples[#:eval instance-eval
 (define token-abi
   (contract-abi
    (list "function balanceOf(address owner) view returns (uint256)"
          "function transfer(address to, uint256 amount) returns (bool)"
          "error InsufficientBalance(uint256 have, uint256 want)")))
 (define node
   (mock-provider
    (hash "eth_call" (bytes->hex-string (abi-encode '(uint256) '(1000))))))
 (define gold
   (contract-instance token-abi
                      "0x5fbdb2315678afecb367f032d93f642f64180aa3"
                      #:provider node))
 gold
 (contract-call gold 'balanceOf
                "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
 (mock-provider-calls node)
 (define refusing
   (mock-provider
    (lambda (method params)
      (raise-rpc-error
       method 3 "execution reverted"
       (bytes->hex-string
        (encode-call "InsufficientBalance(uint256,uint256)" 0 5))))))
 (eval:error
  (contract-send gold 'transfer
                 "0x70997970C51812dc3A010C7d01b50e0d17dc79C8" 5
                 #:from "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266"
                 #:provider refusing))]}

@deftogether[(@defproc[(contract-instance? [v any/c]) boolean?]
              @defproc[(contract-instance-abi [i contract-instance?]) contract-abi?]
              @defproc[(contract-instance-address [i contract-instance?]) checksum-address?]
              @defproc[(contract-instance-provider [i contract-instance?]) (or/c #f provider?)]
              @defproc[(contract-instance-from [i contract-instance?])
                       (or/c #f address? signer?)])]{}

@defproc/contract[(contract-estimate-gas [target (or/c address? contract-instance?)]
                                         [function (or/c string? symbol? abi-signature?)]
                                         [arg any/c] ...)
                  #:more ([#:block block (or/c #f block-param/c) #f])
                  exact-nonnegative-integer?]{
The gas the node estimates for a @racket[contract-send] of the same arguments, with no margin, on
the state of @racket[block].  With @racket[#f] the request names no block, and the node chooses.
The fields given go with the request, as for @racket[contract-call]; @racket[gas], when given, is
the most the estimate may use.  A call that would revert raises
@racket[exn:fail:web3:rpc:revert].}

@defproc[(contract-logs [target (or/c address? contract-instance?)]
                        [event (or/c #f abi-event-spec/c symbol?) #f]
                        [#:where where hash? (hasheq)]
                        [#:from-block from block-param/c "latest"]
                        [#:to-block to block-param/c "latest"]
                        [#:chunk chunk (or/c #f exact-positive-integer?) #f]
                        [#:provider provider (or/c #f provider?) (current-provider)])
         (listof log?)]{
The logs @racket[target] emitted from block @racket[from] to @racket[to], by default in the
latest block only, as @racket[get-logs] gives them:
@racket[event]'s, filtered by @racket[where], or all of them, decoded with
an instance's events.  A name is allowed only with an instance, and
@racket[where] only with an @racket[event]; anything else is a contract
violation.  An instance looks up @racket[event], a string or an @racket[abi-event] too, in its
ABI, whose field names a struct in @racket[where] takes.  A name the instance's ABI does not hold, and a @racket[where]
that names no indexed parameter of @racket[event], raise
@racket[exn:fail:web3:abi].}

@defproc/contract[(deploy-contract-instance [abi (and/c contract-abi? contract-abi-bytecode)]
                                            [arg any/c] ...)
                  #:more ([#:gas-margin gas-margin uint64/c 100000])
                  #:waiting
                  contract-instance?]{
Deploys @racket[abi]'s bytecode with the @racket[arg]s for its
constructor, as @racket[deploy-contract] does, and returns the new contract
as an instance.  A @racket[value] above 0 for a constructor that is not
payable is a contract violation.}

@deftogether[(@defproc[(read-contract-abi [in input-port? (current-input-port)]) contract-abi?]
              @defproc[(file->contract-abi [path path-string?]) contract-abi?])]{
@racket[jsexpr->contract-abi] of the JSON in @racket[in] or the file
@racket[path].  Text that is not one JSON value raises
@racket[exn:fail:web3:abi:type]; a file that cannot be read raises
@racket[exn:fail:filesystem].}

@section[#:tag "binding-contracts"]{Binding Contracts}

@defform[#:literals (function error constructor fallback receive event)
         (define-contract id clause ...+)
         #:grammar ([clause (code:line #:file path-string)
                            (code:line item ...+)
                            (code:line #:bytecode bytecode-expr)
                            (code:line #:rename ([key rename-id] ...))]
                    [item string-literal sexp-item]
                    [key string-literal])
         #:contracts ([bytecode-expr
                       (or/c #f bytes? (and/c string? #px"^0x(?:[0-9a-fA-F]{2})*$"))])]{
Binds @racket[id] to a @racket[contract-abi], read from the JSON ABI or
artifact @racket[path-string] (relative to the enclosing file) when the
module is compiled, or written as @tech{items}.  It also binds, for each
function, a procedure named @racket[id] followed by the function's name in
the table below; for each function that is not @tt{view} or @tt{pure}, that name
followed by @racketidfont{/call}, a procedure that calls the function and sends nothing, by
@racketidfont{/fill}, one that gives the send's transaction, and by @racketidfont{/estimate-gas},
one that gives its gas; for each
event, that name followed by
@racketidfont{-event}, bound to the @racket[abi-event]; and, when the
bytecode is known, @racket[id]@racketidfont{-deploy}, which deploys it
with the constructor's inputs and returns the address, with its own @racketidfont{/fill} and
@racketidfont{/estimate-gas}.  There is one
source, @racket[#:file] or the items, which come together, and at most one
@racket[#:bytecode] and one @racket[#:rename], before or after it.  With
@racket[#:bytecode], @racket[id]@racketidfont{-deploy} is bound even when
@racket[bytecode-expr] gives none, and then raises @racket[exn:fail:web3].

A function procedure takes the contract's address and the function's
inputs: a @tt{view} or @tt{pure} function is a @racket[contract-call],
any other a @racket[contract-send], with their keywords (@racket[#:from] may be a signer;
@racket[#:value]
only for a @tt{payable} function) and the ABI's errors.
A @racketidfont{/call} procedure takes the same address and inputs and is a
@racket[contract-call], with its keywords (@racket[#:value] again only for a @tt{payable}
function): it returns the function's outputs or raises its revert.
A @racketidfont{/fill} procedure is a @racket[contract-fill] and an @racketidfont{/estimate-gas}
one a @racket[contract-estimate-gas] in the same way; those of the deployment are
@racket[deploy-contract/fill] and @racket[deploy-contract/estimate-gas].
A struct is a list of its fields or, when the item names them, a hash by field name; field names
change no binding.  Overloads with
different numbers of inputs share one procedure and, when any of them is not @tt{view} or
@tt{pure}, one each of the procedures with a suffix, which take the @tt{view} ones too;
@racket[#:rename] gives a
function (@racket["name"]), an overload (@racket["name(T,...)"]) or an
event (@racket["event Name"], or @racket["event Name(T,...)"] when the name
is overloaded) another name, which the suffixes then follow.
Arity and keywords are checked where a
procedure is applied, and mistakes in the items are syntax errors at the
item.  Two events with one signature, which a @racket[contract-abi] allows
when they index different numbers of parameters, cannot be bound.

@tabular[#:sep @hspace[2]
         (list (list @bold{Solidity} @bold{bound, with @racket[id] @racketidfont{token}})
               (list @tt{balanceOf} @racketidfont{token-balance-of})
               (list @tt{tokenURI} @racketidfont{token-token-uri})
               (list @tt{DOMAIN_SEPARATOR} @racketidfont{token-domain-separator})
               (list @tt{onERC721Received} @racketidfont{token-on-erc721-received})
               (list @tt{IPFSHash} @racketidfont{token-ipfs-hash})
               (list @tt{v2Swap} @racketidfont{token-v2-swap})
               (list @tt{__ERC20_init} @racketidfont{token-erc20-init})
               (list @tt{balanceOf$} @racketidfont{token-balance-of$})
               (list @elem{a call of @tt{transfer}} @racketidfont{token-transfer/call})
               (list @elem{@tt{transfer} filled, not sent} @racketidfont{token-transfer/fill})
               (list @elem{the gas of @tt{transfer}} @racketidfont{token-transfer/estimate-gas})
               (list @elem{event @tt{Transfer}} @racketidfont{token-transfer-event})
               (list "the bytecode" @racketidfont{token-deploy})
               (list "the deploy filled, not sent" @racketidfont{token-deploy/fill})
               (list "the gas of the deploy" @racketidfont{token-deploy/estimate-gas}))]

Words split at underscores, before an uppercase letter that follows a
lowercase letter or a digit, and before the last letter of an uppercase run
followed by a lowercase letter; they are lowercased and joined with
@litchar{-}.  Two bindings with one name are a syntax error naming both,
and a name with no words, such as @tt{_}, needs @racket[#:rename].
@racket[abi-name->symbol] is this rule as a procedure.

@examples[#:eval instance-eval
 (define-contract erc20
   "function balanceOf(address owner) view returns (uint256)"
   "function transfer(address to, uint256 amount) returns (bool)"
   "error InsufficientBalance(uint256 have, uint256 want)")
 (define token "0x5FbDB2315678afecb367f032d93F642f64180aa3")
 (define node
   (mock-provider
    (hash "eth_call" (bytes->hex-string (abi-encode '(uint256) '(1000))))))
 (erc20-balance-of token "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266"
                   #:provider node)
 (eval:error (erc20-transfer token token 5 #:from token #:provider refusing))
 (eval:error (erc20-balance-of token))
 (define-contract quoter
   "function quote(uint256 amountIn) returns (uint256 amountOut)")
 (quoter-quote/call token 5 #:provider node)]

@racketblock[
(define-contract token #:file "contracts/out/Token.sol/Token.json")
(define gold (token-deploy "Gold" "GLD" 1000000))
(token-transfer gold bob 250 #:max-priority-fee-per-gas (gwei->wei 2))
(token-balance-of gold bob)
]}

@defform[(contract-bindings-out id ...)]{
In @racket[provide]: each @racket[id] and every name its
@racket[define-contract] bound.  @racket[(all-defined-out)] provides them
too.}
