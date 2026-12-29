#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-contracts"]{Contracts}
@(define ev (make-anvil-eval "guide-contracts" #:directory token-directory))

This chapter deploys a token, reads and sends to it, and decodes what it refuses, then deploys and
calls a contract that has no ABI.

Deploying a contract puts its program on the chain at an address of its own.  A token is a
contract that keeps a balance for each address.

@section[#:tag "guide-bindings"]{Binding a Contract}

Most contracts are written in Solidity, whose compiler writes an artifact for each contract: a JSON
file.  The artifact holds the contract's ABI, which lists its functions, events and errors with
their types.  It also holds the contract's bytecode, which deploys it.  The token here is web3's
example @filepath{examples/contracts/Token.sol}, and its artifact is
@filepath{examples/contracts/out/Token.sol/Token.json}.  The code below expects a copy of that
artifact beside the program, as @filepath{Token.json}.

@racket[define-contract] reads the ABI when the program is compiled and binds a procedure for each
function.  Each procedure checks its arguments against the ABI, and
@secref["binding-contracts"] in the Reference gives their names.  @racket[current-account] is the
account that sends when @racket[#:from] is left out, here alice.

@examples[#:eval ev
          #:label #f
          (define-contract token #:file "Token.json")
          (match-define (list alice bob _ ...) (eth-accounts))
          (current-account alice)]

@racket[token-deploy] deploys the token with its constructor's arguments, a name, a symbol and a
supply, and returns its address.  The supply goes to alice, who deploys it.

@examples[#:eval ev
          #:label #f
          (define gold (token-deploy "Gold" "GLD" 1000))
          gold]

A @tt{view} function reads the contract and changes nothing.  Its procedure calls it: the node runs
it, with no transaction and no fee.  A @tt{pure} function is called the same way.

@examples[#:eval ev
          #:label #f
          (token-symbol gold)
          (token-balance-of gold alice)
          (token-balance-of gold bob)]

Any other function is sent as a transaction, and its procedure returns the receipt once the
transaction is mined.  Here alice sends bob 250.

@examples[#:eval ev
          #:label #f
          (define receipt (token-transfer gold bob 250))
          (receipt-succeeded? receipt)
          (token-balance-of gold alice)
          (token-balance-of gold bob)]

A receipt does not hold what the function returned.  The same name followed by
@racketidfont{/call} is a procedure that calls the function instead: the node runs it, returns its
result and changes nothing.  Here the transfer would succeed, and bob still holds 250.

@examples[#:eval ev
          #:label #f
          (token-transfer/call gold bob 250)
          (token-balance-of gold bob)]

Two more procedures send nothing: with @racketidfont{/estimate-gas} the name gives the gas the send
would need, and with @racketidfont{/fill} its transaction, to sign and send later, as
@secref["guide-build-sign-send"] shows.

See @filepath{examples/08-contract-bindings.rkt}.

A struct is given as a list of its fields or as a hash by field name, as @secref["abi-structs"] in
the Reference shows.

@section[#:tag "guide-reverts"]{Reverts}

A contract that refuses a call reverts: it undoes its changes and gives back an error.  Before a
send, web3 asks the node to estimate the send's gas.  A send that would revert fails there, so
nothing is sent.  The revert raises @racket[exn:fail:web3:rpc:revert], and @racket[exn->abi-revert]
gives the token's error by name, with its arguments.  Here bob sends alice 1000, more than bob
holds.

@examples[#:eval ev
          #:label #f
          (define revert
            (with-handlers ([exn:fail:web3:rpc:revert? exn->abi-revert])
              (token-transfer gold alice 1000 #:from bob)))
          (abi-revert-name revert)
          (abi-revert-arguments revert)]

The send's gas limit is the estimate and a margin, as in @secref["guide-sending"].  A send can still
be mined and fail: the chain can change after the estimate, and a send given
@racket[#:gas] is not estimated.  Such a send raises @racket[exn:fail:web3:transaction], which
@racket[exn->abi-revert] reads as well.  A failure with no error given back, such as running out of
gas, is a halt, and @racket[exn->halt] names it.  @secref["guide-errors"] lists the other errors.

@section[#:tag "guide-signatures"]{Signatures Instead of an ABI}

@racket[contract-call] and @racket[contract-send] take a function by its signature, with no
binding.  They suit a function or two of a contract whose artifact you do not have.  A call's
signature gives its outputs after its inputs.

@examples[#:eval ev
          #:label #f
          (contract-call gold "balanceOf(address)(uint256)" bob)
          (receipt-succeeded?
           (contract-send gold "transfer(address,uint256)" bob 50))
          (contract-call gold "balanceOf(address)(uint256)" bob)]

With no ABI, the token's errors are not known: @racket[#:errors] gives them by signature.

@examples[#:eval ev
          #:label #f
          (with-handlers ([exn:fail:web3:rpc:revert?
                           (compose abi-revert->string exn->abi-revert)])
            (contract-send gold "transfer(address,uint256)" alice 1000
                           #:from bob
                           #:errors '("InsufficientBalance(uint256,uint256)")))]

@racket[deploy-contract] deploys init code with the constructor's signature and arguments, and
returns the new contract's address.  Here the init code is the artifact's bytecode:
@racket[token], bound by @racket[define-contract], is the token's ABI as a value, and
@racket[contract-abi-bytecode] reads the bytecode from it.  With a binding, @racket[token-deploy]
is shorter; @racket[deploy-contract] is for init code a program has only as bytes.

@examples[#:eval ev
          #:label #f
          (deploy-contract (contract-abi-bytecode token)
                           "constructor(string,string,uint256)"
                           "Silver" "SLV" 500)]

See @filepath{examples/06-deploy-and-call.rkt}.

@section[#:tag "guide-instances"]{An ABI Read at Run Time}

@racket[define-contract] reads its artifact when the program is compiled.  To read one while the
program runs, @racket[file->contract-abi] reads it and @racket[contract-instance] pairs the ABI
with an address.  @racket[contract-call] and @racket[contract-send] then take a function's name.
@racket[file->contract-abi] reads a relative path from the current directory, so this form fails
when the program runs from another one; @racket[#:file] is relative to the program's own file.

@examples[#:eval ev
          #:label #f
          (define gold-instance
            (contract-instance (file->contract-abi "Token.json") gold))
          (contract-call gold-instance 'balanceOf bob)]

@secref["contract-instances"] in the Reference covers estimating gas, reading logs and deploying
through an instance.

@section[#:tag "guide-raw-contract"]{Contracts Without an ABI}

Code with no ABI takes bytes and returns bytes.  The contract here is 8 bytes written by hand, and
it returns the first @tech{word} of its call data.  The 10 bytes in front of it are init code,
which copies the contract out and returns it: what a deploy returns is the code the contract keeps.

@examples[#:eval ev
          #:label #f
          (define echo-code (hex-string->bytes "0x5f355f5260205ff3"))
          (define echo-init
            (bytes-append (hex-string->bytes "0x6008600a5f3960085ff3")
                          echo-code))]

@racket[send-transaction/receipt] to @racket[#f] deploys init code, and
@racket[receipt-contract-address] gives the new contract's address.  Here the node signs for alice;
a signer works as well.

@examples[#:eval ev
          #:label #f
          (define echo
            (receipt-contract-address
             (send-transaction/receipt alice #f #:data echo-init)))]

@racket[call-transaction] calls the contract with call data as given, sending nothing, and returns
what the contract returned.  If the contract reverts instead, @racket[exn->abi-revert] reads the
exception, and @racket[abi-revert-data] gives the bytes.

@examples[#:eval ev
          #:label #f
          (bytes->hex-string
           (call-transaction alice echo #:data (word->bytes 42)))]

A receipt does not hold a transaction's output; its call trace does, as @racket[call-trace-output].

@examples[#:eval ev
          #:label #f
          (define echoed
            (send-transaction/receipt alice echo #:data (word->bytes 42)))
          (define trace
            (transaction-call-trace (receipt-transaction-hash echoed)))
          (bytes->hex-string (call-trace-output trace))]

@filepath{examples/16-raw-contract.rkt} also deploys from a signer, makes a contract halt, and
compares the gas a send used with its estimate, @racket[intrinsic-gas] and @racket[floor-gas].
@secref["halts"] in the Reference lists every halt, and @secref["trace-calls"] every field of a call
trace.

@(close-eval ev)
