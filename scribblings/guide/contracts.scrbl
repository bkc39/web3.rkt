#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-contracts"]{Contracts}
@(define ev (make-anvil-eval "guide-contracts" #:directory token-directory))

This chapter deploys a token, reads and sends to it, and decodes what it refuses.

@section[#:tag "guide-bindings"]{Binding a Contract}

A Solidity compiler's build writes an artifact for each contract: a JSON file with the contract's
ABI, the list of its functions, events and errors, and the bytecode that deploys it.  The token
here is web3's example @filepath{examples/contracts/Token.sol}, and its artifact is
@filepath{examples/contracts/out/Token.sol/Token.json}.  The code below expects a copy of the
artifact next to the program, as @filepath{Token.json}.

@racket[define-contract] reads the ABI when the module is compiled and binds a procedure for each
function, named as @secref["binding-contracts"] shows, which checks its arguments against the ABI.
Alice sends from here on.

@examples[#:eval ev
          #:label #f
          (define-contract token #:file "Token.json")
          (match-define (list alice bob _ ...) (eth-accounts))
          (current-account alice)]

@racket[token-deploy] deploys the token with its constructor's arguments: a name, a symbol and a
supply, which goes to alice.

@examples[#:eval ev
          #:label #f
          (define gold (token-deploy "Gold" "GLD" 1000))
          (token-symbol gold)
          (token-balance-of gold alice)
          (token-balance-of gold bob)]

A @tt{view} function, such as @tt{balanceOf}, is called: the node runs it without a transaction,
and it costs nothing.  Any other function is sent as a transaction, and its procedure returns the
receipt once it is mined.

@examples[#:eval ev
          #:label #f
          (define receipt (token-transfer gold bob 250))
          (receipt-succeeded? receipt)
          (token-balance-of gold alice)
          (token-balance-of gold bob)]

See @filepath{examples/08-contract-bindings.rkt}.

@section[#:tag "guide-reverts"]{Reverts}

A send is estimated before it is sent.  Bob's transfer of 1000, more than he holds, reverts in the
estimate, so nothing is sent.  The revert raises @racket[exn:fail:web3:rpc:revert], and
@racket[exn->abi-revert] gives the token's error by name, with its arguments.

@examples[#:eval ev
          #:label #f
          (define revert
            (with-handlers ([exn:fail:web3:rpc:revert? exn->abi-revert])
              (token-transfer gold alice 1000 #:from bob)))
          (abi-revert-name revert)
          (abi-revert-arguments revert)]

A send that is mined and fails raises @racket[exn:fail:web3:transaction] instead, which
@racket[exn->abi-revert] reads as well.  A failure with no revert data, such as running out of
gas, is a halt, and @racket[exn->halt] names it.  @secref["guide-errors"] lists the other errors.

@section[#:tag "guide-signatures"]{Calling by Signature}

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
          (define (refusal e)
            (abi-revert->string (exn->abi-revert e)))
          (with-handlers ([exn:fail:web3:rpc:revert? refusal])
            (contract-send gold "transfer(address,uint256)" alice 1000
                           #:from bob
                           #:errors '("InsufficientBalance(uint256,uint256)")))]

@racket[deploy-contract] deploys init code, such as the bytecode in an artifact, with the
constructor's signature and arguments, and returns the new contract's address.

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

@examples[#:eval ev
          #:label #f
          (define gold-instance
            (contract-instance (file->contract-abi "Token.json") gold))
          (contract-call gold-instance 'balanceOf bob)]

@section[#:tag "guide-raw-contract"]{Contracts Without an ABI}

Code with no ABI takes bytes and returns bytes.  The contract here is 34 bytes written by hand,
in three parts.  The first reads the first word of the call data and jumps to the third when the
word's first byte is @tt{ff}.  The second logs the word and returns it, and the third reverts with
it.  The 11 bytes of init code in front copy the contract out and return it: what a deploy
returns is the code it installs.

@examples[#:eval ev
          #:label #f
          (define echo-code
            (bytes-append
             (hex-string->bytes "0x6000358060005260f81c60ff14601c57")
             (hex-string->bytes "0x602a60206000a160206000f3")
             (hex-string->bytes "0x5b60206000fd")))
          (define echo-init
            (bytes-append (hex-string->bytes "0x602280600b6000396000f3")
                          echo-code))]

@racket[send-transaction/receipt] to @racket[#f] deploys init code, and
@racket[receipt-contract-address] gives where.  Alice sends it from the node, and a signer works as
well.

@examples[#:eval ev
          #:label #f
          (define echo
            (receipt-contract-address
             (send-transaction/receipt alice #f #:data echo-init)))]

@racket[call-transaction] calls the contract with call data as given, sending nothing, and returns
the return data.  A revert's bytes
are the @racket[abi-revert-data] of its @racket[exn->abi-revert].

@examples[#:eval ev
          #:label #f
          (bytes->hex-string
           (call-transaction alice echo #:data (word->bytes 42)))
          (define refused
            (bytes-append (bytes #xff) (make-bytes 30 0) (bytes 42)))
          (define echo-revert
            (with-handlers ([exn:fail:web3:rpc:revert? exn->abi-revert])
              (call-transaction alice echo #:data refused)))
          (bytes->hex-string (abi-revert-data echo-revert))]

A receipt does not hold what a send returned; its trace does, as @racket[call-trace-output].

@examples[#:eval ev
          #:label #f
          (define echoed
            (send-transaction/receipt alice echo #:data (word->bytes 42)))
          (define trace
            (transaction-call-trace (receipt-transaction-hash echoed)))
          (bytes->hex-string (call-trace-output trace))]

@filepath{examples/16-raw-contract.rkt} deploys from a signer, halts on an invalid opcode, and
compares the gas a send used with its estimate.  @secref["halts"], @secref["trace-calls"] and
@racket[estimate-transaction] have the rest.

@(close-eval ev)
