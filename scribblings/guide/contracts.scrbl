#lang scribble/manual
@(require "../utils.rkt")

@(define abi-guide-eval (make-base-eval '(require web3)))

@title[#:tag "guide-contracts-chapter"]{Contracts}

@section[#:tag "guide-abi"]{Encoding and Decoding}

A contract is called with call data: a four-byte selector, from the Keccak-256 hash of the
function's canonical signature, then the arguments in the contract ABI's encoding.  Types are
written as Solidity writes them, as s-expressions, or as @secref["abi-types"] structs.
@racket[encode-call] encodes a call.  A string or an array is written after the fixed-size words,
which hold its offset: for @tt{submit}, the string's offset, the array's, the string's length and
bytes, then the array's length and elements.

@examples[#:eval abi-guide-eval
          (define calls
            `(("transfer(address, uint)" "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"
               ,(ether->wei 1))
              ("submit(string,uint256[])" "hello" (1 2))))
          (define (print-call signature . arguments)
            (define data (apply encode-call signature arguments))
            (printf "~a\n" (abi-signature->string (string->abi-signature signature)))
            (printf "  selector ~a\n" (bytes->hex-string (function-selector signature)))
            (for ([word (in-list (bytes->words (subbytes data 4)))])
              (printf "  ~a\n" (bytes->hex-string (word->bytes word)))))
          (for ([call (in-list calls)])
            (apply print-call call))]

See @filepath{examples/04-abi-encode.rkt}.

Decoding goes the other way.  @racket[decode-result] reads what @racket[eth-call] returns, given
the function's outputs, and @racket[decode-call] reads call data back into its arguments.  A
revert's data is decoded by @racket[decode-revert]: @tt{Error(string)}, @tt{Panic(uint256)}, and
the contract's own errors given in @racket[#:errors].  A call that reverts raises
@racket[exn:fail:web3:rpc] with that data, which @racket[rpc-exn->revert] decodes the same way.

@examples[#:eval abi-guide-eval
          (define token-info "info()(string,uint256)")
          (define transfer "transfer(address,uint256)")
          (define errors '("InsufficientBalance(uint256,uint256)"))
          (define result (abi-encode '(string uint256) '("Token" 1000)))
          (define call-data
            (encode-call transfer "0x70997970C51812dc3A010C7d01b50e0d17dc79C8" 250))
          (define reverts
            (list (encode-call "Error(string)" "not the owner")
                  (encode-call "Panic(uint256)" #x11)
                  (encode-call "InsufficientBalance(uint256,uint256)" 250 1000)))
          (printf "result ~s\n" (decode-result token-info result))
          (printf "call ~s\n" (decode-call transfer call-data))
          (for ([data (in-list reverts)])
            (printf "revert ~a\n" (abi-revert->string (decode-revert data #:errors errors))))]

What a node returns is untrusted: anything that is not an encoding raises
@racket[exn:fail:web3:abi:decode].

@examples[#:eval abi-guide-eval
          (with-handlers ([exn:fail:web3:abi:decode?
                           (lambda (e) (printf "refused: ~a\n" (exn-message e)))])
            (decode-call transfer (subbytes call-data 0 36)))]

See @filepath{examples/05-abi-decode.rkt}.

@section[#:tag "guide-contracts"]{Contracts}

@racket[deploy-contract] sends a contract's init code with its constructor's arguments and
returns the new contract's address.  @racket[contract-call] calls a function without sending a
transaction and returns its outputs, one value each; @racket[contract-send] sends a transaction
from @racket[current-account], or @racket[#:from], and returns its receipt once mined.  A function
is named by its signature, with its outputs for a call.  @racket[file->contract-abi] reads a
compiled artifact, which holds the init code.

A send is estimated first, so one that would revert raises @racket[exn:fail:web3:rpc:revert] and
is not sent; one mined and failed raises @racket[exn:fail:web3:transaction].  Either way
@racket[exn->abi-revert] gives the revert, decoded with the errors given as @racket[#:errors].
A failure without revert data, such as running out of gas, is a halt, and @racket[exn->halt]
gives it as a symbol.

@racketblock[
(define-runtime-path token-artifact "contracts/out/Token.sol/Token.json")

(define init-code (contract-abi-bytecode (file->contract-abi token-artifact)))
(define transfer "transfer(address,uint256)")
(define errors '("InsufficientBalance(uint256,uint256)"))

(define (print-refusal e)
  (printf "refused: ~a\n" (abi-revert->string (exn->abi-revert e))))]

Alice deploys the token, which gives her all 1000 tokens, and sends bob 250.  Bob then tries to
send alice 1000, more than he holds: the estimate reverts with @tt{InsufficientBalance(250, 1000)}
and nothing is sent.

@racketblock[
(with-anvil ()
  (match-define (list alice bob _ ...) (eth-accounts))
  (parameterize ([current-account alice])
    (define token
      (deploy-contract init-code "constructor(string,string,uint256)" "Token" "TOK" 1000))
    (printf "~a at ~a\n" (contract-call token "name()(string)") token)
    (define receipt (contract-send token transfer bob 250))
    (printf "transfer succeeded ~a\n" (receipt-succeeded? receipt))
    (printf "balances ~s\n"
            (contract-call token "balancesOf(address[])(uint256[])" (list alice bob)))
    (with-handlers ([exn:fail:web3? print-refusal])
      (contract-send token transfer alice 1000 #:from bob #:errors errors))))]

A contract's ABI read once, with a procedure per function, is @secref["guide-bindings"].

See @filepath{examples/06-deploy-and-call.rkt}.

@section[#:tag "guide-bindings"]{Contract Bindings}

@racket[define-contract] reads a contract's ABI when its module is compiled, from a compiled
artifact, from Solidity's declarations or from s-expressions, and binds a procedure for each
function, named as in @secref["binding-contracts"].  Arguments are checked against the ABI before
anything is sent.

A @tt{view} function's procedure calls it and returns its outputs; any other sends a transaction
and returns the receipt.  With bytecode, as in an artifact, @racketidfont{-deploy} deploys the
contract.  Errors decode by name with no @racket[#:errors], and each event is bound with an
@racketidfont{-event} suffix, which @racket[contract-logs] takes.

@racketblock[
(define-contract token #:file "contracts/out/Token.sol/Token.json")

(define (print-refusal e)
  (define revert (exn->abi-revert e))
  (printf "refused ~a ~s\n" (abi-revert-name revert) (abi-revert-arguments revert)))]

As in @secref["guide-contracts"], bob's transfer of 1000 is refused with
@tt{InsufficientBalance}, here by name.

@racketblock[
(with-anvil ()
  (match-define (list alice bob _ ...) (eth-accounts))
  (parameterize ([current-account alice])
    (define gold (token-deploy "Gold" "GLD" 1000))
    (token-transfer gold bob 250)
    (printf "~a: alice ~a, bob ~a\n"
            (token-symbol gold) (token-balance-of gold alice) (token-balance-of gold bob))
    (with-handlers ([exn:fail:web3? print-refusal])
      (token-transfer gold alice 1000 #:from bob))
    (for ([entry (in-list (contract-logs gold token-transfer-event #:where (hasheq 'to bob)
                                         #:from-block "earliest"))])
      (printf "transfer to bob ~a\n" (event-log-ref entry 'value)))))]

@racket[contract-instance] binds an ABI read at run time to an address instead.

See @filepath{examples/08-contract-bindings.rkt}.

@section[#:tag "guide-raw-contract"]{Contracts Without an ABI}

Code with no ABI takes bytes and returns bytes.  The echo contract here is assembled by hand: its
runtime returns the first word of its call data, logs it under topic @tt{0x2a}, and reverts with
it when its first byte is @tt{0xff}; the creation prefix copies the runtime out of the init code
and returns it.

@racketblock[
(define key
  (hex-string->secret-key "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
(define signer (local-signer key))

(define echo-runtime
  (hex-string->bytes "0x6000358060005260f81c60ff14601c57602a60206000a160206000f35b60206000fd"))
(define creation-prefix (hex-string->bytes "0x602280600b6000396000f3"))
(define echo-init (bytes-append creation-prefix echo-runtime))
(define invalid-opcode (hex-string->bytes "0xfe"))

(define word (word->bytes 42))
(define refused (bytes-append (bytes #xff) (make-bytes 30 0) (bytes 42)))
(define broken (integer->address #xbad))]

@racket[send-transaction/receipt] to @racket[#f] deploys the init code from the signer, and
@racket[receipt-contract-address] is where.  @racket[call-transaction] sends the call data as
given and returns the return data.  A revert raises @racket[exn:fail:web3:rpc:revert], whose
@racket[exn->abi-revert] holds the revert's bytes as @racket[abi-revert-data]; a halt raises
@racket[exn:fail:web3:rpc], and @racket[exn->halt] names it: @racket['invalid-opcode] for code
@tt{fe} installed with @racket[anvil-set-code].  A receipt does not hold a send's return data;
its @racket[transaction-call-trace] does, as @racket[call-trace-output].
@racket[estimate-transaction] estimates the call @racket[call-transaction] makes; on anvil, the
estimate for this echo is the gas the send used, above the @racket[intrinsic-gas] and
@racket[floor-gas] of its call data.

@racketblock[
(with-anvil (#:args '("--accounts" "0"))
  (anvil-set-balance (signer-address signer) (ether->wei 10))
  (define echo (receipt-contract-address (send-transaction/receipt signer #f #:data echo-init)))
  (printf "deployed ~a\n" echo)
  (printf "call ~a\n" (bytes->hex-string (call-transaction signer echo #:data word)))
  (define revert
    (with-handlers ([exn:fail:web3:rpc:revert? exn->abi-revert])
      (call-transaction signer echo #:data refused)))
  (printf "revert ~a\n" (bytes->hex-string (abi-revert-data revert)))
  (anvil-set-code broken invalid-opcode)
  (define halt
    (with-handlers ([exn:fail:web3:rpc? exn->halt])
      (call-transaction signer broken)))
  (printf "halt ~a\n" halt)
  (define receipt (send-transaction/receipt signer echo #:data word))
  (define trace (transaction-call-trace (receipt-transaction-hash receipt)))
  (printf "trace ~a output ~a gas used ~a\n"
          (call-trace-type trace)
          (bytes->hex-string (call-trace-output trace))
          (call-trace-gas-used trace))
  (printf "gas estimate ~a intrinsic ~a floor ~a used ~a\n"
          (estimate-transaction signer echo #:data word)
          (intrinsic-gas word)
          (floor-gas word)
          (receipt-gas-used receipt)))]

See @filepath{examples/16-raw-contract.rkt}.
