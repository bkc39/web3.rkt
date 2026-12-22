#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "under-the-hood"]{Under the Hood}
@(define ev (make-anvil-eval "guide-under-the-hood"))
@(define abi-guide-eval (make-base-eval '(require racket/list web3)))
@(define provider-guide-eval (make-base-eval '(require racket/generic racket/match web3)))

This chapter defines endpoints and providers of your own, and encodes and decodes calls by hand.

@section[#:tag "guide-endpoints"]{Defining an Endpoint}

@racket[define-jsonrpc-endpoint] defines an endpoint for a method this library lacks.  Each
argument is a contract and its encoder, and the result goes through @racket[#:result-transform].

@examples[#:eval ev
          #:label #f
          (define-jsonrpc-endpoint eth_getUncleCountByBlockNumber
            (-> [exact-nonnegative-integer? number->hex-string]
                exact-nonnegative-integer?)
            #:result-transform hex-string->number)
          (eth-get-uncle-count-by-block-number 0)]

See @filepath{examples/00-provider.rkt}.

@section[#:tag "guide-custom-providers"]{Writing a Provider}

Anything implementing @racket[gen:provider] is a provider, so one can wrap another to log, cache
or retry its requests.  @racket[mock-provider] answers from a table instead of a node, which tests
code that calls a node without one.  An entry is a result, or a procedure of the request's params;
@racket[raise-rpc-error] answers with an error, as a node does.

@examples[#:eval provider-guide-eval
          #:label #f
          (struct logging (inner)
            #:methods gen:provider
            [(define/generic inner-request provider-request)
             (define/generic inner-close provider-close)
             (define (provider-request provider method params)
               (printf "request ~a\n" method)
               (inner-request (logging-inner provider) method params))
             (define (provider-close provider)
               (inner-close (logging-inner provider)))])]

The mock holds alice's balance and refuses @tt{eth_call}.

@examples[#:eval provider-guide-eval
          #:label #f
          (define alice "0x00000000000000000000000000000000000a11ce")
          (define token "0x00000000000000000000000000000000000c0de0")
          (define balances (hash alice "0xde0b6b3a7640000"))
          (define (balance-of params)
            (match-define (list address _block) params)
            (hash-ref balances address "0x0"))
          (define (refuse-call _params)
            (raise-rpc-error "eth_call" 3 "execution reverted" "0x"))
          (define node
            (mock-provider (hash "eth_chainId" "0x7a69"
                                 "eth_getBalance" balance-of
                                 "eth_call" refuse-call)))]

@racket[mock-provider-calls] keeps every request the mock received, with its params.

@examples[#:eval provider-guide-eval
          #:label #f
          (define (print-refusal e)
            (printf "refused: ~a\n" (exn-message e)))
          (with-provider (logging node)
            (printf "chain id ~a\n" (eth-chain-id))
            (printf "balance ~a ether\n" (wei->string (eth-get-balance alice)))
            (with-handlers ([exn:fail:web3:rpc? print-refusal])
              (eth-call (hasheq 'to token 'data "0x"))))
          (length (mock-provider-calls node))]

See @filepath{examples/03-custom-providers.rkt}.

@section[#:tag "guide-abi"]{Encoding and Decoding}

A contract is called with call data: a four-byte selector, then the arguments.  The selector is
the start of the Keccak-256 hash of the function's canonical signature, which
@racket[string->abi-signature] reads from a signature written as Solidity writes it.

@examples[#:eval abi-guide-eval
          #:label #f
          (define transfer (string->abi-signature "transfer(address, uint)"))
          (abi-signature->string transfer)
          (bytes->hex-string (function-selector transfer))]

@racket[encode-call] gives the call data.  After the selector, each of these arguments is one
@tech{word}.

@examples[#:eval abi-guide-eval
          #:label #f
          (define bob "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
          (define call-data (encode-call transfer bob 250))
          (bytes->hex-string (subbytes call-data 4 36))
          (bytes->natural (subbytes call-data 36))]

A string or an array is written after the words of fixed size, and its word holds its offset in
bytes.  Here the string is at 64: its length, 5, then its bytes in one word, padded with zeros.
The array is at 128: its length, then its elements.

@examples[#:eval abi-guide-eval
          #:label #f
          (define submit
            (encode-call "submit(string,uint256[])" "hello" '(1 2)))
          (define words (bytes->words (subbytes submit 4)))
          (take words 3)
          (word->bytes (fourth words))
          (drop words 4)]

See @filepath{examples/04-abi-encode.rkt}.

@racket[decode-result] reads what a call returns, given the function's outputs, and
@racket[decode-call] reads call data back into its arguments.

@examples[#:eval abi-guide-eval
          #:label #f
          (decode-result "info()(string,uint256)"
                         (abi-encode '(string uint256) '("Token" 1000)))
          (decode-call transfer call-data)]

@racket[decode-revert] reads a revert's data: @tt{Error(string)}, @tt{Panic(uint256)}, and the
contract's own errors, given in @racket[#:errors].

@examples[#:eval abi-guide-eval
          #:label #f
          (define errors '("InsufficientBalance(uint256,uint256)"))
          (define (revert->string data)
            (abi-revert->string (decode-revert data #:errors errors)))
          (revert->string (encode-call "Error(string)" "not the owner"))
          (revert->string (encode-call "Panic(uint256)" #x11))
          (revert->string
           (encode-call "InsufficientBalance(uint256,uint256)" 250 1000))]

Bytes that are not a valid encoding raise @racket[exn:fail:web3:abi:decode].  Here the call data
stops after the first argument.

@examples[#:eval abi-guide-eval
          #:label #f
          (eval:error (decode-call transfer (subbytes call-data 0 36)))]

See @filepath{examples/05-abi-decode.rkt}.

@(close-eval abi-guide-eval)
@(close-eval provider-guide-eval)
@(close-eval ev)
