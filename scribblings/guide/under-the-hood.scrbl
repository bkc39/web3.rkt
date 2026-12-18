#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "under-the-hood"]{Under the Hood}
@(define ev (make-anvil-eval "guide-under-the-hood"))
@(define provider-guide-eval (make-base-eval '(require racket/generic racket/match web3)))

This chapter adds endpoints and providers of your own.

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

@(close-eval provider-guide-eval)
@(close-eval ev)
