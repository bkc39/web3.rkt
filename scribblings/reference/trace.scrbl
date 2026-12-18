#lang scribble/manual
@(require "../utils.rkt")

@(define trace-eval
   (make-base-eval
    '(require web3)
    '(define call-trace-json
       (hasheq 'type "CALL"
               'from "0xf39fd6e51aad88f6f4ce6ab8827279cfffb92266"
               'to "0x5fbdb2315678afecb367f032d93f642f64180aa3"
               'value "0x0"
               'gas "0x428"
               'gasUsed "0x56bc"
               'input "0x0000000000000000000000000000000000000000000000000000000000000007"
               'output "0x0000000000000000000000000000000000000000000000000000000000000007"))
    '(define halted-json
       (hasheq 'type "CALL"
               'from "0xf39fd6e51aad88f6f4ce6ab8827279cfffb92266"
               'to "0x00000000000000000000000000000000000c0de1"
               'value "0x0"
               'gas "0x13498"
               'gasUsed "0x186a0"
               'input "0x"
               'error "invalid opcode: INVALID"))))

@title[#:tag "traces"]{Traces}

@defmodule[web3/trace]

@guide-introduction["guide-raw-contract"]

What a call or a mined transaction did, frame by frame: go-ethereum's call tracer, read into
records, and the tracing methods of go-ethereum and of parity-style nodes, whose results are the
node's JSON.  They need a node that implements them, such as one started with
@racket[start-anvil].  In the examples, @racket[call-trace-json] is anvil's trace of a mined call
and @racket[halted-json] its trace of a call that met an invalid opcode.

@section[#:tag "trace-calls"]{Call Traces}

@defproc[(call-trace? [v any/c]) boolean?]{
Recognizes call traces: one frame of the call tracer, a call or a creation with the frames of the
calls it made.  A call trace prints with its type, its addresses, the gas it used, how many calls
it made and its error.}

@deftogether[(@defproc[(call-trace-type [trace call-trace?]) string?]
              @defproc[(call-trace-from [trace call-trace?]) checksum-address?]
              @defproc[(call-trace-to [trace call-trace?]) (or/c #f checksum-address?)]
              @defproc[(call-trace-value [trace call-trace?]) (or/c #f uint256/c)]
              @defproc[(call-trace-gas [trace call-trace?]) uint64/c]
              @defproc[(call-trace-gas-used [trace call-trace?]) uint64/c]
              @defproc[(call-trace-input [trace call-trace?]) bytes?]
              @defproc[(call-trace-output [trace call-trace?]) bytes?]
              @defproc[(call-trace-error [trace call-trace?]) (or/c #f string?)]
              @defproc[(call-trace-revert-reason [trace call-trace?]) (or/c #f string?)]
              @defproc[(call-trace-calls [trace call-trace?]) (listof call-trace?)])]{
The fields of a frame, each the tracer's field of the same name in camelCase: the type as the
tracer writes it, such as @racket["CALL"], @racket["STATICCALL"], @racket["DELEGATECALL"],
@racket["CALLCODE"], @racket["CREATE"], @racket["CREATE2"] or @racket["SELFDESTRUCT"]; the input,
call data or init code; the output, return data, revert data or deployed code; and the error, the
tracer's words, such as @tt{execution reverted}.  An absent output is @racket[#""], absent calls
@racket['()], and the tracer's @tt{logs} stay in @racket[call-trace->jsexpr].

@examples[#:eval trace-eval
          (define trace (jsexpr->call-trace call-trace-json))
          trace
          (call-trace-output trace)
          (call-trace-error trace)]}

@defproc[(call-trace-halt [trace call-trace?]) (or/c #f halt/c)]{
The halt that @racket[(call-trace-error trace)] names, read with @racket[message->halt];
@racket[#f] for a frame with no error or one that reverted.

@examples[#:eval trace-eval
          (call-trace-halt (jsexpr->call-trace halted-json))
          (call-trace-halt trace)]}

@defproc[(jsexpr->call-trace [v any/c]) call-trace?]{
A call trace, and the traces of the calls it made, from the node's JSON.  Raises
@racket[exn:fail:web3], naming the field, for anything else, and for frames nested more than
1025 below the top one: the EVM runs calls 1024 deep, and a tracer records the call it refuses
beyond that as a frame.  Unknown fields are kept in
@racket[call-trace->jsexpr].

@examples[#:eval trace-eval
          (eval:error (jsexpr->call-trace (hash-set call-trace-json 'gas "zz")))]}

@defproc[(call-trace->jsexpr [trace call-trace?]) hash?]{
The node's object @racket[trace] was read from.}

@defproc[(transaction-call-trace [tx-hash #,hash-argument-contract]
                                 [#:provider provider (or/c #f provider?) (current-provider)])
         call-trace?]{
The call trace of the mined transaction @racket[tx-hash]: @tt{debug_traceTransaction} with the
call tracer.  Its output is the transaction's return data, which its receipt does not hold.}

@defproc/filling[(call-transaction/trace [from (or/c #f address? signer?)]
                                         [to (or/c #f address?)])
                 #:more ([#:block block block-param/c "latest"])
                 call-trace?]{
The call trace of the call @racket[call-transaction] makes with the same arguments:
@tt{debug_traceCall} of the same transaction object at @racket[block], with the call tracer.
Arguments are checked as @racket[call-transaction] checks them.  A call that fails is a trace
with an error; anvil answers so for reverts and halts alike.  A node that answers with an error
instead raises it as @racket[call-transaction] does: a revert as
@racket[exn:fail:web3:rpc:revert], decoded against @racket[errors].}

@section[#:tag "trace-methods"]{Tracing Methods}

@deftogether[(
@defproc[(debug-trace-call [tx hash?]
                           [block block-param/c]
                           [options (and/c hash? jsexpr?)]
                           [#:provider provider (or/c #f provider?) (current-provider)])
         hash?]
@defproc[(debug-trace-transaction [tx-hash #,hash-argument-contract]
                                  [options (and/c hash? jsexpr?)]
                                  [#:provider provider (or/c #f provider?) (current-provider)])
         hash?])]{
go-ethereum's traces of a call or a mined transaction.  @racket[options] follows its tracer
configuration: by default struct-log traces, one entry per executed opcode in
@racket['structLogs], such as with @racket[(hasheq 'enableMemory #t)]; with
@racket[(hasheq 'tracer "callTracer")] the JSON @racket[jsexpr->call-trace] reads.
@racketmodname[web3/anvil] provides these too.}

@deftogether[(
@defproc[(trace-transaction [tx-hash #,hash-argument-contract]
                            [#:provider provider (or/c #f provider?) (current-provider)])
         (listof hash?)]
@defproc[(trace-call [tx hash?]
                     [types (non-empty-listof (or/c "trace" "vmTrace" "stateDiff"))]
                     [block block-param/c]
                     [#:provider provider (or/c #f provider?) (current-provider)])
         hash?])]{
Parity-style traces: @tt{trace_transaction}, the flat list of a mined transaction's frames, each
with its @racket['action], @racket['result] and @racket['traceAddress]; and @tt{trace_call},
the traces of a call that @racket[types] asks for, under @racket['trace], @racket['vmTrace] and
@racket['stateDiff], with its return data under @racket['output].}
