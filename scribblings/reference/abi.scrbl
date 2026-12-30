#lang scribble/manual
@(require "../utils.rkt")

@(define halt-eval (make-base-eval '(require web3/halt web3/rpc)))
@(define event-type-eval (make-base-eval '(require web3)))
@(define description-eval (make-base-eval '(require web3)))
@(define struct-eval (make-base-eval '(require web3)))
@(define (evm-error name) (tt name))
@(define (wording . content) (apply tt content))

@title[#:tag "abi"]{Contract ABI}

@defmodule[web3/abi]

@guide-introduction["guide-abi"]

Encodes and decodes values for the
@hyperlink["https://docs.soliditylang.org/en/latest/abi-spec.html"]{contract ABI}
and decodes reverts.  Also provides everything in
@racketmodname[web3/abi/type], @racketmodname[web3/abi/event-type] and
@racketmodname[web3/abi/description].

@section[#:tag "abi-types"]{ABI Types}

@defmodule[web3/abi/type]

Types are values of the structs below.  Wherever a type is expected, a
canonical string such as @racket["(address,uint256)[2]"] or an
s-expression such as @racket['(array (tuple address uint256) 2)] works
too.  This module depends on nothing but @racketmodname[racket/base] and
its contract library, so macros can use it at phase 1.

The reader treats @litchar{[]} as parentheses, so the s-expression form
cannot spell @tt{T[]} as a symbol: write @racket[(array T)].

@racketgrammar*[#:literals (array tuple uint uint8 uint256 int int8 int256 address bool
                            bytes bytes1 bytes32 string)
 [type uint8 ... uint256 uint int8 ... int256 int address bool bytes1 ... bytes32 bytes string
       (array type) (array type length) (tuple type ...+)]]

A type has no names in it.  The fields of a struct are named in a parameter, where a type may also
be written @racket[(struct [field-name type] ...+)] or, in a string,
@tt{(uint256 id, string label)}: see @secref["abi-structs"].

@deftogether[(@defstruct*[abi-uint ([bits (integer-in 8 256)]) #:transparent]
              @defstruct*[abi-int ([bits (integer-in 8 256)]) #:transparent])]{
@tt{uint}@racket[bits] and @tt{int}@racket[bits]; @racket[bits] is a multiple of 8.}

@deftogether[(@defstruct*[abi-address () #:transparent]
              @defstruct*[abi-bool () #:transparent]
              @defstruct*[abi-bytes () #:transparent]
              @defstruct*[abi-string () #:transparent])]{
@tt{address}, @tt{bool}, @tt{bytes} and @tt{string}.}

@defstruct*[abi-fixed-bytes ([size (integer-in 1 32)]) #:transparent]{
@tt{bytes}@racket[size].}

@deftogether[(@defstruct*[abi-array ([element abi-type-spec/c]) #:transparent]
              @defstruct*[abi-fixed-array ([element abi-type-spec/c]
                                           [length (integer-in 1 (sub1 (expt 2 64)))])
                          #:transparent]
              @defstruct*[abi-tuple ([components (non-empty-listof abi-type-spec/c)])
                          #:transparent])]{
@racket[element]@tt{[]}, @racket[element]@tt{[}@racket[length]@tt{]} and
the tuple of @racket[components].  The constructors accept any type form
and convert it with @racket[abi-type], so the fields hold type structs.

@examples[#:eval abi-eval
          (abi-array "uint")
          (equal? (abi-array 'uint256) (abi-type "uint256[]"))]}

@defproc[(abi-type? [v any/c]) boolean?]{
Recognizes the type structs.}

@defthing[abi-type-spec/c flat-contract?]{
A type struct, string or s-expression.  Only the rough shape is checked;
a string or s-expression that does not parse raises
@racket[exn:fail:web3:abi:type].}

@defproc[(abi-type [spec abi-type-spec/c]) abi-type?]{
The type @racket[spec] denotes.

@examples[#:eval abi-eval
          (abi-type "(address,uint)[2]")
          (abi-type '(array (tuple address uint) 2))
          (eval:error (abi-type "uint7"))]}

@deftogether[(@defproc[(string->abi-type [s string?]) abi-type?]
              @defproc[(sexp->abi-type [v (or/c symbol? pair?)]) abi-type?])]{
Parse one form.  White space, newlines included, is allowed next to parentheses and commas, but
not before @litchar{[};
@tt{uint} and @tt{int} mean @tt{uint256} and @tt{int256};
@tt{tuple(...)} means @tt{(...)}.}

@deftogether[(@defproc[(abi-type->string [t abi-type-spec/c]) string?]
              @defproc[(abi-type->sexp [t abi-type-spec/c]) (or/c symbol? pair?)])]{
The canonical forms, as used in selectors.

@examples[#:eval abi-eval
          (abi-type->string "tuple(uint, int)[]")
          (abi-type->sexp "uint8[2][]")]}

@defproc[(abi-type-dynamic? [t abi-type-spec/c]) boolean?]{
Whether @racket[t] is encoded by offset: @tt{bytes}, @tt{string},
@tt{T[]}, and arrays and tuples containing them.}

@defproc[(abi-type-static-size [t abi-type-spec/c]) (or/c #f exact-positive-integer?)]{
Bytes in the encoding of a static type, or @racket[#f] for a dynamic one.

@examples[#:eval abi-eval
          (abi-type-static-size "(uint256,bool)[3]")
          (abi-type-static-size "string")]}

@defproc[(abi-value? [t abi-type-spec/c] [v any/c]) boolean?]{
Whether @racket[v] is a value of @racket[t] (see the table in
@secref["abi-values"]).}

@defproc[(abi-value/c [t abi-type-spec/c]) flat-contract?]{
@racket[abi-value?] as a contract named after @racket[t].}

@defstruct*[abi-signature ([name (and/c string? #px"^[A-Za-z_$][A-Za-z0-9_$]*$")]
                           [inputs (listof abi-type-spec/c)]
                           [outputs (or/c #f (listof abi-type-spec/c))])
            #:transparent]{
A function: @racket[name] is a Solidity identifier and @racket[outputs]
is @racket[#f] when not given.  The constructor converts the types with
@racket[abi-type].}

@defthing[abi-signature-spec/c flat-contract?]{
A signature struct or a string read by @racket[string->abi-signature].}

@defproc[(string->abi-signature [s string?]) abi-signature?]{
Reads @racket["name(T,...)"] or, with outputs,
@racket["name(T,...)(U,...)"].}

@defproc[(abi-signature->string [sig abi-signature?]
                                [#:outputs? outputs? boolean? #f])
         string?]{
The canonical signature; without outputs it is the selector preimage.

@examples[#:eval abi-eval
          (abi-signature->string (string->abi-signature "balanceOf(address)(uint)"))]}

@subsection[#:tag "abi-events"]{Events}

@defmodule[web3/abi/event-type]

Like @racketmodname[web3/abi/type], usable at phase 1.

@defstruct*[abi-event-parameter ([name (or/c #f (and/c string? #px"^[A-Za-z_$][A-Za-z0-9_$]*$"))]
                                 [type abi-type-spec/c]
                                 [indexed? boolean?])
            #:transparent]{
One parameter of an event.  @racket[name] is @racket[#f] when unnamed,
and is not a keyword or a type name.  The constructor converts
@racket[type] with @racket[abi-type], so it takes no field names (@secref["abi-structs"]): only
an event read from a string, an s-expression or JSON has them, and @racket[struct-copy] drops
them.}

@defstruct*[abi-event ([name (and/c string? #px"^[A-Za-z_$][A-Za-z0-9_$]*$")]
                       [parameters (listof abi-event-parameter?)]
                       [anonymous? boolean?])
            #:transparent]{
An event: at most three indexed parameters, four when
@racket[anonymous?], with distinct names.  Wherever an event is
expected, a string or s-expression such as the ones below works too.

@racketgrammar*[#:literals (event)
 [event (event name ([param-name type maybe-indexed] ...) maybe-anonymous)]
 [param-name identifier #f]
 [maybe-indexed code:blank #:indexed]
 [maybe-anonymous code:blank #:anonymous]]

@examples[#:eval event-type-eval
          (string->abi-event "event Deposit(address indexed from, uint256 value)")
          (abi-event->string '(event Deposit ([from address #:indexed]
                                              [value uint256]
                                              [memo string])))]}

@defthing[abi-event-spec/c flat-contract?]{
An @racket[abi-event], string or s-expression.}

@deftogether[(@defproc[(string->abi-event [s string?]) abi-event?]
              @defproc[(sexp->abi-event [v pair?]) abi-event?])]{
Parse one form.  The string is Solidity's declaration without the semicolon, on one line or
several; @tt{event} is optional.}

@deftogether[(@defproc[(abi-event->string [e abi-event-spec/c]) string?]
              @defproc[(abi-event->sexp [e abi-event-spec/c]) pair?])]{
The canonical forms.}

@defproc[(abi-event->signature [e abi-event-spec/c]) abi-signature?]{
The signature whose hash is the event's topic.

@examples[#:eval event-type-eval
          (abi-signature->string
           (abi-event->signature
            "Deposit(address indexed from, uint256 value, string memo)"))]}

@section[#:tag "abi-values"]{Values}

@tabular[#:style 'boxed
         #:row-properties '(bottom-border ())
 (list (list @bold{type} @bold{value})
       (list @tt{uintN} @elem{an exact integer in [0, 2@superscript{N})})
       (list @tt{intN} @elem{an exact integer in [-2@superscript{N-1}, 2@superscript{N-1})})
       (list @tt{address} @elem{a string: @tt{0x} and 40 hex digits in any case; the encoders take
                                only an @racket[address?]})
       (list @tt{bool} @elem{@racket[#t] or @racket[#f]})
       (list @tt{bytesN} @elem{a byte string of exactly N bytes})
       (list @tt{bytes} @elem{a byte string})
       (list @tt{string} @elem{a string, written as UTF-8})
       (list @tt{T[]} @elem{a list of @tt{T} values})
       (list @tt{T[k]} @elem{a list of exactly k @tt{T} values})
       (list @tt{(T1,...,Tn)} @elem{a list of n values, in order; as an argument, also a hash of
                                    its fields, where they are named (@secref["abi-structs"])}))]

Integers must be exact, and vectors are not lists.  @racket[abi-value?] cannot compute a
checksum, so it accepts a mixed-case address that the encoders, and so every call, send and
topic, refuse with @racket[exn:fail:web3:abi:value].

@section[#:tag "abi-structs"]{Structs by Field Name}

The ABI encodes a struct as the tuple of its fields.  Where a description names every field, and
no two alike, an argument may be a hash from the fields' names, as symbols spelled as Solidity
spells them, to their values; the hash has every field and no other key.  A list of the values in
order is always accepted, and the two forms mix at any depth.

@examples[#:eval struct-eval
 (define quote-exact-input-single
   (abi-item
    '(function quoteExactInputSingle
               ([params (struct [tokenIn address]
                                [tokenOut address]
                                [amountIn uint256]
                                [fee uint24]
                                [sqrtPriceLimitX96 uint160])])
               #:returns ([amountOut uint256]
                          [sqrtPriceX96After uint160]
                          [initializedTicksCrossed uint32]
                          [gasEstimate uint256]))))
 (define weth "0xC02aaA39b223FE8D0A0e5C4F27eAD9083C756Cc2")
 (define usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")
 (equal? (encode-call quote-exact-input-single
                      (hasheq 'tokenIn weth
                              'tokenOut usdc
                              'amountIn (ether->wei 1)
                              'fee 500
                              'sqrtPriceLimitX96 0))
         (encode-call quote-exact-input-single
                      (list weth usdc (ether->wei 1) 500 0)))
 (eval:error (encode-call quote-exact-input-single
                          (hasheq 'tokenIn weth 'tokenOut usdc 'amountIn 1 'fees 500)))]

A hash that lacks a field or has another key, and a hash where the fields have no names or two
have the same one, raise @racket[exn:fail:web3:abi:value].  For missing and other keys the message
lists the fields; no message shows the hash.

The names are those of the item given to @racket[encode-call] or to a procedure of
@secref["contracts"], such as @racket[contract-send] or @racket[deploy-contract], of the event
given to @racket[event-topics], @racket[log-filter] or @racket[contract-logs], and of the ABI that
@racket[define-contract] binds or @racket[deploy-contract-instance] deploys.  A
@racket[contract-instance] looks up a name, a string or an @racket[abi-event] in its ABI and takes
the names there, whatever names the string or event has; an @racket[abi-function] given to it keeps
its own.  A type or a signature string has none, and neither has a field that a string or JSON
names with a keyword or a type, such as @tt{tuple}: its struct is always a list.

Results are lists.

@defproc[(abi-value->named [p (or/c abi-parameter? abi-event-parameter?)] [v any/c]) any/c]{
@racket[v], a value of @racket[p]'s type, with each struct whose fields have distinct names as an
immutable @racket[hasheq], at any depth; everything else is as it was.  Raises
@racket[exn:fail:web3:abi:value] when @racket[v] is not a value of that type.

@examples[#:eval struct-eval
 (define fills
   (abi-parameter "fills" "(uint256 id, (bool ok, string note) result)[]"))
 (abi-value->named fills '((1 (#t "all")) (2 (#f ""))))]

A custom error's arguments are named by its item:

@examples[#:eval struct-eval
 #:label #f
 (define refused
   (abi-item "error Refused((bool zeroForOne, int256 amount) params)"))
 (define r
   (decode-revert (encode-call refused '(#t 0)) #:errors (list refused)))
 (abi-revert-arguments r)
 (map abi-value->named
      (abi-error-parameters (abi-revert-signature r))
      (abi-revert-arguments r))]}

@defproc[(abi-result->named [f abi-function?] [v any/c] ...) any]{
Each @racket[v], one output of @racket[f], as @racket[abi-value->named] gives it, as multiple
values.

@examples[#:eval struct-eval
 (define slot0
   (abi-item
    "function slot0() view returns ((uint160 price, int24 tick) slot)"))
 (define slot (abi-result->named slot0 (list (expt 2 96) -7)))
 (hash-ref slot 'tick)]}

@section[#:tag "abi-encoding"]{Encoding}

@defproc[(abi-encode [types (listof abi-type-spec/c)] [vs list?]) bytes?]{
The standard encoding of @racket[vs] as values of @racket[types].  Raises
@racket[exn:fail:web3:abi:value] when a value does not fit its type or
the lengths differ.

@examples[#:eval abi-eval
          (bytes->hex-string (abi-encode '(int8 bytes3) (list -1 #"abc")))
          (eval:error (abi-encode '(uint8) '(256)))]}

@defproc[(abi-encode-packed [types (listof abi-type-spec/c)] [vs list?]) bytes?]{
Solidity's @tt{abi.encodePacked}: elementary values in their own width,
@tt{bytes} and @tt{string} unpadded, array elements padded to 32 bytes.
Tuples, nested arrays and arrays of dynamic types raise
@racket[exn:fail:web3:abi:type].

@examples[#:eval abi-eval
          (bytes->hex-string
           (abi-encode-packed '(uint16 bytes1 string) (list 1 #"A" "hi")))]}

@defproc[(encode-call [signature abi-signature-spec/c] [v any/c] ...) bytes?]{
Call data: the selector of @racket[signature] and the encoding of the
@racket[v]s as its inputs.  Outputs in @racket[signature] are ignored.

@examples[#:eval abi-eval
          (bytes->hex-string (encode-call "add(uint256,uint256)" 2 40))]}

@defproc[(function-selector [signature (or/c string? bytes? abi-signature?)]) bytes?]{
The first four bytes of the Keccak-256 hash of the canonical signature.
A string must parse as a signature, or @racket[exn:fail:web3:abi:type] is
raised; a byte string is hashed as given.

@examples[#:eval abi-eval
          (bytes->hex-string (function-selector "transfer(address, uint)"))
          (eval:error (function-selector "foo"))]

@racket[(require web3)] also provides @racketidfont{keccak256}, the same binding as
the @tt{keccak} package's, so requiring it from both is no conflict.}

@defproc[(word->bytes [n (integer-in 0 (sub1 (expt 2 256)))]) bytes?]{
@racket[n] as a 32-byte big-endian word.}

@defproc[(bytes->words [bs bytes?]) (listof exact-nonnegative-integer?)]{
Reads @racket[bs] as consecutive 32-byte big-endian words.  A trailing
chunk shorter than 32 bytes is read as a number on its own.}

@section[#:tag "abi-decoding"]{Decoding}

Decoders treat their input as untrusted.  They return the values in
@secref["abi-values"], with addresses checksummed, and raise
@racket[exn:fail:web3:abi:decode] for bytes that are not an encoding:
data shorter than its head, an offset or length past the end, tails that
overlap or point backwards, dirty high bits, a @tt{bool} other than 0 or
1, and invalid UTF-8.  Trailing bytes, gaps between tails and the padding
after @tt{bytes} and @tt{string} are not checked.

@defproc[(abi-decode [types (listof abi-type-spec/c)] [data bytes?]) list?]{
The values @racket[data] encodes as @racket[types].

@examples[#:eval abi-eval
          (abi-decode '(uint8 string) (abi-encode '(uint8 string) '(7 "hi")))
          (abi-decode '(address)
                      (abi-encode '(address)
                                  '("0x5aaeb6053f3e94c9b9a09f33669435e7ef1beaed")))
          (eval:error (abi-decode '(uint8) (word->bytes 256)))]}

@defproc[(decode-result [signature abi-signature-spec/c] [data bytes?]) list?]{
@racket[data] decoded as the outputs of @racket[signature], such as what @racket[eth-call] returns.
Raises @racket[exn:fail:web3:abi:type] when @racket[signature] has no outputs.

@examples[#:eval abi-eval
          (decode-result "balanceOf(address)(uint256)" (word->bytes 1000))]}

@defproc[(decode-call [signature abi-signature-spec/c] [data bytes?]) list?]{
The arguments in call data for @racket[signature]; the inverse of
@racket[encode-call].  A different selector raises
@racket[exn:fail:web3:abi:decode] with reason @racket['selector].

@examples[#:eval abi-eval
          (decode-call "transfer(address,uint256)"
                       (encode-call "transfer(address,uint256)"
                                    "0x5aaeb6053f3e94c9b9a09f33669435e7ef1beaed"
                                    1000))]}

@section[#:tag "abi-reverts"]{Reverts}

A revert's data is a selector and arguments, like call data.
@tt{Error(string)} and @tt{Panic(uint256)} are always recognised; custom
errors are passed as signatures.

@defstruct*[abi-revert ([signature (or/c #f abi-signature?)]
                        [arguments list?]
                        [data bytes?])
            #:transparent]{
A decoded revert.  When @racket[signature] is an @racket[abi-signature],
@racket[arguments] must be values of its inputs, one for each, or the
constructor raises a contract violation.  @racket[signature] is
@racket[#f], and @racket[arguments] is @racket['()], when the selector is
not recognised or @racket[data] is shorter than four bytes.}

@deftogether[(@defproc[(abi-revert-name [r abi-revert?]) (or/c #f string?)]
              @defproc[(abi-revert-selector [r abi-revert?]) (or/c #f bytes?)])]{
The name of the error, and the first four bytes of its data.}

@defproc[(error-selector [signature abi-signature-spec/c]) bytes?]{
The selector of a custom error.

@examples[#:eval abi-eval
          (bytes->hex-string
           (error-selector "InsufficientBalance(uint256,uint256)"))]}

@defproc[(decode-revert [data bytes?]
                        [#:errors errors (listof abi-signature-spec/c) '()])
         abi-revert?]{
Decodes revert @racket[data] against the built-in errors and
@racket[errors].  An unrecognised selector is not an error.  Two
signatures with one selector raise @racket[exn:fail:web3:abi:type].

@examples[#:eval abi-eval
          (define data (encode-call "InsufficientBalance(uint256,uint256)" 10 20))
          (abi-revert-arguments
           (decode-revert data #:errors '("InsufficientBalance(uint256,uint256)")))
          (abi-revert->string (decode-revert data))]}

@defproc[(abi-revert->string [r abi-revert?]) string?]{
A readable form of @racket[r].

@examples[#:eval abi-eval
          (abi-revert->string (decode-revert (encode-call "Panic(uint256)" #x11)))]}

@defproc[(panic-description [code exact-nonnegative-integer?]) (or/c #f string?)]{
What a Solidity panic code means, or @racket[#f].

@examples[#:eval abi-eval
          (panic-description #x32)]}

@defproc[(rpc-exn->revert [e exn:fail:web3:rpc?]
                          [#:errors errors (listof abi-signature-spec/c) '()])
         (or/c #f abi-revert?)]{
The revert carried by @racket[e]'s @racket[data]: a hex string,
@racket["Reverted 0x..."], or an object whose @tt{data} is one of those.
No data under the message @tt{execution reverted} is an empty revert.
Gives @racket[#f] when @racket[e] carries no revert.  A payload that does
not decode is returned unrecognised.

@examples[#:eval abi-eval
          (with-handlers ([exn:fail:web3:rpc?
                           (lambda (e)
                             (abi-revert->string
                              (or (rpc-exn->revert e) (raise e))))])
            (raise-rpc-error "eth_call" 3 "execution reverted"
                             (bytes->hex-string
                              (encode-call "Error(string)" "oops!"))))]}

@defproc[(rpc-exn->revert-exn [e exn:fail:web3:rpc?]
                              [#:errors errors (listof abi-signature-spec/c) '()])
         (or/c #f exn:fail:web3:rpc:revert?)]{
@racket[e] as an @racket[exn:fail:web3:rpc:revert], for re-raising, or
@racket[#f].}

@defproc[(exn->abi-revert [e exn?]) (or/c #f abi-revert?)]{
The revert an @racket[exn:fail:web3:rpc:revert] or
@racket[exn:fail:web3:transaction] carries, or @racket[#f].  Where
@racket[rpc-exn->revert] and @racket[rpc-exn->revert-exn] decode an RPC
error's data, this reads the revert decoded when @racket[e] was raised.

@examples[#:eval abi-eval
          (abi-revert->string
           (exn->abi-revert
            (rpc-exn->revert-exn
             (with-handlers ([exn:fail:web3:rpc? values])
               (raise-rpc-error "eth_call" 3 "execution reverted"
                                (bytes->hex-string
                                 (encode-call "Error(string)" "oops!")))))))
          (exn->abi-revert (exn:fail "f: no" (current-continuation-marks)))]}

@defstruct*[(exn:fail:web3:rpc:revert exn:fail:web3:rpc) ([revert abi-revert?])]{
A call that reverted, with its decoded @racket[revert].}

@defproc[(decode-revert-reason [data bytes?]) (or/c string? #f)]{
@racket[(abi-revert->string (decode-revert data))] for @tt{Error}
payloads and @racket["Panic(0x11)"] for @tt{Panic} payloads; @racket[#f]
for anything else, including malformed data.}

@section[#:tag "halts"]{Halts}

@defmodule[web3/halt]

An execution that fails without revert data halts: it runs out of gas, meets an invalid opcode,
overflows the stack.  A node reports a halt only in words, and each node has its own; these
procedures read them as symbols.

@defthing[halt/c flat-contract?]{
One of the symbols in @racket[halts].}

@defthing[halts (listof halt/c)]{
The halts, in the order of the table below.}

@defproc[(message->halt [message string?]) (or/c #f halt/c)]{
The halt that @racket[message], a node's or a call tracer's words, names, or @racket[#f].
Matching ignores case.  A halt's words are the whole message, or, where the table shows a
@italic{detail}, their start followed by @tt{: } and a detail that is not empty and does not
start with white space; so words that merely contain a halt's give @racket[#f], and so does any
message that starts
@tt{execution reverted}, whatever its reason says.

anvil's errors from @tt{eth_call} and @tt{eth_estimateGas} are mostly @tt{EVM error} followed by
a name.  Its call tracer (@racket[call-trace-error]), its other
errors and go-ethereum use words; @italic{N} and @italic{M} stand for numbers.

@tabular[#:style 'boxed
         #:sep @hspace[2]
         #:row-properties '(bottom-border ())
 (list (list @bold{halt} @bold{anvil's @tt{EVM error}} @bold{anvil's words}
             @bold{go-ethereum's words})
       (list @racket['out-of-gas]
             @elem{@evm-error{OutOfGas}, @evm-error{MemoryOOG}, @evm-error{MemoryLimitOOG},
                   @evm-error{PrecompileOOG}, @evm-error{InvalidOperandOOG},
                   @evm-error{ReentrancySentryOOG}}
             @elem{@wording{out of gas}, @wording{out of gas: @italic{detail}}; from an
                   estimate, @wording{Out of gas: gas required exceeds allowance: @italic{N}}}
             @elem{@wording{out of gas}, @wording{contract creation code storage out of gas},
                   @wording{gas uint64 overflow}; from an estimate,
                   @wording{gas required exceeds allowance (@italic{N})}})
       (list @racket['stack-overflow] @evm-error{StackOverflow} @wording{Out of stack}
             @wording{stack limit reached @italic{N} (@italic{M})})
       (list @racket['stack-underflow] @evm-error{StackUnderflow} @wording{stack underflow}
             @wording{stack underflow (@italic{N} <=> @italic{M})})
       (list @racket['invalid-opcode] @evm-error{InvalidFEOpcode}
             @wording{invalid opcode: INVALID} @wording{invalid opcode: INVALID})
       (list @racket['undefined-opcode]
             @elem{@evm-error{OpcodeNotFound}, @evm-error{NotActivated}}
             @wording{invalid opcode}
             @elem{@wording{invalid opcode: @italic{detail}}, for a detail that does not start
                   @tt{INVALID}, such as @tt{opcode 0xc not defined} or @tt{PUSH0}})
       (list @racket['invalid-jump] @evm-error{InvalidJump} @wording{invalid jump destination}
             @wording{invalid jump destination})
       (list @racket['return-data-out-of-bounds] @evm-error{OutOfOffset}
             @wording{return data out of bounds} @wording{return data out of bounds})
       (list @racket['precompile-failure] @evm-error{PrecompileError}
             @wording{precompiled failed} @elem{—})
       (list @racket['write-protection]
             @elem{@evm-error{StateChangeDuringStaticCall},
                   @evm-error{CallNotAllowedInsideStatic}}
             @wording{write protection} @wording{write protection})
       (list @racket['call-depth] @evm-error{CallTooDeep} @elem{—}
             @wording{max call depth exceeded})
       (list @racket['code-size] @evm-error{CreateContractSizeLimit}
             @wording{max code size exceeded} @wording{max code size exceeded})
       (list @racket['initcode-size] @evm-error{CreateInitCodeSizeLimit}
             @wording{max initcode size exceeded} @wording{max initcode size exceeded})
       (list @racket['invalid-code] @evm-error{CreateContractStartingWithEF}
             @wording{invalid code: must not begin with 0xef}
             @wording{invalid code: must not begin with 0xef})
       (list @racket['address-collision] @evm-error{CreateCollision}
             @wording{contract address collision} @wording{contract address collision}))]

A @racket['precompile-failure] is a precompile that refused its input, such as a point not on
the curve; go-ethereum reports each precompile's failure in that precompile's own words, which
name no halt.  A @racket['write-protection] or @racket['call-depth] halt ends a nested call only:
the call that made it sees a call that failed, so they appear in a call tracer's frames, not in
the error of a call or a transaction.  A node refuses a transaction whose own init code is over
the size limit, before it runs and in the words of @racket['initcode-size], so nothing is mined
and @racket[exn->halt] of that refusal names the halt too.

@examples[#:eval halt-eval
          (message->halt "EVM error OutOfGas")
          (message->halt "Out of stack")
          (message->halt "execution reverted: out of gas")]}

@defproc[(exn->halt [e exn?]) (or/c #f halt/c)]{
For an @racket[exn:fail:web3:rpc] that is not an @racket[exn:fail:web3:rpc:revert], the halt
its @racket[rpc-message] names; for an @racket[exn:fail:web3:transaction], its @racket[halt];
@racket[#f] for anything else.

@examples[#:eval halt-eval
          (exn->halt
           (with-handlers ([exn:fail:web3:rpc? values])
             (raise-rpc-error "eth_call" -32003 "EVM error InvalidFEOpcode")))
          (exn->halt
           (exn:fail "EVM error InvalidFEOpcode" (current-continuation-marks)))]}

@section[#:tag "abi-errors"]{Errors}

@declare-exporting[web3/abi/type web3/abi]

@defstruct*[(exn:fail:web3:abi exn:fail:web3) ()]{
Raised for ABI failures.}

@defstruct*[(exn:fail:web3:abi:type exn:fail:web3:abi)
            ([input any/c] [position (or/c #f exact-nonnegative-integer?)])]{
A type that does not parse or cannot be used here.  @racket[position]
indexes a string @racket[input].}

@defstruct*[(exn:fail:web3:abi:value exn:fail:web3:abi)
            ([type (or/c abi-type? (listof abi-type?))]
             [value any/c]
             [path (listof exact-nonnegative-integer?)])]{
A value that does not fit @racket[type]; @racket[path] is the argument index followed by element
and component indices, a field's index when the struct was given by name.}

@defstruct*[(exn:fail:web3:abi:decode exn:fail:web3:abi)
            ([type (or/c abi-type? (listof abi-type?))]
             [offset exact-nonnegative-integer?]
             [reason (or/c 'short 'offset 'overlap 'length 'non-canonical 'utf-8 'selector 'topic)])]{
Bytes that do not decode.  @racket[offset] indexes the data passed in;
@racket[type] is the type being read there.}

@section[#:tag "abi-vectors"]{Conformance Vectors}

@defmodule[web3/abi/vectors]

@defstruct*[abi-vector ([mode (or/c 'encode 'packed 'call 'decode)]
                        [name string?]
                        [signature string?]
                        [values list?]
                        [hex string?])]{
One case: @racket[hex] is what @racket[abi-encode],
@racket[abi-encode-packed] or @racket[encode-call] produces for
@racket[values] and the inputs of @racket[signature].}

@defthing[abi-encode-vectors (listof abi-vector?)]{
The cases, checked against Foundry's @tt{cast}.}

@defthing[abi-decode-vectors (listof abi-vector?)]{
Inputs in mode @racket['decode]: @racket[hex] decodes to @racket[values]
but need not be canonical.}

@defstruct*[abi-reject-vector ([name string?]
                               [signature string?]
                               [hex string?]
                               [reason symbol?]
                               [offset exact-nonnegative-integer?]
                               [type (or/c string? (listof string?))])]{
Bytes that do not decode as the inputs of @racket[signature]: decoding
raises @racket[exn:fail:web3:abi:decode] with @racket[reason] at
@racket[offset], and the type there is @racket[type], or the list of
input types when the whole head is short.
@racket['overlap] and @racket['utf-8] rows are this library's rules;
Solidity's decoder accepts them.}

@defthing[abi-reject-vectors (listof abi-reject-vector?)]{
The rejected inputs.}

@section[#:tag "abi-descriptions"]{ABI Descriptions}

@defmodule[web3/abi/description]

A contract's interface: its functions, events, errors, constructor,
fallback and receive, as @deftech{items}.  An item is written as a struct,
a Solidity declaration string, an s-expression or a JSON ABI object, and
every form converts to every other.  Like @racketmodname[web3/abi/type],
this module can be used at phase 1.

@racketgrammar*[#:literals (function error constructor fallback receive event)
 [item (function name (param ...) clause ...)
       (error name (param ...))
       (constructor (param ...) maybe-payable)
       (fallback maybe-payable)
       (receive)
       event]
 [clause (code:line #:returns (param ...)) #:view #:pure #:payable]
 [param [param-name type]]
 [param-name identifier #f]
 [maybe-payable code:blank #:payable]]

@racketgrammar*[#:literals (struct)
 [type _abi-type (struct [field-name type] ...+)]
 [field-name identifier #f]]

A @racket[struct] is a @racket[tuple] whose fields are named; it can stand wherever a type does
in an item, inside @racket[array] too.

@defproc[(abi-parameter [name (or/c #f abi-parameter-name/c)] [type abi-type-spec/c]) abi-parameter?]{
A named or unnamed parameter.  @racket[name] is an identifier that is not a keyword or a type.
@racket[type] as a string or s-expression may name the fields of its structs.

@examples[#:eval description-eval
 (define pairs (abi-parameter "pairs" "(uint256 id, string label)[]"))
 (abi-type->string (abi-parameter-type pairs))
 (map abi-parameter-name (abi-parameter-components pairs))]}

@deftogether[(@defproc[(abi-parameter? [v any/c]) boolean?]
              @defproc[(abi-parameter-name [p abi-parameter?]) (or/c #f string?)]
              @defproc[(abi-parameter-type [p abi-parameter?]) abi-type?])]{}

@deftogether[(@defproc[(abi-parameter-components [p abi-parameter?]) (listof abi-parameter?)]
              @defproc[(abi-event-parameter-components [p abi-event-parameter?])
                       (listof abi-parameter?)])]{
The fields of the struct that @racket[p] is, or is an array of, in order; @racket['()] for any
other type.}

@defproc[(abi-function [name abi-identifier/c]
                       [inputs (listof (or/c abi-parameter? abi-type-spec/c))]
                       [outputs (listof (or/c abi-parameter? abi-type-spec/c))]
                       [state-mutability (or/c 'pure 'view 'nonpayable 'payable) 'nonpayable])
         abi-function?]{
A function.  An @racket[abi-function] is an @racket[abi-signature] with its
outputs, so it works wherever a signature does: @racket[encode-call],
@racket[decode-result], @racket[contract-call].  A type in place of a
parameter is an unnamed parameter.  Two parameters with one name raise
@racket[exn:fail:web3:abi:type].

@examples[#:eval description-eval
 (define balance-of
   (abi-function "balanceOf"
                 (list (abi-parameter "owner" 'address))
                 '(uint256)
                 'view))
 balance-of
 (abi-signature->string balance-of #:outputs? #t)
 (bytes->hex-string (function-selector balance-of))]}

@deftogether[(@defproc[(abi-function? [v any/c]) boolean?]
              @defproc[(abi-function-parameters [f abi-function?]) (listof abi-parameter?)]
              @defproc[(abi-function-returns [f abi-function?]) (listof abi-parameter?)]
              @defproc[(abi-function-state-mutability [f abi-function?])
                       (or/c 'pure 'view 'nonpayable 'payable)])]{}

@defproc[(abi-error [name abi-identifier/c] [inputs (listof (or/c abi-parameter? abi-type-spec/c))])
         abi-error?]{
A custom error; also an @racket[abi-signature], for @racket[decode-revert]'s
@racket[#:errors].}

@deftogether[(@defproc[(abi-error? [v any/c]) boolean?]
              @defproc[(abi-error-parameters [e abi-error?]) (listof abi-parameter?)])]{}

@defproc[(abi-constructor [inputs (listof (or/c abi-parameter? abi-type-spec/c))]
                          [state-mutability (or/c 'nonpayable 'payable) 'nonpayable])
         abi-constructor?]{
A constructor; also the @racket["constructor(...)"] signature
@racket[deploy-contract] takes.}

@deftogether[(@defproc[(abi-constructor? [v any/c]) boolean?]
              @defproc[(abi-constructor-parameters [c abi-constructor?]) (listof abi-parameter?)]
              @defproc[(abi-constructor-state-mutability [c abi-constructor?])
                       (or/c 'nonpayable 'payable)]
              @defproc[(abi-fallback [state-mutability (or/c 'nonpayable 'payable) 'nonpayable])
                       abi-fallback?]
              @defproc[(abi-fallback? [v any/c]) boolean?]
              @defproc[(abi-fallback-state-mutability [f abi-fallback?]) (or/c 'nonpayable 'payable)]
              @defproc[(abi-receive) abi-receive?]
              @defproc[(abi-receive? [v any/c]) boolean?])]{
The constructor, fallback and receive items.}

@defproc[(abi-item? [v any/c]) boolean?]{Recognizes items, @racket[abi-event] included.}

@defthing[abi-item-spec/c flat-contract?]{An item, a string or an s-expression:
@racket[(or/c abi-item? string? pair?)].}

@defproc[(abi-item [spec abi-item-spec/c]) abi-item?]{The item @racket[spec] denotes.}

@deftogether[(@defproc[(string->abi-item [s string?]) abi-item?]
              @defproc[(sexp->abi-item [v pair?]) abi-item?])]{
Parse one item.  The string is a Solidity declaration without its
semicolon, starting with @tt{function}, @tt{event}, @tt{error},
@tt{constructor}, @tt{fallback} or @tt{receive}, on one line or several; @tt{external},
@tt{public} and data locations are allowed and dropped.  Anything else raises
@racket[exn:fail:web3:abi:type], with the position of the offending token for a string.

@examples[#:eval description-eval
 (string->abi-item
  "function balanceOf(address owner) external view returns (uint256)")
 (eval:error
  (string->abi-item
   "function balanceOf(address owner) veiw returns (uint256)"))]}

@deftogether[(@defproc[(abi-item->string [i abi-item-spec/c]) string?]
              @defproc[(abi-item->sexp [i abi-item-spec/c]) pair?])]{
The canonical forms.  Names of struct fields are part of them, which some tools refuse in a
signature; @racket[abi-signature->string] writes the types alone.

@examples[#:eval description-eval
 (abi-item->string '(function transfer ([to address] [amount uint256])
                              #:returns ([#f bool])))
 (abi-item->sexp "constructor(string name_, uint256 supply) payable")
 (abi-item->sexp "function mint((uint256 id, string label)[] pairs)")
 (abi-signature->string
  (abi-item "function mint((uint256 id, string label)[] pairs)"))]}

@deftogether[(@defproc[(jsexpr->abi-item [v any/c]) abi-item?]
              @defproc[(abi-item->jsexpr [i abi-item-spec/c]) hash?])]{
An item of a Solidity JSON ABI.  @tt{internalType} is not kept; the legacy @tt{constant} and
@tt{payable} keys are read.  A component whose name is not a parameter name, such as
@racket["tuple"], @racket[42] or @racket["a b"], has no name, so its struct takes only a list.
Anything else raises @racket[exn:fail:web3:abi:type].

@examples[#:eval description-eval
 (abi-item->jsexpr "error InsufficientBalance(uint256 have, uint256 want)")]}

@defproc[(contract-abi [items (listof abi-item-spec/c)]
                       [#:bytecode bytecode
                                   (or/c #f bytes? (and/c string? #px"^0x(?:[0-9a-fA-F]{2})*$"))
                                   #f])
         contract-abi?]{
A contract's description: its items, in order, and the init code that
deploys it, if known; empty bytecode is none.  Errors with one signature,
and events with one signature, anonymity and indexed positions, are
repeats, as solc lists one declared by two libraries under any parameter
names; the first is kept.  Two functions with one signature, two events
with one signature, anonymity and number of indexed parameters but
different indexed positions, or two constructors, fallbacks or receives,
raise @racket[exn:fail:web3:abi:type].

@examples[#:eval description-eval
 (define erc20
   (contract-abi
    (list "function balanceOf(address owner) view returns (uint256)"
          "function transfer(address to, uint256 amount) returns (bool)"
          '(event Transfer ([from address #:indexed]
                            [to address #:indexed]
                            [value uint256])))))
 erc20
 (bytes->hex-string
  (encode-call (contract-abi-function erc20 'transfer)
               "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"
               250))]}

@deftogether[(@defproc[(contract-abi? [v any/c]) boolean?]
              @defproc[(contract-abi-items [d contract-abi?]) (listof abi-item?)]
              @defproc[(contract-abi-bytecode [d contract-abi?]) (or/c #f bytes?)]
              @defproc[(contract-abi-functions [d contract-abi?]) (listof abi-function?)]
              @defproc[(contract-abi-events [d contract-abi?]) (listof abi-event?)]
              @defproc[(contract-abi-errors [d contract-abi?]) (listof abi-error?)]
              @defproc[(contract-abi-constructor [d contract-abi?]) (or/c #f abi-constructor?)]
              @defproc[(contract-abi-fallback [d contract-abi?]) (or/c #f abi-fallback?)]
              @defproc[(contract-abi-receive [d contract-abi?]) (or/c #f abi-receive?)])]{
The items of each kind, in order.}

@defproc[(contract-abi-function [d contract-abi?]
                                [key (or/c symbol? string? abi-signature?)]
                                [#:arity arity exact-nonnegative-integer?])
         abi-function?]{
The function named @racket[key], with the signature @racket[key], or
@racket[key] itself.  An overloaded name needs @racket[arity], the number
of inputs, to pick one.  A key that names no function, or more than one,
raises @racket[exn:fail:web3:abi].

@examples[#:eval description-eval
 (define nft
   (contract-abi
    (list "function safeTransferFrom(address from, address to, uint256 id)"
          '(function safeTransferFrom ([from address]
                                       [to address]
                                       [id uint256]
                                       [data bytes])))))
 (abi-item->string (contract-abi-function nft 'safeTransferFrom #:arity 4))
 (abi-item->string
  (contract-abi-function nft "safeTransferFrom(address,address,uint256)"))
 (eval:error (contract-abi-function nft 'safeTransferFrom))]}

@deftogether[(@defproc[(contract-abi-event [d contract-abi?]
                                            [key (or/c symbol? string? abi-event?)])
                        abi-event?]
              @defproc[(contract-abi-error [d contract-abi?]
                                            [key (or/c symbol? string? abi-signature?)])
                        abi-error?])]{
The event or error named @racket[key], with that signature, or
@racket[key] itself; anything else raises @racket[exn:fail:web3:abi].}

@defproc[(jsexpr->contract-abi [v any/c]) contract-abi?]{
A description from a JSON ABI (a list of items) or a compiled artifact with
an @tt{abi}, as forge, solc, Hardhat and Truffle write them; the bytecode
is read from the artifact's @tt{bytecode}, @tt{bytecode.object},
@tt{evm.bytecode.object} or @tt{bin}, the first present and not
@tt{null}.  Repeated and duplicate items are as for
@racket[contract-abi].  Bytecode with unlinked library references, a
bytecode key holding the wrong kind of value, and anything else raise
@racket[exn:fail:web3:abi:type].}

@defproc[(contract-abi->jsexpr [d contract-abi?]) (listof hash?)]{
The JSON ABI of @racket[d].

@examples[#:eval description-eval
 (contract-abi->jsexpr
  (contract-abi '((function count () #:view #:returns ([#f uint256])))))]}

@defproc[(abi-name->symbol [name abi-identifier/c]) (or/c #f symbol?)]{
The name @racket[define-contract] gives a function or event named @racket[name], without the
contract's name before it or a suffix such as @racketidfont{-event}: its words in lowercase, joined
with @litchar{-}.
@secref["binding-contracts"] says where words split.  A name with no words, such as @tt{_}, gives
@racket[#f].

@examples[#:eval description-eval
 (abi-name->symbol "balanceOf")
 (abi-name->symbol "onERC721Received")
 (abi-name->symbol "_")]}
