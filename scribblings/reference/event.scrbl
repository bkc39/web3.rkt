#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "events"]{Events}

@defmodule[web3/event]

@guide-introduction["guide-events"]

Reading the logs contracts emit.  Also provides everything in
@racketmodname[web3/abi/event] and @racketmodname[web3/eth/log].

@section[#:tag "event-logs"]{Logs}

@defmodule[web3/eth/log]

@defproc[(log? [v any/c]) boolean?]{
Recognizes logs.  A log prints with its address, position and
abbreviated topics.}

@deftogether[(@defproc[(log-address [l log?]) checksum-address?]
              @defproc[(log-topics [l log?])
                       (and/c (listof #,hash-string-contract)
                              (property/c length (<=/c 4)))]
              @defproc[(log-data [l log?]) bytes?]
              @defproc[(log-block-number [l log?]) (or/c #f uint64/c)]
              @defproc[(log-block-hash [l log?]) (or/c #f #,hash-string-contract)]
              @defproc[(log-block-timestamp [l log?]) (or/c #f uint64/c)]
              @defproc[(log-transaction-hash [l log?])
                       (or/c #f #,hash-string-contract)]
              @defproc[(log-transaction-index [l log?]) (or/c #f uint64/c)]
              @defproc[(log-index [l log?]) (or/c #f uint64/c)]
              @defproc[(log-removed? [l log?]) boolean?])]{
The fields of a log, each the node's field of the same name in camelCase, except that
@racket[log-index] reads @tt{logIndex}: a checksummed address, up to four lowercase topics, the
data, and its place in the chain, @racket[#f] while pending or when the node leaves it out.
@racket[log-removed?] is true for a log undone by a reorg.}

@defproc[(jsexpr->log [v any/c]) log?]{
A log from the node's JSON.  Raises @racket[exn:fail:web3] for anything
else.  Unknown fields are kept in @racket[log->jsexpr].

@examples[#:eval event-eval
          (define transfer-json
            (hasheq
             'address "0x5fbdb2315678afecb367f032d93f642f64180aa3"
             'topics
             '("0xddf252ad1be2c89b69c2b068fc378daa952ba7f163c4a11628f55a4df523b3ef"
               "0x000000000000000000000000f39fd6e51aad88f6f4ce6ab8827279cfffb92266"
               "0x00000000000000000000000070997970c51812dc3a010c7d01b50e0d17dc79c8")
             'data
             "0x00000000000000000000000000000000000000000000000000000000000000fa"
             'blockNumber "0x2" 'logIndex "0x0" 'transactionIndex "0x0" 'removed #f
             'blockHash (string-append "0x" (make-string 64 #\a))
             'transactionHash (string-append "0x" (make-string 64 #\b))))
          (jsexpr->log transfer-json)]}

@defproc[(log->jsexpr [l log?]) hash?]{
The node's object @racket[l] was read from.}

@section[#:tag "event-topics"]{Topics and Decoding}

@defmodule[web3/abi/event]

@defproc[(event-topic [e abi-event-spec/c]) (or/c #f #,hash-string-contract)]{
Topic 0 of @racket[e]'s logs, or @racket[#f] for an anonymous event,
which has none.

@examples[#:eval event-eval
          (event-topic
           "Transfer(address indexed from, address indexed to, uint256 value)")]}

@defproc[(abi-value->topic [t abi-type-spec/c] [v any/c]) #,hash-string-contract]{
The topic of @racket[v] as an indexed parameter of type @racket[t]: its
word for a value type, otherwise the Keccak-256 hash of its in-place
encoding, so @tt{string}, @tt{bytes}, arrays and structs cannot be
recovered from a log.

@examples[#:eval event-eval
          (abi-value->topic 'string "hello")]}

@defproc[(event-topics [e abi-event-spec/c] [where hash? (hasheq)])
         (and/c (listof (or/c #f
                                       (and/c string? #px"^0x[0-9a-fA-F]{64}$")
                                       (non-empty-listof (and/c string? #px"^0x[0-9a-fA-F]{64}$"))))
                       (property/c length (<=/c 4)))]{
Topic positions matching @racket[e] with the indexed parameters in
@racket[where], keyed by name or position; @racket[#f] matches anything
and a list matches any of its topics.  A key that is not an indexed
parameter of @racket[e] is a contract violation.  A struct may be given by field name.

@examples[#:eval event-eval
          (event-topics
           "Transfer(address indexed from, address indexed to, uint256 value)"
           (hasheq 'to "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"))]}

@defproc[(any-of [v any/c] ...+) any-of?]{
Any of the @racket[v]s, as a value in @racket[where].}

@deftogether[(@defproc[(any-of? [v any/c]) boolean?]
              @defproc[(any-of-values [a any-of?]) (non-empty-listof any/c)])]{
Recognizes the result of @racket[any-of], and gives its values.}

@defstruct*[indexed-hash ([topic (and/c string? #px"^0x[0-9a-fA-F]{64}$")]) #:transparent]{
The value of an indexed parameter whose type is hashed.  The constructor
lowercases @racket[topic].}

@defproc[(decode-log [e abi-event-spec/c] [l log?]) event-log?]{
Decodes @racket[l] as @racket[e].  Raises
@racket[exn:fail:web3:abi:decode] with reason @racket['topic] when the
topics do not match; offsets count bytes in the topics followed by the
data.

@examples[#:eval event-eval
          (define sent
            (decode-log
             "Transfer(address indexed from, address indexed to, uint256 value)"
             (jsexpr->log transfer-json)))
          sent
          (event-log-ref sent 'value)]}

@defproc[(decode-logs [events (listof abi-event-spec/c)] [logs (listof log?)]) (listof log?)]{
Each log decoded as the one event in @racket[events] with its topic 0
and number of topics, or returned unchanged when there is none or it
does not decode.  Two events that cannot be told apart raise
@racket[exn:fail:web3:abi:type]; of events that differ only in the names of struct fields, the
first is used.}

@defproc[(event-log? [v any/c]) boolean?]{
A decoded log; also a @racket[log?].}

@deftogether[(@defproc[(event-log-event [el event-log?]) abi-event?]
              @defproc[(event-log-name [el event-log?]) string?]
              @defproc[(event-log-arguments [el event-log?]) list?]
              @defproc[(event-log-ref [el event-log?]
                                      [key (or/c symbol? string? exact-nonnegative-integer?)])
                       any/c])]{
The event, its name, the arguments in order, and one argument by name or
position; a key that names no parameter is a contract violation.}

@defproc[(event-log-ref/named [el event-log?]
                              [key (or/c symbol? string? exact-nonnegative-integer?)])
         any/c]{
@racket[event-log-ref], with each struct by field name as @racket[abi-value->named] gives it.  An
indexed struct is still its @racket[indexed-hash].

@examples[#:eval event-eval
 (define filled
   (string->abi-event
    "event Filled(address indexed by, (uint256 id, string note) fill)"))
 (define filler "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
 (define fill-log
   (decode-log
    filled
    (jsexpr->log
     (hasheq 'address "0x5FbDB2315678afecb367f032d93F642f64180aa3"
             'topics (event-topics filled (hasheq 'by filler))
             'data (bytes->hex-string
                    (abi-encode '((tuple uint256 string))
                                '((7 "all"))))))))
 (event-log-ref fill-log 'fill)
 (event-log-ref/named fill-log 'fill)]}

@section[#:tag "event-filters"]{Filters and Fetching}

@defproc[(log-filter [#:address address (or/c #f
                                              address?
                                              (non-empty-listof address?))
                                #f]
                     [#:from-block from block-param/c "latest"]
                     [#:to-block to block-param/c "latest"]
                     [#:block-hash block-hash (or/c #f (and/c string? #px"^0x[0-9a-fA-F]{64}$")) #f]
                     [#:topics topics (and/c (listof (or/c #f
                                       (and/c string? #px"^0x[0-9a-fA-F]{64}$")
                                       (non-empty-listof (and/c string? #px"^0x[0-9a-fA-F]{64}$"))))
                       (property/c length (<=/c 4))) '()]
                     [#:event event (or/c #f abi-event-spec/c) #f]
                     [#:where where hash? (hasheq)])
         log-filter?]{
Logs from @racket[address] in a block range or one block, with
@racket[topics] given raw or as @racket[event] with indexed arguments as
for @racket[event-topics].  @racket[block-hash] excludes the range,
@racket[topics] excludes @racket[event], and @racket[where] must be
empty without @racket[event].

The default range is the latest block.  For every block since the first, give
@racket[#:from-block "earliest"]; for a range that ends before the latest block, give both ends.

@examples[#:eval event-eval
          (log-filter->jsexpr
           (log-filter
            #:address "0x5FbDB2315678afecb367f032d93F642f64180aa3"
            #:from-block 10
            #:event
            "Transfer(address indexed from, address indexed to, uint256 value)"
            #:where
            (hasheq 'from
                    (any-of "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266"
                            "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"))))]}

@defproc[(log-filter? [v any/c]) boolean?]{
Recognizes filters.}

@defproc[(log-filter->jsexpr [f log-filter?]) (and/c hash? jsexpr?)]{
The filter as @racket[eth-get-logs] takes it.}

@defproc[(get-logs [f log-filter?]
                   [#:events events (listof abi-event-spec/c) (list event)]
                   [#:chunk chunk (or/c #f exact-positive-integer?) #f]
                   [#:provider provider (or/c #f provider?) (current-provider)])
         (listof log?)]{
The logs matching @racket[f], in chain order, decoded with
@racket[decode-logs]; @racket[events] defaults to the filter's event.  A
range is fetched in requests of @racket[chunk] blocks; a request the
node refuses as too large is halved and retried.  Splitting a range reads
its tags as block numbers, @racket["pending"] as the latest block.

With @racket[#:chunk], a range from a numbered block that its end has not reached has no logs, so
a program can poll for new blocks.  Without it the node answers, and most refuse such a range.

@examples[#:eval event-eval
          (define node (mock-provider (hash "eth_getLogs" (list transfer-json))))
          (get-logs
           (log-filter
            #:event
            "Transfer(address indexed from, address indexed to, uint256 value)")
           #:provider node)
          (mock-provider-calls node)]}

@defproc[(receipt-logs [receipt receipt?]
                       [#:events events (listof abi-event-spec/c) '()])
         (listof log?)]{
The logs of @racket[receipt], decoded with @racket[decode-logs].

@examples[#:eval results-eval
          (receipt-logs (jsexpr->receipt receipt-json))
          (receipt-logs
           (jsexpr->receipt receipt-json)
           #:events (list "Transfer(address indexed, address indexed, uint256)"))]}
