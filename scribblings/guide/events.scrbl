#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "guide-events"]{Events}
@(define ev (make-anvil-eval "guide-events" #:directory token-directory))

This chapter reads what a contract logged: from one receipt, and from the whole chain.

A contract records what it does as events, and each event it emits is a log.  A log holds topics
and data.  Its first topic is normally the hash of the event's signature.  The next topics are the
event's @tt{indexed} arguments, and the data holds the rest.  Here alice deploys the token of
@secref["guide-contracts"] and sends bob 250, and bob sends alice 100.

@examples[#:eval ev
          #:label #f
          (define-contract token #:file "Token.json")
          (match-define (list alice bob _ ...) (eth-accounts))
          (current-account alice)
          (define gold (token-deploy "Gold" "GLD" 1000))
          (receipt-succeeded? (token-transfer gold bob 250))
          (define receipt (token-transfer gold alice 100 #:from bob))]

@section[#:tag "guide-contract-logs"]{A Contract's Events}

@racket[define-contract] binds each event with an @racketidfont{-event} suffix.
@racket[contract-logs] gives a contract's logs of that event, decoded, and @racket[event-log-ref]
reads an argument by name.  Without @racket[#:from-block], only the latest block is read.

@examples[#:eval ev
          #:label #f
          (define transfers
            (contract-logs gold token-transfer-event #:from-block "earliest"))
          (define (amounts logs)
            (map (lambda (entry) (event-log-ref entry 'value)) logs))
          (amounts transfers)
          (event-log-ref (first transfers) 'from)]

The deploy created the supply, which the token logs as a transfer from the zero address.
@racket[#:where] picks logs by the value of an indexed argument.

@examples[#:eval ev
          #:label #f
          (amounts (contract-logs gold token-transfer-event
                                  #:where (hasheq 'to alice)
                                  #:from-block "earliest"))]

@section[#:tag "guide-receipt-logs"]{The Events of One Receipt}

@racket[receipt-logs] gives the logs a transaction made, and @racket[decode-log] reads one as an
event.

@examples[#:eval ev
          #:label #f
          (match-define (list raw) (receipt-logs receipt))
          (define sent (decode-log token-transfer-event raw))
          (event-log-name sent)
          (event-log-ref sent 'value)]

@section[#:tag "guide-log-filters"]{Any Contract's Events}

An event written as Solidity declares it needs no binding: @racket[string->abi-event] reads it.
@racket[log-filter] says which logs to fetch, here every transfer bob made on any contract, and
@racket[get-logs] fetches and decodes them.

@examples[#:eval ev
          #:label #f
          (define transfer-event
            (string->abi-event
             "Transfer(address indexed from, address indexed to, uint256 value)"))
          (define from-bob
            (log-filter #:event transfer-event
                        #:where (hasheq 'from bob)
                        #:from-block "earliest"))
          (amounts (get-logs from-bob))]

@racket[get-logs] halves a request the node refuses as too large.  With @racket[#:chunk], it splits
a long range into requests of that many blocks.

@secref["events"] in the Reference lists every field of a log, and @racket[any-of] matches any of
several values.  See @filepath{examples/07-events.rkt}.

@(close-eval ev)
