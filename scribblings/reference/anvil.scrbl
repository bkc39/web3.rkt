#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "anvil"]{Local Nodes with anvil}

@defmodule[web3/anvil]

@guide-introduction["guide-anvil"]

@section[#:tag "anvil-running"]{Running anvil}

@defparam[current-anvil-path path (or/c #f path-string?)]{
The anvil executable used by @racket[start-anvil].  Defaults to the
@envvar{WEB3_ANVIL} environment variable when it is set and non-empty,
and otherwise to @tt{anvil} found on @envvar{PATH}, or @racket[#f].}

@defstruct*[anvil ([process subprocess?]
                   [port (integer-in 1 65535)]
                   [log-file path?]
                   [provider http-provider?])
            #:omit-constructor]{
A running anvil started by @racket[start-anvil], with a provider
connected to it.  Its output goes to @racket[log-file].}

@defproc[(start-anvil [#:path path (or/c #f path-string?) (current-anvil-path)]
                      [#:port port (integer-in 1 65535) _free-port]
                      [#:hardfork hardfork (or/c #f string?) #f]
                      [#:args args (listof string?) '()]
                      [#:timeout timeout real? 20.0]
                      [#:request-timeout request-timeout
                                         (or/c #f (and/c real? positive?)) 30])
         anvil?]{

Starts anvil listening on @tt{127.0.0.1}, by default on a port the
operating system reports as free, and returns once it answers
RPC requests.  @racket[hardfork] and @racket[args] are passed to anvil
on its command line.  Raises @racket[exn:fail:web3] if no anvil
executable is configured, if anvil exits during startup (the message
includes its output) or if it does not answer within @racket[timeout]
seconds.

@racket[request-timeout] is the @racket[#:timeout] of the node's provider, as for
@racket[url->http-provider]: the seconds each request has, or @racket[#f] to wait as long as it
takes, as for a trace of a long run.

The process is registered with the current custodian, so shutting the
custodian down stops it, and it is also stopped when Racket exits.}

@defproc[(stop-anvil [node anvil?]) void?]{
Stops @racket[node] if it is running and waits for it to exit.}

@defproc[(anvil-running? [node anvil?]) boolean?]{
Whether @racket[node]'s process is still running.}

@defform[(with-anvil (start-anvil-arg ...) body ...+)]{
Starts anvil by applying @racket[start-anvil] to the
@racket[start-anvil-arg]s, evaluates the @racket[body]s with the new
node's provider as @racket[current-provider], and stops the node when
the @racket[body]s return or raise.

@racketblock[
(with-anvil (#:hardfork "prague")
  (eth-accounts))
(with-anvil (#:request-timeout #f)
  (debug-trace-call (hasheq 'to token 'data data) "latest" (hasheq)))
]}

@section[#:tag "anvil-methods"]{anvil Methods}

These wrap anvil's own methods and the hardhat-style @tt{evm_*}
methods.  They need a node that implements them, such as one started
with @racket[start-anvil].

@defproc[(anvil-set-code [address address?]
                         [code #,data-argument-contract]
                         [#:provider provider (or/c #f provider?) (current-provider)])
         void?]{
Replaces the code at @racket[address] with @racket[code].}

@defproc[(anvil-set-balance [address address?]
                            [wei exact-nonnegative-integer?]
                            [#:provider provider (or/c #f provider?) (current-provider)])
         void?]{
Sets the balance of @racket[address].}

@defproc[(anvil-set-storage-at [address address?]
                               [slot storage-slot/c]
                               [value (or/c uint256/c (and/c bytes? (property/c bytes-length (=/c 32)))
                                            hex-string?)]
                               [#:provider provider (or/c #f provider?) (current-provider)])
         void?]{
Sets storage @racket[slot] of @racket[address] to @racket[value]: 32 bytes, as bytes or hex, or a
number, sent as its 32-byte word.}

@defproc[(anvil-mine [#:provider provider (or/c #f provider?) (current-provider)])
         void?]{
Mines a block.}

@deftogether[(
@defproc[(anvil-impersonate-account
          [address address?]
          [#:provider provider (or/c #f provider?) (current-provider)])
         void?]
@defproc[(anvil-stop-impersonating-account
          [address address?]
          [#:provider provider (or/c #f provider?) (current-provider)])
         void?])]{
Lets @racket[send-transaction] send from @racket[address] without
its key, or stops doing so.}

@deftogether[(
@defproc[(evm-snapshot [#:provider provider (or/c #f provider?) (current-provider)])
         hex-string?]
@defproc[(evm-revert [snapshot hex-string?]
                     [#:provider provider (or/c #f provider?) (current-provider)])
         boolean?])]{
Saves the chain state and returns its id, or restores the state saved
as @racket[snapshot].}

@section[#:tag "anvil-tracing"]{Tracing}

@racketmodname[web3/anvil] also provides @racket[debug-trace-call] and
@racket[debug-trace-transaction], described with the other tracing methods in
@secref["traces"].
