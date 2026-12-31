#lang scribble/manual
@(require "../utils.rkt")

@(define provider-eval (make-base-eval '(require openssl web3)))
@(define retries-eval (make-base-eval '(require web3)))

@title[#:tag "providers"]{Providers and Calls}

@defmodule[web3/rpc]

@guide-introduction["guide-providers"]

A provider delivers JSON-RPC requests to a node: over HTTP
(@racket[url->http-provider]), from a table (@racket[mock-provider]),
or any other way a structure implementing @racket[gen:provider] chooses.

@defproc[(provider? [v any/c]) boolean?]{
Recognizes providers: instances of structures implementing
@racket[gen:provider].}

@defproc[(provider-request [provider provider?]
                           [method string?]
                           [params (listof jsexpr?)])
         jsexpr?]{
Sends one request and returns its @tt{result}.  Raises
@racket[exn:fail:web3:rpc] for an error response,
@racket[exn:fail:web3:transport] when the exchange with the node
fails, @racket[exn:fail:web3:http] for an HTTP answer that is neither,
and @racket[exn:fail:web3] for anything else @racket[provider] cannot
deliver, including a result that is not a @racket[jsexpr?].  Most code
calls @racket[rpc-call] or an endpoint instead.}

@defproc[(provider-close [provider provider?]) void?]{
Releases what @racket[provider] holds open.  Providers that hold
nothing do nothing.  An HTTP provider closes its idle connections at
once, and those of requests in flight when they finish.}

@defparam[current-provider provider (or/c #f provider?)
          #:value #f]{
The provider used by endpoints and @racket[rpc-call] when no
@racket[#:provider] argument is given.}

@defform[(with-provider provider-expr body ...+)
         #:contracts ([provider-expr (or/c #f provider?)])]{
Evaluates the @racket[body]s with @racket[current-provider] set to the
value of @racket[provider-expr].}

@defproc[(rpc-call [method string?]
                   [params (listof jsexpr?)]
                   [#:provider provider (or/c #f provider?)
                    (current-provider)])
         jsexpr?]{

Sends a JSON-RPC request for @racket[method] with positional
@racket[params] through @racket[provider-request] and returns the
response's @tt{result}.  Raises @racket[exn:fail:web3] when
@racket[provider] is @racket[#f].

@racketblock[
(rpc-call "eth_getBalance" (list address "latest"))
]}

@defform[#:literals (->)
         (define-jsonrpc-endpoint rpc-name
           (-> arg-spec ... result-contract-expr)
           maybe-transform)
         #:grammar ([arg-spec contract-expr
                              [contract-expr ->param-expr]
                              [contract-expr #:default default-expr]
                              [contract-expr ->param-expr #:default default-expr]
                              (code:line keyword [contract-expr #:default default-expr])]
                    [maybe-transform (code:line)
                                     (code:line #:result-transform transform-expr)
                                     (code:line #:result-reader reader-expr)])]{

Defines a function for the JSON-RPC method @racket[rpc-name], named
after it in kebab-case (@racket[eth_getBalance] defines
@racket[eth-get-balance]).  The function takes one positional argument
per @racket[arg-spec] without a @racket[keyword], an optional keyword argument per
@racket[arg-spec] with one, @racket[default-expr] when the call leaves it out, and an optional
@racket[#:provider], which no @racket[arg-spec] may name.  Each argument is the JSON parameter at
its spec's position.  The name is bound as syntax that
stands for the function wherever it appears, so it cannot be @racket[set!].

A spec with @racket[#:default] and no keyword is an optional positional argument; it must follow
the required ones.  @racket[default-expr], evaluated when the call leaves the argument out, is
converted and sent as a given argument is, and is not checked against @racket[contract-expr].  A
call with the wrong number of arguments or an unknown keyword raises
@racket[exn:fail:contract:blame] naming the counts and keywords, never an argument.

Each argument is checked against its @racket[contract-expr], which blames the
module of the call, and, when the spec gives a @racket[->param-expr], converted by it into
the JSON parameter.  Two expressions in brackets or parentheses are always a contract and its
conversion, so a contract of two parts, such as @racket[(listof string?)], is written
@racket[[(listof string?) values]].  The response's @tt{result} goes through
@racket[transform-expr] (default @racket[values]) and is checked against
@racket[result-contract-expr], a flat contract.  A result that
@racket[transform-expr] raises on or that fails the contract raises
@racket[exn:fail:web3] with the message
@racket["method: unexpected result value"], unless @racket[transform-expr] raises
@racket[exn:fail:web3] itself, which is raised as it is.  A @racket[reader-expr] takes the
place of @racket[transform-expr] and is applied to the method's name, a string, the result and
the function's arguments before their conversion, in their specs' order.

@racketblock[
(define-jsonrpc-endpoint eth_getBalance
  (-> string?
      [block-param/c block-param->string #:default "latest"]
      exact-nonnegative-integer?)
  #:result-transform hex-string->number)
(define-jsonrpc-endpoint eth_getBlockByNumber
  (-> [block-param/c block-param->string]
      #:full-transactions? [boolean? #:default #f]
      (or/c #f hash?))
  #:result-transform (lambda (v) (and (hash? v) v)))
]}

@section[#:tag "provider-http"]{HTTP Providers}

@defproc[(url->http-provider [url string?]
                             [#:headers headers (and/c (hash/c string? string?) immutable?)
                              (hash)]
                             [#:ssl-context ssl-context ssl-client-context?
                              (ssl-secure-client-context)]
                             [#:ca-file ca-file (or/c #f path-string?) #f]
                             [#:max-connections max-connections exact-positive-integer? 10]
                             [#:timeout timeout (or/c #f (and/c real? positive?)) 30]
                             [#:retry retry (or/c #f retry-policy?) (retry-policy)])
         http-provider?]{

Returns a provider that sends JSON-RPC requests to @racket[url] over
HTTP or HTTPS.  The path and query of @racket[url] are kept, so URLs
that carry an API key in their path work as given.

@racket[url] is an @tt{http} or @tt{https} URL in printable ASCII; percent-encode anything else
in its path and query.  A user and password in it are sent as @tt{Authorization: Basic},
percent-decoded.  In them, write @litchar{%}, @litchar{/}, @litchar{?}, @litchar{#} and
@litchar["@"] as @tt{%25}, @tt{%2F}, @tt{%3F}, @tt{%23} and @tt{%40}.  The user cannot hold a
@litchar{:}, even as @tt{%3A}.

@racketblock[
(url->http-provider "https://alice:s3cret@node.example/rpc")]

@racket[headers] are sent with every request, and a @tt{Content-Type} or @tt{User-Agent} among
them replaces the default.  Values are printable ASCII, spaces and tabs.  @tt{Host},
@tt{Content-Length}, @tt{Transfer-Encoding}, @tt{Connection} and @tt{Accept-Encoding} cannot be
given, nor @tt{Authorization} when @racket[url] has a user.

@racketblock[
(define api-key (getenv "NODE_API_KEY"))
(url->http-provider "https://node.example/rpc"
                    #:headers (hash "X-Api-Key" api-key))]

No message or printed provider shows the URL, the password or a header's value.

Over @tt{http} everything is sent unencrypted, including passwords, keys in the URL and headers.
Use it for a node on your own machine or private network, and @tt{https} for any other.

An @tt{https} URL's connections use @racket[ssl-context], by default
@racket[(ssl-secure-client-context)] as called when the provider is made: it checks the
certificate against @racket[(ssl-default-verify-sources)] and the host name.  A refused
handshake sends nothing and raises @racket[exn:fail:web3:transport] naming the host and port.
A context from @racket[ssl-make-client-context] with nothing loaded trusts any certificate.

@racket[ca-file] is a PEM file or a directory of hashed certificates: connections then trust
only the authorities it holds, and check the host name.  If it cannot be read, making the
provider raises @racket[exn:fail:web3].  An @tt{http} URL takes neither @racket[ssl-context] nor
@racket[ca-file], and an @tt{https} URL takes one of them at most.

@racketblock[
(url->http-provider "https://node.internal:8545" #:ca-file "ca.pem")]

A failure to reach the node raises @racket[exn:fail:web3:transport], whose stage says how
far the request got; an answer cut short, including a body shorter than its
@tt{Content-Length}, is one at stage @racket['body].  An answer with a status other than 2xx
raises @racket[exn:fail:web3:http], or @racket[exn:fail:web3:rpc:http] when its body is a
JSON-RPC error.  A 2xx answer that is not a JSON-RPC response to the request raises
@racket[exn:fail:web3].  Messages name the node's host and port, never the URL, a header or
the body.

Each attempt has @racket[timeout] seconds in all, from its start to the last byte of the answer.
When they pass, its connection is closed and it raises @racket[exn:fail:web3:timeout] at the
stage it had reached.  An answer read whole as they pass is returned.  With @racket[#f] or
@racket[+inf.0] a request waits as long as it takes.

@examples[#:eval provider-eval
          (with-handlers ([exn:fail:web3:transport? exn:fail:web3:transport-stage])
            (rpc-call "eth_chainId" '()
                      #:provider (url->http-provider "http://127.0.0.1:1")))]

Reads and signed transactions are tried up to five times by default, as @secref["retries"]
describes, each attempt with @racket[timeout] seconds of its own.  With @racket[#:retry #f], every
request is tried once.

The provider can be shared between threads.  It opens up to @racket[max-connections]
connections as they are needed, so requests from different threads run at once, each on a
connection of its own.  An idle connection is reused, the most recently used first, if the
node has not closed it; at most @racket[max-connections] are kept, with no idle timer.  An
interrupted or failed request never leaks its reply into a later one.  Connections lost or
closed by @racket[provider-close] are replaced on the next request.

Connections belong to a custodian made with the provider, under the custodian current when
the provider was made, not to the custodian of the thread making a request.  A request whose
thread is killed, directly or by a custodian shutdown, loses its connection, which is never
reused and is closed by the provider's next request, by @racket[provider-close], or when the
request's deadline passes.  A broken request raises the break, and its connection is closed.
The other requests are untouched.  A suspended request keeps its connection until it resumes
or its deadline passes.  Once the custodian current when the provider was made is shut down,
requests in flight in threads that outlive it raise
@racket[exn:fail:web3:transport] at the stage they reached and later ones at stage
@racket['connect]; made under a custodian already shut down, @racket[url->http-provider]
raises @racket[exn:fail:web3].

@examples[#:eval provider-eval
          (url->http-provider "https://127.0.0.1:8545"
                              #:ssl-context (ssl-make-client-context 'auto))]}

@defproc[(http-provider? [v any/c]) boolean?]{
Recognizes providers made by @racket[url->http-provider].}

@defproc[(http-provider-url [provider http-provider?]) string?]{
The URL @racket[provider] was made from, as given, with any password or key in it.}

@section[#:tag "retries"]{Retries}

A read that fails in a way that may pass, such as a node too busy to answer, is tried again
after a pause, and so is a signed transaction, which can be mined only once.  The HTTP provider
does this by default, and @racket[retry-provider] does it for any provider.  Other requests are
tried once.

Each attempt at @tt{eth_sendRawTransaction} sends the same bytes.  After an attempt that may have
arrived, any of these messages, in upper or lower case, counts as success, and the request returns
the transaction's hash:

@itemlist[
 @item{@litchar{already known}}
 @item{@litchar{transaction already imported}}
 @item{@litchar{known transaction}}]

Then any other refusal of the node's that is not tried again, such as @tt{nonce too low}, has the
node asked, as by any read, for the transaction with @tt{eth_getTransactionByHash}.  If it has the
transaction, the request returns the hash.  If not, @racket[exn:fail:web3:sent] is raised, with the
refusal as its cause.

A blob transaction, and one of a type later than 4, is tried once.

Below, a gateway gives up on the first attempt, and the node already has the transaction at the
second.  The key is the published key of anvil's first account, for test chains only.

@examples[#:eval retries-eval
          (define key
            (hex-string->secret-key
             "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
          (define signed
            (sign-transaction
             key
             (legacy-transaction #:chain-id 31337 #:nonce 0
                                 #:gas-price (gwei->wei 2) #:gas-limit 21000
                                 #:to "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"
                                 #:value (ether->wei 1))))
          (define first-try? #t)
          (define gateway
            (mock-provider
             (lambda (method params)
               (cond
                 [first-try?
                  (set! first-try? #f)
                  (raise (exn:fail:web3:http "gateway timeout"
                                             (current-continuation-marks)
                                             method "node.example" 443 504
                                             '() #""))]
                 [else (raise-rpc-error method -32000 "already known")]))))
          (eth-send-raw-transaction
           (signed-transaction->bytes signed)
           #:provider (retry-provider gateway (retry-policy #:backoff 0)))
          (signed-transaction-hash signed)]

@defproc[(retry-policy [#:attempts attempts exact-positive-integer? 5]
                       [#:backoff backoff (and/c real? (>=/c 0)) 0.125]
                       [#:max-delay max-delay (and/c real? (>=/c 0)) 30]
                       [#:jitter jitter (real-in 0 1) 0.5]
                       [#:retry-method? retry-method? (-> string? any/c) retryable-method?]
                       [#:retry-exn? retry-exn? (-> exn? any/c) retryable-exn?])
         retry-policy?]{
A request whose method satisfies @racket[retry-method?] is made up to @racket[attempts]
times, as long as each failure satisfies @racket[retry-exn?].  The waits between attempts
double from @racket[backoff] seconds up to @racket[max-delay], each shortened at random by up
to @racket[jitter] of itself.  By default they are at most 0.125, 0.25, 0.5 and 1 s.

If the node answers with a @tt{Retry-After} header in seconds, the wait is at least that long;
if it asks for more than @racket[max-delay], the failure is raised at once.  A wait holds no
connection, and a break ends it.

After the last attempt, the last failure is raised as it was, with one exception.  When a
signed transaction's last attempt certainly sent nothing but an earlier one may have arrived, the
last failure is not raised as it was: the request returns the hash, as said above, or raises
@racket[exn:fail:web3:sent] with the last failure as its cause.

A method with @tt{send} in its name, in upper or lower case, is tried once, whatever
@racket[retry-method?] says, since sending it again could pay twice; only
@tt{eth_sendRawTransaction} is not.  The second policy below retries reads alone.

@racketblock[
(url->http-provider "https://node.example/rpc"
                    #:retry (retry-policy #:attempts 3))
(url->http-provider "https://node.example/rpc"
                    #:retry (retry-policy #:retry-method? read-method?))]}

@defproc[(retry-policy? [v any/c]) boolean?]{
Recognizes values made by @racket[retry-policy].}

@defproc[(retry-provider [provider provider?] [policy retry-policy? (retry-policy)])
         retry-provider?]{
A provider that sends each request through @racket[provider], retrying as @racket[policy]
says.  @racket[provider-close] closes @racket[provider].  Around an HTTP provider, make that
one with @racket[#:retry #f], or the attempts multiply.  A read or a signed transaction cut off by
the shutdown of that provider's custodian is tried once more, and that attempt fails with
@racket[exn:fail:web3:transport] at stage @racket['connect].

@examples[#:eval provider-eval
          (define busy 2)
          (define node
            (mock-provider
             (lambda (method params)
               (cond
                 [(zero? busy) "0x1"]
                 [else
                  (set! busy (sub1 busy))
                  (raise (exn:fail:web3:http "eth_chainId: busy"
                                             (current-continuation-marks)
                                             method "node.example" 443 503
                                             '() #""))]))))
          (rpc-call "eth_chainId" '()
                    #:provider (retry-provider node (retry-policy #:backoff 0)))
          (length (mock-provider-calls node))]}

@defproc[(retry-provider? [v any/c]) boolean?]{
Recognizes providers made by @racket[retry-provider].}

@defproc[(read-method? [method string?]) boolean?]{
Whether @racket[method] is one of these reads, which ask the node and change nothing:

@tt{web3_clientVersion}, @tt{web3_sha3}, @tt{net_version}, @tt{net_listening} and
@tt{net_peerCount}.

@tt{eth_protocolVersion}, @tt{eth_syncing}, @tt{eth_coinbase}, @tt{eth_chainId},
@tt{eth_mining}, @tt{eth_hashrate}, @tt{eth_gasPrice}, @tt{eth_maxPriorityFeePerGas},
@tt{eth_blobBaseFee}, @tt{eth_feeHistory}, @tt{eth_accounts}, @tt{eth_blockNumber},
@tt{eth_getBalance}, @tt{eth_getStorageAt}, @tt{eth_getTransactionCount}, @tt{eth_getProof},
@tt{eth_getBlockTransactionCountByHash}, @tt{eth_getBlockTransactionCountByNumber},
@tt{eth_getUncleCountByBlockHash}, @tt{eth_getUncleCountByBlockNumber}, @tt{eth_getCode},
@tt{eth_getBlockByNumber}, @tt{eth_getBlockByHash}, @tt{eth_getBlockReceipts},
@tt{eth_getTransactionByBlockHashAndIndex}, @tt{eth_getTransactionByBlockNumberAndIndex},
@tt{eth_getUncleByBlockHashAndIndex}, @tt{eth_getUncleByBlockNumberAndIndex}, @tt{eth_call},
@tt{eth_estimateGas}, @tt{eth_createAccessList}, @tt{eth_getTransactionByHash},
@tt{eth_getTransactionReceipt}, @tt{eth_getRawTransactionByHash}, @tt{eth_getLogs} and
@tt{eth_getFilterLogs}.

@tt{debug_traceCall}, @tt{debug_traceTransaction}, @tt{trace_call} and @tt{trace_transaction}.

Any other method is not a read.}

@defproc[(retryable-method? [method string?]) boolean?]{
Whether @racket[method] is a read, as @racket[read-method?] says, or
@tt{eth_sendRawTransaction}.

@examples[#:eval provider-eval
          (retryable-method? "eth_getBalance")
          (retryable-method? "eth_sendRawTransaction")
          (retryable-method? "eth_sendTransaction")]}

@defproc[(retryable-exn? [e exn?]) boolean?]{
Whether @racket[e] is an @racket[exn:fail:web3:http] or @racket[exn:fail:web3:rpc:http] with
status 429, 502, 503 or 504, or an @racket[exn:fail:web3:transport] at stage
@racket['request], @racket['response] or @racket['body] that is not an
@racket[exn:fail:web3:timeout].  A refused connection, a timeout and any other error the node
answered are not retried.

@racketblock[
(retry-policy
 #:retry-exn?
 (lambda (e) (or (retryable-exn? e) (exn:fail:web3:timeout? e))))]}

@section[#:tag "provider-writing"]{Writing a Provider}

@defthing[gen:provider any/c]{
A generic interface with the methods @racket[provider-request], which
every implementation defines, and @racket[provider-close], which
defaults to doing nothing.
Report failures as @racket[exn:fail:web3:transport] or @racket[exn:fail:web3:http] so
retries and sends treat them as the HTTP provider's, with headers as a list of pairs of
strings, names in lower case.

@racketblock[
(struct logging (inner)
  #:methods gen:provider
  [(define/generic inner-request provider-request)
   (define/generic inner-close provider-close)
   (define (provider-request p method params)
     (define start (current-inexact-milliseconds))
     (begin0 (inner-request (logging-inner p) method params)
       (printf ";; ~a ~s took ~a ms\n"
               method
               params
               (real->decimal-string
                (- (current-inexact-milliseconds) start) 1))))
   (define (provider-close p)
     (inner-close (logging-inner p)))])

(with-provider (logging (url->http-provider "http://127.0.0.1:8545"))
  (eth-block-number))
]}

@section[#:tag "provider-mock"]{Mock Providers}

@defproc[(mock-provider [handler (or/c (-> string? list? jsexpr?)
                                       (hash/c string?
                                               (or/c (-> list? jsexpr?)
                                                     jsexpr?)))])
         mock-provider?]{
A provider that answers from @racket[handler] instead of a node.  A
procedure is called with each request's method and params.  A hash
maps method names to a result, or to a procedure of the params; a
method it lacks raises @racket[exn:fail:web3:rpc] with code
@racket[-32601].  Handlers answer with an error by calling
@racket[raise-rpc-error].  A mock can be shared between threads.

@examples[#:eval provider-eval
          (define p (mock-provider (hash "eth_chainId" "0x1"
                                         "eth_getBalance" "0xff")))
          (define alice "0x00000000000000000000000000000000000a11ce")
          (eth-get-balance alice 5 #:provider p)
          (mock-provider-calls p)]}

@defproc[(mock-provider? [v any/c]) boolean?]{
Recognizes providers made by @racket[mock-provider].}

@defproc[(mock-provider-calls [provider mock-provider?])
         (listof (cons/c string? list?))]{
The requests @racket[provider] has received, oldest first, each as
@racket[(cons method params)].}

@section[#:tag "provider-errors"]{Errors}

@defstruct*[(exn:fail:web3 exn:fail) ()]{
Raised for failures specific to this library, such as calling an
endpoint with no provider.}

@defstruct*[(exn:fail:web3:rpc exn:fail:web3)
            ([method string?]
             [code (or/c #f exact-integer?)]
             [rpc-message string?]
             [data (or/c #f jsexpr?)])]{

Raised when a node answers with a JSON-RPC error.  @racket[code],
@racket[rpc-message] and @racket[data] are the error's fields.  Nodes
put a reverting call's return data in @racket[data] as a hex string.

@racketblock[
(with-handlers ([exn:fail:web3:rpc?
                 (lambda (e)
                   (abi-revert->string
                    (or (rpc-exn->revert e) (raise e))))])
  (eth-call (hasheq 'to contract 'data "0x")))
]}

@defstruct*[(exn:fail:web3:transport exn:fail:web3)
            ([method string?]
             [host string?]
             [port (integer-in 1 65535)]
             [stage (or/c 'pool 'connect 'tls 'request 'response 'body)]
             [cause (or/c #f exn?)])]{
Raised when the exchange with the node at @racket[host] and
@racket[port] fails for @racket[method].  @racket[stage] is how far it
got:
@itemlist[
 @item{@racket['pool]: waiting for a free connection; nothing was sent;}
 @item{@racket['connect]: opening the connection, host name lookup
       included; nothing was sent;}
 @item{@racket['tls]: the TLS handshake; nothing was sent;}
 @item{@racket['request]: writing the request, which the node may have
       received in part or whole;}
 @item{@racket['response]: after the request was written, before the
       answer's status and headers; the node may have acted on it;}
 @item{@racket['body]: reading the answer's body; the node received the
       request.}]
@racket[cause] is the exception underneath, such as
@racket[tcp-connect]'s, or @racket[#f].}

@defstruct*[(exn:fail:web3:timeout exn:fail:web3:transport)
            ([seconds (and/c real? positive?)])]{
Raised when a request takes more than @racket[seconds].  @racket[stage] is the stage it had
reached.}

@defstruct*[(exn:fail:web3:http exn:fail:web3)
            ([method string?]
             [host string?]
             [port (integer-in 1 65535)]
             [status (integer-in 100 999)]
             [headers (listof (cons/c string? string?))]
             [body bytes?])]{
Raised when the node, or a gateway in front of it, answers
@racket[method] with an HTTP @racket[status] other than 2xx and a body
that is not a JSON-RPC error.  @racket[headers] are the answer's, names
in lowercase, in order; @racket[body] is its first 1024 bytes at most.}

@defstruct*[(exn:fail:web3:rpc:http exn:fail:web3:rpc)
            ([status (integer-in 100 999)]
             [headers (listof (cons/c string? string?))])]{
A JSON-RPC error that came with an HTTP @racket[status] other than 2xx,
such as a hosted node's rate limit with status 429.  With a 2xx status
the error is an @racket[exn:fail:web3:rpc] and not this.  A revert read
from it, as by @racket[rpc-exn->revert-exn], is an
@racket[exn:fail:web3:rpc:revert] without the status.}

@defproc[(raise-rpc-error [method string?]
                          [code (or/c #f exact-integer?)]
                          [message string?]
                          [data (or/c #f jsexpr?) #f])
         any]{
Raises @racket[exn:fail:web3:rpc] with the given fields and the message
@racket["method: message"], as a provider does for an error response.}

@section[#:tag "hex-strings"]{Hex Strings}

@defproc[(hex-string? [v any/c]) boolean?]{
Recognizes strings of the form @racket["0x"] followed by zero or more
hexadecimal digits.}

@defproc[(hex-string->number [s hex-string?]) exact-nonnegative-integer?]{
Reads a JSON-RPC quantity: @racket["0x"] and hexadecimal digits in either case.
@racket["0x"] alone reads as @racket[0].  A string without the prefix is not a quantity, even
when all its digits are decimal.

@examples[#:eval provider-eval
          (hex-string->number "0x10")
          (eval:error (hex-string->number "10"))]}

@defproc[(number->hex-string [n exact-nonnegative-integer?]) string?]{
Writes @racket[n] as a JSON-RPC quantity, such as @racket["0xbeef"].}

@defproc[(bytes->hex-string [bs bytes?]) string?]{
Writes @racket[bs] as @racket["0x"] followed by two digits per byte.}

@defproc[(hex-string->bytes [s string?]) bytes?]{
Reads data written as hexadecimal, with or without the @racket["0x"]
prefix.  Raises an error if the number of digits is odd.}

@defproc[(bytes->natural [bs bytes?]) exact-nonnegative-integer?]{
@racket[bs] read as a big-endian unsigned number; @racket[#""] is @racket[0].  On 32 bytes it is
the inverse of @racket[word->bytes].

@examples[#:eval provider-eval
          (bytes->natural (bytes 1 0))
          (bytes->natural (word->bytes 42))]}
