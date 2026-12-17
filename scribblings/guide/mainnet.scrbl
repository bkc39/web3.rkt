#lang scribble/manual
@(require "../utils.rkt")

@(define mainnet-guide-eval (make-base-eval '(require web3)))

@title[#:tag "guide-mainnet"]{Real Nodes}

This chapter connects a program to a hosted node and handles what can go wrong.  The examples need
no node: they use a port where nothing listens and mock providers.

@section[#:tag "guide-node-url"]{A Node's URL}

A hosted node is reached by a URL that usually carries a key to the service, so a program reads it
from the environment and keeps it out of its source.

@racketblock[
(current-provider (url->http-provider (getenv "ETH_RPC_URL")))]

A provider prints without its URL, and errors name the node's host and port, never the URL.  Here
the node is port 1 of this machine, where nothing listens.

@examples[#:eval mainnet-guide-eval
          #:label #f
          (define nowhere (url->http-provider "http://127.0.0.1:1/my-key"))
          nowhere
          (define (where e)
            (list (exn:fail:web3:transport-host e)
                  (exn:fail:web3:transport-port e)))
          (with-handlers ([exn:fail:web3:transport? where])
            (eth-block-number #:provider nowhere))]

An @tt{http} URL sends everything unencrypted, the key in it too.  web3 does not refuse one for
another machine: use @tt{https} for any node that is not on this machine or your own network.

@section[#:tag "guide-node-retries"]{Time Limits and Retries}

Each attempt at a request has 30 seconds, from its start to the last byte of the answer.
@racket[#:timeout] changes that, and @racket[#f] waits as long as it takes.

@racketblock[
(url->http-provider (getenv "ETH_RPC_URL") #:timeout 10)]

A read is tried again when its failure may pass: an HTTP status of 429, 502, 503 or 504, which a
busy node answers, or a connection that broke once the request was being written.  A refused
connection and a timeout are not tried again.  A read is tried up to five times, and the waits
between attempts are at most an eighth of a second, then a quarter, a half and one second.

@racket[retry-provider] retries in the same way around any provider.  Here it wraps a mock node
that is always busy, with no waits.

@examples[#:eval mainnet-guide-eval
          #:label #f
          (define (busy method params)
            (raise (exn:fail:web3:http (format "~a: busy" method)
                                       (current-continuation-marks)
                                       method "node.example" 443 503 '() #"")))
          (define mock (mock-provider busy))
          (define busy-node (retry-provider mock (retry-policy #:backoff 0)))
          (with-handlers ([exn:fail:web3:http? exn:fail:web3:http-status])
            (eth-block-number #:provider busy-node))
          (length (mock-provider-calls mock))]

A send is tried once, whatever the policy: the first attempt may have reached the node, and
@secref["guide-lost-sends"] says what to do then.

@examples[#:eval mainnet-guide-eval
          #:label #f
          (with-handlers ([exn:fail:web3:http? exn:fail:web3:http-status])
            (eth-send-raw-transaction #"\1" #:provider busy-node))
          (length (mock-provider-calls mock))]

@racket[#:retry] takes a @racket[retry-policy] of other attempts and waits, or @racket[#f] to try
every request once.  @secref["retries"] has the details.

@racketblock[
(url->http-provider (getenv "ETH_RPC_URL")
                    #:retry (retry-policy #:attempts 3 #:max-delay 5))
(url->http-provider (getenv "ETH_RPC_URL") #:retry #f)]

@section[#:tag "guide-node-errors"]{Which Error Is Which}

A node can be out of reach, slow, busy or unwilling, and each raises an exception of its own:
@secref["guide-errors"] lists them.  A timeout is a kind of transport failure, and an HTTP error
whose body is a JSON-RPC error is a kind of refusal, so a handler tests the narrower kind first.

@examples[#:eval mainnet-guide-eval
          #:label #f
          (define (trouble e)
            (cond
              [(exn:fail:web3:timeout? e) "too slow"]
              [(exn:fail:web3:transport? e) "unreachable"]
              [(exn:fail:web3:http? e)
               (format "HTTP ~a" (exn:fail:web3:http-status e))]
              [(exn:fail:web3:rpc:http? e)
               (format "HTTP ~a" (exn:fail:web3:rpc:http-status e))]
              [(exn:fail:web3:rpc? e)
               (format "refused: ~a" (exn:fail:web3:rpc-rpc-message e))]
              [else (raise e)]))
          (define (block-number provider)
            (with-handlers ([exn:fail:web3? trouble])
              (eth-block-number #:provider provider)))
          (block-number nowhere)
          (block-number busy-node)
          (block-number (mock-provider (hash)))]

@section[#:tag "guide-node-blocks"]{Many Blocks}

A chain grows while a program reads it, by a block every 12 seconds on mainnet.  Reads that must
agree name the same block: read its number once and pass it to each.

@racketblock[
(define head (eth-block-number))
(define alice-balance (eth-get-balance alice head))
(define bob-balance (eth-get-balance bob head))]

Most nodes limit the blocks one request for logs may cover.  @racket[get-logs] halves a request
the node refuses as too large, and @racket[#:chunk] splits a long range into requests of that many
blocks.

@racketblock[
(define transfer "Transfer(address indexed, address indexed, uint256)")
(get-logs (log-filter #:address token #:event transfer
                      #:from-block (- head 50000) #:to-block head)
          #:chunk 1000)]

Many public nodes keep the state of recent blocks only, and refuse a read of an older one.  A node
that keeps every block's state is called an archive node.

@(close-eval mainnet-guide-eval)
