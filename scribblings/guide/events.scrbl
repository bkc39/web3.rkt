#lang scribble/manual
@(require "../utils.rkt")

@(define event-guide-eval (make-base-eval '(require web3)))

@title[#:tag "guide-events"]{Events}

A contract logs what it does as events.  An event is written as Solidity declares it; its topic
0, the hash of its signature, picks its logs out.

@racket[decode-log] reads a log as an event, whose arguments @racket[event-log-ref] gives by
name.  The token that logs here is deployed as in @secref["guide-contracts"].

@racketblock[
(define-runtime-path token-artifact "contracts/out/Token.sol/Token.json")

(define init-code (contract-abi-bytecode (file->contract-abi token-artifact)))
(define transfer "transfer(address,uint256)")]

@examples[#:eval event-guide-eval
          (define transfer-event
            (string->abi-event
             "event Transfer(address indexed from, address indexed to, uint256 value)"))
          (define (print-transfer entry)
            (printf "  ~a -> ~a ~a\n"
                    (event-log-ref entry 'from) (event-log-ref entry 'to)
                    (event-log-ref entry 'value)))]

@racket[receipt-logs] gives a receipt's logs, and @racket[get-logs] fetches the logs a
@racket[log-filter] matches: from an address, of an event, with given values of its indexed
arguments.  A filter reads the latest block unless given @racket[#:from-block].  The token's
deploy is a transfer from the zero address, so every transfer is three here, and one of them is
to bob.

@racketblock[
(with-anvil ()
  (match-define (list alice bob carol _ ...) (eth-accounts))
  (parameterize ([current-account alice])
    (define token
      (deploy-contract init-code "constructor(string,string,uint256)" "Token" "TOK" 1000))
    (define receipt (contract-send token transfer bob 250))
    (match-define (list raw) (receipt-logs receipt))
    (printf "receipt\n")
    (print-transfer (decode-log transfer-event raw))
    (contract-send token transfer carol 100)
    (printf "every transfer\n")
    (define transfers
      (log-filter #:address token #:event transfer-event #:from-block "earliest"))
    (for ([entry (in-list (get-logs transfers))])
      (print-transfer entry))
    (printf "to bob\n")
    (define to-bob
      (log-filter #:address token #:event transfer-event #:where (hasheq 'to bob)
                  #:from-block "earliest"))
    (for ([entry (in-list (get-logs to-bob))])
      (print-transfer entry))))]

With @racket[#:chunk], @racket[get-logs] fetches a long range of blocks in requests of that many
blocks, and halves a request the node refuses as too large.

See @filepath{examples/07-events.rkt}.
