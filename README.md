web3
====

An Ethereum JSON-RPC client for Racket.  It reads chains and contracts, binds a contract's ABI to
Racket procedures, signs and sends transactions, and starts local
[anvil](https://getfoundry.sh) nodes for tests.

## Install

```
raco pkg install web3
```

Racket 8.8 is the oldest version supported.

## A First Program

This program starts a local chain, sends one ether from alice to bob and prints their balances.
It needs anvil on `PATH`, or named by `WEB3_ANVIL`.

```racket
#lang racket/base
(require racket/match web3)

(with-anvil ()
  (match-define (list alice bob _ ...) (eth-accounts))
  (define receipt
    (send-transaction/receipt alice bob #:value (ether->wei 1)))
  (printf "succeeded ~a\n" (receipt-succeeded? receipt))
  (printf "alice ~a ether\n" (wei->string (eth-get-balance alice)))
  (printf "bob ~a ether\n" (wei->string (eth-get-balance bob))))
```

It prints:

```
succeeded #t
alice 9998.999958 ether
bob 10001 ether
```

## Documentation

`raco docs web3` opens the manual: a Guide that works through the library by example, and a
Reference.  Once the package is on the catalog, the manual is also at
https://docs.racket-lang.org/web3/.

## Examples

[`examples/`](examples/) has numbered programs, one flow each.
`racket examples/NN-name.rkt` runs its `main`, which prints a few lines;
the ones that need a node start their own local anvil.
`17-mainnet.rkt` reads mainnet from a public node.

```
racket examples/00-provider.rkt
```

## Development

The flake pins Racket, foundry (anvil) and keccak-rkt; the build runs the
test suite, including integration tests against a fresh anvil.

```
nix develop                  # shell with pinned tools; provisions web3 on first entry
raco test -x -p web3         # unit + anvil integration tests
nix build                    # hermetic build + tests
```

Outside Nix the anvil tests use `$WEB3_ANVIL` or `anvil` on `PATH`, and are
skipped if neither exists.

## License

Licensed under either of [Apache License, Version 2.0](LICENSE-APACHE) or
[MIT license](LICENSE-MIT), at your option.
