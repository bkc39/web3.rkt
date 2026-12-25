# AGENTS.md

Guidance for agents working in this repository.

## What this is

`web3`: an Ethereum client library for Racket.  One package, one collection
(`web3`), one manual (`scribblings/web3.scrbl`, a front page over a Guide, one
chapter a file in `scribblings/guide/`, and a Reference, one module group a file in
`scribblings/reference/`).  Consumers are yul and bezzle, which pin it as a flake input.

| module | holds |
|---|---|
| `rpc.rkt` | providers, `rpc-call`, errors, hex helpers and `bytes->natural`, `define-jsonrpc-endpoint` (whose argument specs may be optional keywords or optional positional specs, sent as their default when left out; whose `#:result-reader` gets the method name, the result and the call's arguments, defaults included; and whose endpoints are under `closed-call/c`); `gen:provider` is `private/provider.rkt`'s; the HTTP provider runs each attempt of a request through `private/retry.rkt`'s `call-with-retries`, each on a connection from `private/pool.rkt`'s pool, opened by `private/http.rkt`, allocates request ids, turns a failed exchange, or a pool whose custodian is shut down, into `exn:fail:web3:transport`, checks the answer with `private/jsonrpc.rkt` while holding the connection, so an answer out of step drops it, and raises the node's own errors after giving it back |
| `eth.rkt` | `web3_*`, `net_*`, `eth_*` endpoints (fees, blocks, receipts, proofs, filters), `wait-for-receipt`; the reads of state take their block last, `"latest"` when left out; data a node returns (return data, code, signatures, raw transactions) is bytes and a storage word 32 bytes, read with `private/record.rkt`'s field kinds, so a malformed answer is `raise-node-malformed`'s; an `internal` submodule holds `wait-for-receipt/who`, the poll every wait runs, under the caller's `who` and with the caller's reader, and the poll's sleep as a parameter, for tests |
| `private/eth-params.rkt` | the endpoints' parameter contracts and their conversions to the node's JSON: block parameters, reward percentiles, storage slots, JSON objects, whose address fields `transaction-object/c` and `filter-object/c` check with `address/c`, naming the field, and whose `data` and `input` are `data/c`'s, bytes or `0x` and an even number of hex digits, which `transaction-object->jsexpr` sends as lowercase hex; `data/c` and `data->hex`, every data argument's contract and conversion (`anvil.rkt`'s too); `eth.rkt` exports the documented ones |
| `abi.rkt` | the contract ABI: encoders, decoders, selectors, reverts, and `abi-value->named` and `abi-result->named`, which give structs by field name; an `internal` submodule of entry points that take the caller's `who`, `encode-inputs`, the arguments of a call or deploy, whose structs may be by field name when the signature is an item, and `encodable-values`, the value check every encoder and topic runs, `abi/type.rkt`'s with the address checksum |
| `contract.rkt` | deploying, calls and sends, contract instances, define-contract, contract addresses; an `internal` submodule of entry points that take the caller's `who` |
| `private/contract-call.rkt` | the calls, sends, estimates and deploys `contract.rkt` and bound procedures run, under their caller's `who`; the sending itself is `private/send.rkt`'s |
| `send.rkt` | filling transactions from a node, signing them with a signer and sending them raw, sends from an address the node signs or a signer (`send-transaction`), `call-transaction`, an `eth_call` of the fill keywords, bytes in and bytes out, and `estimate-transaction`, the `eth_estimateGas` of the same object (a `define/filling` over `private/send.rkt`'s `call-order`, as `trace.rkt`'s `call-transaction/trace` is); every procedure under `opaque->` |
| `private/send.rkt` | filling, raw sends, node-signed sends (`send-from-node`, which contract sends from an address share), the estimate/send/wait/replay every send runs (the replay's revert or `halt.rkt`'s halt goes in the `exn:fail:web3:transaction`), and `call-transaction`, whose object holds only the fields given and whose reverts are a contract call's (`call-raising-reverts`), under the caller's `who`; `node-gas-estimate`, the one reader of a node's gas estimate (a quantity below 2^64, not 0), which every send's estimate, `contract-estimate-gas` and `send.rkt`'s `estimate-transaction` share; `call-order`, the checks, object and request every call runs, which `send.rkt`'s `estimate-transaction` and `trace.rkt` share with `define/filling`; `define-fill-keywords`, the one table of fill keywords their formals, their contracts and the fields a send names come from, and to which `define/filling` and `filling->` add a procedure's own keywords; JSON objects through `transaction.rkt`'s field mapping |
| `trace.rkt` | `web3/trace`: call traces (`eth/call-trace.rkt`'s records, re-exported), `transaction-call-trace` and `call-transaction/trace` (a `define/filling` over `private/send.rkt`'s `call-order`, so it traces exactly the object `call-transaction` sends), both through `private/trace-endpoints.rkt`'s endpoints, which it re-exports; an `internal` submodule holds `call-tracer-options`, the call tracer's options |
| `private/trace-endpoints.rkt` | the `debug_traceCall`, `debug_traceTransaction`, `trace_transaction` and `trace_call` endpoints; requires only `rpc.rkt`, `private/argument.rkt`, `private/eth-params.rkt` and racket/base and JSON libraries, so `anvil.rkt` re-exports the two `debug-trace-*` without loading the send stack |
| `eth/call-trace.rkt` | frames of go-ethereum's call tracer, a `define-node-record` table whose `calls` are records of the same table, at most 1025 below the top frame (the EVM runs calls 1024 deep, and a tracer records the call refused beyond that), and whose `type` is any string; `call-trace-halt`, the frame's error read with `message->halt`; the tracer's `logs` stay in the JSON; an `internal` submodule holds the reader under the caller's `who` and the table |
| `private/gas.rkt` | `intrinsic-gas` and `floor-gas`, unchecked, one named constant per figure; racket/base libraries only; `transaction.rkt` exports them under contracts |
| `private/contracts.rkt` | the argument contracts the send and contract entry points share: senders, `to`, errors, providers |
| `private/bindings.rkt` | `define-contract` and `contract-bindings-out`, and the procedures they bind |
| `private/define-contract.rkt` | define-contract's expansion-time half; its syntax classes read a type with its fields, `struct`, `tuple` and `array` matched as data; a mistake in an item string is a syntax error at the token's line and column, unless the string is written with escapes; reads JSON at phase 1, never keccak |
| `private/binding-rules.rkt` | the keywords a bound procedure accepts and the messages for what it refuses, shared by the expansion-time checks and the procedures |
| `private/abi-json.rkt` | reading JSON ABIs and artifacts from ports and files |
| `address.rkt` | `address?`, the one check of an address argument (lowercase, uppercase or EIP-55), EIP-55 checksums, and addresses as 20 bytes and as integers (`address->bytes`, `integer->address`, …), `private/address.rkt`'s procedures under `private/argument.rkt`'s contracts, so an argument they refuse is described, never shown, unless it is a string of `0x` and at most 40 hex digits; a call with the wrong number of arguments or an unknown keyword gets Racket's message, which prints the arguments (bkc39/web3.rkt#87: `opaque->` would load libsecp256k1); requires only `racket/base` libraries and `private/address.rkt` and `argument.rkt` |
| `private/address.rkt` | the unchecked address procedures: `address?`, checksums, the conversions, `address-modulus`, `digest->address` (the address in the last 20 bytes of a hash) and `address->checksum-string`, which respells what a node or signer returns; requires only `racket/base` libraries, `keccak` and `private/hex.rkt`, so `private/argument.rkt`, `private/node.rkt` and `private/abi-decode.rkt` can use it |
| `account.rkt` | secret keys (libsecp256k1's), addresses, `sign-digest`, EIP-191 messages, `recover-address`, signatures and their 65 bytes; every procedure under `opaque->`, the constructor too: `signature` is a match expander that, as an expression, is the checked constructor, so the struct cannot be extended or copied around it; no network, JSON or node modules; a `private` submodule holds `recoverable->signature`, `sign-digest/who` and `bytes->signature/who` |
| `signer.rkt` | `gen:signer`, local and node signers, and the checks on what any signer returns; every procedure under `opaque->`; an `internal` submodule of entry points that take the caller's `who` |
| `private/signer.rkt` | the `define-generics` form of `gen:signer`, its methods exported with a `generic-` prefix so `signer.rkt` can give the public names to the checked procedures; racket/base and racket/generic only, so `private/argument.rkt` can name a signer |
| `rlp.rkt` | RLP: `rlp-encode`, strict `rlp-decode`, scalars; an `internal` submodule of entry points that take the caller's `who`; requires only `racket/base` libraries and `private/exn`, `hex`, `who` |
| `halt.rkt` | exceptional halts as symbols: `halts`, `halt/c`, `message->halt` and `exn->halt`, from one table of fourteen halts, each with anvil's `EVM error` names and the words of call tracers and go-ethereum, written as the nodes write them and matched ignoring case: a string is the whole message, `(detail words (except word) ...)` those words, `: ` and a detail that starts with a character other than white space and does not start with an excepted word, and a regexp, only where the words carry numbers, the whole message; a message that starts `execution reverted` is never a halt; an `internal` submodule holds the table, which `tests/halt.rkt` holds the manual's table to both ways; requires only `racket/base` libraries and `private/exn.rkt` |
| `units.rkt` | amounts: decimal strings and exact numbers in wei, gwei, ether or a token's decimals, and back; requires only `racket/base` libraries and `private/exn.rkt` |
| `transaction.rkt` | legacy, EIP-2930 and EIP-1559 transactions: values, encodings, signing, strict parsing; `transaction->jsexpr`, built without JSON modules; `private/gas.rkt`'s intrinsic and floor gas under contracts; an `internal` submodule holds the parser under the caller's `who`, its reasons, the wire field table, `fields->transaction` (a transaction from a table of its fields, unchecked), `signed-transaction/who`, `field-json-key` and `field->jsexpr` (the one mapping of fields to the node's JSON), the scalar rules of `private/transaction-rules.rkt`, `transaction/c` and `transaction-difference`, none of them public names; no network or JSON modules |
| `typed-data.rkt` | EIP-712 typed data: declarations as s-expressions and JSON, checked values, `encode-type`, `hash-struct`, the domain separator, `hash-typed-data`, the JSON wallets exchange both ways; every refusal of what is inside a list, hash or document is `exn:fail:web3:typed-data`, whose path says where and whose message has at most 200 characters a line and shows a value only as `private/argument.rkt` does; an `internal` submodule holds `typed-data/c` and `jsexpr->typed-data/who`; no network, JSON, node or libsecp256k1 modules |
| `private/opaque.rkt` | `opaque/c` and `opaque->`, contracts whose errors name the kind of value, never the value; copied from libsecp256k1, which does not export them, with the kinds only web3 has (`private/argument.rkt`'s `describe-value`) and required keyword arguments added; `describe-kind`, which knows secret and public keys, is registered with `private/argument.rkt` when this module runs. Also the contracts web3's modules share: `secret-key/c` (`account.rkt`, `transaction.rkt`, `signer.rkt`), and the digest and message contracts (`account.rkt`, `transaction.rkt`, `signer.rkt`); `opaque->` keeps `private/argument.rkt`'s contracts as they are, makes every flat contract opaque and refuses, when it is built, any other contract that is not flat, since Racket's combinators print the value they refuse |
| `private/argument.rkt` | `address/c` and `hash-argument/c`, the contracts of every address and hash argument, field and topic; `argument/c`, which makes one from a noun, a predicate and its reasons (`to`), and `address-or/c`, an address or one other kind (senders, a contract call's target); `one-or-more/c`, one of them or a non-empty list; `count/c`, an exact positive integer (attempts, connections); `argument-list/c`, a list of at most so many elements of an `or/c` of the flat contracts and at most one of them it is given, a precondition its contract checks (topics); `argument/c`'s `#:project` and `raise-refusal`, for contracts that look inside a value (`private/eth-params.rkt`'s objects). Chaperone contracts whose first-order checks are their predicates, so an `or/c` of flat contracts and one of them keeps its projection, which raises `exn:fail:contract:blame` with the one short message: who, which argument (an ordinal or a keyword) or field, the value, the reason, whom it blames. `closed-call/c` wraps an arrow so a call with an unknown or missing keyword or the wrong count of arguments is refused naming none of them, where Racket's own message prints every argument; `call-refusal`, the texts of that refusal, is shared with `private/opaque.rkt`'s `opaque->`. `listof` and the other container contracts print a value of the wrong shape and an `or/c` of two that are not flat falls back to Racket's message, so lists of them are `one-or-more/c` or `argument-list/c`; `tests/agents.rkt` reads the library's sources for an argument contract at any depth inside `listof`, `non-empty-listof`, `list/c`, `vectorof`, `cons/c`, `box/c` or `hash/c`, and for an `or/c` with two disjuncts that hold an argument contract or are arrows (`->`, `->*`, `->i`), where an argument contract is a call of `argument/c`, `address-or/c`, `one-or-more/c`, `argument-list/c` or `private/eth-params.rkt`'s `fields/c`, `address/c`, `hash-argument/c`, or a name `define`d to a form that holds one. The value is shown only when it is a string of `0x` and at most 40 hex digits; any other is described by the registered describer, never shown: `describe-value`, then `describe-kind` once `private/opaque.rkt` has run, so a program that has loaded only ffi-free modules sees a secret key as a value of another kind. No libsecp256k1, JSON or network modules, so `abi/event.rkt` and `eth/log.rkt` can use it |
| `private/transaction-rules.rkt` | the rules on a transaction's scalars that `transaction.rkt` and `eth/transaction-info.rkt` share: legacy `v`, y-parity, curve scalars, fee caps; requires only `account.rkt` |
| `private/equality.rkt` | `equal+hash-by`, equality by a key for opaque structs; requires only `racket/base` |
| `private/signature.rkt` | the unchecked, opaque `signature` struct, its equality, its printer and its 65 bytes, shared by `account.rkt`, which exports it under contracts, and `private/argument.rkt`, whose `describe-value` names a signature |
| `abi/type.rkt` | ABI types, signatures and value checks; phase-1 safe, so it requires only `racket/base` libraries, `private/exn.rkt` and `private/hex.rkt`; a type never holds a field name; a `private` submodule holds the contracts other modules share, the readers and writers, which also give and take a type's fields, the names a parameter keeps beside its type, `names-failure` and `keys-failure`, the check of a hash's keys, which take the names alone, `keys-text`, which words a list of keys, showing only one that could be a field name, `no-fields`, the fields of types without names, `positional-values`, the one check of values, which gives them with every struct a list, or a `mismatch`, and whose `#:address-ok?` is the address check it cannot compute, and `named-value`, its inverse |
| `abi/event-type.rkt` | event descriptions (`abi-event`, string and s-expression forms); `abi-event-parameter` is a public struct of three fields, so one whose type has named fields is a private subtype, which only `abi-event-parameter/fields` makes; phase-1 safe like `abi/type.rkt`, plus `private/who.rkt`; a `private` submodule holds the readers under their caller's `who`, `abi-event-parameter/fields`, `same-event?`, equality but for field names, and `constructor-writer`, which prints a struct as its constructor's call, `private/abi-item.rkt`'s too |
| `abi/description.rkt` | ABI items and contract descriptions from strings, s-expressions and JSON, and the components of a parameter; phase-1 safe, as abi/type.rkt |
| `abi/event.rkt` | event topics, `event-topics`, decoding logs into `event-log`s, whose structs `event-log-ref/named` gives by field name; events that differ only in field names are one event to `decode-logs`, which keeps the first; an `internal` submodule of entry points that take the caller's `who`, `where-failure`, the one check of a `#:where` hash's keys, and the contracts made of it, which never show the hash |
| `eth/log.rkt` | logs, a `define-node-record` table (the struct is `log-struct`; nothing binds `log`); an `internal` submodule holds the reader under the caller's `who`, the table and what `abi/event.rkt` extends |
| `eth/receipt.rkt` | receipts, a `define-node-record` table, and `receipt-succeeded?`; an `internal` submodule holds the reader under the caller's `who`, the check of a receipt's transaction hash, the table and the logs accessor `event.rkt` uses |
| `eth/transaction-info.rkt` | transactions as a node describes them, a `define-node-record` table, and `transaction-info->signed-transaction`, which rebuilds the signed transaction and checks the node's hash and sender against it; an `internal` submodule holds the readers under the caller's `who`, the checks of the asked hash, block and index, the table and its noun |
| `eth/block.rkt` | blocks, withdrawals and fee histories, three `define-node-record` tables; a block's transactions are all hashes or all `transaction-info`s; an `internal` submodule holds the readers under the caller's `who`, the block reader that checks the block and form asked for, the fee history reader that checks one reward per percentile, and the tables and their nouns |
| `eth/proof.rkt` | account proofs and their storage proofs, two `define-node-record` tables; a slot is read from a 32-byte word or a quantity; an `internal` submodule holds `jsexpr->account-proof/who`, `jsexpr->storage-proof/who`, the reader that checks the address and one storage proof per slot asked for, in order, and the tables and their nouns |
| `private/record.rkt` | `define-node-record`: one field table per node object, from which its struct, accessors, contracts, reader, printer hook and `T-fields`, its `field-row`s, come; the field kinds, each a reader under the caller's `who` and a contract (`word-field` is a storage word, 32 bytes), evaluated after the struct and its reader so a table's kinds can name its own records (`record-field`, whose `#:max-depth` bounds how deep they nest); a field's location, the innermost three records it is in and how deep, rendered once per record so reading is linear and messages short; `T-noun`, the noun its messages use; `asked-reader`, a reader that checks the record's hash against the one asked for, and `check-asked` and `check-block-asked`, the checks it and the block readers share |
| `private/field-contracts.rkt` | the field contracts records and transactions share: hashes, `to`, `uint64/c`, `uint256/c`, 32 bytes, access lists (flat, as `transaction.rkt` exports it, so its addresses are `address?`) |
| `event.rkt` | `log-filter`, `get-logs` (chunks, halving on a refused range), `receipt-logs`; an `internal` submodule holds `log-filter/who`, under the caller's `who`, whose caller runs `log-filter`'s checks (`ordered-range?`) itself, as `contract-logs` does |
| `abi/vectors.rkt` | conformance vectors, data in `abi/vectors/encode.rktd` (regenerate with `racket tests/generate-abi-vectors.rkt`) and the hand-written `abi/vectors/decode.rktd` |
| `private/abi-decode.rkt` | the decoder core and its reasons; `abi.rkt` puts contracts on it |
| `private/abi-item.rkt` | ABI item structs, whose parameters hold their type's fields, and their string and s-expression readers under the caller's `who`; `signature-fields`, the fields of a signature's inputs; phase-1 safe; `abi/description.rkt` puts contracts on it |
| `private/hex.rkt` | unchecked conversions between bytes, hex strings and naturals, and the shapes of hex data, addresses and hashes; callers check their input |
| `private/exn.rkt` | the exception structs (`exn:fail:web3`, `…:rpc`, `…:rpc:revert`, `…:rpc:http`, `…:transport`, `…:http`, `…:transaction`, `…:sent`, `…:fill`, `…:abi`, `…:abi:type`, `…:abi:value`, `…:abi:decode`, `…:key`, `…:rlp`, `…:raw-transaction`, `…:signature`, `…:signer`, `…:typed-data`, `…:units`, and `exn:break:web3:sent`) and `raise-web3-error`, the one raiser of a plain `exn:fail:web3` under a `who`; racket/base only |
| `private/http.rkt` | one HTTP/1.1 exchange over a connection the caller holds, through `net/http-client` reading a watched port that turns a read error into an end of file and notes it; a failure carries its stage (`'connect`, `'tls`, `'request`, `'response`, `'body`), judged by what the port met, never by which exception the client raised; an answer with a `Content-Length` or `Transfer-Encoding` whose port met an end of file during the body is cut short, and a body the client cannot read without one is empty; the body is read by one procedure, which also gives up at stage `'body` when the custodian current during the exchange is shut down, since the client copies the body in a thread under it; skips informational answers; asks for gzip only and keeps a body that does not decode as it came; knows nothing of providers, JSON-RPC or ids |
| `private/http-options.rkt` | the HTTP provider's argument contracts, all `private/argument.rkt`'s, which describe a refused URL, header or path and never show it (`http-url/c` and `headers/c`, whose refusals name a header by its name alone); the request target (the URL's path and query) and its header lines in ASCII, with `Host` and the URL's user and password percent-decoded into `Authorization: Basic`; and the context a `#:ca-file` builds, set as `ssl-secure-client-context` sets its own, but trusting only that file and with OpenSSL's own minimum TLS version |
| `private/provider.rkt` | the `define-generics` form of `gen:provider`; racket/base and racket/generic only, so `private/retry.rkt` can define a provider without requiring `rpc.rkt` |
| `private/retry.rkt` | retry policies, `retry-provider`, the table of reads (`read-method?`) and `retryable-exn?`, under `private/argument.rkt`'s contracts; `call-with-retries`, which the HTTP provider and `retry-provider` share: a read is retried while its failure is retryable, waiting in a `with-handlers*` handler, so nothing is held while waiting, a break ends the wait, and the last failure is raised as it was; a method with `_send` in its name is tried once whatever the policy; the HTTP provider stops retrying once its pool is dead; an `internal` submodule holds the sleep and the jitter's random source as parameters, for tests, and the table of reads; the jitter draws from a generator of its own, never `current-pseudo-random-generator` |
| `private/pool.rkt` | at most `max-connections` connections, each under a custodian of its own beneath the pool's; one state replaced whole with `box-cas!`, so a holder killed at any point has changed it or not, and no thread watches for dead holders: the next request or close shuts down their custodians; `call-with-pooled-connection` runs its procedure under the connection's custodian; `connection-pool-dead?` says whether the pool's custodian is shut down; knows nothing of HTTP, JSON-RPC or retries |
| `private/jsonrpc.rkt` | JSON-RPC answers: `answer->reply`, run while the connection is held, raises a plain `exn:fail:web3` for a 2xx answer out of step with its request and turns the rest into a reply; `reply->result` turns that into a result, `exn:fail:web3:rpc`, `…:rpc:http` (an error object with a status other than 2xx) or `…:http`; messages name the host and port, never the URL, a header or the body |
| `private/node.rkt` | checked conversions of node data (hex, quantities, addresses, hashes, naturals of a given width, and 32-byte words, whose leading zeros a node may drop: `node-word->bytes` puts them back); no JSON or transport modules |
| `private/who.rkt` | `define/who`, which defines `name` and `name/who`, the same procedure taking the `who` its messages start with |
| `anvil.rkt` | anvil's methods and process management, and `private/trace-endpoints.rkt`'s `debug-trace-call` and `debug-trace-transaction`, re-exported; `anvil-set-code` takes data as `private/eth-params.rkt`'s `data/c` does, `anvil-set-storage-at` a 32-byte word as bytes or hex, or an integer it sends as one |
| `examples/` | numbered programs (`NN-name.rkt`), each with a `main` submodule; `common.rkt` reads the compiled fixture contracts for the tests |

## Commands

Work inside the dev shell; it pins Racket, anvil and solc and links this checkout.

```bash
nix develop -c raco test -x -p web3      # unit tests, anvil tests, every example
nix develop -c racket examples/00-provider.rkt
nix develop -c raco setup --check-pkg-deps --unused-pkg-deps --pkgs web3   # docs + dependency check
nix develop -c racket scribblings/record.rkt [chapter ...]   # record the manual's node examples
nix build -L                             # hermetic build and tests
```

The gates are in `.racket-dev.rktd`.  After changing `info.rkt` deps, update
the `racket-deps` hash in `flake.nix` (the build prints the new one).

## Rules

- Every public binding has a contract, an entry in its module's file under
  `scribblings/reference/` and a test.  API documentation lives in the manual, not in
  comments.  A Guide section goes in its chapter's file under `scribblings/guide/`; what
  two files share (evaluators, helpers, `for-label` modules) is in `scribblings/utils.rkt`.
  Tests read the manual's text through `tests/helpers/manual.rkt`'s `manual-text`.
- The manual is terse and shows Racket only.  It never mentions Nix.
- A Guide chapter whose examples need a node takes its evaluator from
  `(make-anvil-eval "chapter")`: an anvil with a fixed start time and one second
  between blocks, its answers recorded in `scribblings/logs/chapter.rktd` and
  replayed when the manual is built (`WEB3_DOCS` is `replay`, the default, `record`
  or `live`).  After changing such an example, or anything that changes what it
  shows, run `racket scribblings/record.rkt` with the chapter's name in the dev
  shell and commit the log; `tests/recordings.rkt` records every chapter again and
  fails when a log differs.  With an anvil of another version it skips the comparison,
  or fails when `WEB3_RECORDINGS` is `strict`, as in `nix build` and the dev shell.
- Tests that need a node start their own with `with-anvil` and skip when
  `(current-anvil-path)` is `#f`: the package catalog's build server has no
  anvil.  Anything that can be tested without a node is.
- `tests/certs/` was made once with `openssl req -x509 -days 36500` (`ca.pem`, also in `ca-dir/` under its subject hash; its key not kept) and `openssl x509 -req -days 36500` with `subjectAltName=IP:127.0.0.1` (`node.pem`; `node-test-key.pem` is a test key only), and `openssl req -x509 -days 36500` with the same `subjectAltName` (`self-signed.pem`, signed by its own key; `self-signed-test-key.pem` is a test key only).
- Fixture contracts live in `examples/contracts/`.  After editing a `.sol`,
  run `racket tests/generate-contracts.rkt` in the dev shell;
  `tests/fixtures.rkt` fails when sources and artifacts disagree.
- Every user-visible feature has a test and a reference entry.  Each area of
  the library has an example: a short program, one flow, whose `main`
  submodule prints a few lines; a Guide section that describes it, shows
  its code and names the file; a row in `examples/README.md`; and its own
  `tests/examples/NN-name.rkt`, which checks what `main` prints.  A new
  example takes the next number.
- Errors a caller can meet are `exn:fail:web3` or a subtype, or
  libsecp256k1's `exn:fail:libsecp256k1:load`, which passes through
  unchanged.  No error shows a secret key or the text it was read from.
  Bytes that come from a contract or a node are untrusted: decoders
  validate offsets and lengths and raise `exn:fail:web3`, never an index
  error.
- Macros use `syntax-parse` (`define-syntax-parse-rule`), never
  `define-syntax-rule`.  Conversions are named `a->b`.  Constructors are
  `(type-name ...)`, not `(make-type-name ...)`.
- `master` must always build: the package catalog follows it.  Bump
  `version` in `info.rkt` on API changes.
- The `pkg-build` CI job installs and tests the package as the catalog's build
  server does (`.github/pkg-build.sh`).  Tests must pass in it.
- Each review finding that is fixed gets a test that fails without the fix.
- Names that `define-contract` generates follow the table in the manual's
  Binding Contracts section.  Changing `solidity-name->racket-name` is a
  breaking change.
- The HTTP provider's pool takes a slot back only from a dead holder; a
  suspended holder keeps its slot until it resumes, and its connection
  until then or until its deadline passes.
- A request runs in its caller's thread.  Only connecting runs in a
  thread of its own, which never writes to the node: a caller killed while
  connecting has sent nothing.  The pool owns the deadline: its alarm
  thread ends with the request, but a killed caller's alarm and opener
  stay, under the connection's custodian, until the provider's next
  request, `provider-close` or the deadline closes it.
- Only the reads in `private/retry.rkt`'s table are retried by default,
  judged by the method name; a method with `send` in its name, in any
  case, is tried once under any policy.  Tests never wait for a backoff, but for the one
  that breaks a wait: they set the `internal` sleep and random source, or
  `#:retry #f`, which `tests/canned-node.rkt`'s provider has unless a test
  passes its own `#:connect`.
- Once a send has handed the transaction to the provider, every failure is
  `exn:fail:web3:sent` except those `certainly-unsent?` in
  `private/sent.rkt` names; a failure it does not know counts as sent.  A
  break is `exn:break:web3:sent`, but for hang-up and terminate breaks.
