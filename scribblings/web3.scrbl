#lang scribble/manual

@title{web3: Ethereum JSON-RPC for Racket}
@author{bkc}

An Ethereum JSON-RPC client: typed wrappers for the standard
@tt{web3_*}, @tt{net_*} and @tt{eth_*} methods, the contract ABI, and
support for running local
@hyperlink["https://book.getfoundry.sh/anvil/"]{anvil} nodes.

The manual has two parts: the @secref["guide"] works through the library by
example, and the @secref["reference"] documents every exported name.

@bold{License.} This package is distributed under @bold{Apache-2.0} or @bold{MIT}, at your
option.

@bold{Acknowledgements.} The library is tested against anvil and cast, from the
@hyperlink["https://github.com/foundry-rs/foundry"]{Foundry} project.  Its signatures come from
bitcoin-core's @hyperlink["https://github.com/bitcoin-core/secp256k1"]{libsecp256k1}.

@bold{AI Disclosure.} This package and its documentation were created with the
use of AI tools.

@local-table-of-contents[]

@include-section["guide.scrbl"]
@include-section["reference.scrbl"]
