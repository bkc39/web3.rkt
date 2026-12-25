#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "web3-module"]{The @racketmodname[web3] Module}

@defmodule[web3]

@guide-introduction["gs-first-program"]

@racket[(require web3)] provides everything in @racketmodname[web3/rpc],
@racketmodname[web3/eth], @racketmodname[web3/abi], @racketmodname[web3/halt],
@racketmodname[web3/address], @racketmodname[web3/account], @racketmodname[web3/rlp],
@racketmodname[web3/units], @racketmodname[web3/transaction],
@racketmodname[web3/typed-data], @racketmodname[web3/signer], @racketmodname[web3/send],
@racketmodname[web3/trace], @racketmodname[web3/contract], @racketmodname[web3/event] and
@racketmodname[web3/anvil].
