#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "units"]{Units}

@defmodule[web3/units]

@guide-introduction["guide-units"]

Amounts as exact integers of wei, or of a token's smallest unit, read from and written as
decimal strings.  Nothing is rounded.  A unit is @racket['wei], @racket['gwei]
(10@superscript{9} wei), @racket['ether] (10@superscript{18} wei), or a number of decimals, such
as an ERC-20 token's @tt{decimals()}.

@defproc[(units->wei [amount (or/c string? (and/c rational? exact?))]
                     [unit (or/c 'wei 'gwei 'ether (integer-in 0 255))])
         exact-integer?]{
@racket[amount] of @racket[unit], in wei.  A string is an optional @racket["-"] and ASCII
digits with at most one @racket["."]; there must be a digit, and nothing else is allowed: no
spaces, @racket["+"], exponents or separators.  Raises @racket[exn:fail:web3:units] with reason
@racket['syntax] for any other string, and @racket['precision] when @racket[amount] is not a
whole number of wei.  Zeros past the unit's decimals are allowed.

@examples[#:eval units-eval
          (units->wei "0.25" 'gwei)
          (units->wei "1.500000000" 6)
          (eval:error (units->wei "1.0000005" 6))]}

@deftogether[(@defproc[(ether->wei [amount (or/c string? (and/c rational? exact?))])
                       exact-integer?]
              @defproc[(gwei->wei [amount (or/c string? (and/c rational? exact?))])
                       exact-integer?])]{
@racket[(units->wei amount 'ether)] and @racket[(units->wei amount 'gwei)], raising under their
own names.

@examples[#:eval units-eval
          (gwei->wei "1.5")
          (ether->wei 1/1000)]}

@defproc[(wei->string [n exact-integer?]
                      [unit (or/c 'wei 'gwei 'ether (integer-in 0 255)) 'ether]
                      [#:min-fraction-digits min-digits (integer-in 0 255) 0])
         string?]{
@racket[n] wei in @racket[unit], as a decimal number with every digit it needs and no more,
padded with zeros to at least @racket[min-digits] places after the point.  For every
@racket[n], @racket[(units->wei (wei->string n unit) unit)] is @racket[n].

@examples[#:eval units-eval
          (wei->string 1500000000000000000)
          (wei->string -1 'gwei)
          (wei->string 1500000 6 #:min-fraction-digits 2)]}

@defstruct*[(exn:fail:web3:units exn:fail:web3)
            ([index (or/c #f exact-nonnegative-integer?)]
             [reason (or/c 'syntax 'precision)])]{
An amount that is not a decimal number (@racket['syntax]) or is finer than one wei
(@racket['precision]).  @racket[index] is the position in the string, counted from 0: the
unexpected character, the string's length when it has no digits, or the first nonzero digit past
the unit's decimals.  It is @racket[#f] for an exact number.}
