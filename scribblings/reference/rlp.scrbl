#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "rlp"]{Recursive Length Prefix}

@defmodule[web3/rlp]

@guide-introduction["guide-rlp"]

The @hyperlink["https://ethereum.org/en/developers/docs/data-structures-and-encoding/rlp/"]{RLP}
serialization.  An item is a byte string or a list of items; integers are written as scalars.

@defproc[(rlp-item? [v any/c]) boolean?]{
Whether @racket[v] is a byte string or a list of items.

@examples[#:eval rlp-eval
          (rlp-item? (list #"" (list #"a")))
          (rlp-item? (list "a"))]}

@defproc[(rlp-encode [item rlp-item?]) bytes?]{
The encoding of @racket[item].  A single byte below @racket[#x80] is its own encoding.

@examples[#:eval rlp-eval
          (bytes->hex-string (rlp-encode #"\x7f"))
          (bytes->hex-string (rlp-encode #"\x80"))
          (bytes->hex-string (rlp-encode (list #"" '())))]}

@defproc[(rlp-decode [bs bytes?]) rlp-item?]{
The item @racket[bs] encodes.  @racket[bs] is untrusted: unless it is exactly one canonical
encoding, @racket[rlp-decode] raises @racket[exn:fail:web3:rlp] with one of these reasons:

@itemlist[
 @item{@racket['short]: the input, or the list the item is in, ends before the item does;}
 @item{@racket['single-byte]: a byte below @racket[#x80] written with a prefix;}
 @item{@racket['size]: a length below 56 written in the long form;}
 @item{@racket['leading-zero]: a length written with a leading zero byte;}
 @item{@racket['trailing]: bytes after the item.}]

The reason is the first fault in reading order.  Byte strings in the result are fresh and
mutable.  Nesting is not limited.

@examples[#:eval rlp-eval
          (rlp-decode (bytes #xc3 #x80 #xc1 #x01))
          (eval:error (rlp-decode (bytes #xb8 #x01 #xff)))]}

@defproc[(natural->rlp-scalar [n exact-nonnegative-integer?]) bytes?]{
@racket[n] as big-endian bytes without leading zeros; zero is the empty byte string.

@examples[#:eval rlp-eval
          (natural->rlp-scalar 0)
          (natural->rlp-scalar 1024)]}

@defproc[(rlp-scalar->natural [item rlp-item?]) exact-nonnegative-integer?]{
The integer the scalar @racket[item] writes.  Raises @racket[exn:fail:web3:rlp] with reason
@racket['leading-zero] when @racket[item] starts with a zero byte, and @racket['list] when it is
a list.

@examples[#:eval rlp-eval
          (rlp-scalar->natural #"\4\0")
          (eval:error (rlp-scalar->natural #"\0\4"))]}

@defstruct*[(exn:fail:web3:rlp exn:fail:web3)
            ([offset (or/c #f exact-nonnegative-integer?)]
             [reason (or/c 'short 'single-byte 'size 'leading-zero 'trailing 'list)])]{
Bytes that are not one canonical encoding, or an item that is not a scalar.  @racket[offset]
indexes the bytes passed to @racket[rlp-decode]: where the item at fault starts, or the first
trailing byte.  It is @racket[#f] for @racket[rlp-scalar->natural].}
