#lang racket/base

(require (only-in racket/match match struct*)
         (only-in "../abi/type.rkt" abi-address abi-bool abi-fixed-bytes abi-int abi-uint)
         (only-in "address.rkt" address->integer)
         (only-in "hex.rkt" natural->bytes))

(provide atomic->word)

;; The 32 bytes of v, unchecked, whose type t is an integer, address, bool or bytesN: the ABI and
;; EIP-712 encode these alike.
(define (atomic->word t v)
  (define (natural->word n)
    (natural->bytes n 32))
  (match t
    [(struct* abi-uint ()) (natural->word v)]
    [(struct* abi-int ()) (natural->word (modulo v (expt 2 256)))]
    [(struct* abi-address ()) (natural->word (address->integer v))]
    [(struct* abi-bool ()) (natural->word (if v 1 0))]
    [(struct* abi-fixed-bytes ([size n])) (bytes-append v (make-bytes (- 32 n) 0))]))
