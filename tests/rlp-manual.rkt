#lang racket/base

(module+ test
  (require rackunit
           (only-in "helpers/manual.rkt" check-manual-examples))

  (define created "0xe7f1725E7734CE288F8367e1Bb143E90bb3F0512")

  (test-case "M1: the manual's RLP examples give what the manual shows"
    (check-manual-examples
     'rlp-eval
     '(((value #t)
        (value #f))
       ((value "0x7f")
        (value "0x8180")
        (value "0xc280c0"))
       ((value (#"" (#"\1")))
        (raises "rlp-decode: non-canonical size: a length of 1 takes the short form\n  offset: 0"))
       ((value #"")
        (value #"\4\0"))
       ((value 1024)
        (raises "rlp-scalar->natural: leading zero: a scalar of 2 bytes starts with 0x00")))))

  (test-case "M2: the Guide's RLP examples give what the Guide shows"
    (check-manual-examples
     'rlp-guide-eval
     `(((value "0xc88363617483646f67")
        (value (#"cat" #"dog")))
       ((value "0xc480820400"))
       ((void)
        (void)
        (value ,created)
        (value ,created))))))
