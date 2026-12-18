#lang racket/base

(module+ test
  (require rackunit
           (only-in "helpers/manual.rkt" check-manual-examples))

  (test-case "M1: the manual's units examples give what the manual shows"
    (check-manual-examples
     'units-guide-eval
     '(((value 1500000000000000000)
        (value 30000000000)
        (value "0.00063"))
       ((value 1500000000000000000)
        (raises "ether->wei: too many decimals: ether has 18, but decimal 19 is 1")
        (blames ether->wei))))
    (check-manual-examples
     'units-eval
     '(((value 250000000)
        (value 1500000)
        (raises "units->wei: too many decimals: the unit has 6, but decimal 7 is 5"))
       ((value 1500000000)
        (value 1000000000000000))
       ((value "1.5")
        (value "-0.000000001")
        (value "1.50"))))))
