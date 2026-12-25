#lang racket/base

(module+ test
  (require rackunit
           (only-in "helpers/manual.rkt" check-manual-examples))

  (define alice "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")

  (test-case "M1: the manual's account examples give what the manual shows"
    (check-manual-examples
     'account-eval
     `(((void)
        (value ,alice)
        (value "0x7E5F4552091A69125d5DfCb7b8C2659029395Bdf")
        (raises ,(string-append "hex-string->secret-key: invalid secret key;\n"
                                " the value is zero or not less than the curve order")))
       ((value ,alice))
       ((void)
        (void)
        (value ,alice))
       ((void)
        (value #f)
        (value ,alice))
       ((void)
        (value #t)
        (raises "bytes->signature: invalid signature;\n v is 37, not 0, 1, 27 or 28"))
       ((value "0x50b2c43fd39106bafbba0da34fc430e1f91e3c96ea2acee2bc34119f92b37750")
        (value #t)
        (value #f))
       ((value #t))
       ((void)
        (void)
        (value ,alice))
       ((void)
        (value #t)
        (void)
        (value #f))))))
