#lang racket/base

(module+ test
  (require rackunit
           (only-in "helpers/manual.rkt" check-manual-examples))

  (define alice "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")

  (test-case "M1: the manual's transaction examples give what the manual shows"
    (check-manual-examples
     'transaction-eval
     `(((void)
        (prints "#<legacy-transaction chain-id 1 nonce 9>"))
       ((blames eip1559-transaction))
       ((value "0x3535353535353535353535353535353535353535")
        (value 1))
       ((value 21000)
        (value 21052)
        (value 53532)
        (value 25300))
       ((value 21130)
        (value 21130))
       ((value ,(string-append
                 "0xec098504a817c800825208943535353535353535353535353535353535353535880de0b6b3a7"
                 "64000080018080"))
        (value "0xcd098504a817c800825208808080"))
       ((value "0xdaf5a779ae972f972197303d7b574746c7ef83eadac0f2791ad23db92e4c8e53"))
       ((void)
        (void)
        (value "0x33469b22e9f636356c4160a87eb19df52b7412e8eac32a4a55ffe88ea8350788"))
       ((void)
        (value #t))
       ((void)
        (value "0x9d8A62f656a8d1615C1294fd71e9CFb3E4855A4F")
        (raises "bytes->signed-transaction: not a transaction: no bytes")
        (raises ,(string-append "bytes->signed-transaction: not a transaction: "
                                "first byte 0xb8 is neither a type nor a list"))
        (raises ,(string-append "bytes->signed-transaction: input too short: "
                                "110 bytes needed, 100 bytes left\n  offset: 0")))
       ((value #hasheq((type . "0x0") (from . "0x9d8A62f656a8d1615C1294fd71e9CFb3E4855A4F")
                       (to . "0x3535353535353535353535353535353535353535") (nonce . "0x9")
                       (gas . "0x5208") (gasPrice . "0x4a817c800")
                       (value . "0xde0b6b3a7640000") (data . "0x") (chainId . "0x1")))))))

  (test-case "M2: the Guide's transaction examples give what the Guide shows"
    (check-manual-examples
     'transaction-guide-eval
     `(((void)
        (void)
        (void))
       ((void)
        (value "0x21f97614e3117d6e9083ba46b8b2be20c428008e5f6801adcc19fc00741833a6")
        (void)
        (value 119))
       ((void)
        (value ,alice)
        (value #t)
        (raises "bytes->signed-transaction: not a transaction: type 3 is not supported"))
       ((void)
        (value ,alice))))))
