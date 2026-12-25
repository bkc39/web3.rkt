#lang racket/base

(module+ test
  (require rackunit
           (only-in "helpers/manual.rkt" check-manual-examples rendered-page))

  ;; the digest and the struct hash are eth-account 0.13.7's
  (test-case "M1: the manual's typed data examples give what the manual shows"
    (check-manual-examples
     'typed-data-eval
     `(((void)
        (prints "#<typed-data Permit>"))
       ((value (EIP712Domain [name string]
                             [version string]
                             [chainId uint256]
                             [verifyingContract address]))
        (value 25000000))
       ((value "0xf977a751b086fb492277196a3d1819e0b2d899a2645aa1ac98fcdd96596e8b9b"))
       ((void)
        (value ,(string-append "Mail(Person from,Person to,string contents)"
                               "Person(string name,address wallet)")))
       ((void)
        (value "0xfc71e5fa27ff56c350aa531bc129ebdf613b772b6604664f5d8dbe21b85eb0c8")
        (raises ,(string-append "hash-struct: missing field: wallet\n  type: Person\n"
                                "  fields: name, wallet\n  at: value")))
       ((void)
        (value #hasheq((id . 42)))
        (void)
        (raises ,(string-append "jsexpr->typed-data: expected an integer, or a string of its "
                                "decimal digits or of 0x and hex digits\n  type: uint256\n"
                                "  given: a string of 9 characters\n  at: message, field id")))
       ((value #hasheq((owner . "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
                       (spender . "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
                       (value . 25000000)
                       (nonce . 0)
                       (deadline . 1767225600))))
       ((void)
        (value (message id))))))

  (test-case "a reader sees the digest's prefix in hex, as the EIP writes it"
    (check-regexp-match (regexp-quote "the keccak-256 hash of #\"\\x19\\x01\", (typed-data-")
                        (rendered-page "reference/typed-data.scrbl"))))
