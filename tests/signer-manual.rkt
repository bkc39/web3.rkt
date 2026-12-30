#lang racket/base

(module+ test
  (require rackunit
           (only-in "helpers/manual.rkt" check-manual-examples))

  (test-case "M1: the manual's signer examples give what the manual shows"
    (check-manual-examples
     'signer-eval
     `(((void)
        (void)
        (prints "#<local-signer 0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266>")
        (value #t))
       ((void)
        (prints "#<node-signer 0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266>")
        (raises "signer-sign-digest: not supported: the signer signs no digests"))
       ((void)
        (prints "#<nonce-manager 0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266>")
        (void)
        (void)
        (void)
        (value #f)
        (value ("eth_chainId" "eth_getTransactionCount" "eth_sendRawTransaction"
                "eth_chainId" "eth_sendRawTransaction"))
        (value 7))
       ((void)
        (raises ,(string-append "signer-sign-message: wrong signer: the signature recovers "
                                "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266, not the signer's "
                                "address 0x70997970C51812dc3A010C7d01b50e0d17dc79C8")))))))
