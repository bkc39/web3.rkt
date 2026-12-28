#lang racket/base

(module+ test
  (require (only-in racket/match match-define)
           (only-in racket/string string-split)
           rackunit
           (only-in web3/private/send fill-reasons)
           "helpers/manual.rkt")

  (define sent-hash "0x160f33532ea19ed394a539d14f3283627485718a567e5bb25a3cae976b5de2b9")

  (define expectations
    `(((void)
       (void)
       (void)
       (void)
       (void)
       (void)
       (void)
       (prints "#<eip1559-transaction chain-id 31337 nonce 0>")
       (value 3000000000)
       (raises "fill-transaction: wrong chain: #:chain-id is 1, but the node's chain is 31337")
       (raises "fill-transaction: #:type 0 takes no #:access-list")
       (void)
       (raises ,(string-append "fill-transaction: no base fee: the latest block has no base fee, "
                               "so a type 2 transaction needs #:max-fee-per-gas")))
      ((value ,sent-hash))
      ((void)
       (void)
       (value ,sent-hash)
       (value (("eth_estimateGas"
                #hasheq((from . "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
                        (to . "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
                        (data . "0x")
                        (value . "0x14d1120d7b160000")))
               ("eth_sendTransaction"
                #hasheq((from . "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
                        (to . "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
                        (data . "0x")
                        (value . "0x14d1120d7b160000")
                        (gas . "0x1d8a8"))))))
      ((void)
       (value ,(bytes-append (make-bytes 31 0) #"\52"))
       (value (("eth_call"
                #hasheq((to . "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
                        (data . ,(string-append "0x" (make-string 62 #\0) "2a")))
                "latest")))
       (void)
       (void)
       (value #"\336\255\276\357"))
      ((void)
       (value 22576)
       (value (("eth_estimateGas"
                #hasheq((from . "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
                        (to . "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")
                        (data . ,(string-append "0x" (make-string 62 #\0) "2a")))
                "latest"))))
      ((void)
       (void)
       (void)
       (value ,(string-append "send-signed-transaction: sent transaction " sent-hash
                              ", outcome unknown: eth_sendRawTransaction: the connection to "
                              "node:8545 ended"))
       (value ,sent-hash))))

  (test-case "M1: the manual's sending examples give what the manual shows"
    (check-manual-examples 'send-eval expectations))

  (test-case "M2: the manual's exn:fail:web3:fill reasons are the ones raised"
    (define manual (manual-text))
    (match-define (list _ documented)
      (regexp-match #px"exn:fail:web3:fill exn:fail:web3\\) \\(\\[reason \\(or/c ([^)]*)\\)" manual))
    (check-equal? (sort (map (lambda (s) (string->symbol (substring s 1)))
                             (string-split documented))
                        symbol<?)
                  (sort fill-reasons symbol<?))))
