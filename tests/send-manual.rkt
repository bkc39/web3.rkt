#lang racket/base

(module+ test
  (require (only-in racket/match match-define)
           (only-in racket/string string-contains? string-normalize-spaces string-split)
           rackunit
           (only-in web3/anvil anvil-mine)
           (only-in web3/private/fill fill-reasons)
           (only-in (submod web3/scribblings/utils pending) pending-definitions)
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
      ((value "0x3f78fbf06463785e7696a1d83dabaeda499970e06d89d28d699a2a57181c8db8")
       (value ("eth_getTransactionByHash" "eth_chainId" "eth_estimateGas" "eth_sendRawTransaction"))
       (raises ,(string-append "replace-transaction: wrong sender: transaction "
                               "0x0b5a507f3974513cd546ccb2607fa33f71e90055ca98d9e7b728024a3e5e08e7 is from "
                               "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266, not "
                               "0x70997970C51812dc3A010C7d01b50e0d17dc79C8")))
      ((value "0xc9074438d2ea242f9acb1fe1a647326618efbc303a8228cfec5e4e423a4dae4d")
       (void)
       (value 11250000000)
       (value 5))
      ((void)
       (void)
       (value 0)
       (value 10000000000))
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

  (define claims
    '("An estimate is the gas limit the transaction would need now"
      "so that at most one of the two is mined."
      "To cancel it, send nothing to yourself."
      "A fee not given is an eighth more than the old one's, rounded up, and 1 wei where"
      "A gas price is the one @racket[current-gas-price-strategy] gives when that is more;"
      "@tt{eth_gasPrice} is not asked."
      "A priority fee and a fee cap are those a fill gives now when they are more;"
      "Ethereum charges for the gas a transaction uses, not for its gas limit"
      "spends all the gas it is given, as one that halts does"
      "A chain that charges for the gas limit charges for the margin."
      "needs a smaller @racket[gas-margin], or 0."
      "the gas is estimated first, so a transaction that would revert raises"
      "an estimate of the transfer's gas and the fees."
      "Ethereum charges for the gas used, not for the limit"
      "The gas limit the node estimates @racket[tx] needs."
      "Such a transaction is type 0, or type 1 with an access list or @racket[#:type] 1."
      "and no strategy set, so a fill or send inside it asks no strategy."))

  (test-case "M1: the manual's sending examples give what the manual shows"
    (check-manual-examples 'send-eval expectations pending-definitions))

  (test-case "M2: the manual's exn:fail:web3:fill reasons are the ones raised"
    (define manual (manual-text))
    (match-define (list _ documented)
      (regexp-match #px"exn:fail:web3:fill exn:fail:web3\\) \\(\\[reason \\(or/c ([^)]*)\\)" manual))
    (check-equal? (sort (map (lambda (s) (string->symbol (substring s 1)))
                             (string-split documented))
                        symbol<?)
                  (sort fill-reasons symbol<?)))

  (test-case "M3: the manual says what an estimate is and what a margin costs"
    (define manual (string-normalize-spaces (manual-text)))
    (for ([claim (in-list claims)])
      (check-true (string-contains? manual claim) claim))
    (for ([falsehood (in-list '("An estimate is the gas the transaction would use"
                                "An estimate of the gas @racket[tx] would use"
                                "Gas that is not used is not paid for"
                                "needs a @racket[gas-margin] of 0"))])
      (check-false (string-contains? manual falsehood) falsehood)))

  (test-case "M4: the manual says how to go on waiting, and what ends a wait for a depth on an anvil"
    (define manual (string-normalize-spaces (manual-text)))
    (for ([claim (in-list (list
                           (string-append
                            "@racket[wait-for-receipt] with @racket[tx-hash] and the same "
                            "@racket[#:confirmations] goes on waiting.")
                           (string-append
                            "a wait there for more than one confirmation succeeds only when further "
                            "blocks are mined. @racket[anvil-mine] mines one")))])
      (check-true (string-contains? manual claim) claim))
    (check-false (string-contains? manual "@racket[(wait-for-receipt tx-hash)] goes on waiting"))
    (check-pred procedure? anvil-mine)))
