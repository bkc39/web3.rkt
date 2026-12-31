#lang racket/base

(module+ test
  (require (only-in racket/file file->string)
           (only-in racket/match match-define)
           (only-in racket/string string-contains? string-normalize-spaces string-split)
           rackunit
           web3
           (only-in web3/private/fill fill-reasons)
           (only-in (submod web3/scribblings/utils pending) pending-definitions)
           "helpers/manual.rkt"
           (only-in "helpers/mock.rkt" call-with-fields method-names raw-transactions run-mock)
           (only-in "helpers/replacements.rkt" info-json pool signed)
           (only-in "helpers/signers.rkt" signer0)
           (only-in "util.rkt" anvil-bob))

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
      "A chain mines only one transaction of an account with that nonce."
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

  (define (check-claims text claims)
    (for ([claim (in-list claims)])
      (check-true (string-contains? text claim) claim)))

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
    (check-claims manual claims)
    (for ([falsehood (in-list '("An estimate is the gas the transaction would use"
                                "An estimate of the gas @racket[tx] would use"
                                "Gas that is not used is not paid for"
                                "needs a @racket[gas-margin] of 0"))])
      (check-false (string-contains? manual falsehood) falsehood)))

  (test-case "M4: the manual says how to go on waiting, and what ends a wait for a depth on an anvil"
    (define manual (string-normalize-spaces (manual-text)))
    (check-claims manual
                  (list (string-append
                         "@racket[wait-for-receipt] with @racket[tx-hash] and the same "
                         "@racket[#:confirmations] goes on waiting.")
                        (string-append
                         "a wait there for more than one confirmation succeeds only when further "
                         "blocks are mined. @racket[anvil-mine] mines one")))
    (check-false (string-contains? manual "@racket[(wait-for-receipt tx-hash)] goes on waiting"))
    (check-pred procedure? anvil-mine))

  (test-case "M5: the manual says what a false nonce does where the old transaction cannot be checked"
    (define old (signed #:nonce 0))
    (define said (hash-set* (info-json old) 'type "0x3" 'nonce "0x1"))
    (define (replaced . fields)
      (run-mock (pool said)
                (lambda ()
                  (call-with-fields replace-transaction fields (signed-transaction-hash old) signer0
                                    anvil-bob))))
    (define-values (_result calls) (replaced))
    (check-equal? (map transaction-nonce (raw-transactions calls)) '(1))
    (define-values (refusal refused-calls) (replaced '#:nonce 0))
    (check-pred exn:fail:web3:fill? refusal)
    (when (exn:fail:web3:fill? refusal)
      (check-equal? (exn:fail:web3:fill-reason refusal) 'nonce))
    (check-equal? (method-names refused-calls) '("eth_getTransactionByHash"))
    (define manual (string-normalize-spaces (manual-text)))
    (check-claims manual
                  '("The type itself is the node's word."
                    "of another type, such as 3 or 4, cannot be checked:"
                    "its nonce, chain id and fees are then what the node says."
                    "If that nonce is false, both transactions can be mined."
                    "Give @racket[nonce] to have a false one refused."
                    "So does an old transaction of another type than 0, 1 or 2."))
    (check-false (string-contains? manual "so that at most one of the two is mined")))

  (test-case "M6: the manual says which chain a replacement from a signer is for"
    (check-claims (string-normalize-spaces (manual-text))
                  (list (string-append "A legacy transaction signed without a chain id is replaced by "
                                       "one for the node's chain.")
                        (string-append "A replacement from a signer without a @racket[#:chain-id] "
                                       "also raises @racket['chain-id], when the old transaction's "
                                       "chain id is not the node's."))))

  (test-case "M7: the Guide says how each replacement of a stuck transaction ends when it is too late"
    (define page
      (file->string (collection-file-path "mainnet.scrbl" "web3" "scribblings" "guide")))
    (match-define (list _ section)
      (regexp-match #px"#:tag \"guide-node-stuck\"\\](.*?)@section\\[" page))
    (check-claims (string-normalize-spaces section)
                  (list (string-append "already mined at the call, @racket[modify-transaction] and "
                                       "@racket[replace-transaction] raise "
                                       "@racket[exn:fail:web3:fill] and send nothing.")
                        (string-append "the node either refuses the new one, which raises "
                                       "@racket[exn:fail:web3:rpc], or never mines it.")
                        (string-append "A send that waits for it raises "
                                       "@racket[exn:fail:web3:sent] when its wait runs out of time.")
                        (string-append "With @racket[#:check-replacement?] it raises "
                                       "@racket[exn:fail:web3:replaced] instead,")
                        "The handler below catches only that exception."
                        "To cancel the transaction instead of speeding it up,"
                        "run this instead of the first @racket[modify-transaction]."
                        "so a further replacement names the new one's hash.")))

  (test-case "M8: the manual says what the names in the examples of a replacement are"
    (check-claims (string-normalize-spaces (manual-text))
                  (list "@racket[slow-hash] is the hash of a pending transfer"
                        (string-append "@racket[pool] is a @racket[mock-provider] that answers for a "
                                       "node that has it."))))

  (test-case "M9: the manual says who refuses a replacement's fee cap that is too low"
    (define manual (string-normalize-spaces (manual-text)))
    (check-claims manual
                  (list (string-append "A fee cap given that is below the priority fee is refused, "
                                       "and nothing is sent.")
                        (string-append "The refusal is @racket[exn:fail:web3:fill] when the priority "
                                       "fee is chosen as above, and @racket[exn:fail:contract], as "
                                       "for any send, when it is given too.")
                        (string-append "Any other fee cap or priority fee that is too low is left to "
                                       "the node, which refuses it with @racket[exn:fail:web3:rpc].")
                        (string-append "a @racket[#:max-fee-per-gas] below the priority fee, the "
                                       "node's or the one a replacement raises "
                                       "(@racket['fee-cap]).")))
    (check-false (string-contains? manual "A fee cap or priority fee too low is left to the node"))
    (check-false (string-contains? manual "below the node's priority fee"))))
