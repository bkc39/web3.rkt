#lang racket/base

(module+ test
  (require racket/format
           (only-in racket/match match-define)
           rackunit
           (only-in web3/eth eth-get-proof)
           web3/eth/proof
           (only-in (submod web3/eth/proof internal) account-proof-fields storage-proof-fields)
           (only-in web3/rpc hex-string->bytes mock-provider mock-provider-calls)
           (only-in "helpers/records.rkt"
                    check-fields check-in-web3-and-manual message-of provided-accessors)
           (only-in "helpers/accounts.rkt" random-natural)
           "helpers/results.rkt"
           "modules.rkt"
           "util.rkt")

  (define asked (hash-ref account-proof-json 'address))
  (define checksummed "0x00000000000000000000000000000000000c0De0")
  (define stranger "0x000000000000000000000000000000000000beef")
  (define funded-json (hash-set* account-proof-json 'balance "0x1bc16d674ec80000" 'nonce "0x2"))

  (define (word-key n)
    (string-append "0x" (~r n #:base 16 #:min-width 64 #:pad-string "0")))

  (define (quantity-key n)
    (string-append "0x" (~r n #:base 16)))

  (define (mixed-case prng s)
    (string-append "0x" (list->string (for/list ([c (in-string (substring s 2))])
                                        (if (zero? (random 2 prng)) (char-upcase c) c)))))

  (define (proving json)
    (mock-provider (hash "eth_getProof" json)))

  (define (proof-message address slots json)
    (message-of (lambda () (eth-get-proof address slots "latest" #:provider (proving json)))))

  (test-case "an account proof reads into its fields"
    (define proof (jsexpr->account-proof funded-json))
    (check-fields proof "account-proof" account-proof-fields
                  `([address ,checksummed]
                    [balance 2000000000000000000]
                    [nonce 2]
                    [code-hash ,(hash-ref account-proof-json 'codeHash)]
                    [storage-hash ,(hash-ref account-proof-json 'storageHash)]
                    [nodes ,(map hex-string->bytes (hash-ref account-proof-json 'accountProof))]
                    [storage-proofs ,(list (jsexpr->storage-proof storage-proof-json))]))
    (check-fields (jsexpr->storage-proof storage-proof-json) "storage-proof" storage-proof-fields
                  `([slot 3]
                    [value 99]
                    [nodes ,(map hex-string->bytes (hash-ref storage-proof-json 'proof))])))

  (test-case "a proof gives back the node's object it was read from"
    (check-eq? (account-proof->jsexpr (jsexpr->account-proof account-proof-json))
               account-proof-json)
    (check-eq? (storage-proof->jsexpr (jsexpr->storage-proof storage-proof-json))
               storage-proof-json))

  (test-case "proofs print their address, nonce, balance, storage proofs, slot and value"
    (define proof (jsexpr->account-proof funded-json))
    (for ([mode (in-list (list ~a ~s ~v))])
      (check-equal? (mode proof)
                    (~a "#<account-proof " checksummed
                        " nonce 2 balance 2000000000000000000 storage proofs 1>"))
      (check-equal? (mode (jsexpr->storage-proof storage-proof-json))
                    "#<storage-proof slot 3 value 99>")))

  (test-case "proof accessors blame their caller"
    (check-blames-here (account-proof-nonce 42))
    (check-blames-here (account-proof->jsexpr (hasheq)))
    (check-blames-here (storage-proof-slot (jsexpr->account-proof account-proof-json))))

  (test-case "a slot reads the same from a 32-byte word or a quantity, in any case"
    (define prng (seeded 7 1 0 1 8 6))
    (for ([_ (in-range 40)])
      (define slots
        (for/list ([_ (in-range (random 5 prng))])
          (pick prng (list 0 max-word (random-natural prng) (random 256 prng)))))
      (define spellings
        (for/list ([slot (in-list slots)])
          (mixed-case prng ((pick prng (list word-key quantity-key)) slot))))
      (define node (proving (account-proof-json/keys spellings)))
      (define proof (eth-get-proof asked slots "latest" #:provider node))
      (check-equal? (map storage-proof-slot (account-proof-storage-proofs proof)) slots
                    (~s spellings))
      (match-define (list (list _ _ sent _)) (mock-provider-calls node))
      (check-equal? sent (map word-key slots))))

  (test-case "eth-get-proof refuses a proof of another address"
    (check-equal? (proof-message stranger '(3) account-proof-json)
                  (~a "eth_getProof: malformed account proof address from the node: " (~s asked)))
    (define shouted (string-append "0x" (string-upcase (substring asked 2))))
    (for ([address (in-list (list checksummed shouted))])
      (check-equal? (eth-get-proof address '(3) "latest" #:provider (proving account-proof-json))
                    (jsexpr->account-proof account-proof-json)
                    address)))

  (test-case "eth-get-proof wants one storage proof per slot, in order"
    (for ([keys (in-list (list '() (list (word-key 3) (word-key 3))))])
      (define json (account-proof-json/keys keys))
      (check-equal? (proof-message asked '(3) json)
                    (format "eth_getProof: malformed account proof storage proofs from the node: ~e"
                            (hash-ref json 'storageProof))))
    (check-equal? (proof-message asked '(3 4) (account-proof-json/keys (list (word-key 4)
                                                                         (word-key 3))))
                  (~a "eth_getProof: malformed storage proof slot in account proof storage proofs 0"
                      " from the node: " (~s (word-key 4))))
    (check-equal? (proof-message asked '(3 4) (account-proof-json/keys (list (word-key 3)
                                                                         (quantity-key 5))))
                  (~a "eth_getProof: malformed storage proof slot in account proof storage proofs 1"
                      " from the node: \"0x5\""))
    (define sixty-five-digits (string-append "0x1" (make-string 64 #\0)))
    (check-equal? (proof-message asked '(3) (account-proof-json/keys (list sixty-five-digits)))
                  (~a "eth_getProof: malformed storage proof slot in account proof storage proofs 0"
                      " from the node: " (~s sixty-five-digits))))

  (test-case "an answer that is not an object is a malformed account proof"
    (check-equal? (proof-message asked '() 'null)
                  "eth_getProof: malformed account proof from the node: 'null")
    (check-equal? (proof-message asked '() "0x")
                  "eth_getProof: malformed account proof from the node: \"0x\""))

  (test-case "every proof accessor is in web3 and the manual"
    (check-in-web3-and-manual
     (append (provided-accessors "account-proof" account-proof-fields)
             (provided-accessors "storage-proof" storage-proof-fields)
             '(account-proof? jsexpr->account-proof account-proof->jsexpr
               storage-proof? jsexpr->storage-proof storage-proof->jsexpr)))
    (define names (exported-names 'web3))
    (for ([name (in-list (exported-names 'web3/eth/proof))])
      (check-not-false (memq name names) (~a name)))))
