#lang racket/base

(module+ test
  (require rackunit
           web3
           (only-in "abi-gen.rkt" random-bytes)
           (only-in "cast.rkt" cast-path run-cast)
           (only-in "helpers/accounts.rkt" random-natural)
           (only-in "util.rkt" seeded))

  ;; calldatacopy(0, 0, calldatasize); return(0, calldatasize)
  (define echo #"\x36\x5f\x5f\x37\x36\x5f\xf3")
  (define echoer "0x00000000000000000000000000000000000ec400")
  (define stranger "0x000000000000000000000000000000000000beef")

  (cond
    [(not cast-path) (displayln "skipping state cast tests: cast not found")]
    [(not (current-anvil-path)) (displayln "skipping state cast tests: anvil not found")]
    [else
     (with-anvil ()
       (define url (http-provider-url (current-provider)))
       (define prng (seeded 5 4 3 2 1 0))
       (anvil-set-code echoer echo)

       (test-case "S1: cast reads the code eth-get-code returns"
         (for ([address (in-list (list echoer stranger))])
           (check-equal? (bytes->hex-string (eth-get-code address "latest"))
                         (run-cast "code" address "--rpc-url" url)
                         address)))

       (test-case "S2: cast reads the storage word eth-get-storage-at returns"
         (for ([n (in-list (list 0 1 42 (sub1 (expt 2 256)) (random-natural prng 32)
                                 (random-natural prng 3)))]
               [slot (in-naturals)])
           (anvil-set-storage-at echoer slot n)
           (check-equal? (bytes->hex-string (eth-get-storage-at echoer slot "latest"))
                         (run-cast "storage" echoer (number->string slot) "--rpc-url" url)
                         (number->string n))))

       (test-case "S3: cast reads the return data eth-call returns"
         (for ([size (in-list (list 1 4 32 33 100))])
           (define calldata (random-bytes prng size))
           (check-equal? (bytes->hex-string (eth-call (hasheq 'to echoer 'data calldata) "latest"))
                         (run-cast "call" echoer (bytes->hex-string calldata) "--rpc-url" url)
                         (format "~a bytes" size))))

       (test-case "S4: cast's keccak is the node's web3-sha3"
         (check-equal? (web3-sha3 #"hello") (run-cast "keccak" "0x68656c6c6f"))))]))
