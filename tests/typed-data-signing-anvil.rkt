#lang racket/base

;; Typed data signed by anvil, which hashes the document itself.  Oracles: anvil 1.8.4, and
;; eth-account 0.13.7's signature of the permit.

(module+ test
  (require (only-in json string->jsexpr)
           racket/list
           (only-in racket/string string-suffix?)
           rackunit
           web3
           (only-in "helpers/accounts.rkt" anvil-keys)
           "helpers/typed-data.rkt"
           (only-in "util.rkt" anvil-alice max-word raised seeded))

  (define key0 (hex-string->secret-key (first anvil-keys)))
  (define alice (node-signer anvil-alice))
  (define permit (typed-data permit-types 'Permit permit-domain permit-message))
  (define permit-signature
    (string-append "0xed2fd9816e5e1eb4dc1cf3707249e8bd2b1f8214347f1604eb60f1103c3938ac"
                   "6eccd219926b2b1b3cb87f838b551731ffcb9fa425535e7c3700af10219918d21c"))

  ;; anvil refuses struct types that refer to themselves and absent structs
  (define anvil-refuses '("recursive-array" "recursive-null" "null-in-array" "mutual-recursion"))

  (define (row->typed-data row)
    (jsexpr->typed-data (string->jsexpr (vector-row-json row))))

  (define (refused-by? row)
    (member (vector-row-name row) anvil-refuses))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping typed data node tests: anvil not found")]
    [else
     (with-anvil ()
       (test-case "anvil's signature of the permit is the owner's, whatever chain anvil runs"
         (check-not-equal? (eth-chain-id) 1)
         (check-equal? (bytes->hex-string (eth-sign-typed-data-v4 anvil-alice permit))
                       permit-signature)
         (check-equal? (signer-sign-typed-data alice permit) (sign-typed-data key0 permit)))

       (test-case "anvil signs every recorded document it takes to the digest computed here"
         (check-equal? (length (filter refused-by? vector-rows)) (length anvil-refuses))
         (for ([row (in-list vector-rows)]
               #:unless (refused-by? row))
           (define data (row->typed-data row))
           (check-equal? (signer-sign-typed-data alice data) (sign-typed-data key0 data)
                         (vector-row-name row))))

       (test-case "anvil signs random documents to the digest computed here"
         (define prng (seeded 19 7 1 2 3 3))
         (for ([_ (in-range 60)])
           (define-values (types primary-type domain message)
             (random-typed-data prng #:recursive? #f))
           (define data (typed-data types primary-type domain message))
           (check-equal? (signer-sign-typed-data alice data) (sign-typed-data key0 data)
                         (format "~s" (typed-data->jsexpr data)))))

       (test-case "a document anvil refuses raises anvil's error, and a local key signs it"
         (for ([row (in-list (filter refused-by? vector-rows))])
           (define data (row->typed-data row))
           (define e (raised (lambda () (signer-sign-typed-data alice data))))
           (check-pred exn:fail:web3:rpc? e (vector-row-name row))
           (check-true (typed-data-signed-by? (sign-typed-data key0 data) data anvil-alice))))

       (test-case "anvil hashes a domain in the EIP's order, so one declared in another is refused"
         (define reordered
           (jsexpr->typed-data
            (hash-update mail-json 'types
                         (lambda (types) (hash-update types 'EIP712Domain reverse)))))
         (define e (raised (lambda () (signer-sign-typed-data alice reordered))))
         (check-pred exn:fail:web3:signer? e)
         (check-eq? (exn:fail:web3:signer-reason e) 'wrong-signer)
         (check-true (string-suffix? (exn-message e) "; it may be a signature of another digest"))
         (check-true
          (typed-data-signed-by? (sign-typed-data key0 reordered) reordered anvil-alice)))

       (test-case "anvil takes 2^256-1 as the string sent, and refuses it as a number"
         (define sent (typed-data->jsexpr permit))
         (define as-number
           (hash-update sent 'message (lambda (message) (hash-set message 'deadline max-word))))
         (define (sign j)
           (rpc-call "eth_signTypedData_v4" (list anvil-alice j)))
         (check-equal? (sign sent) permit-signature)
         (check-equal? (bytes->hex-string (eth-sign-typed-data-v4 anvil-alice permit))
                       permit-signature)
         (check-pred exn:fail:web3:rpc? (raised (lambda () (sign as-number)))))

       (test-case "an address anvil does not hold is anvil's error"
         (define stranger (node-signer "0x00000000000000000000000000000000000000aa"))
         (check-pred exn:fail:web3:rpc?
                     (raised (lambda () (signer-sign-typed-data stranger permit))))))]))
