#lang racket/base

;; Typed data signed with a secret key: sign-typed-data, recover-typed-data-address and
;; typed-data-signed-by?.  Oracles: the EIP's own signature (its Example.js), eth-account 0.13.7's
;; and anvil 1.8.4's signature of the permit, eth-account's recorded digests, and recovery.

(module+ test
  (require (only-in json string->jsexpr)
           (only-in keccak keccak256)
           racket/list
           racket/match
           (only-in racket/string string-split)
           rackunit
           web3/account
           (only-in web3/rpc bytes->hex-string hex-string->bytes)
           web3/typed-data
           "helpers/accounts.rkt"
           (only-in "helpers/secrets.rkt" check-no-leak marker marker-hex marker-integer)
           "helpers/typed-data.rkt"
           (only-in "modules.rkt" collection exported-names import-closure module-name)
           (only-in "util.rkt" anvil-alice anvil-bob check-blames-here raised seeded))

  (define key0 (hex-string->secret-key (first anvil-keys)))
  (define cow-key (hex-string->secret-key (bytes->hex-string (keccak256 #"cow"))))

  (define mail (typed-data mail-types 'Mail mail-domain mail-message))
  (define permit (typed-data permit-types 'Permit permit-domain permit-message))

  (define mail-signature
    (string-append "0x4355c47d63924e8a72e509b65029052eb6c299d53a04e167c5775fd466751c9d"
                   "07299936d304c153f6443dfa05f40ff007d72911b6f72307f996231605b915621c"))
  (define permit-signature
    (string-append "0xed2fd9816e5e1eb4dc1cf3707249e8bd2b1f8214347f1604eb60f1103c3938ac"
                   "6eccd219926b2b1b3cb87f838b551731ffcb9fa425535e7c3700af10219918d21c"))

  (define (random-value prng)
    (define-values (types primary-type domain message) (random-typed-data prng))
    (typed-data types primary-type domain message))

  ;;;; signatures

  (test-case "the owner's signature of the permit is eth-account's and anvil's"
    (check-equal? (signature-hex (sign-typed-data key0 permit)) permit-signature)
    (check-equal? (signature-hex (sign-typed-data key0 (jsexpr->typed-data permit-json)))
                  permit-signature))

  (test-case "Cow's signature of the EIP's Mail is the EIP's"
    (check-equal? (secret-key->address cow-key) "0xCD2a3d9F938E13CD947Ec05AbC7FE734Df8DD826")
    (check-equal? (signature-hex (sign-typed-data cow-key mail)) mail-signature))

  (test-case "what is signed is the digest eth-account recorded for each document"
    (for ([row (in-list vector-rows)])
      (define data (jsexpr->typed-data (string->jsexpr (vector-row-json row))))
      (check-equal? (sign-typed-data key0 data)
                    (sign-digest key0 (hex-string->bytes (vector-row-digest row)))
                    (vector-row-name row))))

  (test-case "a signature recovers its signer, and has a low s"
    (define prng (seeded 19 7 1 2 3 1))
    (for ([_ (in-range 100)])
      (define key (random-key prng))
      (define data (random-value prng))
      (define sig (sign-typed-data key data))
      (define address (secret-key->address key))
      (check-true (signature-low-s? sig))
      (check-equal? (recover-typed-data-address sig data) address)
      (for ([spelling (list address (string-downcase address))])
        (check-true (typed-data-signed-by? sig data spelling)))
      (check-false (typed-data-signed-by? sig data anvil-alice))))

  (test-case "a signature is of its domain, its type and its message, and of no other"
    (define sig (sign-typed-data key0 permit))
    (define (permit-with #:types [types permit-types] #:type [type 'Permit]
                         #:domain [domain permit-domain] #:message [message permit-message])
      (typed-data types type domain message))
    (define others
      (append
       (for/list ([(field value) (in-hash (hasheq 'name "USD coin" 'version "1" 'chainId 10
                                                  'verifyingContract anvil-bob))])
         (permit-with #:domain (hash-set permit-domain field value)))
       (for/list ([(field value) (in-hash (hasheq 'owner anvil-bob 'spender anvil-alice
                                                  'value 1000001 'nonce 1 'deadline 0))])
         (permit-with #:message (hash-set permit-message field value)))
       (list (permit-with #:domain (hash-remove permit-domain 'version))
             (permit-with #:type 'Allow #:types `((Allow ,@(rest (first permit-types))))))))
    (check-equal? (length others) 11)
    (for ([other (in-list others)] [i (in-naturals)])
      (check-false (typed-data-signed-by? sig other anvil-alice) (number->string i))
      (check-not-equal? (recover-typed-data-address sig other) anvil-alice (number->string i)))
    (check-true (typed-data-signed-by? sig (permit-with) anvil-alice)))

  (test-case "typed data and a message with the same bytes have different signatures"
    (define digest (hash-typed-data permit))
    (check-false (message-signed-by? (sign-typed-data key0 permit) digest anvil-alice))
    (check-false (typed-data-signed-by? (sign-message key0 digest) permit anvil-alice)))

  (test-case "a high s is accepted, as recover-address accepts it"
    (define high (other-s (sign-typed-data key0 permit)))
    (check-false (signature-low-s? high))
    (check-equal? (recover-typed-data-address high permit) anvil-alice)
    (check-true (typed-data-signed-by? high permit anvil-alice)))

  (test-case "a signature that recovers no address is nobody's"
    ;; no point of the curve has x = 5
    (define sig (signature 5 1 0))
    (check-false (recover-typed-data-address sig permit))
    (check-false (typed-data-signed-by? sig permit anvil-alice)))

  ;;;; refusals

  (define marker-key (hex-string->secret-key marker-hex))
  (define a-hash "not typed data: a hash, which jsexpr->typed-data reads")
  (define no-value "not typed data: not a typed-data value")

  ;; Typed data whose every value a message could show.
  (define secret-types '((Secret [text string] [word bytes32] [number uint256])))
  (define secret-message (hasheq 'text marker-hex 'word marker 'number marker-integer))
  (define secret (typed-data secret-types 'Secret (hasheq 'name marker-hex) secret-message))

  ;; the call, then the lines of its message that are asked for
  (define refused
    `((,(lambda () (sign-typed-data marker-key (typed-data->jsexpr secret)))
       ,(string-append "sign-typed-data: " a-hash) "  argument: 2nd" "  given: a hash table")
      (,(lambda () (sign-typed-data marker-key marker-hex))
       ,(string-append "sign-typed-data: " no-value) "  argument: 2nd"
       "  given: a string of 64 characters")
      (,(lambda () (sign-typed-data marker-key marker))
       ,(string-append "sign-typed-data: " no-value) "  given: a byte string of length 32")
      (,(lambda () (sign-typed-data marker-key marker-key))
       ,(string-append "sign-typed-data: " no-value) "  given: a secret key")
      (,(lambda () (sign-typed-data marker-hex secret))
       "sign-typed-data: contract violation" "  expected: a secret key"
       "  given: a string of 64 characters")
      (,(lambda () (sign-typed-data secret marker-key))
       "sign-typed-data: contract violation" "  expected: a secret key"
       "  given: a value of another kind")
      (,(lambda () (sign-typed-data marker-key))
       "sign-typed-data: contract violation" "  expected: 2 arguments" "  given: 1 argument")
      (,(lambda () (sign-typed-data marker-key secret #:chain-id 1))
       "sign-typed-data: contract violation" "  expected: no keyword arguments"
       "  given: keyword #:chain-id")
      (,(lambda () (recover-typed-data-address marker secret))
       "recover-typed-data-address: contract violation" "  expected: a signature"
       "  given: a byte string of length 32")
      (,(lambda () (recover-typed-data-address (signature 5 6 0) (typed-data->jsexpr secret)))
       ,(string-append "recover-typed-data-address: " a-hash) "  argument: 2nd")
      (,(lambda () (typed-data-signed-by? secret secret anvil-alice))
       "typed-data-signed-by?: contract violation" "  expected: a signature"
       "  given: a value of another kind")
      (,(lambda () (typed-data-signed-by? (signature 5 6 0) marker-hex anvil-alice))
       ,(string-append "typed-data-signed-by?: " no-value) "  argument: 2nd")
      (,(lambda () (typed-data-signed-by? (signature 5 6 0) secret "0x12"))
       "typed-data-signed-by?: not an address: not 0x and 40 hex digits" "  argument: 3rd"
       "  given: \"0x12\"")
      (,(lambda () (typed-data-signed-by? (signature 5 6 0) secret marker-key))
       "typed-data-signed-by?: not an address: not a string" "  argument: 3rd"
       "  given: a secret key")))

  (test-case "a wrong argument blames the caller, says which and why, and is never shown"
    (for ([row (in-list refused)])
      (match-define (list* call first-line lines) row)
      (check-blames-here (call))
      (define message (exn-message (raised call)))
      (define given (string-split message "\n"))
      (check-equal? (first given) first-line)
      (for ([line (in-list lines)])
        (check-not-false (member line given) (format "~a\nin\n~a" line message)))
      (check-no-leak message first-line)))

  ;;;; the module

  (test-case "web3/account needs no network, JSON or node modules"
    (define names (filter values (map module-name (import-closure 'web3/account))))
    (check-not-false (member "web3/typed-data" names))
    (check-equal? (filter (lambda (n) (member (collection n) '("net" "json"))) names) '())
    (check-equal? (filter (lambda (n) (member n '("web3/rpc" "web3/eth" "web3/private/node"
                                                             "web3/signer")))
                          names)
                  '()))

  (test-case "web3/account and web3 export the three, and web3/typed-data none of them"
    (define names '(sign-typed-data recover-typed-data-address typed-data-signed-by?))
    (for ([name (in-list names)])
      (check-not-false (memq name (exported-names 'web3/account)) (format "~a" name))
      (check-not-false (memq name (exported-names 'web3)) (format "~a" name))
      (check-false (memq name (exported-names 'web3/typed-data)) (format "~a" name)))))
