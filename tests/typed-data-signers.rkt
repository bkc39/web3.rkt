#lang racket/base

;; Typed data through signers and nodes: signer-sign-typed-data and eth-sign-typed-data-v4 with mock
;; nodes.  Oracles: sign-typed-data, which tests/typed-data-signing.rkt holds to the EIP's and
;; eth-account's signatures, the JSON of typed-data->jsexpr, and the texts of the specification.

(module+ test
  (require (for-syntax racket/base)
           racket/list
           racket/match
           (only-in racket/string string-prefix? string-split)
           rackunit
           syntax/parse/define
           web3
           (only-in (submod web3/private/retry internal) current-retry-sleep)
           "helpers/accounts.rkt"
           (only-in "helpers/secrets.rkt" check-no-leak marker marker-hex)
           (only-in "helpers/signers.rkt"
                    key0 key1 liar message-only secret-typed-data watched watched-calls)
           "helpers/typed-data.rkt"
           (only-in "modules.rkt" exported-names)
           (only-in "util.rkt" anvil-alice anvil-bob check-blames-here raised seeded))

  (define lowercase-alice (string-downcase anvil-alice))

  (define permit-digest (hash-typed-data permit))
  (define signed-permit (bytes->signature (hex-string->bytes permit-signature)))

  (define declared-order
    '(EIP712Domain [chainId uint256] [verifyingContract address] [name string] [version string]))
  (define reordered
    (typed-data (cons declared-order permit-types) 'Permit permit-domain permit-message))

  ;;;; signers written outside this library

  (struct recording (address answer calls))

  (define (record! s call)
    (set-box! (recording-calls s) (cons call (unbox (recording-calls s)))))

  (define-syntax-parse-rule (define-recording-signer name:id [method:id call:id] ...)
    ;; #:methods ignores a definition whose name has other scopes than gen:signer has here.
    #:with (own-method ...) (for/list ([m (in-list (attribute method))])
                              (datum->syntax #'here (syntax-e m)))
    (struct name recording ()
      #:methods gen:signer
      [(define (signer-address s)
         (record! s 'address)
         (recording-address s))
       (define (own-method s argument)
         (record! s 'call)
         ((recording-answer s) argument))
       ...]))

  (define-recording-signer address-only)
  (define-recording-signer typed-data-signer [signer-sign-typed-data typed-data])
  (define-recording-signer digest-signer [signer-sign-digest digest])
  (define-recording-signer both-signer
    [signer-sign-typed-data typed-data]
    [signer-sign-digest digest])

  (define (made constructor answer #:address [address anvil-alice])
    (constructor address answer (box '())))

  (define (calls s)
    (reverse (unbox (recording-calls s))))

  (define (check-signer-refusal signer reason text #:data [data permit])
    (define e (raised (lambda () (signer-sign-typed-data signer data))))
    (check-pred exn:fail:web3:signer? e text)
    (when (exn:fail:web3:signer? e)
      (check-equal? (exn-message e) (string-append "signer-sign-typed-data: " text))
      (check-eq? (exn:fail:web3:signer-reason e) reason text)))

  (define (not-alice recovered)
    (format "wrong signer: the signature recovers ~a, not the signer's address ~a"
            recovered anvil-alice))

  (test-case "a local signer signs typed data as sign-typed-data does"
    (define prng (seeded 19 7 1 2 3 2))
    (for ([_ (in-range 50)])
      (define key (random-key prng))
      (define data (random-value prng))
      (check-equal? (signer-sign-typed-data (local-signer key) data) (sign-typed-data key data))))

  (test-case "a signer written before typed data signs its digest, once, after its address is read"
    (define signer (watched key0))
    (check-equal? (signer-sign-typed-data signer permit) signed-permit)
    (check-equal? (watched-calls signer) '(address digest))
    (define seen (box #f))
    (define seeing
      (made digest-signer (lambda (digest) (set-box! seen digest) (sign-digest key0 digest))))
    (check-equal? (signer-sign-typed-data seeing permit) signed-permit)
    (check-equal? (unbox seen) permit-digest))

  (test-case "a digest signer that writes another document's digest over its own is refused"
    (define another (hash-typed-data reordered))
    (define overwriting
      (made digest-signer (lambda (digest)
                            (bytes-copy! digest 0 another)
                            (sign-digest key0 digest))))
    (check-signer-refusal
     overwriting 'wrong-signer
     (not-alice (recover-address (sign-digest key0 another) permit-digest))))

  (test-case "a signer may write its address in lowercase, whichever method signs"
    (for ([signer (list (made typed-data-signer (lambda (data) (sign-typed-data key0 data))
                              #:address lowercase-alice)
                        (made digest-signer (lambda (digest) (sign-digest key0 digest))
                              #:address lowercase-alice))])
      (check-equal? (signer-sign-typed-data signer permit) signed-permit)))

  (test-case "a typed data method is given the value itself, once, and goes before the digest's"
    (for ([constructor (in-list (list typed-data-signer both-signer))])
      (define seen (box #f))
      (define signer
        (made constructor (lambda (data) (set-box! seen data) (sign-typed-data key0 data))))
      (check-equal? (signer-sign-typed-data signer permit) signed-permit)
      (check-eq? (unbox seen) permit)
      (check-equal? (calls signer) '(address typed-data))))

  (test-case "a signer of typed data only signs no digest and no message"
    (define signer (made typed-data-signer (lambda (data) (sign-typed-data key0 data))))
    (check-equal? (exn-message (raised (lambda () (signer-sign-digest signer permit-digest))))
                  "signer-sign-digest: not supported: the signer signs no digests")
    (check-equal? (exn-message (raised (lambda () (signer-sign-message signer "hello"))))
                  (string-append "signer-sign-message: not supported: "
                                 "the signer signs neither messages nor digests"))
    (check-equal? (calls signer) '()))

  (define alice-not-bob
    (string-append "wrong signer: the signature recovers "
                   "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266, not the signer's address "
                   "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"))
  (define another-digest "; it may be a signature of another digest")

  (test-case "a signer that signs neither typed data nor digests is asked for nothing"
    (define text "not supported: the signer signs neither typed data nor digests")
    (check-signer-refusal (message-only) 'unsupported text)
    (define silent (made address-only void))
    (check-signer-refusal silent 'unsupported text)
    (check-equal? (calls silent) '()))

  (test-case "what a signer returns is checked, whichever method gave it"
    (define malformed "malformed result: the signer returned ~a, not a signature")
    (define returns
      `((,(signature->bytes signed-permit) malformed
                                           ,(format malformed "a byte string of length 65"))
        (,marker-hex malformed ,(format malformed "a string of 64 characters"))
        (#f malformed ,(format malformed "a boolean"))
        (,(other-s signed-permit) high-s "high s: s is more than half the curve order (EIP-2)")
        ;; no point of the curve has x = 5
        (,(signature 5 1 0) wrong-signer "wrong signer: the signature recovers no address")))
    (for* ([constructor (in-list (list typed-data-signer digest-signer))]
           [row (in-list returns)])
      (match-define (list answer reason text) row)
      (check-signer-refusal (made constructor (lambda (_) answer)) reason text)))

  (test-case "only a signer that hashed the data itself may have signed another digest"
    (check-signer-refusal (liar marker key0) 'wrong-signer alice-not-bob)
    (check-signer-refusal
     (made typed-data-signer (lambda (data) (sign-typed-data key0 data)) #:address anvil-bob)
     'wrong-signer
     (string-append alice-not-bob another-digest)))

  (test-case "a signer's address is read before it signs, and refused when it is not one"
    (for ([constructor (in-list (list typed-data-signer digest-signer))])
      (define signer (made constructor (lambda (_) (error "signed")) #:address "0x12"))
      (check-signer-refusal
       signer 'malformed
       "malformed result: the signer's address is a string of 4 characters, not an address")
      (check-equal? (calls signer) '(address))))

  (test-case "what a signer's method raises is raised as it is"
    (define failure (exn:fail "the vault is offline" (current-continuation-marks)))
    (define signer (made typed-data-signer (lambda (_) (raise failure))))
    (check-eq? (raised (lambda () (signer-sign-typed-data signer permit))) failure))

  ;;;; nodes

  (define method "eth_signTypedData_v4")

  (define (node answer)
    (mock-provider (hash method answer)))

  (define (node-signer-of provider)
    (node-signer lowercase-alice #:provider provider))

  (define (with-v sig v)
    (bytes->hex-string (bytes-append (subbytes (signature->bytes sig) 0 64) (bytes v))))

  (test-case "a node signer sends the address and the JSON, asks nothing else, and takes either v"
    (for ([answer (list permit-signature (with-v signed-permit (signature-y-parity signed-permit)))])
      (define provider (node answer))
      (check-equal? (signer-sign-typed-data (node-signer-of provider) permit) signed-permit)
      (check-equal? (mock-provider-calls provider)
                    `((,method ,anvil-alice ,(typed-data->jsexpr permit))))))

  (test-case "an integer that JavaScript would round is sent as a string"
    (define provider (node permit-signature))
    (eth-sign-typed-data-v4 anvil-alice permit #:provider provider)
    (match-define (list (list _ _ sent)) (mock-provider-calls provider))
    (check-equal? (hash-ref (hash-ref sent 'message) 'deadline)
                  (number->string (sub1 (expt 2 256))))
    (check-equal? (hash-ref (hash-ref sent 'domain) 'chainId) 1))

  (test-case "a node may hash the domain as declared; a signature of it in another order is refused"
    (check-not-equal? (hash-typed-data reordered) permit-digest)
    (define honest (sign-typed-data key0 reordered))
    (check-equal? (signer-sign-typed-data (node-signer-of (node (signature-hex honest))) reordered)
                  honest)
    (define recovered (recover-address signed-permit (hash-typed-data reordered)))
    (check-signer-refusal
     (node-signer-of (node permit-signature))
     'wrong-signer
     (string-append (not-alice recovered) another-digest)
     #:data reordered))

  (test-case "what a node returns is checked as any signer's signature is"
    (for ([bs (in-list (list #"" (make-bytes 64 1) (make-bytes 66 1)))])
      (check-signer-refusal
       (node-signer-of (node (bytes->hex-string bs)))
       'malformed
       (format "malformed result: the node returned a byte string of length ~a, ~a"
               (bytes-length bs) "not a 65-byte signature")))
    (check-signer-refusal (node-signer-of (node (signature-hex (other-s signed-permit))))
                          'high-s "high s: s is more than half the curve order (EIP-2)")
    (define bad-v (node (with-v signed-permit 37)))
    (define e (raised (lambda () (signer-sign-typed-data (node-signer-of bad-v) permit))))
    (check-pred exn:fail:web3:signature? e)
    (check-equal? (exn-message e)
                  "signer-sign-typed-data: invalid signature;\n v is 37, not 0, 1, 27 or 28"))

  (define malformed-answers '("0xabc" "ab" "" 42 #t null #hasheq((signature . "0xab")) ("0xab")))

  (test-case "an answer that is not hex data is malformed, for the endpoint and the signer alike"
    (for* ([answer (in-list malformed-answers)]
           [call (in-list
                  (list (lambda (p) (eth-sign-typed-data-v4 anvil-alice permit #:provider p))
                        (lambda (p) (signer-sign-typed-data (node-signer-of p) permit))))])
      (define e (raised (lambda () (call (node answer)))))
      (check-pred exn:fail:web3? e)
      (check-equal? (exn-message e)
                    (format "eth_signTypedData_v4: malformed signature from the node: ~e" answer))))

  (test-case "the endpoint gives the node's bytes, of whatever length"
    (for ([bs (in-list (list #"" #"\253" (signature->bytes signed-permit) (make-bytes 96 7)))])
      (check-equal? (eth-sign-typed-data-v4 anvil-alice permit
                                            #:provider (node (bytes->hex-string bs)))
                    bs)))

  (test-case "a node's refusal is its own error"
    (define (refuse _params)
      (raise-rpc-error method -32602 "No Signer available"))
    (define e
      (raised (lambda () (signer-sign-typed-data (node-signer-of (node refuse)) permit))))
    (check-pred exn:fail:web3:rpc? e)
    (check-equal? (exn-message e) "eth_signTypedData_v4: No Signer available")
    (check-equal? (exn:fail:web3:rpc-code e) -32602))

  (test-case "a node whose answer is lost is asked to sign once, where a read is asked again"
    (define lost
      (exn:fail:web3:transport "connection lost" (current-continuation-marks)
                               method "node.example" 443 'response #f))
    (define losing (mock-provider (lambda (_method _params) (raise lost))))
    (define retrying (retry-provider losing (retry-policy #:attempts 3)))
    (parameterize ([current-retry-sleep void])
      (check-eq? (raised (lambda () (signer-sign-typed-data (node-signer-of retrying) permit)))
                 lost)
      (check-eq? (raised (lambda () (eth-chain-id #:provider retrying))) lost))
    (check-equal? (map first (mock-provider-calls losing))
                  (list method "eth_chainId" "eth_chainId" "eth_chainId")))

  (test-case "a node signer's own provider is asked, or the one current when it signs"
    (define-values (own first-current second-current)
      (values (node permit-signature) (node permit-signature) (node permit-signature)))
    (define bound (node-signer anvil-alice #:provider own))
    (define unbound (parameterize ([current-provider first-current]) (node-signer anvil-alice)))
    (parameterize ([current-provider second-current])
      (signer-sign-typed-data bound permit)
      (signer-sign-typed-data unbound permit))
    (check-equal? (map (lambda (p) (length (mock-provider-calls p)))
                       (list own first-current second-current))
                  '(1 0 1))
    (define e
      (parameterize ([current-provider #f])
        (raised (lambda () (signer-sign-typed-data unbound permit)))))
    (check-pred exn:fail:web3? e)
    (check-regexp-match #rx"^eth_signTypedData_v4: no provider" (exn-message e)))

  ;;;; refusals

  (define marker-signer (local-signer (hex-string->secret-key marker-hex)))
  (define a-hash "not typed data: a hash, which jsexpr->typed-data reads")

  (define refused
    `((,(lambda () (signer-sign-typed-data marker-signer (typed-data->jsexpr secret-typed-data)))
       ,(string-append "signer-sign-typed-data: " a-hash) "  argument: 2nd" "  given: a hash table")
      (,(lambda () (signer-sign-typed-data marker-signer marker-hex))
       "signer-sign-typed-data: not typed data: not a typed-data value"
       "  given: a string of 64 characters")
      (,(lambda () (signer-sign-typed-data marker-hex secret-typed-data))
       "signer-sign-typed-data: contract violation" "  expected: a signer"
       "  given: a string of 64 characters")
      (,(lambda () (signer-sign-typed-data marker-signer))
       "signer-sign-typed-data: contract violation" "  expected: 2 arguments")
      (,(lambda () (eth-sign-typed-data-v4 anvil-alice (typed-data->jsexpr secret-typed-data)))
       ,(string-append "eth-sign-typed-data-v4: " a-hash) "  argument: 2nd" "  given: a hash table")
      (,(lambda () (eth-sign-typed-data-v4 marker-hex secret-typed-data))
       "eth-sign-typed-data-v4: not an address: not 0x and 40 hex digits" "  argument: 1st"
       "  given: a string of 64 characters")
      (,(lambda () (eth-sign-typed-data-v4 anvil-alice))
       "eth-sign-typed-data-v4: contract violation" "  given: 1 argument")))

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

  (test-case "no refusal of a signer shows the signer or the typed data"
    (define elsewhere (sign-digest key1 permit-digest))
    (define signers
      (append (list (message-only) (liar marker key0))
              (for*/list ([constructor (in-list (list typed-data-signer digest-signer))]
                          [answer (in-list (list marker-hex marker elsewhere (other-s elsewhere)))])
                (made constructor (lambda (_) answer)))
              (for/list ([answer (list "0x" 'null (signature-hex elsewhere))])
                (node-signer-of (node answer)))))
    (for ([signer (in-list signers)])
      (define e (raised (lambda () (signer-sign-typed-data signer secret-typed-data))))
      (check-pred exn:fail:web3? e)
      (check-true (or (string-prefix? (exn-message e) "signer-sign-typed-data: ")
                      (string-prefix? (exn-message e) "eth_signTypedData_v4: ")))
      (check-no-leak (exn-message e))))

  (test-case "web3 exports the endpoint and the method"
    (check-not-false (memq 'signer-sign-typed-data (exported-names 'web3/signer)))
    (check-not-false (memq 'eth-sign-typed-data-v4 (exported-names 'web3/eth)))
    (for ([name (in-list '(signer-sign-typed-data eth-sign-typed-data-v4))])
      (check-not-false (memq name (exported-names 'web3)) (format "~a" name)))))
