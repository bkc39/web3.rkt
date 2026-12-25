#lang racket/base

(module+ test
  (require (only-in casemate ->kebab-case)
           (only-in racket/contract
                    ->
                    ->i
                    any
                    any/c
                    blame-positive
                    contract
                    contract-first-order
                    exn:fail:contract:blame-object
                    exn:fail:contract:blame?
                    listof
                    or/c)
           (only-in racket/list drop-right filter-map last make-list remove-duplicates)
           (only-in racket/match match match-define)
           racket/string
           rackunit
           (only-in libsecp256k1 integer->secret-key)
           web3
           (only-in web3/private/argument address/c hash-argument/c)
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "helpers/secrets.rkt" check-no-leak marker-hex)
           (only-in "modules.rkt" collection import-closure module-name)
           (only-in "util.rkt" anvil-alice anvil-bob))

  (define typo "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAeD")
  (define checksum-mismatch "mixed case that is not its EIP-55 checksum")
  (define checksum-reason (string-append "not an address: " checksum-mismatch))
  (define sender-checksum-reason (string-append "not an address or a signer: " checksum-mismatch))

  (define-contract c "function f(uint256 a) view returns (uint256)")

  (define (refusal thunk)
    (with-handlers ([exn:fail:contract:blame? values])
      (thunk)
      #f))

  (struct row (label thunk lines) #:transparent)

  (define (quoted v)
    (format "given: ~s" v))

  (define rows
    (list
     (row "a positional address on an endpoint"
          (lambda () (eth-get-balance typo "latest"))
          `(,(string-append "eth-get-balance: " checksum-reason) "argument: 1st" ,(quoted typo)))
     (row "send-transaction's to"
          (lambda () (send-transaction anvil-alice typo #:value 1))
          `(,(string-append "send-transaction: " checksum-reason) "argument: 2nd" ,(quoted typo)))
     (row "send-transaction's from"
          (lambda () (send-transaction typo anvil-bob #:value 1))
          `(,(string-append "send-transaction: " sender-checksum-reason)
            "argument: 1st" ,(quoted typo)))
     (row "call-transaction's from"
          (lambda () (call-transaction typo anvil-bob))
          `(,(string-append "call-transaction: " sender-checksum-reason)
            "argument: 1st" ,(quoted typo)))
     (row "call-transaction's to"
          (lambda () (call-transaction anvil-alice typo))
          `(,(string-append "call-transaction: " checksum-reason) "argument: 2nd" ,(quoted typo)))
     (row "a 32-byte string where call-transaction's from goes"
          (lambda () (call-transaction (string-append "0x" (make-string 64 #\a)) anvil-bob))
          '("call-transaction: not an address or a signer: not 0x and 40 hex digits"
            "argument: 1st" "given: a string of 66 characters"))
     (row "a secret key where call-transaction's from goes"
          (lambda () (call-transaction (integer->secret-key 7) anvil-bob))
          '("call-transaction: not an address or a signer: neither a string nor a signer"
            "argument: 1st" "given: a secret key"))
     (row "estimate-transaction's from"
          (lambda () (estimate-transaction typo anvil-bob))
          `(,(string-append "estimate-transaction: " sender-checksum-reason)
            "argument: 1st" ,(quoted typo)))
     (row "estimate-transaction's to"
          (lambda () (estimate-transaction anvil-alice typo))
          `(,(string-append "estimate-transaction: " checksum-reason)
            "argument: 2nd" ,(quoted typo)))
     (row "a secret key where estimate-transaction's from goes"
          (lambda () (estimate-transaction (integer->secret-key 7) anvil-bob))
          '("estimate-transaction: not an address or a signer: neither a string nor a signer"
            "argument: 1st" "given: a secret key"))
     (row "contract-call's #:from"
          (lambda () (contract-call anvil-bob "f()()" #:from typo))
          `(,(string-append "contract-call: " sender-checksum-reason)
            "argument: #:from" ,(quoted typo)))
     (row "contract-send's #:from"
          (lambda () (contract-send anvil-bob "f()" #:from typo))
          `(,(string-append "contract-send: " sender-checksum-reason)
            "argument: #:from" ,(quoted typo)))
     (row "contract-call's target, counted like any positional argument"
          (lambda () (contract-call typo "f()()"))
          `(,(string-append "contract-call: not an address or a contract instance: "
                            checksum-mismatch)
            "argument: 1st" ,(quoted typo)))
     (row "a secret key where fill-transaction's sender goes"
          (lambda () (fill-transaction (integer->secret-key 7) anvil-bob))
          '("fill-transaction: not an address or a signer: neither a string nor a signer"
            "argument: 1st" "given: a secret key"))
     (row "a secret key where contract-call's #:from goes"
          (lambda () (contract-call anvil-bob "f()()" #:from (integer->secret-key 7)))
          '("contract-call: not an address or a signer: neither a string nor a signer"
            "argument: #:from" "given: a secret key"))
     (row "a bound procedure's address"
          (lambda () (c-f typo 1))
          `(,(string-append "c-f: " checksum-reason) "argument: 1st" ,(quoted typo)))
     (row "a bound procedure's #:from"
          (lambda () (c-f anvil-bob 1 #:from typo))
          `(,(string-append "c-f: " sender-checksum-reason) "argument: #:from" ,(quoted typo)))
     (row "a transaction object's to"
          (lambda () (eth-call (hasheq 'to typo) "latest"))
          `(,(string-append "eth-call: " checksum-reason)
            "argument: 1st" "field: to" ,(quoted typo)))
     (row "a filter object's address"
          (lambda () (eth-get-logs (hasheq 'address typo)))
          `(,(string-append "eth-get-logs: not an address or a list of addresses: "
                            checksum-mismatch)
            "argument: 1st" "field: address" ,(quoted typo)))
     (row "a transaction constructor's #:to, which may be #f"
          (lambda ()
            (eip1559-transaction #:chain-id 1 #:nonce 0 #:max-priority-fee-per-gas 1
                                 #:max-fee-per-gas 2 #:gas-limit 21000 #:to typo))
          `(,(string-append "eip1559-transaction: " checksum-reason)
            "argument: #:to" ,(quoted typo)))
     (row "a log filter's addresses"
          (lambda () (log-filter #:address (list anvil-bob typo)))
          `(,(string-append "log-filter: " checksum-reason)
            "argument: #:address" "in: an element of" ,(quoted typo)))
     (row "a log filter's empty list of addresses"
          (lambda () (log-filter #:address '()))
          '("log-filter: not an address or a non-empty list of addresses: the list is empty"
            "argument: #:address" "given: an empty list"))
     (row "a hash argument"
          (lambda () (eth-get-transaction-receipt "0xaa"))
          '("eth-get-transaction-receipt: not a hash: not 0x and 64 hex digits"
            "argument: 1st" "given: \"0xaa\""))
     (row "a block hash, which may be #f"
          (lambda () (log-filter #:block-hash "0xaa"))
          '("log-filter: not a hash: not 0x and 64 hex digits"
            "argument: #:block-hash" "given: \"0xaa\""))
     (row "an odd number of hex digits as data"
          (lambda () (eth-sign anvil-bob (string-append "0x" (make-string 65 #\a))))
          '("eth-sign: not data: not 0x and an even number of hex digits"
            "argument: 2nd" "given: a string of 67 characters"))
     (row "a number as data"
          (lambda () (eth-send-raw-transaction 42))
          '("eth-send-raw-transaction: not data: neither bytes nor a string"
            "argument: 1st" "given: an exact integer"))
     (row "a transaction object's data"
          (lambda () (eth-call (hasheq 'data "0xabc") "latest"))
          '("eth-call: not data: not 0x and an even number of hex digits"
            "argument: 1st" "field: data" "given: \"0xabc\""))
     (row "bytes in a transaction object's field that is not data"
          (lambda () (eth-call (hasheq 'value #"\1") "latest"))
          '("eth-call: not a transaction object: its value field is not JSON"
            "argument: 1st" "given: a hash table"))))

  (define (check-short-refusal e lines label)
    (check-pred exn:fail:contract:blame? e label)
    (when e
      (define message (exn-message e))
      (define got (string-split message "\n"))
      (check-equal? (car got) (car lines) label)
      (check-equal? (map string-trim (drop-right (cdr got) 1)) (cdr lines) message)
      (check-regexp-match #rx"^  blaming: [^\n]*tests/refusals[.]rkt" (last got))
      (check-true (<= (length got) 6) message)
      (define after-who (regexp-replace #rx"^[^ ]*: " message ""))
      (check-false (regexp-match? #rx"->|contract from|expected:" after-who) message)))

  (test-case "a refused address or hash says who, which argument, what and why, in a few lines"
    (for ([r (in-list rows)])
      (match-define (row label thunk lines) r)
      (check-short-refusal (refusal thunk) lines label)))

  (test-case "the three reasons an address is refused read differently"
    (define reasons
      (for/list ([bad (in-list (list 'alice "0x12" typo))])
        (car (string-split (exn-message (refusal (lambda () (eth-get-balance bad "latest"))))
                           "\n"))))
    (check-equal? reasons
                  (list "eth-get-balance: not an address: not a string"
                        "eth-get-balance: not an address: not 0x and 40 hex digits"
                        (string-append "eth-get-balance: " checksum-reason))))

  (test-case "the refusal blames the caller, not web3"
    (define e (refusal (lambda () (eth-get-balance typo "latest"))))
    (define party (format "~a" (blame-positive (exn:fail:contract:blame-object e))))
    (check-regexp-match #rx"tests/refusals[.]rkt" party)
    (check-false (regexp-match? #rx"eth[.]rkt" party)))

  (define-namespace-anchor here)

  (define (web3-source resolved)
    (define name (module-name resolved))
    (and name
         (equal? (collection name) "web3")
         (match (resolved-module-path-name resolved)
           [(cons path _) path]
           [path path])))

  (define (endpoint-forms path)
    (match-define (list 'module _ _ (cons '#%module-begin forms))
      (call-with-input-file path
        (lambda (in) (parameterize ([read-accept-reader #t] [read-accept-lang #t]) (read in)))))
    (filter (lambda (form) (and (pair? form) (eq? (car form) 'define-jsonrpc-endpoint))) forms))

  (define endpoint-names
    (for*/list ([path (in-list (remove-duplicates (filter-map web3-source (import-closure 'web3))))]
                [form (in-list (endpoint-forms path))])
      (match-define (list* _ method _) form)
      (->kebab-case method)))

  (test-case "the endpoints are read from every source of the collection"
    (for ([name (in-list '(eth-get-balance anvil-mine trace-transaction debug-trace-call))])
      (check-not-false (memq name endpoint-names) (symbol->string name))))

  (test-case "every endpoint refuses a wrong count or an unknown keyword naming no argument"
    (define marker (string-append "0x" marker-hex))
    (for ([name (in-list endpoint-names)])
      (define procedure (eval name (namespace-anchor->namespace here)))
      (for ([thunk (in-list
                    (list (lambda () (apply procedure (make-list 10 marker)))
                          (lambda () (keyword-apply procedure '(#:marker-key) (list marker) '()))))]
            [given (in-list '("given: 10 arguments" "given: keyword #:marker-key"))])
        (define e (refusal thunk))
        (check-pred exn:fail:contract:blame? e (symbol->string name))
        (when e
          (define message (exn-message e))
          (check-regexp-match (regexp (string-append "\n  " given "\n")) message)
          (check-regexp-match #rx"tests/refusals[.]rkt"
                              (format "~a" (blame-positive (exn:fail:contract:blame-object e))))
          (check-no-leak message (symbol->string name))))))

  (define key (car anvil-keys))
  (define digits (substring key 2))

  (define (check-described thunk given)
    (define e (refusal thunk))
    (check-pred exn:fail:contract:blame? e given)
    (when e
      (define message (exn-message e))
      (check-false (string-contains? (string-downcase message) digits) message)
      (check-regexp-match (regexp (string-append "\n  given: " given "\n")) message)))

  (test-case "what could be a secret key is described, never shown"
    (define not-hashes
      (list (cons digits "a string of 64 characters")
            (cons (string->bytes/latin-1 digits) "a byte string of length 64")
            (cons (integer->secret-key 7) "a secret key")))
    (for ([bad+given (in-list (cons (cons key "a string of 66 characters") not-hashes))])
      (match-define (cons bad given) bad+given)
      (check-described (lambda () (eth-get-balance bad "latest")) given)
      (check-described (lambda () (contract-call anvil-bob "f()()" #:from bad)) given))
    (for ([bad+given (in-list not-hashes)])
      (match-define (cons bad given) bad+given)
      (check-described (lambda () (eth-get-transaction-receipt bad)) given)))

  (define mnemonic "test test test test test test test test test test test junk")
  (define secret-texts
    (list (cons (substring key 0 65) "a string of 65 characters")
          (cons (string-append (substring key 0 34) " " (substring key 34))
                "a string of 67 characters")
          (cons mnemonic (format "a string of ~a characters" (string-length mnemonic)))))

  (define (check-hidden thunk secret given)
    (define e (refusal thunk))
    (check-pred exn:fail:contract:blame? e given)
    (when e
      (define message (exn-message e))
      (check-false (string-contains? message secret) message)
      (check-false (regexp-match? #px"[0-9a-fA-F]{20}|test test" message) message)
      (check-regexp-match (regexp (string-append "\n  given: " given "\n")) message)))

  (test-case "text that is not 0x and at most 40 hex digits is described, never shown"
    (for ([secret+given (in-list secret-texts)])
      (match-define (cons secret given) secret+given)
      (check-hidden (lambda () (send-transaction secret anvil-bob #:value 1)) secret given)
      (check-hidden (lambda () (fill-transaction secret anvil-bob)) secret given)
      (check-hidden (lambda () (call-transaction secret anvil-bob)) secret given)
      (check-hidden (lambda () (estimate-transaction secret anvil-bob)) secret given)
      (check-hidden (lambda () (contract-call anvil-bob "f()()" #:from secret)) secret given)
      (check-hidden (lambda () (c-f anvil-bob 1 #:from secret)) secret given)
      (check-hidden (lambda () (eth-get-transaction-receipt secret)) secret given)))

  (define key-text (string-append "0x" (make-string 60 #\0) "beef"))

  (define key-text-rows
    (list
     (row "a key in a transaction object that is not JSON"
          (lambda () (eth-call (hasheq 'from key-text 'value #"\1") "latest"))
          '("eth-call: not an address: not 0x and 40 hex digits"
            "argument: 1st" "field: from" "given: a string of 66 characters"))
     (row "a key where a transaction object goes"
          (lambda () (eth-send-transaction key-text))
          '("eth-send-transaction: not a transaction object: not a hash table"
            "argument: 1st" "given: a string of 66 characters"))
     (row "a key in a transaction object with string keys"
          (lambda () (eth-call (hash "from" anvil-bob "note" key-text) "latest"))
          '("eth-call: not a transaction object: a key that is not a symbol"
            "argument: 1st" "given: a hash table"))
     (row "a key in a filter object with a field that is not JSON"
          (lambda () (eth-get-logs (hasheq 'address anvil-bob 'x key-text 'y 'sym)))
          '("eth-get-logs: not a filter object: its y field is not JSON"
            "argument: 1st" "given: a hash table"))
     (row "a key's digits as a storage value"
          (lambda () (anvil-set-storage-at anvil-bob 0 (substring key-text 2)))
          '("anvil-set-storage-at: not a storage value: not 0x and hex digits"
            "argument: 3rd" "given: a string of 64 characters"))
     (row "a key's digits as a storage value's bytes"
          (lambda () (anvil-set-storage-at anvil-bob 0 (string->bytes/latin-1 key-text)))
          '("anvil-set-storage-at: not a storage value: not 32 bytes"
            "argument: 3rd" "given: a byte string of length 66"))
     (row "a storage value of 2^256"
          (lambda () (anvil-set-storage-at anvil-bob 0 (expt 2 256)))
          '("anvil-set-storage-at: not a storage value: 2^256 or more"
            "argument: 3rd" "given: an exact integer"))
     (row "a negative storage value"
          (lambda () (anvil-set-storage-at anvil-bob 0 -1))
          '("anvil-set-storage-at: not a storage value: negative"
            "argument: 3rd" "given: an exact integer"))
     (row "a symbol as a storage value"
          (lambda () (anvil-set-storage-at anvil-bob 0 'beef))
          '("anvil-set-storage-at: not a storage value: neither an exact integer, bytes nor a string"
            "argument: 3rd" "given: a symbol"))
     (row "a key where a filter's topics go"
          (lambda () (log-filter #:topics key-text))
          '("log-filter: not a list of topic positions: not a list"
            "argument: #:topics" "given: a string of 66 characters"))
     (row "a symbol where a filter's topics go"
          (lambda () (log-filter #:topics 'topics))
          '("log-filter: not a list of topic positions: not a list"
            "argument: #:topics" "given: a symbol"))
     (row "a key under a wrong name in a filter's #:where"
          (lambda () (log-filter #:event "event E(bytes32 indexed id)" #:where (hasheq 'kee key-text)))
          '("log-filter: not a hash by indexed parameter: names no indexed parameter of E, or one twice: kee"
            "argument: #:where" "given: a hash table"))
     (row "a key as a key of event-topics' hash"
          (lambda () (event-topics "event E(bytes32 indexed id)" (hash key-text 1 'id #f 0 #f)))
          `(,(string-append "event-topics: not a hash by indexed parameter: names no indexed parameter"
                            " of E, or one twice: id and 2 keys that are not parameter names")
            "argument: 2nd" "given: a hash table"))
     (row "a key where event-topics' hash goes"
          (lambda () (event-topics "event E(bytes32 indexed id)" key-text))
          '("event-topics: not a hash by indexed parameter: not a hash"
            "argument: 2nd" "given: a string of 66 characters"))
     (row "a key in a filter's #:where without an event"
          (lambda () (log-filter #:where (hasheq 'id key-text)))
          '("log-filter: not an empty hash: there is no event for its keys"
            "argument: #:where" "given: a hash table"))
     (row "five topic positions"
          (lambda () (log-filter #:topics (make-list 5 #f)))
          '("log-filter: not a list of topic positions: more than 4 elements"
            "argument: #:topics" "given: a list of 5 elements"))))

  (test-case "a refused object or topic list is described in a few lines, its contents never shown"
    (for ([r (in-list key-text-rows)])
      (match-define (row label thunk lines) r)
      (define e (refusal thunk))
      (check-short-refusal e lines label)
      (when e
        (check-false (string-contains? (exn-message e) "beef") (exn-message e))
        (check-false (regexp-match? #px"[0-9a-fA-F]{20}" (exn-message e)) (exn-message e)))))

  (define key-bytes (string->bytes/latin-1 digits))
  (define key-word (hex-string->bytes key))
  (define key-number (string->number digits 16))
  (define not-address "not an address: not 0x and 40 hex digits")
  (define bytes-length-reason "not an address's bytes: not 20 bytes")
  (define number-bound-reason "not an address's number: 2^160 or more")

  (define conversion-rows
    (append
     (for*/list ([name+convert (in-list (list (cons "address->checksum-string"
                                                    address->checksum-string)
                                              (cons "address->bytes" address->bytes)
                                              (cons "address->integer" address->integer)))]
                 [bad+lines (in-list `((,typo ,checksum-reason ,(quoted typo))
                                       (,key ,not-address "given: a string of 66 characters")
                                       (42 "not an address: not a string"
                                           "given: an exact integer")))])
       (match-define (cons name convert) name+convert)
       (match-define (list bad reason given) bad+lines)
       (row (format "~a, ~a" name given)
            (lambda () (convert bad))
            (list (string-append name ": " reason) "argument: 1st" given)))
     (list
      (row "bytes->address given a key's 32 bytes"
           (lambda () (bytes->address key-word))
           `(,(string-append "bytes->address: " bytes-length-reason)
             "argument: 1st" "given: a byte string of length 32"))
      (row "bytes->address given 19 bytes"
           (lambda () (bytes->address (make-bytes 19 1)))
           `(,(string-append "bytes->address: " bytes-length-reason)
             "argument: 1st" "given: a byte string of length 19"))
      (row "bytes->address given 21 bytes"
           (lambda () (bytes->address (make-bytes 21 1)))
           `(,(string-append "bytes->address: " bytes-length-reason)
             "argument: 1st" "given: a byte string of length 21"))
      (row "address->bytes given 20 bytes"
           (lambda () (address->bytes (make-bytes 20 1)))
           '("address->bytes: not an address: not a string"
             "argument: 1st" "given: a byte string of length 20"))
      (row "address->integer given too few digits"
           (lambda () (address->integer "0x123"))
           `(,(string-append "address->integer: " not-address) "argument: 1st" ,(quoted "0x123")))
      (row "bytes->address given a key's hex as bytes"
           (lambda () (bytes->address key-bytes))
           `(,(string-append "bytes->address: " bytes-length-reason)
             "argument: 1st" "given: a byte string of length 64"))
      (row "bytes->address given an address"
           (lambda () (bytes->address typo))
           `("bytes->address: not an address's bytes: not a byte string"
             "argument: 1st" ,(quoted typo)))
      (row "integer->address given a key's number"
           (lambda () (integer->address key-number))
           `(,(string-append "integer->address: " number-bound-reason)
             "argument: 1st" "given: an exact integer"))
      (row "integer->address given 2^160"
           (lambda () (integer->address (expt 2 160)))
           `(,(string-append "integer->address: " number-bound-reason)
             "argument: 1st" "given: an exact integer"))
      (row "integer->address given -1"
           (lambda () (integer->address -1))
           '("integer->address: not an address's number: negative"
             "argument: 1st" "given: an exact integer"))
      (row "integer->address given 1.0"
           (lambda () (integer->address 1.0))
           '("integer->address: not an address's number: not an exact integer"
             "argument: 1st" "given: a value of another kind")))))

  (test-case "the address conversions refuse in a few lines, a key's text, bytes or number unshown"
    (define key-texts (list (number->string key-number) (format "~s" key-word)))
    (for ([r (in-list conversion-rows)])
      (match-define (row label thunk lines) r)
      (define e (refusal thunk))
      (check-short-refusal e lines label)
      (when e
        (define message (exn-message e))
        (check-false (string-contains? (string-downcase message) digits) message)
        (for ([text (in-list key-texts)])
          (check-false (string-contains? message text) message))
        (check-false (regexp-match? #px"[0-9]{20}|#\"" message) message))))

  (test-case "a key named in a refused object is one that could not be hex"
    (for ([key (in-list (list (string->symbol (substring key-text 2)) 'deadbeef '|0x1| 'x-y))])
      (define e (refusal (lambda () (eth-call (hasheq key 'sym) "latest"))))
      (check-equal? (car (string-split (exn-message e) "\n"))
                    "eth-call: not a transaction object: a field that is not JSON"
                    (format "~s" key))))

  (test-case "a program that never loads private/opaque.rkt still sees a key described, not shown"
    (define program
      '((require (only-in libsecp256k1 integer->secret-key) web3/abi/event)
        (define opaque-before? (module-declared? 'web3/private/opaque #f))
        (define message
          (with-handlers ([exn:fail? exn-message])
            (indexed-hash (integer->secret-key 7))))
        (require web3/account)
        (list opaque-before? (module-declared? 'web3/private/opaque #f) message)))
    (match-define (list opaque-before? opaque-after? message)
      (parameterize ([current-namespace (make-base-namespace)])
        (for/last ([form (in-list program)])
          (eval form))))
    (check-equal? (list opaque-before? opaque-after?) '(#f #t))
    (check-not-false (member "  given: a value of another kind" (string-split message "\n"))
                     message)
    (check-false (regexp-match? #px"[0-9a-fA-F]{20}|secret" message) message))

  (test-case "a handler that runs while a refusal is raised sees Racket's own format"
    (define integer-only (contract (-> integer? any) values 'web3 'caller 'integer-only #f))
    (define seen #f)
    (with-handlers ([exn:fail:contract:blame? void])
      (call-with-exception-handler
       (lambda (e)
         (set! seen (with-handlers ([exn:fail:contract:blame? exn-message]) (integer-only 'x)))
         e)
       (lambda () (eth-get-balance typo "latest"))))
    (check-regexp-match #rx"^integer-only: contract violation\n  expected: integer[?]\n" seen)
    (check-equal? (length (regexp-match* #rx"given:" seen)) 1 seen))

  (test-case "an ->i argument is labelled by its position or keyword in that ->i alone"
    (define (labels thunk)
      (for/list ([line (in-list (string-split (exn-message (refusal thunk)) "\n"))]
                 #:when (regexp-match? #rx"^  (argument|in):" line))
        (string-trim line)))
    (define positional
      (contract (->i ([a any/c] [b address/c]) ([c address/c] #:d [d address/c]) any)
                (lambda (a b [c #f] #:d [d #f]) a) 'web3 'caller 'positional #f))
    (check-equal? (labels (lambda () (positional 1 typo))) '("argument: 2nd"))
    (check-equal? (labels (lambda () (positional 1 anvil-bob typo))) '("argument: 3rd"))
    (check-equal? (labels (lambda () (positional 1 anvil-bob #:d typo))) '("argument: #:d"))
    (define nested
      (contract (->i ([g (->i ([x address/c]) any)]) (#:size [x integer?]) any)
                (lambda (g #:size [x 0]) (g typo)) 'web3 'caller 'nested #f))
    (check-equal? (labels (lambda () (nested values))) '("argument: 1st" "argument: x")))

  (test-case "address/c keeps address? as its first-order check, so or/c picks properly"
    (define first-order (contract-first-order address/c))
    (for ([v (list anvil-bob (string-downcase anvil-bob) typo "0x12" 'alice)])
      (check-equal? (first-order v) (address? v) (format "~s" v)))
    (define maybe (contract (or/c #f address/c) #f 'web3 'caller))
    (check-false maybe)
    (check-equal? (contract (or/c #f address/c) anvil-bob 'web3 'caller) anvil-bob)
    (define e (refusal (lambda () (contract (or/c #f address/c) typo 'web3 'caller 'to #f))))
    (check-equal? (string-split (exn-message e) "\n")
                  (list (string-append "to: " checksum-reason)
                        (string-append "  " (quoted typo))
                        "  blaming: web3"))
    (define listed
      (refusal (lambda () (contract (listof hash-argument/c) '("0x1") 'web3 'caller 'topics #f))))
    (check-equal? (string-split (exn-message listed) "\n")
                  '("topics: not a hash: not 0x and 64 hex digits"
                    "  in: an element of"
                    "  given: \"0x1\""
                    "  blaming: web3"))))
