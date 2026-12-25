#lang racket/base

;; EIP-712 typed data (#19): the hashes against the EIP's example, eth-account and the round trip
;; to JSON; what is refused, in which words and in which order.  No node.

(module+ test
  (require (only-in json jsexpr->string jsexpr? string->jsexpr)
           (only-in racket/contract exn:fail:contract:blame?)
           racket/list
           racket/match
           racket/string
           rackunit
           web3
           (only-in (submod web3/typed-data internal) jsexpr->typed-data/who)
           "bounded.rkt"
           "helpers/secrets.rkt"
           "helpers/typed-data.rkt"
           (only-in "modules.rkt" collection exported-names import-closure module-name)
           "util.rkt")

  (define (mail) (typed-data mail-types 'Mail mail-domain mail-message))
  (define (permit) (typed-data permit-types 'Permit permit-domain permit-message))

  (define (hex bs) (bytes->hex-string bs))
  (define (json-field name type) (hasheq 'name name 'type type))
  (define (path-of e) (exn:fail:web3:typed-data-path e))

  ;; private/argument.rkt's words for a string
  (define (describe s)
    (format "a string of ~a characters~a" (string-length s)
            (if (equal? s (string-trim s)) "" ", with leading or trailing whitespace")))

  ;; thunk raises exn:fail:web3:typed-data with this path and these lines and no others.
  (define (check-refused thunk path . lines)
    (define e (raised thunk))
    (check-pred exn:fail:web3:typed-data? e (first lines))
    (when (exn:fail:web3:typed-data? e)
      (check-equal? (string-split (exn-message e) "\n") lines)
      (check-equal? (path-of e) path (first lines))))

  ;;;; hashes: known values

  (test-case "the EIP's example has the EIP's type, domain separator, struct hash and digest"
    (for ([td (in-list (list (mail) (jsexpr->typed-data mail-json)))])
      (check-equal? (hex (typed-data-domain-separator td))
                    "0xf2cee375fa42b42143804025fc449deafd50cc031ca257e0b194a650a912090f")
      (check-equal? (hex (hash-typed-data td))
                    "0xbe609aee343fb3c4b28e1df9e632fca64fcfaede20f02e86244efddf30957bd2"))
    (check-equal? (encode-type mail-types 'Mail)
                  "Mail(Person from,Person to,string contents)Person(string name,address wallet)")
    (check-equal? (hex (hash-struct mail-types 'Mail mail-message))
                  "0xc52c0ee5d84264471806290a3f2c4cecfc5490626bf912d01f240d7a274b371e"))

  (test-case "USDC's permit has the digest eth-account and anvil sign, from values and from JSON"
    (define digest "0xe27184fd030f01bdf7b3fcc48a53105e0bc81aa67228a2b28181165b8d04fa69")
    (define separator "0x06c37168a7db5138defc7866392bb87a741f9b3d104deb5094588ce041cae335")
    (for ([td (in-list
               (list (permit)
                     (typed-data permit-types 'Permit permit-domain
                                 (list anvil-alice anvil-bob 1000000 0 max-word))
                     (jsexpr->typed-data (vector-named "permit-number"))
                     (jsexpr->typed-data (vector-named "permit-decimal"))
                     (jsexpr->typed-data (vector-named "permit-hex"))))])
      (check-equal? td (permit))
      (check-equal? (hex (typed-data-domain-separator td)) separator)
      (check-equal? (hex (hash-typed-data td)) digest)))

  (test-case "the vectors are eth-account 0.13.7's, and cast signs all but those it cannot read"
    (check-match vector-header
                 `(source (eth-account "0.13.7") (cast ,_) (generated-by ,_)))
    (check-equal? (length vector-rows) 107)
    (check-false (check-duplicates (map vector-row-name vector-rows)))
    (check-equal? (for/list ([row (in-list vector-rows)]
                             #:unless (memq 'cast (vector-row-oracles row)))
                    (vector-row-name row))
                  '("permit-number" "recursive-array" "recursive-null" "null-in-array"
                                    "mutual-recursion")))

  (test-case "every recorded document has its recorded type, domain separator, struct hash and digest"
    (for ([row (in-list vector-rows)])
      (match-define (vector-row name _ json type-string separator struct-digest digest) row)
      (define td (jsexpr->typed-data (string->jsexpr json)))
      (define types (typed-data-types td))
      (define primary (typed-data-primary-type td))
      (check-equal? (encode-type types primary) type-string name)
      (check-equal? (hex (typed-data-domain-separator td)) separator name)
      (check-equal? (hex (hash-struct types primary (typed-data-message td))) struct-digest name)
      (check-equal? (hex (hash-typed-data td)) digest name)))

  ;;;; hashes: laws

  (test-case "the digest is that of 0x1901, the domain's struct hash and the message's"
    (define prng (seeded 7 1 2 0 0 2))
    (for ([_ (in-range 200)])
      (define-values (types primary domain message) (random-typed-data prng))
      (define td (typed-data types primary domain message))
      (define declared (typed-data-types td))
      (check-equal? (typed-data-domain-separator td)
                    (hash-struct declared 'EIP712Domain (typed-data-domain td)))
      (check-equal? (hash-typed-data td)
                    (keccak256 (bytes-append #"\x19\x01"
                                             (typed-data-domain-separator td)
                                             (hash-struct types primary message))))))

  (test-case "a type's string is its own fields, then each struct it reaches once, sorted by name"
    (define prng (seeded 7 1 2 0 0 3))
    (define (written types name)
      (define (type->text t)
        (match t
          [`(array ,e) (string-append (type->text e) "[]")]
          [`(array ,e ,n) (format "~a[~a]" (type->text e) n)]
          [_ (symbol->string t)]))
      (format "~a(~a)" name
              (string-join (for/list ([f (in-list (cdr (assq name types)))])
                             (format "~a ~a" (type->text (second f)) (first f)))
                           ",")))
    (define (reached types name)
      (let loop ([seen (list name)])
        (define more
          (remove-duplicates
           (append seen
                   (for*/list ([s (in-list seen)]
                               [f (in-list (cdr (assq s types)))]
                               [t (in-list (flatten (second f)))]
                               #:when (and (symbol? t) (assq t types)))
                     t))))
        (if (= (length more) (length seen)) (cdr seen) (loop more))))
    (for ([_ (in-range 200)])
      (define-values (types primary _domain _message) (random-typed-data prng))
      (for ([name (in-list (map car types))])
        (check-equal? (encode-type types name)
                      (apply string-append (written types name)
                             (map (lambda (n) (written types n))
                                  (sort (reached types name) string<? #:key symbol->string)))))))

  (test-case "a struct that nothing reaches, and the order of the declarations, change no hash"
    (define more (append (reverse mail-types) '((Unused [a uint256] [m Mail]))))
    (check-equal? (hash-typed-data (typed-data more 'Mail mail-domain mail-message))
                  (hash-typed-data (mail))))

  (test-case "a declared domain is hashed in the order declared, and an undeclared one in the EIP's"
    (define reversed
      '(EIP712Domain [verifyingContract address] [chainId uint256] [version string] [name string]))
    (define td (typed-data (cons reversed mail-types) 'Mail mail-domain mail-message))
    (check-equal? (encode-type (typed-data-types td) 'EIP712Domain)
                  (string-append "EIP712Domain(address verifyingContract,uint256 chainId,"
                                 "string version,string name)"))
    ;; eth-account's hash_struct("EIP712Domain", ...) on the reversed declaration
    (check-equal? (hex (typed-data-domain-separator td))
                  "0xe401449d1639d21bde6715c5ef0174c21b5c18b25cc5f2532b4ed8f439117aeb")
    (check-equal? (encode-type (typed-data-types (mail)) 'EIP712Domain)
                  (string-append "EIP712Domain(string name,string version,"
                                 "uint256 chainId,address verifyingContract)"))
    (define declared (cons (cons 'EIP712Domain (reverse (cdr reversed))) mail-types))
    (check-equal? (typed-data declared 'Mail mail-domain mail-message) (mail))
    (check-equal? (typed-data declared 'Mail
                              (list "Ether Mail" "1" 1
                                    "0xcccccccccccccccccccccccccccccccccccccccc")
                              mail-message)
                  (mail)))

  (test-case "an absent struct is #f, null in JSON, and hashes to 32 zero bytes"
    (define types '((Node [value uint256] [next Node])))
    (define node (hasheq 'value 1 'next (hasheq 'value 2 'next #f)))
    (define td (typed-data types 'Node (hasheq 'name "D") node))
    (check-equal? (hash-struct types 'Node (hasheq 'value 2 'next #f))
                  (keccak256 (bytes-append (keccak256 #"Node(uint256 value,Node next)")
                                           (word 2) (make-bytes 32 0))))
    (check-equal? (hash-ref (hash-ref (typed-data->jsexpr td) 'message) 'next)
                  (hasheq 'value 2 'next 'null))
    (check-equal? (jsexpr->typed-data (typed-data->jsexpr td)) td)
    (check-equal? (hash-ref (typed-data-message td) 'next) (hasheq 'value 2 'next #f)))

  ;;;; the value

  (test-case "a struct by name, in order, or mixed gives one value"
    (define prng (seeded 7 1 2 0 0 4))
    (for ([_ (in-range 200)])
      (define-values (types primary domain message) (random-typed-data prng))
      (define td (typed-data types primary domain message))
      (check-equal? (typed-data-message td) message)
      (check-equal? (typed-data-domain td) domain)
      (for ([list? (in-list (list (lambda () #t) (lambda () (zero? (random 2 prng)))))])
        (define other
          (typed-data types primary domain (positional types primary message #:list? list?)))
        (check-equal? other td)
        (check-equal? (equal-hash-code other) (equal-hash-code td)))))

  (test-case "the parts of a value build it again"
    (define prng (seeded 7 1 2 0 0 5))
    (for ([td (in-list (append (list (mail) (permit))
                               (for/list ([_ (in-range 100)])
                                 (call-with-values (lambda () (random-typed-data prng))
                                                   typed-data))))])
      (check-equal? (typed-data (typed-data-types td) (typed-data-primary-type td)
                                (typed-data-domain td) (typed-data-message td))
                    td)))

  (test-case "the declarations are the domain's, then the others by name, in s-expressions"
    (check-equal? (typed-data-types (mail))
                  '((EIP712Domain [name string]
                                  [version string]
                                  [chainId uint256]
                                  [verifyingContract address])
                    (Mail [from Person] [to Person] [contents string])
                    (Person [name string] [wallet address])))
    (define td
      (typed-data '((T [a "S[2][]"] [b "uint8[]"] [c (array (array bytes32) 3)]) (S)) 'T
                  (hasheq 'name "D")
                  (list '() '(1 2) (make-list 3 '()))))
    (check-equal? (cdr (typed-data-types td))
                  '((S)
                    (T [a (array (array S 2))] [b (array uint8)] [c (array (array bytes32) 3)])))
    (check-equal? (encode-type (typed-data-types td) 'T) "T(S[2][] a,uint8[] b,bytes32[][3] c)S()")
    (check-equal? (hash-ref (hash-ref (typed-data->jsexpr td) 'types) 'T)
                  (list (hasheq 'name "a" 'type "S[2][]")
                        (hasheq 'name "b" 'type "uint8[]")
                        (hasheq 'name "c" 'type "bytes32[][3]"))))

  (test-case "addresses are held in their EIP-55 form, whatever their case"
    (define types '((T [a address])))
    (define (t a) (typed-data types 'T (hasheq 'verifyingContract a) (list a)))
    (define upper (string-append "0x" (string-upcase (substring alice 2))))
    (for ([a (in-list (list alice upper alice-checksummed))])
      (check-equal? (t a) (t alice))
      (check-equal? (typed-data-message (t a)) (hasheq 'a alice-checksummed))
      (check-equal? (typed-data-domain (t a)) (hasheq 'verifyingContract alice-checksummed))))

  (test-case "a value keeps nothing of its arguments that can change"
    (define text (string-copy "hi"))
    (define data (bytes 1 2 3))
    (define message (make-hash (list (cons 's text) (cons 'b data))))
    (define td (typed-data '((T [s string] [b bytes])) 'T (hash 'name text) message))
    (define digest (hash-typed-data td))
    (string-set! text 0 #\H)
    (bytes-set! data 0 9)
    (hash-set! message 's "other")
    (check-equal? (hash-typed-data td) digest)
    (check-equal? (typed-data-message td) (hasheq 's "hi" 'b (bytes 1 2 3)))
    (for ([part (in-list (list (typed-data-message td) (typed-data-domain td)
                               (hash-ref (typed-data-message td) 's)
                               (hash-ref (typed-data-message td) 'b)
                               (hash-ref (typed-data-domain td) 'name)))])
      (check-true (immutable? part))))

  (test-case "a value prints its primary type and nothing it holds"
    (check-equal? (format "~a ~s ~v" (permit) (permit) (permit))
                  "#<typed-data Permit> #<typed-data Permit> #<typed-data Permit>")
    (check-pred typed-data? (permit))
    (check-false (typed-data? permit-json)))

  (test-case "values are equal only when types, primary type, domain and message are"
    (check-not-equal? (mail) (typed-data (append mail-types '((U))) 'Mail mail-domain mail-message))
    (check-not-equal? (mail) (typed-data mail-types 'Mail (hash-set mail-domain 'version "2")
                                       mail-message))
    (check-not-equal? (mail) (typed-data mail-types 'Mail mail-domain
                                       (hash-set mail-message 'contents "")))
    (check-not-equal? (mail) (typed-data mail-types 'Person mail-domain
                                       (hash-ref mail-message 'from))))

  ;;;; JSON

  (test-case "every recorded document, written and read back, is the same value"
    (for ([row (in-list vector-rows)])
      (define td (jsexpr->typed-data (string->jsexpr (vector-row-json row))))
      (define j (typed-data->jsexpr td))
      (check-pred jsexpr? j (vector-row-name row))
      (check-equal? (jsexpr->typed-data (string->jsexpr (jsexpr->string j)))
                    td
                    (vector-row-name row))))

  (test-case "random values, written as JSON text and read back, are the same"
    (define prng (seeded 7 1 2 0 0 6))
    (for ([_ (in-range 200)])
      (define-values (types primary domain message) (random-typed-data prng))
      (define td (typed-data types primary domain message))
      (define j (typed-data->jsexpr td))
      (check-equal? (jsexpr->typed-data (string->jsexpr (jsexpr->string j))) td)
      (check-equal? (typed-data->jsexpr (jsexpr->typed-data j)) j)))

  (test-case "the JSON written is the EIP's object, with the domain's type"
    (check-equal? (typed-data->jsexpr (mail)) mail-json)
    (check-equal? (typed-data->jsexpr (permit)) permit-json))

  (test-case "an integer is written as a number up to 2^53-1 and as decimal digits beyond"
    (define (written n)
      (define td (typed-data '((T [n int256])) 'T (hasheq 'chainId (abs n)) (list n)))
      (define j (typed-data->jsexpr td))
      (list (hash-ref (hash-ref j 'message) 'n) (hash-ref (hash-ref j 'domain) 'chainId)))
    (define last (sub1 (expt 2 53)))
    (check-equal? (written last) (list last last))
    (check-equal? (written (- last)) (list (- last) last))
    (check-equal? (written (add1 last)) '("9007199254740992" "9007199254740992"))
    (check-equal? (written (- (add1 last))) '("-9007199254740992" "9007199254740992")))

  (test-case "bytes are written as lowercase hex"
    (define td (typed-data '((T [b bytes] [w bytes2])) 'T (hasheq 'salt (make-bytes 32 255))
                           (list #"" (bytes 1 171))))
    (define j (typed-data->jsexpr td))
    (check-equal? (hash-ref j 'message) (hasheq 'b "0x" 'w "0x01ab"))
    (check-equal? (hash-ref j 'domain) (hasheq 'salt (string-append "0x" (make-string 64 #\f)))))

  (define (json-of type v #:types [types (hasheq)])
    (hasheq 'types (hash-set types 'T (list (hasheq 'name "x" 'type type)))
            'primaryType "T"
            'domain (hasheq 'name "D")
            'message (hasheq 'x v)))

  (define (read-as type v)
    (hash-ref (typed-data-message (jsexpr->typed-data (json-of type v))) 'x))

  (test-case "an integer in JSON is a number, or a string of decimal digits or of 0x and hex digits"
    (for ([v (in-list '(12 "12" "0x0c" "0xC" "012"))])
      (check-equal? (read-as "uint256" v) 12))
    (check-equal? (read-as "int8" "-128") -128)
    (check-equal? (read-as "int256" -1) -1)
    (check-equal? (read-as "uint256" max-word) max-word)
    (check-equal? (read-as "uint256" (string-append "0x" (make-string 64 #\f))) max-word)
    (check-equal? (read-as "uint256" (string-append (make-string 100 #\0) "7")) 7))

  (test-case "a document without the domain's type gets the type of the fields it has"
    (define j (hash-update mail-json 'types (lambda (types) (hash-remove types 'EIP712Domain))))
    (check-equal? (jsexpr->typed-data j) (mail))
    (check-equal? (typed-data->jsexpr (jsexpr->typed-data j)) mail-json))

  (test-case "unknown members of the document and of a field's declaration are not read"
    (define (note h) (hash-set h 'internalType "x"))
    (define j
      (hash-update (hash-set mail-json 'account anvil-alice) 'types
                   (lambda (types)
                     (for/hasheq ([(name fields) (in-hash types)])
                       (values name (map note fields))))))
    (check-equal? (jsexpr->typed-data j) (mail)))

  ;;;; refusals: values

  (define (jsexpr-refused j path . lines)
    (apply check-refused (lambda () (jsexpr->typed-data j)) path lines))

  (test-case "missing and unknown fields are named, never the values"
    (define message (hash-set (hash-remove permit-message 'deadline) 'dedline marker-integer))
    (check-refused (lambda () (typed-data permit-types 'Permit permit-domain message))
                   '(message)
                   "typed-data: missing field: deadline; unknown field: dedline"
                   "  type: Permit"
                   "  fields: owner, spender, value, nonce, deadline"
                   "  at: message")
    (jsexpr-refused (hash-set permit-json 'message
                              (hash-set (hash-ref permit-json 'message) 'note marker-hex))
                    '(message)
                    "jsexpr->typed-data: unknown field: note"
                    "  type: Permit"
                    "  fields: owner, spender, value, nonce, deadline"
                    "  at: message")
    (check-refused (lambda ()
                     (typed-data mail-types 'Mail mail-domain
                                 (hash-set mail-message 'to (hasheq 'name "Bob"))))
                   '(message to)
                   "typed-data: missing field: wallet"
                   "  type: Person"
                   "  fields: name, wallet"
                   "  at: message, field to")
    (check-refused (lambda ()
                     (typed-data permit-types 'Permit permit-domain
                                 (hash-set permit-message marker-hex 1)))
                   '(message)
                   "typed-data: 1 key that is not a field name"
                   "  type: Permit"
                   "  fields: owner, spender, value, nonce, deadline"
                   "  at: message"))

  (test-case "a Racket value that is not of its type is refused in encode-call's words"
    (define (refused type v reason given)
      (check-refused (lambda () (typed-data `((T [x ,type]) (S [a uint8] [b uint8])) 'T
                                            (hasheq 'name "D") (list v)))
                     '(message x)
                     (string-append "typed-data: " reason)
                     (format "  type: ~a" type)
                     (string-append "  given: " given)
                     "  at: message, field x"))
    (refused 'uint256 -1 "out of range: expected an integer from 0 to 2^256-1" "an exact integer")
    (refused 'uint8 256 "out of range: expected an integer from 0 to 255" "an exact integer")
    (refused 'uint256 "12" "expected an exact integer" "a string of 2 characters")
    (refused 'uint256 1.0 "expected an exact integer" "a value of another kind")
    (refused 'address "0x12" "expected a string of 0x and 40 hex digits" "\"0x12\"")
    (refused 'address (string-append "0x5AAeb6053f3e94c9b9a09f33669435e7ef1beaed")
             "mixed case that is not the address's EIP-55 checksum"
             "\"0x5AAeb6053f3e94c9b9a09f33669435e7ef1beaed\"")
    (refused 'bool 1 "expected #t or #f" "an exact integer")
    (refused 'bytes4 #"abc" "expected a byte string of length 4" "a byte string of length 3")
    (refused 'bytes "0x00" "expected a byte string" "\"0x00\"")
    (refused 'string #"abc" "expected a string" "a byte string of length 3")
    (refused "uint8[]" 7 "expected a list" "an exact integer")
    (refused "uint8[2]" '(1) "expected a list of 2 values" "a list of 1 element")
    (refused 'S '(1) "expected a hash by field name or a list of 2 values" "a list of 1 element")
    (refused 'S 'null "expected a hash by field name or a list of 2 values" "null"))

  (define integer-reason
    "expected an integer, or a string of its decimal digits or of 0x and hex digits")

  (test-case "a JSON value that is not of its type is refused in JSON's words"
    (define (refused type v reason given)
      (jsexpr-refused (json-of type v #:types (hasheq 'S (list (hasheq 'name "a" 'type "uint8"))))
                      '(message x)
                      (string-append "jsexpr->typed-data: " reason)
                      (format "  type: ~a" type)
                      (string-append "  given: " given)
                      "  at: message, field x"))
    (for ([s (in-list '("" "-" "+1" "1_2" " 12" "12 " "1e3" "0x" "0XC" "-0x1" "x"))])
      (refused "uint256" s integer-reason (if (equal? s "0x") "\"0x\"" (describe s))))
    (refused "uint256" 1e18 integer-reason "a value of another kind")
    (refused "uint256" 'null integer-reason "null")
    (refused "uint256" #t integer-reason "a boolean")
    (refused "uint8" "256" "out of range: expected an integer from 0 to 255"
             "a string of 3 characters")
    (refused "uint8" -1 "out of range: expected an integer from 0 to 255" "an exact integer")
    (refused "address" 'null "expected a string of 0x and 40 hex digits" "null")
    (refused "address" (substring anvil-alice 2) "expected a string of 0x and 40 hex digits"
             "a string of 40 characters")
    (refused "bool" "false" "expected true or false" "a string of 5 characters")
    (refused "bool" 0 "expected true or false" "an exact integer")
    (refused "bytes4" "0x0102" "expected a string of 0x and 8 hex digits" "\"0x0102\"")
    (refused "bytes4" "abcd" "expected a string of 0x and 8 hex digits" "a string of 4 characters")
    (refused "bytes4" 1 "expected a string of 0x and 8 hex digits" "an exact integer")
    (refused "bytes" "0x102" "expected a string of 0x and an even number of hex digits" "\"0x102\"")
    (refused "bytes" "hi" "expected a string of 0x and an even number of hex digits"
             "a string of 2 characters")
    (refused "bytes" "0X01" "expected a string of 0x and an even number of hex digits"
             "a string of 4 characters")
    (refused "bytes" 'null "expected a string of 0x and an even number of hex digits" "null")
    (refused "string" 'null "expected a string" "null")
    (refused "string" 7 "expected a string" "an exact integer")
    (refused "uint8[]" 'null "expected an array" "null")
    (refused "uint8[2]" '(1 2 3) "expected an array of 2 elements" "a list of 3 elements")
    (refused "S" '(1) "expected an object" "a list of 1 element")
    (refused "S" #f "expected an object" "a boolean"))

  (test-case "a refusal below an array gives the index, and the path in the exception"
    (define types '((T [ps "P[][2]"]) (P [n uint8])))
    (check-refused (lambda ()
                     (typed-data types 'T (hasheq 'name "D") (hasheq 'ps '(((1) (2)) ((3) (300))))))
                   '(message ps 1 1 n)
                   "typed-data: out of range: expected an integer from 0 to 255"
                   "  type: uint8"
                   "  given: an exact integer"
                   "  at: message, field ps, index 1, index 1, field n"))

  (test-case "the message itself may not be absent"
    (jsexpr-refused (hash-set mail-json 'message 'null) '(message)
                    "jsexpr->typed-data: expected an object"
                    "  type: Mail"
                    "  given: null"
                    "  at: message"))

  (test-case "a value that contains itself is refused, not followed"
    (define types '((Node [value uint256] [next Node])))
    (define node (make-hasheq '((value . 1))))
    (hash-set! node 'next node)
    (match (call-bounded (lambda () (typed-data types 'Node (hasheq 'name "D") node)))
      [(list 'raised (? exn:fail:web3:typed-data? e))
       (check-equal? (exn-message e)
                     (string-append "typed-data: the value contains itself\n  type: Node\n"
                                    "  at: message, field next"))
       (check-equal? (path-of e) '(message next))]
      [other (fail (format "~e" other))])
    (define kids '((Node [kids (array Node)])))
    (define loop (make-hasheq))
    (hash-set! loop 'kids (list (hasheq 'kids '()) loop))
    (check-match (call-bounded (lambda () (hash-struct kids 'Node loop)))
                 (list 'raised (? exn:fail:web3:typed-data?)))
    (define leaf (hasheq 'value 1 'next #f))
    (check-pred bytes? (hash-struct '((Two [a Node] [b Node]) (Node [value uint256] [next Node]))
                                    'Two (list leaf leaf))))

  ;;;; refusals: declarations

  (define (types-refused types path reason . more)
    (apply check-refused (lambda () (encode-type types 'T)) path
           (string-append "encode-type: " reason) more))

  (define (json-types-refused types path reason . more)
    (apply jsexpr-refused
           (hasheq 'types types 'primaryType "T" 'domain (hasheq 'name "D") 'message (hasheq))
           path (string-append "jsexpr->typed-data: " reason) more))

  (test-case "a declaration of the wrong form is refused where it stands"
    (types-refused '((T) 7) '(types 1) "expected (name [field-name type] ...)"
                   "  given: an exact integer" "  at: types, index 1")
    (types-refused '((T . 7)) '(types 0) "expected (name [field-name type] ...)"
                   "  given: a value of another kind" "  at: types, index 0")
    (types-refused '((T [a . uint8])) '(types T 0) "expected [field-name type]"
                   "  given: a value of another kind" "  at: types, T, field 0")
    (types-refused '((T [a uint8] [b])) '(types T 1) "expected [field-name type]"
                   "  given: a list of 1 element" "  at: types, T, field 1")
    (types-refused '((T [a uint8]) ("T" [a uint8])) '(types 1) "not a struct type's name"
                   "  given: a string of 1 characters" "  at: types, index 1")
    (types-refused '((T [a uint8]) (T)) '(types T) "two struct types are named T" "  at: types, T")
    (types-refused '((T [a uint8] [b uint8] [a bool])) '(types T) "two fields are named a"
                   "  at: types, T")
    (json-types-refused '() '(types) "expected an object" "  given: an empty list" "  at: types")
    (json-types-refused (hasheq 'T "x") '(types T) "expected an array of fields"
                        "  given: a string of 1 characters" "  at: types, T")
    (for ([f (in-list (list (hasheq 'name "a") (hasheq 'type "uint8")
                            (json-field 'null "uint8") (json-field "a" 8)))])
      (json-types-refused (hasheq 'T (list f)) '(types T 0)
                          "expected an object with a name and a type, both strings"
                          "  given: a hash table" "  at: types, T, field 0")))

  (test-case "a name that could make two declarations hash alike is refused"
    (for ([name (in-list '(|| |a b| |1a| |a-b| |a,uint8 b| |a(uint8 b| |a.b| |é| |a:b|))])
      (check-exn (lambda (e) (and (exn:fail:web3:typed-data? e) (equal? (path-of e) '(types T 0))
                                  (string-prefix? (exn-message e) "encode-type: not a field name\n")))
                 (lambda () (encode-type `((T [,name uint8])) 'T)) (format "~s" name))
      (check-exn (lambda (e) (and (exn:fail:web3:typed-data? e) (equal? (path-of e) '(types T 0))
                                  (string-prefix? (exn-message e)
                                                  "jsexpr->typed-data: not a field name\n")))
                 (lambda ()
                   (jsexpr->typed-data
                    (hasheq 'types (hasheq 'T (list (json-field (symbol->string name) "uint8")))
                            'primaryType "T" 'domain (hasheq 'name "D") 'message (hasheq name 1))))
                 (format "~s" name)))
    (for ([name (in-list '(|| |a b| |1a| |a-b| |a,b| |a()| |T[]| |a.b| |é| |:a|))])
      (define e (raised (lambda () (encode-type `((T) (,name)) 'T))))
      (check-pred exn:fail:web3:typed-data? e (format "~s" name))
      (check-regexp-match #rx"^encode-type: not a struct type's name\n" (exn-message e))
      (define e/json
        (raised (lambda ()
                  (jsexpr->typed-data
                   (hasheq 'types (hasheq 'T '() name '()) 'primaryType "T"
                           'domain (hasheq 'name "D") 'message (hasheq))))))
      (check-pred exn:fail:web3:typed-data? e/json (format "~s" name))
      (check-equal? (path-of e/json) '(types))))

  (test-case "a struct type may not take the name of a built-in type, or of what looks like one"
    (for ([name (in-list '(address bool string bytes bytes32 bytes33 uint int uint7 uint256 int256
                                   function fixed ufixed fixed128x18))])
      (check-refused (lambda () (encode-type `((T) (,name)) 'T)) '(types 1)
                     (format "encode-type: ~a cannot name a struct type" name)
                     "  at: types, index 1")))

  (test-case "a type that is neither built in nor declared is refused"
    (define at "  at: types, T, field 0")
    (define path '(types T 0))
    (define (refused type reason . more)
      (apply types-refused `((T [a ,type])) path reason (append more (list at)))
      (when (string? type)
        (apply json-types-refused (hasheq 'T (list (json-field "a" type))) path reason
               (append more (list at)))))
    (refused "Nope" "no struct type Nope is declared")
    (refused 'Nope "no struct type Nope is declared")
    (refused "Nope[2][]" "no struct type Nope is declared")
    (refused '(array Nope) "no struct type Nope is declared")
    (refused "uint" "uint is not a type in EIP-712; write uint256")
    (refused "int[]" "int is not a type in EIP-712; write int256")
    (refused "EIP712Domain" "EIP712Domain is the domain's type only")
    (for ([type (in-list '("" "uint7" "bytes33" "function" "fixed128x18" "uint8[0]" "uint8[01]"
                              "uint8 []" "uint8[" "uint8]" "[]" "uint8[-1]" " uint8" "(uint8)"
                              "uint8[18446744073709551616]" "T b,uint8"))])
      (refused type "not a type" (string-append "  given: " (describe type))))
    (refused '(tuple uint8) "not a type" "  given: a list of 2 elements")
    (refused '(array uint8 0) "not a type" "  given: a list of 3 elements")
    (refused 7 "not a type" "  given: an exact integer"))

  (test-case "a declared domain has one or more of the EIP's five fields, with the EIP's types"
    (define (refused fields path reason . more)
      (apply types-refused `((T) (EIP712Domain ,@fields)) path reason more))
    (refused '() '(types EIP712Domain) "the domain has no fields" "  at: types, EIP712Domain")
    (refused '([name string] [chainId uint8]) '(types EIP712Domain 1)
             "the domain's chainId is uint256" "  at: types, EIP712Domain, field 1")
    (refused '([name string] [chain uint256]) '(types EIP712Domain 1)
             (string-append "not a field of EIP712Domain: its fields are name, version, chainId, "
                            "verifyingContract, salt")
             "  at: types, EIP712Domain, field 1")
    (refused '([name string] [name string]) '(types EIP712Domain) "two fields are named name"
             "  at: types, EIP712Domain"))

  ;;;; refusals: the document, the primary type and the domain

  (test-case "a document is an object with types, primaryType, domain and message"
    (jsexpr-refused (jsexpr->string mail-json) '()
                    "jsexpr->typed-data: expected an object"
                    (format "  given: ~a" (describe (jsexpr->string mail-json)))
                    "  at: the document")
    (jsexpr-refused (hash-remove (hash-remove mail-json 'primaryType) 'domain) '()
                    "jsexpr->typed-data: missing fields: primaryType, domain"
                    "  at: the document"))

  (test-case "the primary type is a declared struct other than the domain's"
    (jsexpr-refused (hash-set mail-json 'primaryType 'null) '(primaryType)
                    "jsexpr->typed-data: expected a string" "  given: null" "  at: primaryType")
    (jsexpr-refused (hash-set mail-json 'primaryType "Letter") '(primaryType)
                    "jsexpr->typed-data: no struct type Letter is declared" "  at: primaryType")
    (jsexpr-refused (hash-set mail-json 'primaryType "Mail[]") '(primaryType)
                    "jsexpr->typed-data: no such struct type is declared"
                    "  given: a string of 6 characters" "  at: primaryType")
    (jsexpr-refused (hash-set mail-json 'primaryType "EIP712Domain") '(primaryType)
                    "jsexpr->typed-data: EIP712Domain is the domain's type only"
                    "  at: primaryType")
    (check-refused (lambda () (typed-data mail-types 'uint256 mail-domain mail-message))
                   '(primaryType)
                   "typed-data: no struct type uint256 is declared" "  at: primaryType")
    (check-refused (lambda () (encode-type mail-types 'Letter)) '(name)
                   "encode-type: no struct type Letter is declared" "  at: name")
    (check-refused (lambda () (hash-struct mail-types 'EIP712Domain mail-domain)) '(name)
                   "hash-struct: no struct type EIP712Domain is declared" "  at: name"))

  (test-case "a domain has its declared fields, or some of the EIP's five"
    (define fields "  fields: name, version, chainId, verifyingContract, salt")
    (check-refused (lambda () (typed-data mail-types 'Mail (hasheq 'name "x" 'chain-id 1)
                                          mail-message))
                   '(domain)
                   "typed-data: 1 key that is not a field name"
                   "  type: EIP712Domain" fields "  at: domain")
    (check-refused (lambda () (typed-data mail-types 'Mail (hasheq 'name "x" 'chain 1)
                                          mail-message))
                   '(domain)
                   "typed-data: unknown field: chain" "  type: EIP712Domain" fields "  at: domain")
    (check-refused (lambda () (typed-data mail-types 'Mail (hasheq) mail-message)) '(domain)
                   "typed-data: the domain has no fields" "  at: domain")
    (check-refused (lambda () (typed-data mail-types 'Mail '("Ether Mail") mail-message)) '(domain)
                   "typed-data: expected a hash by field name"
                   "  type: EIP712Domain" "  given: a list of 1 element" "  at: domain")
    (check-refused (lambda () (typed-data mail-types 'Mail (hasheq 'salt #"short") mail-message))
                   '(domain salt)
                   "typed-data: expected a byte string of length 32" "  type: bytes32"
                   "  given: a byte string of length 5" "  at: domain, field salt")
    (jsexpr-refused (hash-update mail-json 'domain (lambda (d) (hash-remove d 'version)))
                    '(domain)
                    "jsexpr->typed-data: missing field: version" "  type: EIP712Domain"
                    "  fields: name, version, chainId, verifyingContract" "  at: domain")
    (jsexpr-refused (hash-update mail-json 'domain
                                 (lambda (d) (hash-set d 'salt (filled-hash #\1))))
                    '(domain)
                    "jsexpr->typed-data: unknown field: salt" "  type: EIP712Domain"
                    "  fields: name, version, chainId, verifyingContract" "  at: domain"))

  (test-case "checks run: the document, its types, its primary type, its domain, its message"
    (define wrong
      (hasheq 'types (hasheq 'B (list (json-field "x" "Nope")) 'A (list (json-field "y" "uint8")
                                                                        (json-field "y" "uint")))
              'primaryType "C" 'domain (hasheq) 'message 'null))
    (define (fix j) ; each step repairs what the last refusal was about
      (list j
            (hash-set j 'types (hasheq 'B (list (json-field "x" "Nope"))
                                       'A (list (json-field "y" "uint8") (json-field "y" "uint8"))))
            (hash-set j 'types (hasheq 'B (list (json-field "x" "Nope"))))
            (hash-set j 'types (hasheq 'B (list (json-field "x" "uint8"))))
            (hash-set* j 'types (hasheq 'B (list (json-field "x" "uint8"))) 'primaryType "B")
            (hash-set* j 'types (hasheq 'B (list (json-field "x" "uint8"))) 'primaryType "B"
                       'domain (hasheq 'name "D"))))
    (check-equal? (for/list ([j (in-list (fix wrong))])
                    (path-of (raised (lambda () (jsexpr->typed-data j)))))
                  '((types A 1) (types A) (types B 0) (primaryType) (domain) (message)))
    (define types '((T [a uint8] [b S] [c uint8]) (S [d uint8])))
    (define (path-with a b c)
      (path-of (raised (lambda () (typed-data types 'T (hasheq 'name "D") (list a b c))))))
    (check-equal? (path-with -1 (hasheq) -1) '(message a))
    (check-equal? (path-with 1 (hasheq 'e -1) -1) '(message b))
    (check-equal? (path-with 1 '(-1) -1) '(message b d))
    (check-equal? (path-with 1 '(1) -1) '(message c)))

  ;;;; refusals: what they show

  (test-case "no refusal shows what was given, unless it is 0x and at most 40 hex digits"
    (for ([v (in-list (list marker marker-hex (string-append "0x" marker-hex) marker-integer
                            (number->string marker-integer) (list marker) (hasheq 'k marker)
                            (hash marker-hex 1) (string->symbol marker-hex)))])
      (for ([type (in-list '(uint8 address bool bytes4 bytes string "uint8[]" "uint8[2]" S))])
        (define e (raised (lambda ()
                            (typed-data `((T [x ,type]) (S [a uint8])) 'T (hasheq 'name "D")
                                        (list v)))))
        (when e
          (check-pred exn:fail:web3:typed-data? e)
          (check-no-leak (exn-message e) (format "~a" type))
          (check-no-leak (format "~s" (path-of e)) (format "~a" type)))))
    (for ([thunk (in-list
                  (list (lambda () (encode-type `((,(string->symbol marker-hex))) 'T))
                        (lambda () (encode-type `((T [,(string->symbol marker-hex) uint8])) 'T))
                        (lambda () (encode-type `((T [a ,marker-hex])) 'T))
                        (lambda () (encode-type '((T)) (string->symbol marker-hex)))
                        (lambda () (jsexpr->typed-data (hash-set mail-json 'primaryType marker-hex)))
                        (lambda () (jsexpr->typed-data marker-hex))))])
      (check-no-leak (exn-message (raised thunk)))))

  (test-case "a refusal of a huge document is short: at most 200 characters a line, six lines"
    (define long (make-string 100000 #\a))
    (define many (for/list ([i (in-range 5000)]) (json-field (format "f~a" i) "uint8")))
    (define (chain depth)
      (for/fold ([m (hasheq 'n "x" 'k '())]) ([_ (in-range depth)]) (hasheq 'n 1 'k (list m))))
    (define node (hasheq 'N (list (json-field "n" "uint8") (json-field "k" "N[]"))))
    (define (document types primary message)
      (hasheq 'types types 'primaryType primary 'domain (hasheq 'name "D") 'message message))
    (for ([j (in-list
              (list (document (hasheq 'T many) "T" (hasheq))
                    (document (hasheq 'T many) "T" (for/hasheq ([i (in-range 5000)])
                                                     (values (string->symbol (format "g~a" i)) 1)))
                    (document node "N" (chain 2000))
                    (document (hasheq 'T '()) long (hasheq))
                    (document (hasheq 'T (list (json-field "a" long))) "T" (hasheq 'a 1))
                    (document (hasheq (string->symbol long) (list (json-field "a" "uint8")))
                              long (hasheq))
                    (document (hasheq 'T (list (json-field long "uint8"))) "T" (hasheq))
                    long))])
      (define e (raised (lambda () (jsexpr->typed-data j))))
      (check-pred exn:fail:web3:typed-data? e)
      (define lines (string-split (exn-message e) "\n"))
      (check-true (<= (length lines) 6))
      (for ([line (in-list lines)])
        (check-true (<= (string-length line) 200) line)))
    (define deep (raised (lambda () (jsexpr->typed-data (document node "N" (chain 2000))))))
    (check-equal? (length (path-of deep)) 4002)
    (check-regexp-match #rx"\n  at: message, field k, index 0, .* [.][.][.] .*, index 0, field n$"
                        (exn-message deep)))

  (test-case "a string of millions of digits is refused by its length, not converted first"
    (for ([digits (in-list (list (make-string 4000000 #\7)
                                 (string-append "0x" (make-string 4000000 #\f))))])
      (define j (json-of "uint256" digits))
      (check-true (< (cpu-milliseconds
                      (lambda ()
                        (jsexpr-refused j '(message x)
                                        (string-append "jsexpr->typed-data: " integer-reason)
                                        "  type: uint256"
                                        (string-append "  given: " (describe digits))
                                        "  at: message, field x")))
                     2000))))

  (test-case "any damage to a document gives a value or exn:fail:web3:typed-data, nothing else"
    (define prng (seeded 7 1 2 0 0 7))
    (define junk
      (list 'null #t #f 0 -1 1.5 +inf.0 (expt 2 300) "" "0x" "0xzz" "T" "Mail" "uint256[" "[]"
            '() '(1) (list (hasheq)) (hasheq) (hasheq 'name "x") (hasheq 'name 1 'type "uint8")))
    (define (damage j)
      (match j
        [_ #:when (zero? (random 12 prng)) (pick prng junk)]
        [(? hash?)
         #:when (positive? (hash-count j))
         (define key (pick prng (sort (hash-keys j) symbol<?)))
         (match (random 8 prng)
           [0 (hash-remove j key)]
           [1 (hash-set j 'extra (pick prng junk))]
           [_ (hash-update j key damage)])]
        [(cons _ _)
         (define i (random (length j) prng))
         (match (random 6 prng)
           [0 (append j (list (list-ref j i)))]
           [1 (append (take j i) (drop j (add1 i)))]
           [_ (list-set j i (damage (list-ref j i)))])]
        [_ (pick prng junk)]))
    (define documents
      (for/list ([row (in-list vector-rows)]) (string->jsexpr (vector-row-json row))))
    (define-values (read refused)
      (for/fold ([read 0] [refused 0]) ([_ (in-range 4000)])
        (define j (damage (pick prng documents)))
        (match (raised-or-value (lambda () (jsexpr->typed-data j)))
          [(? typed-data? td)
           (check-equal? (jsexpr->typed-data (typed-data->jsexpr td)) td)
           (check-equal? (bytes-length (hash-typed-data td)) 32)
           (values (add1 read) refused)]
          [(? exn:fail:web3:typed-data? e)
           (check-regexp-match #rx"^jsexpr->typed-data: " (exn-message e))
           (check-true (list? (path-of e)))
           (values read (add1 refused))]
          [other (fail (format "~e from ~s" other j)) (values read refused)])))
    (check-true (> read 100) (format "~a read" read))
    (check-true (> refused 1000) (format "~a refused" refused)))

  ;;;; contracts

  (test-case "an argument of the wrong kind is the caller's, and is described, not shown"
    (define (refused thunk . lines)
      (define e (raised thunk))
      (check-pred exn:fail:contract:blame? e (first lines))
      (check-equal? (take (string-split (exn-message e) "\n") (length lines)) lines)
      (check-no-leak (exn-message e)))
    (define secret (hasheq 'k marker))
    (refused (lambda () (hash-typed-data secret))
             "hash-typed-data: not typed data: a hash, which jsexpr->typed-data reads"
             "  argument: 1st" "  given: a hash table")
    (refused (lambda () (typed-data->jsexpr marker))
             "typed-data->jsexpr: not typed data: not a typed-data value"
             "  argument: 1st" "  given: a byte string of length 32")
    (refused (lambda () (typed-data secret 'T secret secret))
             "typed-data: not a list of struct types: not a list"
             "  argument: 1st" "  given: a hash table")
    (refused (lambda () (typed-data '() marker-hex secret secret))
             "typed-data: not a struct type's name: not a symbol"
             "  argument: 2nd" "  given: a string of 64 characters")
    (refused (lambda () (typed-data '((T)) 'T marker '()))
             "typed-data: not a struct's value: neither a hash nor a list"
             "  argument: 3rd" "  given: a byte string of length 32")
    (refused (lambda () (hash-struct '((T)) 'T marker-integer))
             "hash-struct: not a struct's value: neither a hash nor a list"
             "  argument: 3rd" "  given: an exact integer")
    (for ([thunk (in-list (list (lambda () (typed-data marker-hex))
                                (lambda () (typed-data '((T)) 'T secret '() marker-hex))
                                (lambda () (jsexpr->typed-data secret marker))
                                (lambda () (hash-typed-data (permit) #:note marker-hex))))])
      (define e (raised thunk))
      (check-pred exn:fail:contract:blame? e)
      (check-no-leak (exn-message e)))
    (check-blames-here (encode-type mail-types "Mail"))
    (check-blames-here (typed-data-message mail-json))
    (check-blames-here (typed-data-types mail-json))
    (check-blames-here (typed-data-domain mail-json))
    (check-blames-here (typed-data-primary-type mail-json))
    (check-blames-here (typed-data-domain-separator mail-json)))

  ;;;; cost

  (test-case "time grows with the size of the message, not with its square"
    (define types '((Batch [orders (array Order)]) (Order [n uint256] [next Order])))
    (define (wide n)
      (hasheq 'orders (for/list ([i (in-range n)]) (hasheq 'n i 'next #f))))
    (define (deep n)
      (hasheq 'orders (list (for/fold ([o #f]) ([i (in-range n)]) (hasheq 'n i 'next o)))))
    (define (time-of message)
      (for/fold ([least +inf.0]) ([_ (in-range 3)])
        (collect-garbage)
        (min least
             (cpu-milliseconds
              (lambda ()
                (define td (typed-data types 'Batch (hasheq 'name "D") message))
                (hash-typed-data td)
                (jsexpr->typed-data (typed-data->jsexpr td)))))))
    (for ([shape (in-list (list wide deep))])
      (time-of (shape 500))
      (define small (max 5 (time-of (shape 2000))))
      (check-true (< (time-of (shape 16000)) (* 24 small)) (format "~a" (object-name shape)))))

  ;;;; the module

  (test-case "web3/typed-data needs no network, JSON, libsecp256k1 or node modules"
    (define names (filter values (map module-name (import-closure 'web3/typed-data))))
    (check-equal? (filter (lambda (n) (member (collection n) '("net" "json" "libsecp256k1"))) names)
                  '())
    (define own (filter (lambda (n) (equal? (collection n) "web3")) names))
    (check-not-false (member "web3/typed-data" own))
    (check-equal? (remove* '("web3/typed-data" "web3/abi/type" "web3/address" "web3/private/address"
                                               "web3/private/argument" "web3/private/equality"
                                               "web3/private/exn" "web3/private/field-contracts"
                                               "web3/private/hex" "web3/private/signature"
                                               "web3/private/signer" "web3/private/struct-types"
                                               "web3/private/who")
                           own)
                  '()))

  (test-case "web3/typed-data exports these names, and web3 all of them"
    (define names (exported-names 'web3/typed-data))
    (define (exn-name? n) (regexp-match? #rx"^(struct:)?exn:" (symbol->string n)))
    (check-equal? (sort (filter-not exn-name? names) symbol<?)
                  '(encode-type hash-struct hash-typed-data jsexpr->typed-data typed-data
                                typed-data->jsexpr typed-data-domain typed-data-domain-separator
                                typed-data-message typed-data-primary-type typed-data-types
                                typed-data?))
    (define all (exported-names 'web3))
    (for ([name (in-list names)])
      (check-not-false (memq name all) (format "~a" name))))

  (test-case "a refusal is an exn:fail:web3 of its own kind"
    (define e (raised (lambda () (jsexpr->typed-data 1))))
    (check-pred exn:fail:web3:typed-data? e)
    (check-pred exn:fail:web3? e)
    (check-false (exn:fail:web3:abi? e)))

  (test-case "the internal reader refuses under its caller's name, and takes what the public one does"
    (check-refused (lambda () (jsexpr->typed-data/who 'sign-it 1)) '()
                   "sign-it: expected an object" "  given: an exact integer" "  at: the document")
    (check-equal? (jsexpr->typed-data/who 'sign-it mail-json) (mail))))
