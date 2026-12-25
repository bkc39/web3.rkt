#lang racket/base

;; EIP-712 typed data (#19): the hashes against the EIP's example, eth-account and the round trip
;; to JSON.  What is refused is typed-data-refusals.rkt's.  No node.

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

  (test-case "two primary types with the same fields and message give unequal values and digests"
    (define-values (a b)
      (apply values
             (for/list ([primary (in-list '(A B))])
               (typed-data '((A [x uint8]) (B [x uint8])) primary (hasheq 'name "D") '(1)))))
    (check-equal? (typed-data-message a) (typed-data-message b))
    (check-not-equal? a b)
    (check-not-equal? (hash-typed-data a) (hash-typed-data b)))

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

  (test-case "leading zeros do not count towards an integer's digits"
    (define zeros (make-string 100 #\0))
    (define (padded sign n)
      (string-append sign zeros (number->string n)))
    (define (padded-hex n)
      (string-append "0x" zeros (number->string n 16)))
    (check-equal? (read-as "uint256" (padded "" max-word)) max-word)
    (check-equal? (read-as "uint256" (padded-hex max-word)) max-word)
    (define end (expt 2 255))
    (check-equal? (read-as "int256" (padded "" (sub1 end))) (sub1 end))
    (check-equal? (read-as "int256" (padded-hex (sub1 end))) (sub1 end))
    (check-equal? (read-as "int256" (padded "-" end)) (- end)))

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
    (check-equal? (remove* '("web3/typed-data" "web3/abi/type" "web3/address" "web3/private/abi-word"
                                               "web3/private/address"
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
