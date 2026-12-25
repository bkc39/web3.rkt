#lang racket/base

;; EIP-712 typed data (#19): what is refused, in which words and in which order, and what a refusal
;; shows.  No node.

(module+ test
  (require (only-in json jsexpr->string string->jsexpr)
           racket/list
           racket/match
           racket/string
           rackunit
           web3
           "bounded.rkt"
           "helpers/secrets.rkt"
           "helpers/typed-data.rkt"
           "util.rkt")

  (define (json-field name type) (hasheq 'name name 'type type))
  (define (path-of e) (exn:fail:web3:typed-data-path e))

  ;; private/argument.rkt's words for a string
  (define (describe s)
    (format "a string of ~a characters~a" (string-length s)
            (if (equal? s (string-trim s)) "" ", with leading or trailing whitespace")))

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
    (define hole (make-placeholder #f))
    (placeholder-set! hole (list hole))
    (match (call-bounded (lambda ()
                           (typed-data '((T [x T])) 'T (hasheq 'name "D") (make-reader-graph hole))))
      [(list 'raised (? exn:fail:web3:typed-data? e))
       (check-equal? (exn-message e)
                     (string-append "typed-data: the value contains itself\n  type: T\n"
                                    "  at: message, field x"))
       (check-equal? (path-of e) '(message x))]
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

  (test-case "a wrong value in the domain is refused before a wrong message"
    (check-refused (lambda ()
                     (typed-data '((T [x uint8])) 'T (hasheq 'name 7) (hasheq 'x 300)))
                   '(domain name)
                   "typed-data: expected a string" "  type: string" "  given: an exact integer"
                   "  at: domain, field name"))

  (test-case "an integer's string is out of range up to 78 digits or 64 hex digits, unread beyond"
    (define out-of-range "out of range: expected an integer from 0 to 255")
    (for ([row (in-list (list (list (make-string 78 #\9) out-of-range)
                              (list (make-string 79 #\9) integer-reason)
                              (list (string-append "0x" (make-string 64 #\f)) out-of-range)
                              (list (string-append "0x1" (make-string 64 #\f)) integer-reason)))])
      (match-define (list s reason) row)
      (jsexpr-refused (json-of "uint8" s) '(message x)
                      (string-append "jsexpr->typed-data: " reason)
                      "  type: uint8"
                      (string-append "  given: " (describe s))
                      "  at: message, field x")))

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

  ;; Converting the digits is the yardstick, on any machine.  What is ruled out is any walk over
  ;; them: converting takes longer than that, and string-trim took about as long on Racket 8.8,
  ;; which is why the words expected are made outside what is timed.
  (test-case "a string of a million digits is refused without reading them"
    (for ([digits (in-list (list (make-string 1000000 #\7) (make-string 1000000 #\f)))]
          [radix (in-list '(10 16))]
          [prefix (in-list '("" "0x"))])
      (define text (string-append prefix digits))
      (define j (json-of "uint256" text))
      (define given (string-append "  given: " (describe text)))
      (define converting (cpu-milliseconds (lambda () (string->number digits radix))))
      (define refusing
        (least-cpu-milliseconds
         (lambda ()
           (jsexpr-refused j '(message x)
                           (string-append "jsexpr->typed-data: " integer-reason)
                           "  type: uint256"
                           given
                           "  at: message, field x"))))
      (check-true (< (* 20 refusing) converting)
                  (format "refusing ~a ms, converting ~a ms" refusing converting))))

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
    (check-true (> refused 1000) (format "~a refused" refused))))
