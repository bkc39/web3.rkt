#lang racket/base

;; web3/typed-data at the edges of its grammar: names and types that nearly read, and input made to
;; be slow.  No node.

(module+ test
  (require (only-in racket/list make-list)
           (only-in racket/string string-append* string-prefix? string-split)
           rackunit
           web3
           (only-in "bounded.rkt" cpu-milliseconds)
           (only-in "util.rkt" raised))

  (define (field name type) (hasheq 'name name 'type type))

  (define (document types message #:primary [primary "T"] #:domain [domain (hasheq 'name "D")])
    (hasheq 'types types 'primaryType primary 'domain domain 'message message))

  (define (one type value)
    (document (hasheq 'T (list (field "x" type))) (hasheq 'x value)))

  (define (check-refused thunk path . lines)
    (define e (raised thunk))
    (check-pred exn:fail:web3:typed-data? e (format "~s" lines))
    (check-equal? (string-split (exn-message e) "\n") lines)
    (check-equal? (exn:fail:web3:typed-data-path e) path))

  (test-case "of what is wrong with a type, the alias is said first, then the form, then the name"
    (define at "  at: types, T, field 0")
    (define (refused type . lines)
      (apply check-refused (lambda () (encode-type `((T [a ,type])) 'T)) '(types T 0)
             (append lines (list at))))
    (refused "uint[0]" "encode-type: uint is not a type in EIP-712; write uint256")
    (refused "Nope[0]" "encode-type: not a type" "  given: a string of 7 characters")
    (refused "EIP712Domain[0]" "encode-type: not a type" "  given: a string of 15 characters")
    (refused "EIP712Domain[]" "encode-type: EIP712Domain is the domain's type only")
    (refused '(array (array uint)) "encode-type: uint is not a type in EIP-712; write uint256")
    (refused '|uint8[]| "encode-type: not a type" "  given: a symbol")
    (for ([type (in-list '("uint8[2]x" "uint8[[2]]" "a[b]c[2]" "uint8[2\n]" "uint8\n" "uint08"))])
      (check-true (string-prefix? (exn-message (raised (lambda () (encode-type `((T [a ,type])) 'T))))
                                  "encode-type: not a type\n")
                  type)))

  (test-case "an array's size goes up to 2^64-1"
    (check-equal? (encode-type '((T [a "uint8[18446744073709551615]"])) 'T)
                  "T(uint8[18446744073709551615] a)"))

  (test-case "a name past 63 characters, which could be a secret, is not in the reason"
    (define (long prefix) (string->symbol (string-append prefix (make-string 64 #\1))))
    (check-refused (lambda () (encode-type `((T) (,(long "uint"))) 'T)) '(types 1)
                   "encode-type: a built-in type cannot name a struct type"
                   "  at: types, index 1")
    (check-refused (lambda () (encode-type `((T [a ,(long "S")])) 'T)) '(types T 0)
                   "encode-type: no such struct type is declared"
                   "  at: types, T, field 0")
    (check-refused (lambda () (encode-type '((T)) (long "S"))) '(name)
                   "encode-type: no such struct type is declared"
                   "  given: a symbol"
                   "  at: name"))

  (test-case "a symbol that is not interned names nothing, and neither does a key that is no symbol"
    (define other (string->uninterned-symbol "T"))
    (check-refused (lambda () (encode-type `((,other)) 'T)) '(types 0)
                   "encode-type: not a struct type's name" "  given: a symbol" "  at: types, index 0")
    (check-refused (lambda () (encode-type `((T [,other uint8])) 'T)) '(types T 0)
                   "encode-type: not a field name" "  given: a symbol" "  at: types, T, field 0")
    (check-refused (lambda () (jsexpr->typed-data (document (hash "T" '() 'T '()) (hasheq))))
                   '(types)
                   "jsexpr->typed-data: not a struct type's name"
                   "  given: a string of 1 characters"
                   "  at: types"))

  (test-case "two structs of one name are refused before what follows them is read"
    (check-refused (lambda () (encode-type '((T) (T) 7) 'T)) '(types T)
                   "encode-type: two struct types are named T" "  at: types, T"))

  (test-case "a JSON domain that is not an object is refused, declared or not"
    (for ([types (in-list (list (hasheq 'T '())
                                (hasheq 'T '() 'EIP712Domain (list (field "name" "string")))))]
          #:when #t
          [domain (in-list (list 'null '("D")))]
          [given (in-list '("null" "a list of 1 element"))])
      (check-refused (lambda () (jsexpr->typed-data (document types (hasheq) #:domain domain)))
                     '(domain)
                     "jsexpr->typed-data: expected an object"
                     "  type: EIP712Domain"
                     (string-append "  given: " given)
                     "  at: domain")))

  (test-case "a type with millions of digits is refused without converting them"
    (define digits (make-string 2000000 #\7))
    (for ([type (in-list (list (string-append "uint" digits)
                               (string-append "bytes" digits)
                               (string-append "uint8[" digits "]")))])
      (check-true (< (cpu-milliseconds
                      (lambda ()
                        (check-pred exn:fail:web3:typed-data?
                                    (raised (lambda () (jsexpr->typed-data (one type 1)))))))
                     3000))))

  (test-case "time grows with the depth of an array's type, not with its square"
    (define (time-of n)
      (define type (string-append "uint8" (string-append* (make-list n "[]"))))
      (for/fold ([least +inf.0]) ([_ (in-range 3)])
        (min least (cpu-milliseconds (lambda () (jsexpr->typed-data (one type '())))))))
    (time-of 1000)
    (define small (max 5 (time-of 5000)))
    (check-true (< (time-of 40000) (* 24 small)))))
