#lang racket/base

;; web3/typed-data at the edges of its grammar: names and types that nearly read, and input made to
;; be slow.  No node.

(module+ test
  (require (only-in racket/list first make-list second)
           (only-in racket/match match match-define)
           (only-in racket/string string-append* string-prefix? string-split)
           rackunit
           web3
           (only-in "bounded.rkt" call-bounded cpu-milliseconds least-cpu-milliseconds)
           (only-in "helpers/typed-data.rkt" check-refused)
           (only-in "util.rkt" raised word))

  (define (field name type) (hasheq 'name name 'type type))

  (define (document types message #:primary [primary "T"] #:domain [domain (hasheq 'name "D")])
    (hasheq 'types types 'primaryType primary 'domain domain 'message message))

  ;; At load 60 a second of CPU can be four on the clock.
  (define (bounded thunk)
    (match (call-bounded thunk #:seconds 20 #:megabytes 1024)
      [(list 'ok v) v]
      [(list 'raised e) (raise e)]
      [end (error 'bounded "~a" end)]))

  (define (one type value)
    (document (hasheq 'T (list (field "x" type))) (hasheq 'x value)))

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

  (test-case "a type is said to be a symbol that is not interned, not read as the name it prints"
    (for ([type (in-list '("S" "uint8"))])
      (check-refused (lambda () (encode-type `((T [a ,(string->uninterned-symbol type)]) (S)) 'T))
                     '(types T 0)
                     "encode-type: not a type" "  given: a symbol" "  at: types, T, field 0")))

  (test-case "a type that contains itself is refused, not followed"
    (define (looped . size)
      (define hole (make-placeholder #f))
      (placeholder-set! hole (list* 'array hole size))
      (make-reader-graph hole))
    (for ([type (in-list (list (looped) (looped 2) (list 'array (looped))))])
      (check-refused (lambda () (bounded (lambda () (encode-type `((T [n uint8] [a ,type])) 'T))))
                     '(types T 1)
                     "encode-type: the type contains itself" "  at: types, T, field 1"))
    (define shared '(array uint8))
    (check-equal? (encode-type `((T [a ,shared] [b (array ,shared)])) 'T) "T(uint8[] a,uint8[][] b)"))

  (test-case "the domain's fields are held to be distinct before they are held to the EIP's"
    (check-refused (lambda () (encode-type '((T) (EIP712Domain [zz string] [zz string])) 'T))
                   '(types EIP712Domain)
                   "encode-type: two fields are named zz" "  at: types, EIP712Domain"))

  (test-case "a line of 200 characters is whole, and one of 201 keeps its first 97 and last 98"
    (define start "encode-type: two struct types are named ")
    (define (name-for width)
      (build-string (- width (string-length start))
                    (lambda (i) (string-ref "abcdefghijklmnopqrstuvwxyz0123456789_" (modulo i 37)))))
    (define (first-line name)
      (car (string-split (exn-message (raised (lambda ()
                                                (define s (string->symbol name))
                                                (encode-type `((,s) (,s)) 'T))))
                         "\n")))
    (check-equal? (first-line (name-for 200)) (string-append start (name-for 200)))
    (define whole (string-append start (name-for 201)))
    (check-equal? (first-line (name-for 201))
                  (string-append (substring whole 0 97) " ... " (substring whole 103))))

  (test-case "a name asked for and not declared is said up to 63 characters"
    (define (name n) (string->symbol (make-string n #\S)))
    (check-refused (lambda () (encode-type '((T)) (name 63))) '(name)
                   (format "encode-type: no struct type ~a is declared" (name 63))
                   "  at: name")
    (check-refused (lambda () (encode-type '((T)) (name 64))) '(name)
                   "encode-type: no such struct type is declared"
                   "  given: a symbol"
                   "  at: name")
    (check-refused (lambda () (encode-type `((T [a ,(name 63)])) 'T)) '(types T 0)
                   (format "encode-type: no struct type ~a is declared" (name 63))
                   "  at: types, T, field 0")
    (check-refused (lambda () (encode-type `((T [a ,(name 64)])) 'T)) '(types T 0)
                   "encode-type: no such struct type is declared"
                   "  at: types, T, field 0"))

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

  ;; Converting the digits is the yardstick, on any machine.  What is ruled out is any walk over
  ;; them: converting takes longer than that, and a pattern matched against each of them took
  ;; about as long on Racket 8.8.
  (test-case "a type with a million digits is refused without reading them"
    (define digits (make-string 1000000 #\7))
    (define converting (cpu-milliseconds (lambda () (string->number digits))))
    (for ([type (in-list (list (string-append "uint" digits)
                               (string-append "bytes" digits)
                               (string-append "uint8[" digits "]")))])
      (define refusing
        (least-cpu-milliseconds
         (lambda ()
           (check-pred exn:fail:web3:typed-data?
                       (raised (lambda () (jsexpr->typed-data (one type 1))))))))
      (check-true (< (* 20 refusing) converting)
                  (format "refusing ~a ms, converting ~a ms" refusing converting))))

  (test-case "a size of more than 20 digits makes the string no type, whatever it names"
    (for* ([name (in-list '("uint" "int" "uint8" "bool" "Nope"))]
           [type (in-value (string-append name "[" (make-string 21 #\1) "]"))])
      (check-refused (lambda () (jsexpr->typed-data (one type '())))
                     '(types T 0)
                     "jsexpr->typed-data: not a type"
                     (format "  given: a string of ~a characters" (string-length type))
                     "  at: types, T, field 0")))

  (test-case "time grows with the depth of an array's type, not with its square"
    (define (time-of n)
      (define type (string-append "uint8" (string-append* (make-list n "[]"))))
      (for/fold ([least +inf.0]) ([_ (in-range 3)])
        (min least (cpu-milliseconds (lambda () (jsexpr->typed-data (one type '())))))))
    (time-of 1000)
    (define small (max 5 (time-of 5000)))
    (check-true (< (time-of 40000) (* 24 small))))

  ;;;; cost: struct types that refer to each other

  (define limit 1048576)

  (define (nth i) (string->symbol (format "S~a" i)))

  ;; n struct types, each with a field of the next one's type.
  (define (chain n)
    (for/list ([i (in-range n)])
      (list (nth i) (list 'x (if (= (add1 i) n) 'uint8 (nth (add1 i)))))))

  ;; T, which refers to n struct types that each refer to it.
  (define (star n)
    (cons (cons 'T (for/list ([i (in-range n)]) (list (string->symbol (format "f~a" i)) (nth i))))
          (for/list ([i (in-range n)]) (list (nth i) '(x T)))))

  (define (types->jsexpr types)
    (for/hasheq ([declaration (in-list types)])
      (match-define (cons name fields) declaration)
      (values name (for/list ([f (in-list fields)])
                     (field (symbol->string (first f)) (symbol->string (second f)))))))

  (define (total-length types)
    (for/sum ([declaration (in-list types)])
      (string-length (encode-type types (car declaration)))))

  (define (check-over-limit who thunk)
    (check-refused (lambda () (bounded thunk)) '(types)
                   (format "~a: the type strings have more than 1048576 characters in all" who)
                   "  at: types"))

  (test-case "struct types whose strings are too long in all are refused before the domain is read"
    (for ([types (in-list (list (chain 2000) (star 2000)))])
      (define primary (car (first types)))
      (check-over-limit 'jsexpr->typed-data
                        (lambda ()
                          (jsexpr->typed-data
                           (document (types->jsexpr types) 'null
                                     #:primary (symbol->string primary) #:domain 'null))))
      (check-over-limit 'typed-data (lambda () (typed-data types primary '() '())))
      (check-over-limit 'hash-struct (lambda () (hash-struct types primary '())))))

  (test-case "types too long in all and wrong in another way are refused for the other"
    (check-refused (lambda () (typed-data (append (chain 2000) '((T [a Nope]))) 'S0 '() '()))
                   '(types T 0)
                   "typed-data: no struct type Nope is declared" "  at: types, T, field 0")
    (check-refused (lambda () (typed-data (chain 2000) 'Nope '() '())) '(primaryType)
                   "typed-data: no struct type Nope is declared" "  at: primaryType")
    (check-refused (lambda () (hash-struct (chain 2000) 'Nope '())) '(name)
                   "hash-struct: no struct type Nope is declared" "  at: name"))

  (test-case "a chain of 20,000 struct types is refused without walking from each of them"
    (define types (types->jsexpr (chain 20000)))
    (check-over-limit 'jsexpr->typed-data
                      (lambda ()
                        (jsexpr->typed-data (document types (hasheq) #:primary "S0")))))

  (test-case "the type strings may have 1048576 characters in all, and not one more"
    (define (types-of n)
      `((T [s S] [,(string->symbol (make-string n #\a)) uint8])
        (S [,(string->symbol (make-string 300000 #\b)) uint16])))
    (define spare (- limit (total-length (types-of 1))))
    (define exact (types-of (add1 spare)))
    (check-equal? (total-length exact) limit)
    (define (type-hash name)
      (keccak256 (string->bytes/utf-8 (encode-type exact name))))
    (define expected
      (keccak256 (bytes-append (type-hash 'T)
                               (keccak256 (bytes-append (type-hash 'S) (word 7)))
                               (word 8))))
    (check-equal? (hash-struct exact 'T '((7) 8)) expected)
    (define td (typed-data exact 'T (hasheq 'name "D") '((7) 8)))
    (check-equal? (hash-typed-data td)
                  (keccak256 (bytes-append #"\x19\x01" (typed-data-domain-separator td) expected)))
    (define over (types-of (+ 2 spare)))
    (check-over-limit 'hash-struct (lambda () (hash-struct over 'T '((7) 8))))
    (check-over-limit 'typed-data
                      (lambda () (typed-data over 'T (hasheq 'name "D") '((7) 8))))
    (define (with-domain types)
      (cons '(EIP712Domain [name string]) types))
    (check-equal? (hash-typed-data
                   (typed-data (with-domain exact) 'T (hasheq 'name "D") '((7) 8)))
                  (hash-typed-data td))
    (check-over-limit 'typed-data
                      (lambda ()
                        (typed-data (with-domain over) 'T (hasheq 'name "D") '((7) 8)))))

  (test-case "encode-type has no limit"
    (define types (chain 2000))
    (define (declaration name)
      (match-define (list (list _ type)) (cdr (assq name types)))
      (format "~a(~a x)" name type))
    (check-equal? (encode-type types 'S0)
                  (string-append* (map declaration
                                       (cons 'S0 (sort (remq 'S0 (map car types)) symbol<?))))))

  (test-case "struct types that the primary type does not reach do not count, and are kept"
    (define domain (hasheq 'name "D"))
    (define small '((T [a U]) (U [b uint8])))
    (define (beside n)
      (bounded (lambda () (typed-data (append (chain n) small) 'T domain '((1))))))
    (define td (beside 2000))
    (check-equal? (hash-typed-data td) (hash-typed-data (typed-data small 'T domain '((1)))))
    (check-equal? (hash-typed-data (beside 10000)) (hash-typed-data td))
    (define names (list* 'EIP712Domain 'T 'U (map car (chain 2000))))
    (check-equal? (map car (typed-data-types td)) (cons 'EIP712Domain (sort (cdr names) symbol<?)))
    (check-equal? (sort (hash-keys (hash-ref (typed-data->jsexpr td) 'types)) symbol<?)
                  (sort names symbol<?))
    (check-equal? (jsexpr->typed-data (typed-data->jsexpr td)) td))

  (test-case "a struct type is hashed once, however many structs of it a message has"
    (define long (string->symbol (make-string 400000 #\a)))
    (check-pred bytes?
                (bounded (lambda ()
                           (hash-typed-data
                            (typed-data `((T [xs (array S)]) (S [,long uint8])) 'T (hasheq 'name "D")
                                        (list (make-list 30000 '(1)))))))))

  (test-case "a struct type costs its own string, not the number of struct types"
    (define reached 25000)
    (define leaves (for/list ([i (in-range (+ reached 100000))]) (list (nth i))))
    (define types
      (cons (cons 'T (for/list ([leaf (in-list leaves)] [i (in-range reached)])
                       (list (string->symbol (format "f~a" i)) (car leaf))))
            leaves))
    (check-pred bytes? (bounded (lambda () (hash-struct types 'T (make-list reached #f))))))

  (test-case "the longest chain the limit takes is made and hashed, and one more is refused"
    ;; the declaration at i is in the type strings of the first i+1 struct types
    (define (chain-length n)
      (for/sum ([declaration (in-list (chain n))] [i (in-naturals)])
        (match-define (list name (list _ type)) declaration)
        (* (add1 i) (string-length (format "~a(~a x)" name type)))))
    (define n
      (for/last ([n (in-naturals 1)] #:break (> (chain-length n) limit)) n))
    (check-equal? (total-length (chain n)) (chain-length n))
    (define (message n)
      (for/fold ([v 1]) ([_ (in-range n)]) (list v)))
    (define (digest n)
      (hash-typed-data (typed-data (chain n) 'S0 (hasheq 'name "D") (message n))))
    (check-equal? (bytes-length (bounded (lambda () (digest n)))) 32)
    (check-over-limit 'typed-data (lambda () (digest (add1 n))))))
