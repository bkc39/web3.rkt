#lang racket/base

;; EIP-712 typed data: struct types, checked values, the hashes, and the JSON wallets exchange.

(require racket/contract/base
         (only-in keccak keccak256)
         (only-in racket/match match struct*)
         (only-in "abi/type.rkt"
                  abi-address abi-bool abi-bytes abi-fixed-bytes abi-int abi-string abi-uint)
         (only-in (submod "abi/type.rkt" private)
                  elementary-value-failure keys-failure list-length-reason)
         (only-in "private/abi-word.rkt" atomic->word)
         (only-in "private/address.rkt" address->checksum-string address?)
         (only-in "private/argument.rkt" argument/c closed-call/c)
         (only-in "private/equality.rkt" equal+hash-by)
         "private/exn.rkt"
         (only-in "private/field-contracts.rkt" bytes32/c)
         (only-in "private/hex.rkt" bytes->hex hex->bytes hex-data-string?)
         "private/struct-types.rkt"
         "private/who.rkt")

(define struct-types/c
  (argument/c 'list? "a list of struct types" list? (lambda (_) "not a list")))

(define type-name/c
  (argument/c 'symbol? "a struct type's name" symbol? (lambda (_) "not a symbol")))

(define struct-value/c
  (argument/c '(or/c hash? list?)
              "a struct's value"
              (lambda (v) (or (hash? v) (list? v)))
              (lambda (_) "neither a hash nor a list")))

(provide (struct-out exn:fail:web3:typed-data)
         (contract-out
          [typed-data
           (closed-call/c
            (-> struct-types/c type-name/c struct-value/c struct-value/c typed-data?))]
          [typed-data? (closed-call/c (-> any/c boolean?))]
          [typed-data-types (closed-call/c (-> typed-data/c list?))]
          [typed-data-primary-type (closed-call/c (-> typed-data/c symbol?))]
          [typed-data-domain (closed-call/c (-> typed-data/c hash?))]
          [typed-data-message (closed-call/c (-> typed-data/c hash?))]
          [typed-data-domain-separator (closed-call/c (-> typed-data/c bytes32/c))]
          [hash-typed-data (closed-call/c (-> typed-data/c bytes32/c))]
          [encode-type (closed-call/c (-> struct-types/c type-name/c string?))]
          [hash-struct (closed-call/c (-> struct-types/c type-name/c struct-value/c bytes32/c))]
          [jsexpr->typed-data (closed-call/c (-> any/c typed-data?))]
          [typed-data->jsexpr (closed-call/c (-> typed-data/c hash?))]))

;; For signing: the contract of typed data, and the reader under its caller's who.
(module* internal #f
  (provide jsexpr->typed-data/who
           typed-data/c))

;; type-hashes holds those of the domain, the primary type and every struct it reaches.
(struct typed-data (struct-types type-hashes primary-type domain message)
  #:name typed-data-struct
  #:constructor-name sealed-typed-data
  #:property prop:equal+hash
  (equal+hash-by (lambda (data)
                   (list (typed-data-struct-types data)
                         (typed-data-primary-type data)
                         (typed-data-domain data)
                         (typed-data-message data))))
  #:property prop:custom-write
  (lambda (data port mode)
    (fprintf port "#<typed-data ~a>" (typed-data-primary-type data))))

(define typed-data/c
  (argument/c 'typed-data?
              "typed data"
              typed-data?
              (lambda (v)
                (if (hash? v) "a hash, which jsexpr->typed-data reads" "not a typed-data value"))))

;;;; reading values

;; An integer's digits are counted before it is converted, since converting is not linear.
(define (integer-text? v)
  (and (string? v)
       (or (regexp-match? #px"^-?(?=[0-9])0*(?:[1-9][0-9]{0,77})?$" v)
           (regexp-match? #px"^0x(?=[0-9a-fA-F])0*(?:[1-9a-fA-F][0-9a-fA-F]{0,63})?$" v))))

(define (text->integer s)
  (if (regexp-match? #rx"^0x" s)
      (string->number (substring s 2) 16)
      (string->number s)))

;; Why v is not JSON for an elementary type, or #f; #f also when the reason is one that
;; elementary-value-failure gives.
(define (elementary-jsexpr-failure t v)
  (match t
    [(or (struct* abi-uint ()) (struct* abi-int ()))
     (and (not (or (exact-integer? v) (integer-text? v)))
          "expected an integer, or a string of its decimal digits or of 0x and hex digits")]
    [(struct* abi-bool ()) (and (not (boolean? v)) "expected true or false")]
    [(struct* abi-fixed-bytes ([size n]))
     (define digits (* 2 n))
     (and (not (and (hex-data-string? v) (= (string-length v) (+ 2 digits))))
          (format "expected a string of 0x and ~a hex digits" digits))]
    [(struct* abi-bytes ())
     (and (not (hex-data-string? v)) "expected a string of 0x and an even number of hex digits")]
    [_ #f]))

(define (jsexpr->elementary t v)
  (match t
    [(or (struct* abi-uint ()) (struct* abi-int ())) (if (string? v) (text->integer v) v)]
    [(or (struct* abi-fixed-bytes ()) (struct* abi-bytes ())) (hex->bytes v)]
    [_ v]))

(define (canonical t v)
  (match t
    [(struct* abi-address ()) (string->immutable-string (address->checksum-string v))]
    [(struct* abi-string ()) (string->immutable-string v)]
    [(or (struct* abi-fixed-bytes ()) (struct* abi-bytes ())) (bytes->immutable-bytes v)]
    [_ v]))

;; v, a struct called name, in canonical form; start is the first step of its path.
(define (read-struct who types name v start #:json? json?)
  (define absent (if json? 'null #f))
  ;; above holds the structs v is in.
  (define (read-value t v rpath above)
    (define (refuse-value reason)
      (refuse who reason rpath #:type (type->string t) #:given (given-text v)))
    (match t
      [(? symbol? name) (if (eq? v absent) #f (read-fields name v rpath above))]
      [(array-type element size)
       (cond
         [(not (list? v)) (refuse-value (if json? "expected an array" "expected a list"))]
         [(and size (not (= (length v) size)))
          (refuse-value (if json?
                            (format "expected an array of ~a elements" size)
                            (list-length-reason size)))]
         [else
          (for/list ([x (in-list v)] [i (in-naturals)])
            (read-value element x (cons i rpath) above))])]
      [_
       (define misread (and json? (elementary-jsexpr-failure t v)))
       (define x (if (and json? (not misread)) (jsexpr->elementary t v) v))
       (define why (or misread (elementary-value-failure t x address?)))
       (if why (refuse-value why) (canonical t x))]))
  (define (read-fields name v rpath above)
    (define fields (struct-fields types name))
    (define names (map field-name fields))
    (define (refuse-struct reason #:fields [names #f] #:given [given #f])
      (refuse who reason rpath #:type name #:fields names #:given given))
    (define xs
      (cond
        [(hash-ref above v #f) (refuse-struct "the value contains itself")]
        [(and (hash? v) (keys-failure names v))
         => (lambda (why) (refuse-struct why #:fields names))]
        [(hash? v) (map (lambda (name) (hash-ref v name)) names)]
        [json? (refuse-struct "expected an object" #:given (given-text v))]
        [(and (list? v) (= (length v) (length names))) v]
        [else
         (refuse-struct (format "expected a hash by field name or a list of ~a values"
                                (length names))
                        #:given (given-text v))]))
    (define within (hash-set above v #t))
    (for/hasheq ([f (in-list fields)] [x (in-list xs)])
      (values (field-name f)
              (read-value (field-type f) x (cons (field-name f) rpath) within))))
  (read-fields name v (list start) (hasheq)))

;; types, with the domain's type that domain implies when they declare none.
(define (with-domain-type who types domain #:json? json?)
  (define (refuse-domain reason #:fields [names #f] #:given [given #f])
    (refuse who reason '(domain) #:type domain-name #:fields names #:given given))
  (cond
    [(struct-fields types domain-name) types]
    [(not (hash? domain))
     (refuse-domain (if json? "expected an object" "expected a hash by field name")
                    #:given (given-text domain))]
    [(hash-empty? domain) (refuse who "the domain has no fields" '(domain))]
    [else
     (define fields (filter (lambda (f) (hash-has-key? domain (field-name f))) domain-fields))
     (define why (keys-failure (map field-name fields) domain))
     (if why
         (refuse-domain why #:fields (map field-name domain-fields))
         (declare-domain types fields))]))

(define (read-typed-data who types primary-type given-type domain message #:json? json?)
  (define rpath '(primaryType))
  (when (eq? primary-type domain-name)
    (refuse who "EIP712Domain is the domain's type only" rpath))
  (check-declared who types primary-type given-type rpath)
  (define hashes (type-hashes who types primary-type))
  (define all (with-domain-type who types domain #:json? json?))
  (sealed-typed-data all
                     (hash-set hashes domain-name (struct-type-hash all domain-name))
                     primary-type
                     (read-struct who all domain-name domain 'domain #:json? json?)
                     (read-struct who all primary-type message 'message #:json? json?)))

(define (typed-data types primary-type domain message)
  (define declared (sexp->struct-types 'typed-data types))
  (read-typed-data 'typed-data declared primary-type primary-type domain message #:json? #f))

(define members '(types primaryType domain message))

(define/who (jsexpr->typed-data who j)
  (unless (hash? j)
    (refuse who "expected an object" '() #:given (given-text j)))
  (define present (for/hasheq ([m (in-list members)] #:when (hash-has-key? j m)) (values m #t)))
  (define why (keys-failure members present))
  (when why
    (refuse who why '()))
  (define types (jsexpr->struct-types who (hash-ref j 'types)))
  (define primary-type (hash-ref j 'primaryType))
  (unless (string? primary-type)
    (refuse who "expected a string" '(primaryType) #:given (given-text primary-type)))
  (read-typed-data who types (string->symbol primary-type) primary-type
                   (hash-ref j 'domain) (hash-ref j 'message) #:json? #t))

;;;; writing values

(define (typed-data-types data)
  (struct-types->sexp (typed-data-struct-types data)))

;; JavaScript's numbers, which most readers of JSON use, hold integers only below this.
(define integers-end (expt 2 53))

(define (typed-data->jsexpr data)
  (define types (typed-data-struct-types data))
  (define (struct->jsexpr name v)
    (for/hasheq ([f (in-list (struct-fields types name))])
      (define key (field-name f))
      (values key (value->jsexpr (field-type f) (hash-ref v key)))))
  (define (value->jsexpr t v)
    (match t
      [(? symbol? name) (if v (struct->jsexpr name v) 'null)]
      [(array-type element _) (map (lambda (x) (value->jsexpr element x)) v)]
      [(or (struct* abi-uint ()) (struct* abi-int ()))
       (if (< (abs v) integers-end) v (number->string v))]
      [(or (struct* abi-fixed-bytes ()) (struct* abi-bytes ())) (bytes->hex v)]
      [_ v]))
  (define primary-type (typed-data-primary-type data))
  (hasheq 'types (struct-types->jsexpr types)
          'primaryType (symbol->string primary-type)
          'domain (struct->jsexpr domain-name (typed-data-domain data))
          'message (struct->jsexpr primary-type (typed-data-message data))))

;;;; hashing

;; The EIP's encodeData of one value: 32 bytes.
(define (encode-value types hashes t v)
  (match t
    [(? symbol? name) (if v (struct-hash types hashes name v) (make-bytes 32 0))]
    [(array-type element _)
     (keccak256 (apply bytes-append (map (lambda (x) (encode-value types hashes element x)) v)))]
    [(struct* abi-bytes ()) (keccak256 v)]
    [(struct* abi-string ()) (keccak256 (string->bytes/utf-8 v))]
    [_ (atomic->word t v)]))

;; v is canonical; hashes holds the type hashes of name and of every struct it reaches.
(define (struct-hash types hashes name v)
  (define encoded
    (for/list ([f (in-list (struct-fields types name))])
      (encode-value types hashes (field-type f) (hash-ref v (field-name f)))))
  (keccak256 (apply bytes-append (hash-ref hashes name) encoded)))

(define (typed-data-domain-separator data)
  (struct-hash (typed-data-struct-types data)
               (typed-data-type-hashes data)
               domain-name
               (typed-data-domain data)))

(define (hash-typed-data data)
  (define message-hash
    (struct-hash (typed-data-struct-types data)
                 (typed-data-type-hashes data)
                 (typed-data-primary-type data)
                 (typed-data-message data)))
  (keccak256 (bytes-append #"\x19\x01" (typed-data-domain-separator data) message-hash)))

(define (declared-struct-types who declarations name)
  (define types (sexp->struct-types who declarations))
  (check-declared who types name name '(name))
  types)

(define (encode-type types name)
  (struct-type->string (declared-struct-types 'encode-type types name) name))

(define (hash-struct types name value)
  (define declared (declared-struct-types 'hash-struct types name))
  (define hashes (type-hashes 'hash-struct declared name))
  (struct-hash declared
               hashes
               name
               (read-struct 'hash-struct declared name value 'value #:json? #f)))
