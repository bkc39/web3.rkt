#lang racket/base

(require racket/contract/base
         (only-in racket/contract
                  blame-add-context
                  build-compound-type-name
                  contract-first-order
                  get/build-late-neg-projection
                  make-chaperone-contract)
         (only-in json jsexpr?)
         (only-in "../rpc.rkt" number->hex-string)
         (only-in "argument.rkt" address/c argument/c one-or-more/c raise-refusal)
         (only-in "hex.rkt" bytes->hex hex-data-string? natural->bytes))

(provide block-param/c
         block-param->string
         data/c
         data->hex
         filter-object/c
         objects/c
         percentiles->jsexpr
         reward-percentiles/c
         storage-slot/c
         storage-slots->jsexpr
         transaction-object/c
         transaction-object->jsexpr)

(define block-param/c
  (flat-named-contract
   'block-param/c
   (or/c exact-nonnegative-integer? "latest" "earliest" "pending" "safe" "finalized")))

(define (block-param->string block)
  (if (exact-nonnegative-integer? block) (number->hex-string block) block))

(define (percentiles->jsexpr percentiles)
  (for/list ([percentile (in-list percentiles)])
    (if (exact-integer? percentile) percentile (exact->inexact percentile))))

(define (increasing-percentiles? percentiles)
  (apply < -inf.0 (percentiles->jsexpr percentiles)))

(define reward-percentiles/c
  (flat-named-contract 'reward-percentiles/c
                       (and/c (listof (real-in 0 100)) increasing-percentiles?)))

(define storage-slot/c (flat-named-contract 'storage-slot/c (integer-in 0 (sub1 (expt 2 256)))))

(define (storage-slots->jsexpr slots)
  (for/list ([slot (in-list slots)])
    (bytes->hex (natural->bytes slot 32))))

(define data/c
  (argument/c '(or/c bytes? hex-data-string?) "data"
              (lambda (v) (or (bytes? v) (hex-data-string? v)))
              (lambda (v) (if (string? v)
                              "not 0x and an even number of hex digits"
                              "neither bytes nor a string"))))

(define (data->hex v)
  (if (bytes? v) (bytes->hex v) v))

(define absent (string->uninterned-symbol "absent"))

;; Only a key that could not be a secret key's hex is named.
(define (key-text key)
  (define text (and (symbol? key) (symbol->string key)))
  (and text
       (regexp-match? #px"^[A-Za-z]{1,32}$" text)
       (not (regexp-match? #px"[0-9a-fA-F]{8}" text))
       text))

(define (object-malformation v data-keys)
  (define (field-ok? key field)
    (or (jsexpr? field) (and (bytes? field) (memq key data-keys))))
  (cond
    [(not (hash? v)) "not a hash table"]
    [(jsexpr? v) #f]
    [(for/or ([key (in-hash-keys v)]) (not (symbol? key))) "a key that is not a symbol"]
    [(for/first ([(key field) (in-hash v)] #:unless (field-ok? key field)) key)
     => (lambda (key)
          (define text (key-text key))
          (if text (format "its ~a field is not JSON" text) "a field that is not JSON"))]
    [else #f]))

;; The fields of an object that the library checks; the node judges the rest, and any value that
;; is not a hash table or a list where one is looked into.  An object's fields are checked before
;; its shape, so a refused address is reported as one.
(define (fields/c name noun fields #:object? [object? #f] #:data-keys [data-keys '()])
  (define checks
    (for/hasheq ([(key field/c) (in-hash fields)])
      (values key (contract-first-order field/c))))
  (define (malformation v)
    (and object? (object-malformation v data-keys)))
  (define (fields-ok? v)
    (or (not (hash? v))
        (for/and ([(key ok?) (in-hash checks)])
          (define field (hash-ref v key absent))
          (or (eq? field absent) (ok? field)))))
  (define (project blame)
    (define projections
      (for/hasheq ([(key field/c) (in-hash fields)])
        (values key ((get/build-late-neg-projection field/c)
                     (blame-add-context blame (format "the ~a field of" key))))))
    (lambda (v neg)
      (when (hash? v)
        (for ([(key project) (in-hash projections)])
          (define field (hash-ref v key absent))
          (unless (eq? field absent)
            (project field neg))))
      (define problem (malformation v))
      (when problem
        (raise-refusal blame neg v noun problem))
      v))
  (argument/c name noun
              (lambda (v) (and (not (malformation v)) (fields-ok? v)))
              (lambda (v) (or (malformation v) "a field that is refused"))
              #:project project))

(define (entries/c entry/c)
  (define entry? (contract-first-order entry/c))
  (define project (get/build-late-neg-projection entry/c))
  (make-chaperone-contract
   #:name (build-compound-type-name 'entries/c entry/c)
   #:first-order (lambda (v) (or (not (list? v)) (andmap entry? v)))
   #:late-neg-projection
   (lambda (blame)
     (define each (project (blame-add-context blame "an element of")))
     (lambda (v neg)
       (when (list? v)
         (for ([entry (in-list v)])
           (each entry neg)))
       v))))

(define data-keys '(data input))

(define transaction-object/c
  (fields/c 'transaction-object/c "a transaction object"
            (hasheq 'from address/c
                    'to (or/c 'null address/c)
                    'data data/c
                    'input data/c
                    'accessList
                    (entries/c (fields/c 'access-list-entry "an access list entry"
                                         (hasheq 'address address/c))))
            #:object? #t
            #:data-keys data-keys))

(define (data-field? key v)
  (and (bytes? v) (memq key data-keys)))

;; A caller's table may be mutable, so the object sent is a new one.
(define (transaction-object->jsexpr tx)
  (if (for/or ([(key v) (in-hash tx)]) (data-field? key v))
      (for/hasheq ([(key v) (in-hash tx)])
        (values key (if (data-field? key v) (bytes->hex v) v)))
      tx))

(define filter-object/c
  (fields/c 'filter-object/c "a filter object"
            (hasheq 'address
                    (or/c null? (one-or-more/c address/c "an address or a list of addresses")))
            #:object? #t))

(define objects/c (listof hash?))
