#lang racket/base

;; Typed data (EIP-712): the EIP's example, USDC's permit, the recorded vectors, random documents,
;; and the check of a refusal.  random-typed-data knows the declarations as s-expressions and never
;; calls web3/typed-data.

(require (only-in json string->jsexpr)
         racket/list
         racket/match
         racket/port
         racket/runtime-path
         (only-in racket/string string-split)
         rackunit
         (only-in web3/address address->checksum-string)
         (only-in web3/rpc bytes->hex-string)
         (only-in web3/typed-data exn:fail:web3:typed-data-path exn:fail:web3:typed-data? typed-data)
         "../util.rkt")

(provide (struct-out vector-row)
         check-refused
         json-of
         mail-domain
         mail-json
         mail-message
         mail-types
         permit
         permit-domain
         permit-json
         permit-message
         permit-signature
         permit-types
         positional
         random-typed-data
         random-value
         vector-header
         vector-named
         vector-rows)

;; thunk raises exn:fail:web3:typed-data with this path and these lines and no others.
(define (check-refused thunk path . lines)
  (define e (raised thunk))
  (check-pred exn:fail:web3:typed-data? e (first lines))
  (when (exn:fail:web3:typed-data? e)
    (check-equal? (string-split (exn-message e) "\n") lines)
    (check-equal? (exn:fail:web3:typed-data-path e) path (first lines))))

(define (json-of type v #:types [types (hasheq)])
  (hasheq 'types (hash-set types 'T (list (hasheq 'name "x" 'type type)))
          'primaryType "T"
          'domain (hasheq 'name "D")
          'message (hasheq 'x v)))

(define mail-types
  '((Mail [from Person] [to Person] [contents string])
    (Person [name string] [wallet address])))
(define mail-domain
  (hasheq 'name "Ether Mail"
          'version "1"
          'chainId 1
          'verifyingContract "0xCcCCccccCCCCcCCCCCCcCcCccCcCCCcCcccccccC"))
(define mail-message
  (hasheq 'from (hasheq 'name "Cow" 'wallet "0xCD2a3d9F938E13CD947Ec05AbC7FE734Df8DD826")
          'to (hasheq 'name "Bob" 'wallet "0xbBbBBBBbbBBBbbbBbbBbbbbBBbBbbbbBbBbbBBbB")
          'contents "Hello, Bob!"))

(define permit-types
  '((Permit [owner address]
            [spender address]
            [value uint256]
            [nonce uint256]
            [deadline uint256])))
(define permit-domain
  (hasheq 'name "USD Coin"
          'version "2"
          'chainId 1
          'verifyingContract "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48"))
(define permit-message
  (hasheq 'owner anvil-alice 'spender anvil-bob 'value 1000000 'nonce 0 'deadline max-word))
(define permit (typed-data permit-types 'Permit permit-domain permit-message))

;; anvil-alice's, by eth-account 0.13.7 and anvil 1.8.4
(define permit-signature
  (string-append "0xed2fd9816e5e1eb4dc1cf3707249e8bd2b1f8214347f1604eb60f1103c3938ac"
                 "6eccd219926b2b1b3cb87f838b551731ffcb9fa425535e7c3700af10219918d21c"))

;;;; recorded vectors

(define-runtime-path vectors-path "../vectors/typed-data.rktd")

;; oracles is a list of encode_typed_data, hash_struct and cast; json is the text they were given.
(struct vector-row (name oracles json type-string separator struct-hash digest) #:transparent)

(define-values (vector-header vector-rows)
  (match (call-with-input-file vectors-path (lambda (in) (port->list read in)))
    [(cons header rows)
     (values header (map (lambda (row) (apply vector-row row)) rows))]))

(define (vector-named name)
  (string->jsexpr
   (vector-row-json (findf (lambda (row) (equal? (vector-row-name row) name)) vector-rows))))

(define mail-json (vector-named "mail"))
(define permit-json (vector-named "permit-decimal"))

;;;; random typed data

(define atoms
  (append '(bool address string bytes bytes1 bytes4 bytes31 bytes32)
          '(int8 int64 int256 uint8 uint56 uint128 uint256)))

(define struct-names '(A B Zed a Order Order2 _x $y Person N:s))

(define (random-field-type prng names)
  (define base (pick prng (append atoms names names names names)))
  (match (random 6 prng)
    [0 `(array ,base)]
    [1 `(array ,base 2)]
    [2 `(array (array ,base) 2)]
    [_ base]))

(define (random-atom prng type)
  (define (integer low high)
    (pick prng (list low high 0 1 (+ low (modulo (for/fold ([n 0]) ([_ (in-range 9)])
                                                   (+ (* n (expt 2 30)) (random (expt 2 30) prng)))
                                                 (add1 (- high low)))))))
  (define (random-bytes n)
    (apply bytes (for/list ([_ (in-range n)]) (random 256 prng))))
  (match (symbol->string type)
    ["bool" (zero? (random 2 prng))]
    ["address" (address->checksum-string (bytes->hex-string (random-bytes 20)))]
    ["string"
     (list->string (for/list ([_ (in-range (random 40 prng))])
                     (pick prng (string->list "ab Z09\"\\\n\t{}éλ😀"))))]
    ["bytes" (random-bytes (pick prng '(0 1 31 32 33 70)))]
    [(pregexp #px"^bytes(\\d+)$" (list _ (app string->number n))) (random-bytes n)]
    [(pregexp #px"^uint(\\d+)$" (list _ (app string->number n))) (integer 0 (sub1 (expt 2 n)))]
    [(pregexp #px"^int(\\d+)$" (list _ (app string->number n)))
     (integer (- (expt 2 (sub1 n))) (sub1 (expt 2 (sub1 n))))]))

;; (values types primary-type domain message), the message by name, in the canonical form that
;; typed-data-message gives: EIP-55 addresses.  With #:recursive? a struct may refer to any other
;; or to itself, and one below the message may be absent, #f; cast refuses both.
(define (random-typed-data prng #:recursive? [recursive? #t])
  (define names (take (shuffle/seeded prng struct-names) (add1 (random 4 prng))))
  (define types
    (for/list ([name (in-list names)] [i (in-naturals)])
      (cons name (for/list ([k (in-range (+ (if (zero? i) 1 0) (random 5 prng)))])
                   (list (string->symbol (format "f~a" k))
                         (random-field-type prng (if recursive? names (drop names (add1 i)))))))))
  (define (value type depth)
    (match type
      [(list 'array e) (for/list ([_ (in-range (if (> depth 3) 0 (random 3 prng)))]) (value e depth))]
      [(list 'array e n) (for/list ([_ (in-range n)]) (value e depth))]
      [_ #:when (assq type types)
         (if (and recursive? (or (> depth 3) (zero? (random 6 prng)))) #f (struct-of type depth))]
      [_ (random-atom prng type)]))
  (define (struct-of name depth)
    (for/hasheq ([field (in-list (cdr (assq name types)))])
      (match-define (list field-name type) field)
      (values field-name (value type (add1 depth)))))
  (define domain-values
    (hasheq 'name "D" 'version "1" 'chainId (random 100000 prng)
            'verifyingContract anvil-carol 'salt (make-bytes 32 7)))
  (define chosen
    (match (filter (lambda (_) (zero? (random 2 prng))) (hash-keys domain-values))
      ['() '(name)]
      [some some]))
  (values types
          (first names)
          (for/hasheq ([name (in-list chosen)]) (values name (hash-ref domain-values name)))
          (struct-of (first names) 0)))

(define (random-value prng #:recursive? [recursive? #t])
  (define-values (types primary-type domain message)
    (random-typed-data prng #:recursive? recursive?))
  (typed-data types primary-type domain message))

(define (shuffle/seeded prng xs)
  (map cdr (sort (map (lambda (x) (cons (random 1000000 prng) x)) xs) < #:key car)))

;; v, by name, with each struct that list? picks as a list in order.
(define (positional types name v #:list? [list? (lambda () #t)])
  (define (value type v)
    (match type
      [(list-rest 'array e _) (map (lambda (x) (value e x)) v)]
      [_ #:when (and v (assq type types)) (positional types type v #:list? list?)]
      [_ v]))
  (define fields (cdr (assq name types)))
  (define vs (for/list ([f (in-list fields)]) (value (second f) (hash-ref v (first f)))))
  (if (list?) vs (make-immutable-hasheq (map cons (map first fields) vs))))
