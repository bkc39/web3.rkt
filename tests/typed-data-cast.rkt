#lang racket/base

;; hash-typed-data against cast, which signs typed data given as JSON.  RFC 6979 signatures are
;; determined by the key and the digest, so equal signatures mean equal digests.  Skipped without
;; cast.

(module+ test
  (require (only-in json jsexpr->string string->jsexpr)
           (only-in libsecp256k1 secret-key->bytes)
           rackunit
           web3
           "cast.rkt"
           "helpers/typed-data.rkt"
           "util.rkt")

  (define key
    (hex-string->secret-key "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))

  (define (cast-sign json)
    (run-cast "wallet" "sign" "--private-key" (bytes->hex-string (secret-key->bytes key))
              "--data" "--" json))

  (define (signature-of td)
    (bytes->hex-string (signature->bytes (sign-digest key (hash-typed-data td)))))

  (cond
    [(not cast-path)
     (displayln "skipping: cast not found (set WEB3_CAST or use `nix develop`)")]
    [else
     (test-case "cast signs the JSON this library writes to the digest it computes"
       (define prng (seeded 7 1 2 0 0 1))
       (for ([_ (in-range 60)])
         (define-values (types primary domain message) (random-typed-data prng #:recursive? #f))
         (define td (typed-data types primary domain message))
         (define json (jsexpr->string (typed-data->jsexpr td)))
         (check-equal? (cast-sign json) (signature-of td) json)))

     (test-case "cast signs the documents recorded as cast's to the digests recorded"
       (for ([row (in-list vector-rows)]
             #:when (memq 'cast (vector-row-oracles row)))
         (check-equal? (cast-sign (vector-row-json row))
                       (signature-of (jsexpr->typed-data (string->jsexpr (vector-row-json row))))
                       (vector-row-name row))))

     (test-case "cast refuses 2^256-1 as a JSON number, so it is written as a string"
       (define (cast-takes? j)
         (cast-succeeds? "wallet" "sign" "--private-key" (bytes->hex-string (secret-key->bytes key))
                         "--data" "--" (jsexpr->string j)))
       (define j (typed-data->jsexpr (jsexpr->typed-data permit-json)))
       (check-true (cast-takes? j))
       (check-false
        (cast-takes? (hash-set j 'message (hash-set (hash-ref j 'message) 'deadline max-word)))))]))
