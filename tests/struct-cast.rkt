#lang racket/base

;; Call data and topics of structs by name against cast, which takes them by
;; position under a signature without field names.  Skipped without cast.

(module+ test
  (require racket/list
           rackunit
           web3
           "cast.rkt"
           "helpers/struct-fields.rkt"
           "util.rkt")

  (cond
    [(not cast-path)
     (displayln "skipping struct comparison with cast: cast not found (set WEB3_CAST or use `nix develop`)")]
    [else
     (test-case "encode-call by name gives cast's call data by position"
       (define prng (seeded 1 1 7 0 0 7))
       (for ([_ (in-range 100)])
         (define-values (specs vs) (random-call prng #:all? #t))
         (define f (abi-item `(function f ,(for/list ([s (in-list specs)]) (list #f s)))))
         (define signature (abi-signature->string f))
         (check-equal? (bytes->hex-string (apply encode-call f (map by-name specs vs)))
                       (cast-encode 'call signature vs)
                       signature)))

     (test-case "cast's call data for the quoter is the recorded one"
       (check-equal? (cast-encode 'call "quoteExactInputSingle((address,address,uint256,uint24,uint160))"
                                  (list quote-arguments))
                     quote-call-data))]))
