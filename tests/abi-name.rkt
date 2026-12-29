#lang racket/base

;; abi-name->symbol, the rule by which define-contract names a function or an event (#197).

(module+ test
  (require (for-syntax racket/base
                       (only-in web3/abi/description abi-name->symbol))
           (only-in racket/list remove-duplicates)
           rackunit
           web3
           (prefix-in abi: (only-in web3/abi abi-name->symbol))
           (prefix-in description: (only-in web3/abi/description abi-name->symbol))
           (only-in "helpers/define-contract.rkt" contract-names)
           (only-in "helpers/records.rkt" check-in-web3-and-manual)
           (only-in "util.rkt" check-blames-here seeded))

  (test-case "N1: words are lowercased and joined with hyphens"
    (for ([row (in-list '(("balanceOf" balance-of) ("tokenURI" token-uri)
                          ("DOMAIN_SEPARATOR" domain-separator)
                          ("onERC721Received" on-erc721-received) ("IPFSHash" ipfs-hash)
                          ("v2Swap" v2-swap) ("__ERC20_init" erc20-init)
                          ("balanceOf$" balance-of$) ("name_" name) ("$" $)))])
      (check-equal? (abi-name->symbol (car row)) (cadr row))))

  (test-case "N2: a name with no words is #f"
    (check-false (abi-name->symbol "_"))
    (check-false (abi-name->symbol "___")))

  (define (random-name prng)
    (define (pick characters)
      (string-ref characters (random (string-length characters) prng)))
    (apply string (pick "aBcD_$") (for/list ([_ (in-range (random 12 prng))])
                                    (pick "abcXYZ019_$"))))

  (test-case "N3: define-contract binds a function and an event under the name it gives"
    (define prng (seeded 1 9 7 1 9 7))
    (define names
      (for*/fold ([taken (hasheq)] #:result (hash-values taken))
                 ([_ (in-range 200)]
                  [name (in-value (random-name prng))]
                  [symbol (in-value (abi-name->symbol name))]
                  #:when symbol)
        (hash-set taken symbol name)))
    (check-true (> (length names) 100))
    (define (named form name)
      (string->symbol (format form (abi-name->symbol name))))
    (define expected
      (append '(c)
              (for/list ([name (in-list names)]) (named "c-~a" name))
              (for/list ([name (in-list names)]) (named "c-~a-event" name))))
    (check-equal? (apply contract-names
                         (append (for/list ([name (in-list names)])
                                   (format "function ~a() view" name))
                                 (for/list ([name (in-list names)])
                                   (format "event ~a()" name))))
                  (sort (remove-duplicates expected) symbol<?)))

  (define-syntax (name-when-expanded stx)
    (syntax-case stx ()
      [(_ s) (datum->syntax #'s (list 'quote (abi-name->symbol (syntax-e #'s))))]))

  (test-case "N4: it can be used when a macro expands"
    (check-equal? (name-when-expanded "balanceOf") 'balance-of))

  (test-case "N5: web3/abi/description, web3/abi and web3 give one procedure, in the manual"
    (check-true (free-identifier=? #'abi-name->symbol #'abi:abi-name->symbol))
    (check-true (free-identifier=? #'abi-name->symbol #'description:abi-name->symbol))
    (check-in-web3-and-manual '(abi-name->symbol)))

  (test-case "N6: a name that is not an identifier of the ABI blames the caller"
    (for ([name (in-list '(balanceOf "" "a b" "1a" "balance-of" "f()"))])
      (check-blames-here (abi-name->symbol name)))))
