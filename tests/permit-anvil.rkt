#lang racket/base

;; examples/contracts/Permit.sol on anvil: what the token recovers from a permit's signature is
;; what this library signed.  Skipped without anvil.

(module+ test
  (require (only-in racket/hash hash-union)
           rackunit
           web3
           (only-in "helpers/reverts.rkt" check-revert)
           (only-in "helpers/signers.rkt" key0 key1)
           (only-in "helpers/typed-data.rkt" permit-types)
           (only-in "util.rkt" anvil-alice anvil-bob anvil-carol max-word raised zero-address))

  (define-contract token #:file "../examples/contracts/out/Permit.sol/Permit.json")

  (define value 250)

  (define (domain at)
    (hasheq 'name (token-name at) 'version "1" 'chainId (eth-chain-id) 'verifyingContract at))

  (define (message at)
    (hasheq 'owner anvil-alice
            'spender anvil-bob
            'value value
            'nonce (token-nonces at anvil-alice)
            'deadline max-word))

  (define (permit at #:domain [domain-changes (hasheq)] #:message [message-changes (hasheq)])
    (define (changed fields changes)
      (hash-union fields changes #:combine (lambda (_ change) change)))
    (typed-data permit-types
                'Permit
                (changed (domain at) domain-changes)
                (changed (message at) message-changes)))

  (define (submit at sig #:owner [owner anvil-alice] #:deadline [deadline max-word])
    (token-permit at owner anvil-bob value deadline
                  (signature-v sig) (word->bytes (signature-r sig)) (word->bytes (signature-s sig))
                  #:from anvil-carol))

  (define (state at [owner anvil-alice])
    (list (token-allowance at owner anvil-bob) (token-nonces at owner)))

  (define (check-refused at sig name arguments
                         #:owner [owner anvil-alice] #:deadline [deadline max-word])
    (define before (state at owner))
    (check-revert (raised (lambda () (submit at sig #:owner owner #:deadline deadline)))
                  exn:fail:web3:rpc:revert? name arguments)
    (check-equal? (state at owner) before))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping permit tests: anvil not found (set WEB3_ANVIL or use `nix develop`)")]
    [else
     (with-anvil ()
       (define gold (token-deploy "Gold" 1000 #:from anvil-alice))
       (define silver (token-deploy "Silver" 1000 #:from anvil-alice))

       ;; The token gives the address it recovered, so a refusal shows that it hashed the permit
       ;; it expected as this library does.
       (define (check-wrong-signer sig)
         (check-refused gold sig "WrongSigner"
                        (list (recover-typed-data-address sig (permit gold)) anvil-alice)))

       (test-case "the token's DOMAIN_SEPARATOR is the domain separator of the typed data"
         (for ([at (in-list (list gold silver))])
           (check-equal? (token-domain-separator at) (typed-data-domain-separator (permit at))))
         (check-not-equal? (token-domain-separator gold) (token-domain-separator silver)))

       (test-case "a permit signed for another field, token or chain, or by another key, is refused"
         (define another
           (list (permit gold #:message (hasheq 'spender anvil-carol))
                 (permit gold #:message (hasheq 'value (add1 value)))
                 (permit gold #:message (hasheq 'nonce (add1 (token-nonces gold anvil-alice))))
                 (permit gold #:message (hasheq 'deadline (sub1 max-word)))
                 (permit gold #:domain (hasheq 'chainId (add1 (eth-chain-id))))
                 (permit gold #:domain (hasheq 'verifyingContract silver))
                 (permit gold #:domain (hasheq 'version "2"))
                 (permit silver)))
         (for ([data (in-list another)])
           (check-wrong-signer (sign-typed-data key0 data)))
         (define bobs (sign-typed-data key1 (permit gold)))
         (check-equal? (recover-typed-data-address bobs (permit gold)) anvil-bob)
         (check-wrong-signer bobs))

       (test-case "a signature that recovers no address is refused, for the zero address too"
         (define no-one (signature 5 1 0))
         (check-false (recover-typed-data-address no-one (permit gold)))
         (for ([owner (in-list (list anvil-alice zero-address))])
           (check-refused gold no-one "WrongSigner" (list zero-address owner) #:owner owner)))

       (test-case "an expired permit is refused, and one is good at its deadline"
         (define (signed deadline)
           (sign-typed-data key0 (permit gold #:message (hasheq 'deadline deadline))))
         (define next (+ (block-timestamp (eth-get-block-by-number "latest")) 1000))
         (rpc-call "evm_setNextBlockTimestamp" (list next))
         (check-true (receipt-succeeded? (submit gold (signed next) #:deadline next)))
         (check-equal? (block-timestamp (eth-get-block-by-number "latest")) next)
         (define past (sub1 next))
         (check-refused gold (signed past) "ExpiredDeadline" (list past) #:deadline past))

       (for ([signer (in-list (list (local-signer key0) (node-signer anvil-alice)))])
         (test-case (format "~a's permit is accepted from another account, once" signer)
           (define nonce (token-nonces silver anvil-alice))
           (define sig (signer-sign-typed-data signer (permit silver)))
           (check-equal? sig (sign-typed-data key0 (permit silver)))
           (define receipt (submit silver sig))
           (check-true (receipt-succeeded? receipt))
           (check-equal? (map event-log-arguments
                              (receipt-logs receipt #:events (list token-approval-event)))
                         (list (list anvil-alice anvil-bob value)))
           (check-equal? (state silver) (list value (add1 nonce)))
           (check-refused silver sig "WrongSigner"
                          (list (recover-typed-data-address sig (permit silver)) anvil-alice))))

       (test-case "a spender moves what a permit allows, no more, and the allowance falls by it"
         (define copper (token-deploy "Copper" 1000 #:from anvil-alice))
         (define (move amount)
           (token-transfer-from copper anvil-alice anvil-carol amount #:from anvil-bob))
         (define (check-too-much amount allowed)
           (check-revert (raised (lambda () (move amount)))
                         exn:fail:web3:rpc:revert? "InsufficientAllowance" (list allowed amount)))
         (submit copper (sign-typed-data key0 (permit copper)))
         (check-too-much (add1 value) value)
         (check-true (receipt-succeeded? (move 100)))
         (define left (- value 100))
         (check-equal? (token-allowance copper anvil-alice anvil-bob) left)
         (check-equal? (token-balance-of copper anvil-carol) 100)
         (check-too-much value left)))]))
