#lang info
(define collection "web3")
;; web3 itself needs 8.0 (define-syntax-parse-rule); keccak needs 8.8
;; (format-id on syntax-wrapped numbers, and crypto -> scramble-lib needs 8.6).
(define deps '(("base" #:version "8.8") "casemate" ("keccak" #:version "0.2") ("libsecp256k1" #:version "0.1")))
(define build-deps '("racket-doc" "rackunit-lib" "sandbox-lib" "scribble-lib"))
(define scribblings '(("scribblings/web3.scrbl" (multi-page) (library))))
(define pkg-desc "Ethereum JSON-RPC client for Racket, with ABI helpers and anvil support")
(define version "0.5.1")
(define pkg-authors '(bkc))
(define license '(Apache-2.0 OR MIT))
;; Nix build links and direnv state live next to the sources.
(define compile-omit-paths '("result" ".direnv"))
;; The manual's parts run only within it: an example may use what an earlier chapter defined.
;; scribblings/record.rkt records the manual's examples against anvil when run, not when tested.
(define test-omit-paths
  '("result" ".direnv"
    "scribblings/guide" "scribblings/guide.scrbl" "scribblings/record.rkt"
    "scribblings/reference" "scribblings/reference.scrbl"))
