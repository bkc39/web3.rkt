#lang racket/base

(require (only-in racket/list first last)
         (only-in racket/match match match-define)
         (only-in racket/string string-split)
         rackunit
         (only-in web3)
         (only-in "../modules.rkt" exported-names))

(provide check-srcloc
         check-syntax-error
         contract-names
         expand-text
         fresh-namespace
         module-exports
         solidity-names
         syntax-error-of)

(define solidity-names
  '(("balanceOf" balance-of) ("totalSupply" total-supply) ("name" name) ("tokenURI" token-uri)
    ("getURIForToken" get-uri-for-token) ("DOMAIN_SEPARATOR" domain-separator)
    ("onERC721Received" on-erc721-received) ("ERC20Permit" erc20-permit) ("IPFSHash" ipfs-hash)
    ("ABCDef" abc-def) ("v2Swap" v2-swap) ("get2X" get2-x) ("uint256Max" uint256-max)
    ("a1b2" a1b2) ("set_owner" set-owner) ("foo__bar" foo-bar) ("__ERC20_init" erc20-init)
    ("name_" name) ("balanceOf$" balance-of$) ("A" a) ("$" $)))

(define-namespace-anchor anchor)

(define (fresh-namespace)
  (define ns (make-base-namespace))
  (namespace-attach-module (namespace-anchor->namespace anchor) 'web3 ns)
  (parameterize ([current-namespace ns])
    (namespace-require 'web3))
  ns)

(define (syntax-error-of ns . forms)
  (with-handlers ([exn:fail:syntax? values])
    (for ([form (in-list forms)])
      (eval form ns))
    #f))

(define (module-exports datum)
  (parameterize ([current-namespace (fresh-namespace)])
    (eval datum)
    (sort (exported-names `',(cadr datum)) symbol<?)))

(define (contract-names . clauses)
  (module-exports `(module m racket/base
                     (require web3)
                     (provide (contract-bindings-out c))
                     (define-contract c ,@clauses))))

(define (expand-text text #:dir [dir #f])
  (define source (if dir (build-path dir "m.rkt") 'm))
  (when dir
    (call-with-output-file source #:exists 'truncate (lambda (out) (write-string text out))))
  (define in (open-input-string text))
  (port-count-lines! in)
  (define stx (read-syntax source in))
  (define e
    (with-handlers ([exn:fail:syntax? values])
      (parameterize ([current-namespace (fresh-namespace)])
        (expand stx))
      #f))
  (values e text))

(define (check-syntax-error e message at)
  (check-pred exn:fail:syntax? e message)
  (when e
    (check-equal? (first (string-split (exn-message e) "\n")) message)
    (check-equal? (syntax->datum (first (exn:fail:syntax-exprs e))) at message)))

(define (check-srcloc e text needle nth message)
  (define label (format "~a ~s" needle message))
  (check-pred exn:fail:syntax? e label)
  (when e
    (check-regexp-match (regexp message) (exn-message e) label)
    (define start (car (list-ref (regexp-match-positions* (regexp-quote needle) text) nth)))
    (define before (substring text 0 start))
    (define line (add1 (length (regexp-match-positions* #rx"\n" before))))
    (define column (- start (match (regexp-match-positions* #rx"\n" before)
                              ['() 0]
                              [newlines (cdr (last newlines))])))
    (match-define (list stx _ ...) (exn:fail:syntax-exprs e))
    (check-equal? (list (syntax-position stx) (syntax-line stx) (syntax-column stx) (syntax-span stx))
                  (list (add1 start) line column (string-length needle))
                  label)))
