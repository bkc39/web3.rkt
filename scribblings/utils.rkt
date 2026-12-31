#lang racket/base

(require (for-label json
                    libsecp256k1
                    openssl
                    racket/base
                    racket/contract
                    racket/generic
                    racket/list
                    racket/match
                    (only-in racket/math nan?)
                    racket/runtime-path
                    (except-in web3 keccak256)
                    web3/abi
                    web3/account
                    web3/abi/description
                    web3/abi/event-type
                    web3/abi/type
                    web3/abi/vectors
                    web3/address
                    web3/anvil
                    web3/contract
                    web3/abi/event
                    web3/eth
                    web3/eth/block
                    web3/eth/log
                    web3/eth/proof
                    web3/eth/receipt
                    web3/eth/transaction-info
                    web3/event
                    web3/halt
                    web3/rlp
                    web3/rpc
                    web3/send
                    web3/signer
                    web3/trace
                    web3/transaction
                    web3/typed-data
                    web3/units)
         (for-syntax racket/base
                     syntax/parse
                     (only-in compiler/cm-accomplice register-external-file)
                     (only-in "recording.rkt" mainnet-recording)
                     (only-in "logged-eval.rkt" chapter-log docs-mode record-command))
         ;; whole module: define-runtime-path's expansion uses more than its name
         racket/runtime-path
         (only-in racket/sandbox
                  call-in-sandbox-context
                  get-error-output
                  get-output
                  sandbox-eval-limits
                  sandbox-memory-limit
                  sandbox-path-permissions
                  sandbox-security-guard)
         scribble/example
         scribble/manual
         syntax/parse/define
         (only-in "logged-eval.rkt"
                  chapter-log
                  close-logged-eval
                  docs-mode
                  make-logged-eval)
         (only-in "recording.rkt" mainnet-recording recorded-answers))

(provide (except-out (all-from-out scribble/example) close-eval)
         (rename-out [close-logged-eval close-eval]) ;; noqa
         (for-label (all-from-out json
                                  libsecp256k1
                                  openssl
                                  racket/base
                                  racket/contract
                                  racket/generic
                                  racket/list
                                  racket/match
                                  racket/runtime-path
                                  web3
                                  web3/abi
                                  web3/account
                                  web3/abi/description
                                  web3/abi/event-type
                                  web3/abi/type
                                  web3/abi/vectors
                                  web3/address
                                  web3/anvil
                                  web3/contract
                                  web3/abi/event
                                  web3/eth
                                  web3/eth/block
                                  web3/eth/log
                                  web3/eth/proof
                                  web3/eth/receipt
                                  web3/eth/transaction-info
                                  web3/event
                                  web3/halt
                                  web3/rlp
                                  web3/rpc
                                  web3/send
                                  web3/signer
                                  web3/trace
                                  web3/transaction
                                  web3/typed-data
                                  web3/units))
         abi-eval
         account-eval
         contract-eval
         data-argument-contract
         defproc/contract
         defproc/changing
         defproc/filling
         event-eval
         guide-introduction
         hash-argument-contract
         hash-string-contract
         make-anvil-eval
         make-mainnet-eval
         module-example
         permit-directory
         results-eval
         rlp-eval
         send-eval
         signer-eval
         token-directory
         transaction-eval
         typed-data-eval
         units-eval)

(define abi-eval (make-base-eval '(require web3/abi web3/address web3/rpc)))
(define contract-eval (make-base-eval '(require web3)))
(define event-eval (make-base-eval '(require web3)))
(define account-eval (make-base-eval '(require web3 (only-in keccak keccak256))))
(define rlp-eval (make-base-eval '(require web3 (only-in keccak keccak256))))
(define units-eval (make-base-eval '(require web3)))
(define transaction-eval (make-base-eval '(require web3)))
(define typed-data-eval (make-base-eval '(require web3)))
(define signer-eval (make-base-eval '(require racket/match web3)))

;; The pending transaction of the examples of `replace-transaction`, and a node that holds it.
(module pending racket/base
  (provide pending-definitions)
  (define pending-definitions
    '((define slow
        (signer-sign-transaction
         (local-signer
          (hex-string->secret-key
           "0xac0974bec39a17e36ba4a6b4d238ff944bacb478cbed5efcae784d7bf4f2ff80"))
         (legacy-transaction #:chain-id 31337 #:nonce 7
                             #:gas-price (gwei->wei 10) #:gas-limit 21000
                             #:to "0x70997970C51812dc3A010C7d01b50e0d17dc79C8" #:value 5)))
      (define slow-hash (signed-transaction-hash slow))
      (define slow-json
        (match (signed-transaction-signature slow)
          [(signature r s y-parity)
           (hash-set* (transaction->jsexpr
                       (signed-transaction-transaction slow)
                       #:from "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266")
                      'hash slow-hash
                      'input "0x"
                      'v (number->hex-string (+ 35 (* 2 31337) y-parity))
                      'r (number->hex-string r)
                      's (number->hex-string s))]))
      (define pool
        (mock-provider
         (hash "eth_chainId" "0x7a69"
               "eth_estimateGas" "0x5208"
               "eth_getTransactionByHash" slow-json
               "eth_sendRawTransaction"
               (match-lambda
                 [(list raw)
                  (signed-transaction-hash
                   (bytes->signed-transaction (hex-string->bytes raw)))])))))))

(require 'pending)

(define send-eval
  (apply make-base-eval '(require racket/match web3) pending-definitions))
(define results-eval
  (make-base-eval
   '(require web3)
   '(define log-json
      (hasheq 'address "0x5fbdb2315678afecb367f032d93f642f64180aa3"
              'topics
              '("0xddf252ad1be2c89b69c2b068fc378daa952ba7f163c4a11628f55a4df523b3ef"
                "0x000000000000000000000000f39fd6e51aad88f6f4ce6ab8827279cfffb92266"
                "0x00000000000000000000000070997970c51812dc3a010c7d01b50e0d17dc79c8")
              'data "0x00000000000000000000000000000000000000000000000000000000000000fa"
              'blockNumber "0x2"
              'blockHash "0x78e3cb19177d24232982259d6717f8ea45cfae5f369be21280af7b8e535146b5"
              'transactionHash "0xf6530f5992a7b2b0ff8b8014dc54ad20e0f16ae89343cfb98640c6a7d94cf5d4"
              'transactionIndex "0x0"
              'logIndex "0x0"
              'removed #f))
   '(define receipt-json
      (hasheq 'transactionHash "0xf6530f5992a7b2b0ff8b8014dc54ad20e0f16ae89343cfb98640c6a7d94cf5d4"
              'transactionIndex "0x0"
              'blockHash "0x78e3cb19177d24232982259d6717f8ea45cfae5f369be21280af7b8e535146b5"
              'blockNumber "0x2"
              'from "0xf39fd6e51aad88f6f4ce6ab8827279cfffb92266"
              'to "0x5fbdb2315678afecb367f032d93f642f64180aa3"
              'type "0x2"
              'status "0x1"
              'cumulativeGasUsed "0xcbf6"
              'gasUsed "0xcbf6"
              'effectiveGasPrice "0x705f9991"
              'contractAddress 'null
              'logs (list log-json)
              'logsBloom (string-append "0x" (make-string 512 #\0))))
   '(define transaction-info-json
      (hasheq 'hash "0x4a02a85a61dbc92fec29ffa220781b27b2c6bc91527b22a04af286791e41c28a"
              'blockHash "0x56268c1258891dd669aacbe1c854f83204063dd979b3207267179897f8e45d7c"
              'blockNumber "0x1"
              'transactionIndex "0x0"
              'from "0xf39fd6e51aad88f6f4ce6ab8827279cfffb92266"
              'to "0x70997970c51812dc3a010c7d01b50e0d17dc79c8"
              'type "0x0"
              'chainId "0x7a69"
              'nonce "0x0"
              'value "0x1"
              'input "0x"
              'gas "0x5208"
              'gasPrice "0x6fc23ac00"
              'v "0xf4f6"
              'r "0xbbfa8af4971395f4254befd93c53c020fb096fc451369a7dc6496814972c5948"
              's "0x17e6be4dd1cdb05aa9f72da7d69aa2af9d5c619ad2d29b538f7cf16e40a21411"))
   '(define withdrawal-json
      (hasheq 'index "0x7"
              'validatorIndex "0x2a"
              'address "0x70997970c51812dc3a010c7d01b50e0d17dc79c8"
              'amount "0x3b9aca00"))
   '(define block-json
      (hasheq 'hash "0x56268c1258891dd669aacbe1c854f83204063dd979b3207267179897f8e45d7c"
              'parentHash "0xcf3edcafefb348d27cb299d18f73cbcc4e93a912168b6291369a3fc8e0580e5b"
              'stateRoot "0xb1b8d88a4b0a2acaaa60e14245dc7d794bcce5a13d918af30890c565db667608"
              'transactionsRoot
              "0x681c8e89df028e0c0d0fb8c3c3dc8a4185b9ea50aab92f381704fd7cfa5a1f52"
              'receiptsRoot "0xdfeff9dad83b6f7eb62afe83ba8adff1d0951e31f085553500598d2a77725114"
              'logsBloom (string-append "0x" (make-string 512 #\0))
              'number "0x1"
              'gasLimit "0x1c9c380"
              'gasUsed "0x5208"
              'timestamp "0x6b02118f"
              'baseFeePerGas "0x3b9aca00"
              'withdrawals (list withdrawal-json)
              'transactions
              '("0x4a02a85a61dbc92fec29ffa220781b27b2c6bc91527b22a04af286791e41c28a")))
   '(define proof-json
      (hasheq 'address "0x00000000000000000000000000000000000c0de0"
              'balance "0x0"
              'nonce "0x0"
              'codeHash "0xc5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470"
              'storageHash "0xd31c9cc683276903edda1ff6d3630cb20cd38098294ff49df15fca0f71b06195"
              'accountProof
              '("0xf90191a00a699d20f95a8ac475ef0cf447d12ba97d881fffd3baa6a4509a9dfb8f8da886a01689b2a5203afd9ea0a0ca3765e4a538c7176e53eac1f8307a344ffc3c61765580a0d4d73c7f221617e0bfb2d26079b1c2011f3670e79cf1cb67042ee1f20055c79aa037658e942168bc0b2a5e6b7278ff4aadd9e919f7ae5768dc98b36eb3761508c1a07e56f2f326dc0a6bb22a0fdc58af094cd465ab4a27c9aaaef9413be1da26cb57a0677b979f0c18af4c8b4368a597e98966481bcd12f7ba840fc06aa1bc0b65dd6180a04b29efa44ecf50c19b34950cf1d0f05e00568bcc873120fbea9a4e8439de0962a0d0a1bfe5b45d2d863a794f016450a4caca04f3b599e8d1652afca8b752935fd880a0bf9b09e442e044778b354abbadb5ec049d7f5e8b585c3966d476c4fbc9a181d280a0790246e443226568e8e28a7a70e77c5054bb012bdf72e505ee44786476232a47a0213ebe73c28294598d6317486f3cdecd5409542531cf7dfbba30cc1710dda25fa0e5c557a0ce3894afeb44c37f3d24247f67dc76a174d8cacc360c1210eef60a7680"
                "0xf851a0aec789c3ba1ee156598acd6685bbf908d219a8eb220abbb92d58b7469e2de3d08080808080808080808080a09c190b615e7b7c7447f630cfad7a2f99d31205f206af72f0bea13e1a2dd47bd080808080"
                "0xf869a020956037ac9963a790efcf5b112adb3962a55fc6449ecfae3518ffe7567e9267b846f8448080a0d31c9cc683276903edda1ff6d3630cb20cd38098294ff49df15fca0f71b06195a0c5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470")
              'storageProof
              (list (hasheq 'key "0x0000000000000000000000000000000000000000000000000000000000000003"
                            'value "0x63"
                            'proof
                            '("0xe3a120c2575a0e9e593c00f959f8c92f12db2869c3395a3b0502d05e2516446f71f85b63")))))))

(define (guide-introduction tag)
  (para "For an introduction, see " (secref tag) " in the Guide."))

(define-runtime-path token-directory "../examples/contracts/out/Token.sol")
(define-runtime-path permit-directory "../examples/contracts/out/Permit.sol")

;; A fixed start time and one second between blocks make every recording the same.
(define (live-anvil-eval directory)
  (define ev
    (parameterize ([sandbox-memory-limit #f]
                   [sandbox-eval-limits #f]
                   [sandbox-security-guard current-security-guard]
                   [sandbox-path-permissions '((exists "/"))])
      (make-base-eval '(require racket/list racket/match web3))))
  (ev '(current-provider (anvil-provider (start-anvil #:args '("--timestamp" "1767225600")))))
  (ev '(rpc-call "anvil_setBlockTimestampInterval" '(1)))
  (when directory
    (call-in-sandbox-context ev (lambda () (current-directory directory))))
  ev)

(define (anvil-version ev)
  (ev '(rpc-call "web3_clientVersion" '())))

(define-syntax-parse-rule (make-anvil-eval chapter:str
                                           (~optional (~seq #:directory directory:expr)
                                                      #:defaults ([directory #'#f])))
  #:do [(define log (chapter-log (syntax-e #'chapter)))
        (when (file-exists? log)
          (register-external-file log))]
  #:fail-when (and (eq? (docs-mode) 'replay) (not (file-exists? log)))
              (format "~a does not exist; record it with `~a ~a`"
                      log
                      record-command
                      (syntax-e #'chapter))
  (make-logged-eval (docs-mode)
                    (chapter-log chapter)
                    (lambda () (live-anvil-eval directory))
                    #:recorded-with anvil-version))

(define (replay-eval recording)
  (define ev (make-base-eval '(require racket/list racket/match web3)))
  (ev `(current-provider
        (let ([answers ,(list 'quote (recorded-answers recording))])
          (mock-provider
           (lambda (method params)
             (hash-ref answers (list method params)
                       (lambda ()
                         (raise-rpc-error method -32601
                                          (format "not recorded: ~s" params)))))))))
  ev)

(define-syntax-parse-rule (make-mainnet-eval)
  #:do [(register-external-file (mainnet-recording))]
  (replay-eval (mainnet-recording)))

(begin-for-syntax
  ;; racketmod lays the #lang line out by its source location: the line above the first form.
  (define (lang-above form)
    (datum->syntax #'here
                   'racket/base
                   (vector (syntax-source form)
                           (sub1 (syntax-line form))
                           (syntax-column form)
                           (sub1 (syntax-position form))
                           1)))

  (define (file->module-name file)
    (string->symbol (regexp-replace #rx"[.]rkt$" (syntax-e file) ""))))

(define-syntax-parse-rule (module-example #:eval ev:expr #:file file:str first-form form ...)
  #:with lang (lang-above #'first-form)
  #:with name (datum->syntax #'here (file->module-name #'file))
  (cons (racketmod #:file file lang first-form form ...)
        (module-output ev '(module name lang first-form form ...) 'name)))

(define (module-output ev module-form name)
  (get-output ev)
  (get-error-output ev)
  (ev module-form)
  (ev `(require ',name))
  (define lines
    (append (output-lines (get-output ev) racketoutput)
            (output-lines (get-error-output ev) racketerror)))
  (if (null? lines)
      '()
      (list (nested #:style 'code-inset (tabular (map list lines))))))

(define (output-lines text style)
  (for/list ([line (in-lines (open-input-string text))])
    (for/list ([piece (in-list (regexp-match* #px" +|[^ ]+" line))])
      (if (char=? (string-ref piece 0) #\space)
          (hspace (string-length piece))
          (style (literal piece))))))

(define hash-string-contract (racket (and/c string? #px"^0x[0-9a-f]{64}$")))
(define hash-argument-contract (racket (and/c string? #px"^0x[0-9a-fA-F]{64}$")))
(define data-argument-contract (racket (or/c bytes? (and/c string? #px"^0x(?:[0-9a-fA-F]{2})*$"))))

(define-syntax-parse-rule (defproc/fields (name:id positional ...)
                            #:value value-row
                            #:data (data ...)
                            #:gas [gas-kw:keyword gas:id]
                            #:before-options (before ...)
                            #:after-options (after ...)
                            result:expr body ...)
  (defproc (name positional ...
            value-row
            data ...
            [#:nonce nonce (or/c #f uint64/c) #f]
            [gas-kw gas (or/c #f uint64/c) #f]
            [#:chain-id chain-id (or/c #f uint64/c) #f]
            [#:type type (or/c #f 0 1 2) #f]
            [#:gas-price gas-price (or/c #f uint256/c) #f]
            [#:max-priority-fee-per-gas max-priority-fee-per-gas (or/c #f uint256/c) #f]
            [#:max-fee-per-gas max-fee-per-gas (or/c #f uint256/c) #f]
            [#:access-list access-list (or/c #f access-list/c) #f]
            before ...
            [#:errors errors (listof (or/c string? abi-signature?)) '()]
            [#:provider provider (or/c #f provider?) (current-provider)]
            after ...)
    result
    body ...))

(begin-for-syntax
  (define-splicing-syntax-class waiting
    (pattern (~seq #:waiting)
             #:with (row ...)
             #'([#:confirmations confirmations
                                 (or/c exact-positive-integer? "safe" "finalized") 1]
                [#:timeout timeout (or/c #f (and/c real? (not/c nan?))) 120]
                [#:interval interval (or/c #f (>=/c 0)) #f]
                [#:check-replacement? check-replacement? boolean? #f]))
    (pattern (~seq)
             #:with (row ...) #'())))

(define-syntax-parse-rule (defproc/contract (name:id positional ...)
                            (~optional (~seq #:more (more ...)) #:defaults ([(more 1) '()]))
                            wait:waiting
                            result:expr body ...)
  (defproc/fields (name positional ...
                   [#:from from (or/c #f address? signer?) (current-account)])
    #:value [#:value value uint256/c 0]
    #:data ()
    #:gas [#:gas gas]
    #:before-options (more ... wait.row ...)
    #:after-options ()
    result
    body ...))

(define-syntax-parse-rule (defproc/filling (name:id positional ...)
                            (~optional (~seq #:more (more ...)) #:defaults ([(more 1) '()]))
                            wait:waiting
                            result:expr body ...)
  (defproc/fields (name positional ...)
    #:value [#:value value uint256/c 0]
    #:data ([#:data data bytes? #""])
    #:gas [#:gas-limit gas-limit]
    #:before-options ()
    #:after-options (more ... wait.row ...)
    result
    body ...))

(define-syntax-parse-rule (defproc/changing (name:id positional ...) wait:waiting
                            result:expr body ...)
  (defproc/fields (name positional ... [#:to to (or/c #f address?) #f])
    #:value [#:value value (or/c #f uint256/c) #f]
    #:data ([#:data data (or/c #f bytes?) #f])
    #:gas [#:gas-limit gas-limit]
    #:before-options ()
    #:after-options (wait.row ...)
    result
    body ...))
