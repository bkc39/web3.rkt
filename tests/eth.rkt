#lang racket/base

(module+ test
  (require json
           (only-in racket/contract flat-contract-predicate)
           (only-in racket/list drop-right list-set)
           (only-in racket/match match match-define match-lambda match-lambda**)
           (only-in racket/string string-prefix? string-split)
           rackunit
           web3
           (only-in "helpers/results.rkt"
                    account-proof-json/keys
                    block-json
                    full-block-json
                    receipt-json
                    transaction-info-json/0)
           (only-in "abi-gen.rkt" random-bytes)
           (only-in "helpers/accounts.rkt" random-natural)
           (only-in "util.rkt" check-blames-here filled-hash first-lines max-word raised seeded))

  (define addr "0x00000000000000000000000000000000000c0de0")
  (define mined-hash (hash-ref full-block-json 'hash))
  (define a-block (jsexpr->block full-block-json))
  (define a-transaction (jsexpr->transaction-info transaction-info-json/0))
  (define a-receipt (jsexpr->receipt receipt-json))
  (define receipt-hash (hash-ref receipt-json 'transactionHash))
  (define transaction-hash (hash-ref transaction-info-json/0 'hash))
  (define a-log (hasheq 'address addr 'topics '() 'data "0x"))
  (define a-tx (hasheq 'from addr 'to addr 'data "0x"))
  (define a-query (hasheq 'address addr 'fromBlock "earliest"))
  (define history (hasheq 'oldestBlock "0x10" 'baseFeePerGas '("0x7" "0x7")
                          'gasUsedRatio '(0.5) 'reward '(("0x1" "0x2" "0x3"))))
  (define a-history (jsexpr->fee-history history))
  (define unrewarded (hash-remove history 'reward))
  (define an-access-list (hasheq 'accessList '() 'gasUsed "0x5208"))
  (define zero-word (filled-hash #\0))
  (define word-255 (string-append "0x" (make-string 62 #\0) "ff"))
  (define two-slot-proof (account-proof-json/keys (list zero-word word-255)))
  (define a-hash (filled-hash #\a))

  (define (upcase-hex s)
    (string-append "0x" (string-upcase (substring s 2))))
  (define b-hash (filled-hash #\b))

  (define endpoints
    `([,eth-blob-base-fee () "eth_blobBaseFee" () "0x1" 1]
      [,eth-get-balance (,addr "latest") "eth_getBalance" (,addr "latest") "0x2a" 42]
      [,eth-get-transaction-count (,addr 16) "eth_getTransactionCount" (,addr "0x10") "0x3" 3]
      [,eth-fee-history (4 16 (1/2 25 75.5)) "eth_feeHistory" ("0x4" "0x10" (0.5 25 75.5))
                        ,history ,a-history]
      [,eth-fee-history (1 "latest" ()) "eth_feeHistory" ("0x1" "latest" ()) ,unrewarded
                        ,(jsexpr->fee-history unrewarded)]
      [,eth-get-proof (,addr (0 255) "latest")
                      "eth_getProof" (,addr (,zero-word ,word-255) "latest") ,two-slot-proof
                      ,(jsexpr->account-proof two-slot-proof)]
      [,eth-get-block-by-hash (,mined-hash #:full-transactions? #t) "eth_getBlockByHash"
                              (,mined-hash #t) ,full-block-json ,a-block]
      [,eth-get-block-by-number (1) "eth_getBlockByNumber" ("0x1" #f) ,block-json
                                ,(jsexpr->block block-json)]
      [,eth-get-block-receipts (16) "eth_getBlockReceipts" ("0x10") (,receipt-json) (,a-receipt)]
      [,eth-get-transaction-receipt (,receipt-hash) "eth_getTransactionReceipt" (,receipt-hash)
                                    ,receipt-json ,a-receipt]
      [,eth-get-block-receipts ("safe") "eth_getBlockReceipts" ("safe") () ()]
      [,eth-get-transaction-by-block-hash-and-index
       (,mined-hash 0) "eth_getTransactionByBlockHashAndIndex" (,mined-hash "0x0")
       ,transaction-info-json/0 ,a-transaction]
      [,eth-get-transaction-by-block-number-and-index
       ("latest" 0) "eth_getTransactionByBlockNumberAndIndex" ("latest" "0x0")
       ,transaction-info-json/0 ,a-transaction]
      [,eth-get-transaction-by-hash (,transaction-hash) "eth_getTransactionByHash"
                                    (,transaction-hash) ,transaction-info-json/0 ,a-transaction]
      [,eth-get-raw-transaction-by-hash (,a-hash) "eth_getRawTransactionByHash" (,a-hash)
                                        "0x02F8" #"\2\370"]
      [,eth-call (,a-tx "latest") "eth_call" (,a-tx "latest") "0x002a" #"\0*"]
      [,eth-get-code (,addr 16) "eth_getCode" (,addr "0x10") "0x" #""]
      [,eth-get-storage-at (,addr 1 "latest") "eth_getStorageAt" (,addr "0x1" "latest") "0x2a"
                           ,(word->bytes 42)]
      [,eth-sign (,addr #"hi") "eth_sign" (,addr "0x6869") "0xab" #"\253"]
      [,eth-sign-transaction (,a-tx) "eth_signTransaction" (,a-tx) "0x02ab" #"\2\253"]
      [,eth-send-raw-transaction (#"\2\253") "eth_sendRawTransaction" ("0x02ab") ,(upcase-hex a-hash)
                                 ,a-hash]
      [,web3-sha3 ("0x68") "web3_sha3" ("0x68") ,a-hash ,a-hash]
      [,eth-create-access-list (,a-tx "pending") "eth_createAccessList" (,a-tx "pending")
                               ,an-access-list ,an-access-list]
      [,eth-new-filter (,a-query) "eth_newFilter" (,a-query) "0x1f" "0x1f"]
      [,eth-new-block-filter () "eth_newBlockFilter" () "0x2" "0x2"]
      [,eth-new-pending-transaction-filter () "eth_newPendingTransactionFilter" () "0x3" "0x3"]
      [,eth-get-filter-changes ("0x1f") "eth_getFilterChanges" ("0x1f") (,a-log) (,a-log)]
      [,eth-get-filter-changes ("0x2") "eth_getFilterChanges" ("0x2") ("0xbb") ("0xbb")]
      [,eth-get-filter-changes ("0x3") "eth_getFilterChanges" ("0x3") () ()]
      [,eth-get-filter-logs ("0x1f") "eth_getFilterLogs" ("0x1f") (,a-log) (,a-log)]
      [,eth-uninstall-filter ("0x1f") "eth_uninstallFilter" ("0x1f") #t #t]
      [,eth-uninstall-filter ("0x1f") "eth_uninstallFilter" ("0x1f") #f #f]))

  (define (apply-with-provider procedure arguments provider)
    (let split ([arguments arguments] [positional '()] [keywords `((#:provider . ,provider))])
      (match arguments
        ['()
         (define sorted (sort keywords keyword<? #:key car))
         (keyword-apply procedure (map car sorted) (map cdr sorted) (reverse positional))]
        [(list* (? keyword? keyword) value more)
         (split more positional (cons (cons keyword value) keywords))]
        [(cons value more) (split more (cons value positional) keywords)])))

  (define (call-mocked procedure arguments method answer)
    (define node (mock-provider (hash method answer)))
    (define result (apply-with-provider procedure arguments node))
    (list result (mock-provider-calls node)))

  (define (unexpected-message procedure arguments method answer)
    (with-handlers ([exn:fail:web3? exn-message])
      (call-mocked procedure arguments method answer)))

  (test-case "E1: each endpoint sends its method and converted parameters"
    (for ([row (in-list endpoints)])
      (match-define (list procedure arguments method params answer _) row)
      (match-define (list _ calls) (call-mocked procedure arguments method answer))
      (check-equal? calls (list (cons method params)) method)))

  (test-case "E2: each endpoint returns the node's answer"
    (for ([row (in-list endpoints)])
      (match-define (list procedure arguments method _ answer expected) row)
      (match-define (list result _) (call-mocked procedure arguments method answer))
      (check-equal? result expected method)))

  (define reads-of-state
    (list eth-get-balance
          eth-get-transaction-count
          eth-get-code
          eth-get-storage-at
          eth-get-proof
          eth-call
          eth-create-access-list))

  (test-case "a read of state without its block sends \"latest\" for it, with the same result"
    (define rows
      (filter (match-lambda [(cons procedure _) (memq procedure reads-of-state)]) endpoints))
    (check-equal? (length rows) (length reads-of-state))
    (for ([row (in-list rows)])
      (match-define (list procedure arguments method params answer expected) row)
      (define at-latest (list-set params (sub1 (length params)) "latest"))
      (check-equal? (call-mocked procedure (drop-right arguments 1) method answer)
                    (list expected (list (cons method at-latest)))
                    method)))

  (test-case "E3: a missing typed object or raw transaction is #f"
    (for ([row (in-list `([,eth-get-block-receipts ("latest") "eth_getBlockReceipts" null]
                          [,eth-get-transaction-receipt (,a-hash) "eth_getTransactionReceipt" null]
                          [,eth-get-transaction-by-hash (,a-hash) "eth_getTransactionByHash" null]
                          [,eth-get-transaction-by-block-hash-and-index
                           (,b-hash 0) "eth_getTransactionByBlockHashAndIndex" null]
                          [,eth-get-transaction-by-block-number-and-index
                           (16 0) "eth_getTransactionByBlockNumberAndIndex" null]
                          [,eth-get-block-by-hash (,b-hash) "eth_getBlockByHash" null]
                          [,eth-get-block-by-number ("latest" #:full-transactions? #t)
                                                    "eth_getBlockByNumber" null]
                          [,eth-get-raw-transaction-by-hash (,a-hash) "eth_getRawTransactionByHash"
                                                            null]
                          [,eth-get-raw-transaction-by-hash (,a-hash) "eth_getRawTransactionByHash"
                                                            "0x"]))])
      (match-define (list procedure arguments method answer) row)
      (match-define (list result _) (call-mocked procedure arguments method answer))
      (check-false result method)))

  (define sixty-five-digits (string-append "0x1" (make-string 64 #\0)))

  (define malformed
    `([,eth-get-raw-transaction-by-hash (,a-hash) "eth_getRawTransactionByHash" "0x123"
                                        "eth_getRawTransactionByHash: malformed raw transaction from the node: \"0x123\""]
      [,eth-get-raw-transaction-by-hash (,a-hash) "eth_getRawTransactionByHash" 42
                                        "eth_getRawTransactionByHash: malformed raw transaction from the node: 42"]
      [,eth-call (,a-tx "latest") "eth_call" "0x123"
                 "eth_call: malformed return data from the node: \"0x123\""]
      [,eth-get-code (,addr "latest") "eth_getCode" 42
                     "eth_getCode: malformed code from the node: 42"]
      [,eth-get-storage-at (,addr 0 "latest") "eth_getStorageAt" "0x"
                           "eth_getStorageAt: malformed storage word from the node: \"0x\""]
      [,eth-get-storage-at (,addr 0 "latest") "eth_getStorageAt" ,sixty-five-digits
                           ,(format "eth_getStorageAt: malformed storage word from the node: ~s"
                                    sixty-five-digits)]
      [,eth-get-storage-at (,addr 0 "latest") "eth_getStorageAt" "0xzz"
                           "eth_getStorageAt: malformed storage word from the node: \"0xzz\""]
      [,eth-get-storage-at (,addr 0 "latest") "eth_getStorageAt" null
                           "eth_getStorageAt: malformed storage word from the node: 'null"]
      [,eth-sign (,addr "0x68") "eth_sign" "0xabc"
                 "eth_sign: malformed signature from the node: \"0xabc\""]
      [,eth-sign-transaction (,a-tx) "eth_signTransaction" ,(hasheq 'tx (hasheq))
                             "eth_signTransaction: malformed raw transaction from the node: '#hasheq((tx . #hasheq()))"]
      [,eth-sign-transaction (,a-tx) "eth_signTransaction" ,(hasheq 'raw 5)
                             "eth_signTransaction: malformed raw transaction from the node: 5"]
      [,eth-send-raw-transaction ("0x02") "eth_sendRawTransaction" 42
                                 "eth_sendRawTransaction: malformed transaction hash from the node: 42"]
      [,web3-sha3 ("0x68") "web3_sha3" "0x12"
                  "web3_sha3: malformed digest from the node: \"0x12\""]
      [,eth-fee-history (1 "latest" ()) "eth_feeHistory" "0x1"
                        "eth_feeHistory: unexpected result \"0x1\""]
      [,eth-fee-history (1 "latest" ()) "eth_feeHistory" null
                        "eth_feeHistory: unexpected result 'null"]
      [,eth-blob-base-fee () "eth_blobBaseFee" "0x" "eth_blobBaseFee: unexpected result \"0x\""]
      [,eth-blob-base-fee () "eth_blobBaseFee" "10" "eth_blobBaseFee: unexpected result \"10\""]
      [,eth-blob-base-fee () "eth_blobBaseFee" null "eth_blobBaseFee: unexpected result 'null"]
      [,eth-get-block-by-hash (,b-hash) "eth_getBlockByHash" "0xbb"
                              "eth_getBlockByHash: unexpected result \"0xbb\""]
      [,eth-get-block-receipts ("latest") "eth_getBlockReceipts" ("0xaa")
                               "eth_getBlockReceipts: malformed receipt in receipts 0 from the node: \"0xaa\""]
      [,eth-get-block-receipts ("latest") "eth_getBlockReceipts" ,(hasheq)
                               "eth_getBlockReceipts: unexpected result '#hasheq()"]
      [,eth-get-block-receipts ("latest") "eth_getBlockReceipts"
                               (,(hash-set receipt-json 'gasUsed "zz"))
                               "eth_getBlockReceipts: malformed receipt gas used in receipts 0 from the node: \"zz\""]
      [,eth-get-transaction-receipt (,a-hash) "eth_getTransactionReceipt"
                                    ,(hash-set receipt-json 'gasUsed "zz")
                                    "eth_getTransactionReceipt: malformed receipt gas used from the node: \"zz\""]
      [,eth-get-transaction-receipt (,a-hash) "eth_getTransactionReceipt" 42
                                    "eth_getTransactionReceipt: unexpected result 42"]
      [,eth-get-transaction-by-block-hash-and-index
       (,b-hash 0) "eth_getTransactionByBlockHashAndIndex" ()
       "eth_getTransactionByBlockHashAndIndex: unexpected result '()"]
      [,eth-get-transaction-by-block-hash-and-index
       (,b-hash 0) "eth_getTransactionByBlockHashAndIndex" ,(hash-set transaction-info-json/0 'gas "zz")
       "eth_getTransactionByBlockHashAndIndex: malformed transaction gas limit from the node: \"zz\""]
      [,eth-get-transaction-by-hash (,transaction-hash) "eth_getTransactionByHash"
                                    ,(hash-set transaction-info-json/0 'gas "zz")
                                    "eth_getTransactionByHash: malformed transaction gas limit from the node: \"zz\""]
      [,eth-get-transaction-by-hash (,a-hash) "eth_getTransactionByHash" "0xaa"
                                    "eth_getTransactionByHash: unexpected result \"0xaa\""]
      [,eth-get-transaction-by-hash (,(filled-hash #\c)) "eth_getTransactionByHash"
                                    ,transaction-info-json/0
                                    ,(format "eth_getTransactionByHash: malformed transaction hash from the node: ~s"
                                             transaction-hash)]
      [,eth-get-transaction-by-block-number-and-index
       (16 0) "eth_getTransactionByBlockNumberAndIndex" ()
       "eth_getTransactionByBlockNumberAndIndex: unexpected result '()"]
      [,eth-get-proof (,addr () "latest") "eth_getProof" null
                      "eth_getProof: malformed account proof from the node: 'null"]
      [,eth-create-access-list (,a-tx "latest") "eth_createAccessList" ()
                               "eth_createAccessList: unexpected result '()"]
      [,eth-new-filter (,a-query) "eth_newFilter" 1 "eth_newFilter: unexpected result 1"]
      [,eth-new-filter (,a-query) "eth_newFilter" "abc"
                       "eth_newFilter: unexpected result \"abc\""]
      [,eth-get-filter-changes ("0x1") "eth_getFilterChanges" (1)
                               "eth_getFilterChanges: unexpected result '(1)"]
      [,eth-get-filter-changes ("0x1") "eth_getFilterChanges" null
                               "eth_getFilterChanges: unexpected result 'null"]
      [,eth-get-filter-logs ("0x1") "eth_getFilterLogs" ("0xaa")
                            "eth_getFilterLogs: unexpected result '(\"0xaa\")"]
      [,eth-uninstall-filter ("0x1") "eth_uninstallFilter" "0x1"
                             "eth_uninstallFilter: unexpected result \"0x1\""]))

  (test-case "E4: a malformed result raises exn:fail:web3 naming the method"
    (for ([row (in-list malformed)])
      (match-define (list procedure arguments method answer message) row)
      (check-equal? (unexpected-message procedure arguments method answer) message)
      (define e (raised (lambda () (call-mocked procedure arguments method answer))))
      (check-false (exn:fail:contract? e) message)))

  (define bad-arguments
    `([,eth-fee-history (0 "latest" ())]
      [,eth-fee-history (1 "newest" ())]
      [,eth-fee-history (1 "latest" (101))]
      [,eth-fee-history (1 "latest" (75 25))]
      [,eth-fee-history (1 "latest" (50 50))]
      [,eth-fee-history (1 "latest" (0.3333333333333333 1/3))]
      [,eth-fee-history (1 "latest" (+nan.0))]
      [,eth-fee-history (1 "latest" (-1))]
      [,eth-get-block-by-hash (,b-hash #:full-transactions? yes)]
      [,eth-get-block-receipts ("head")]
      [,eth-get-block-receipts (-1)]
      [,eth-get-transaction-by-block-hash-and-index (,b-hash -1)]
      [,eth-get-transaction-by-block-number-and-index ("latest" -1)]
      [,eth-get-proof (,addr (-1) "latest")]
      [,eth-get-proof (,addr (,(expt 2 256)) "latest")]
      [,eth-get-proof (,addr "0x0" "latest")]
      [,eth-create-access-list (,(hasheq 'from (void)) "latest")]
      [,eth-new-filter (x)]
      [,eth-get-filter-changes (1)]
      [,eth-uninstall-filter ("1")]))

  (test-case "E5: bad arguments blame the caller"
    (define node (mock-provider (lambda (method params) 'null)))
    (for ([row (in-list bad-arguments)])
      (match-define (list procedure arguments) row)
      (check-blames-here (apply-with-provider procedure arguments node)))
    (for ([row (in-list endpoints)])
      (match-define (list procedure arguments _ _ _ _) row)
      (check-blames-here (apply-with-provider procedure arguments 'nope))))

  (test-case "a wrong count or an unknown keyword is refused by counts and keywords"
    (check-equal? (first-lines (lambda () (eth-get-balance)))
                  '("eth-get-balance: contract violation"
                    "  expected: 1 argument or 2 arguments"
                    "  given: 0 arguments"))
    (check-equal? (first-lines (lambda () (eth-get-balance addr "latest" 1)))
                  '("eth-get-balance: contract violation"
                    "  expected: 1 argument or 2 arguments"
                    "  given: 3 arguments"))
    (check-equal? (first-lines (lambda () (eth-get-block-by-number "latest" #:block 1)))
                  '("eth-get-block-by-number: contract violation"
                    "  expected: keywords #:full-transactions?, #:provider"
                    "  given: keyword #:block"))
    (check-equal? (cadr (first-lines (lambda () (eth-get-balance addr "head"))))
                  "  expected: block-param/c")
    (check-blames-here (eth-fee-history 1 "latest" #:provider (mock-provider (hash)))))

  (test-case "a bad argument's blame points at the endpoint's definition"
    (define message (exn-message (raised (lambda () (eth-chain-id #:provider 'nope)))))
    (check-regexp-match #rx"at:[ \n]+[^\n]*/eth[.]rkt:[0-9]+[.:][0-9]+" message)
    (check-false (regexp-match? #rx"rpc[.]rkt" message)))

  (test-case "an endpoint is a first-class procedure"
    (define node (mock-provider (hash "eth_chainId" "0x7a69" "eth_getBalance" "0x1")))
    (check-equal? (object-name eth-chain-id) 'eth-chain-id)
    (check-equal? (object-name eth-get-balance) 'eth-get-balance)
    (check-equal? (procedure-arity eth-get-balance) (arity-at-least 0))
    (check-equal? (keyword-apply eth-chain-id '(#:provider) (list node) '()) 31337)
    (check-equal? (apply eth-get-balance addr '("latest") #:provider node) 1)
    (with-provider node
      (check-equal? (map eth-get-balance (list addr addr) '(1 "latest")) '(1 1))
      (check-blames-here (map eth-get-balance (list addr) '("head")))))

  (test-case "E6: existing endpoints blame the caller"
    (parameterize ([current-provider (mock-provider (hash "eth_getBalance" "0x0"))])
      (check-blames-here (eth-get-balance 'x "latest"))
      (check-blames-here (eth-chain-id #:provider 'nope))))

  (test-case "E7: percentiles are JSON numbers"
    (match-define (list _ (list (list _ _ _ percentiles)))
      (call-mocked eth-fee-history '(4 16 (1/2 25 75.5)) "eth_feeHistory" history))
    (check-false (jsexpr? '(1/2 25 75.5)))
    (check-true (jsexpr? percentiles)))

  (define (sent-slots slots)
    (define node
      (mock-provider (match-lambda** [(_ (list _ keys _)) (account-proof-json/keys keys)])))
    (eth-get-proof addr slots "latest" #:provider node)
    (match-define (list (list _ _ sent _)) (mock-provider-calls node))
    sent)

  (test-case "E8: storage slots are 32-byte words"
    (check-equal? (sent-slots (list 0)) (list (string-append "0x" (make-string 64 #\0))))
    (check-equal? (sent-slots (list max-word)) (list (string-append "0x" (make-string 64 #\f))))
    (check-equal? (sent-slots (list 255)) (list (string-append "0x" (make-string 62 #\0) "ff"))))

  (test-case "E9: filter ids pass back verbatim"
    (define node (mock-provider (hash "eth_newFilter" "0x01ab" "eth_getFilterChanges" '())))
    (check-equal? (eth-get-filter-changes (eth-new-filter a-query #:provider node) #:provider node)
                  '())
    (check-equal? (mock-provider-calls node)
                  `(("eth_newFilter" ,a-query) ("eth_getFilterChanges" "0x01ab"))))

  (test-case "E10: quantities are strict"
    (for ([row (in-list `([,eth-blob-base-fee "eth_blobBaseFee"] [,eth-chain-id "eth_chainId"]))])
      (match-define (list procedure method) row)
      (check-equal? (unexpected-message procedure '() method "0x")
                    (format "~a: unexpected result \"0x\"" method))
      (check-equal? (call-mocked procedure '() method "0x0001") `(1 ((,method))))
      (check-equal? (unexpected-message procedure '() method sixty-five-digits)
                    (format "~a: unexpected result ~s" method sixty-five-digits))))

  (test-case "E11: a bad block parameter's violation says block-param/c"
    (define e (raised (lambda () (eth-get-balance addr "head" #:provider (mock-provider (hash))))))
    (check-regexp-match #rx"expected: block-param/c" (exn-message e)))

  (define (passes? contract value)
    ((flat-contract-predicate contract) value))

  (test-case "reward percentiles increase strictly as the node reads them"
    (for ([percentiles (in-list '(() (0) (1/2 25 75.5) (0 100)))])
      (check-true (passes? reward-percentiles/c percentiles) (format "~s" percentiles)))
    (for ([percentiles (in-list '((50 50) (0.3333333333333333 1/3) (25 1/2) (101) x))])
      (check-false (passes? reward-percentiles/c percentiles) (format "~s" percentiles)))
    (define e (raised (lambda ()
                        (eth-fee-history 1 "latest" '(50 50) #:provider (mock-provider (hash))))))
    (check-regexp-match #rx"expected: reward-percentiles/c" (exn-message e)))

  (test-case "a storage slot is a 256-bit word"
    (for ([slot (in-list (list 0 max-word))])
      (check-true (passes? storage-slot/c slot)))
    (for ([slot (in-list (list -1 (add1 max-word) "0x0"))])
      (check-false (passes? storage-slot/c slot)))
    (define e (raised (lambda ()
                        (eth-get-proof addr '(-1) "latest" #:provider (mock-provider (hash))))))
    (check-regexp-match #rx"expected: storage-slot/c" (exn-message e)))

  (test-case "E12: logs are hash tables"
    (check-equal? (unexpected-message eth-get-logs (list a-query) "eth_getLogs" '("0xaa"))
                  "eth_getLogs: unexpected result '(\"0xaa\")"))

  (test-case "E13: a block hash is hex"
    (parameterize ([current-provider (mock-provider (hash "eth_getBlockTransactionCountByHash"
                                                          "0x1"))])
      (check-blames-here (eth-get-block-transaction-count-by-hash "bb"))))

  (define checksummed "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAed")
  (define wrong-checksum "0x5aAeb6053F3E94C9b9A09f33669435E7Ef1BeAeD")

  (define address-arguments
    `([,eth-get-balance 0 (,addr "latest")]
      [,eth-get-storage-at 0 (,addr 0 "latest")]
      [,eth-get-transaction-count 0 (,addr "latest")]
      [,eth-get-code 0 (,addr "latest")]
      [,eth-get-proof 0 (,addr () "latest")]
      [,eth-sign 0 (,addr "0x00")]
      [,anvil-set-code 0 (,addr "0x00")]
      [,anvil-set-balance 0 (,addr 1)]
      [,anvil-set-storage-at 0 (,addr 0 ,zero-word)]
      [,anvil-impersonate-account 0 (,addr)]
      [,anvil-stop-impersonating-account 0 (,addr)]))

  (define hash-arguments
    `([,eth-get-block-by-hash 0 (,mined-hash)]
      [,eth-get-block-transaction-count-by-hash 0 (,mined-hash)]
      [,eth-get-transaction-by-block-hash-and-index 0 (,mined-hash 0)]
      [,eth-get-transaction-by-hash 0 (,transaction-hash)]
      [,eth-get-transaction-receipt 0 (,receipt-hash)]
      [,eth-get-raw-transaction-by-hash 0 (,transaction-hash)]
      [,debug-trace-transaction 0 (,transaction-hash ,(hasheq))]
      [,wait-for-receipt 0 (,receipt-hash)]))

  (define (sent-argument procedure position arguments value)
    (define node (mock-provider (lambda (method params) 'null)))
    (with-handlers ([exn:fail:web3? void])
      (apply procedure (list-set arguments position value) #:provider node))
    (match (mock-provider-calls node)
      [(cons (cons _ params) _) (list-ref params position)]))

  (define (refused-before-any-call? procedure position arguments value)
    (define node (mock-provider (lambda (method params) 'null)))
    (check-blames-here (apply procedure (list-set arguments position value) #:provider node))
    (null? (mock-provider-calls node)))

  (test-case "an address argument is lowercase, uppercase or checksummed, and sent as given"
    (for* ([row (in-list address-arguments)]
           [good (in-list (list checksummed (string-downcase checksummed) (upcase-hex checksummed)))])
      (match-define (list procedure position arguments) row)
      (check-equal? (sent-argument procedure position arguments good) good
                    (format "~a" (object-name procedure)))))

  (test-case "any other address argument blames the caller before any call"
    (for* ([row (in-list address-arguments)]
           [bad (in-list (list wrong-checksum zero-word 'alice))])
      (match-define (list procedure position arguments) row)
      (check-true (refused-before-any-call? procedure position arguments bad)
                  (format "~a ~s" (object-name procedure) bad)))
    (define e (raised (lambda () (eth-get-balance wrong-checksum "latest"
                                                  #:provider (mock-provider (hash))))))
    (check-regexp-match #rx"^eth-get-balance: not an address: mixed case" (exn-message e))
    (check-regexp-match (regexp-quote wrong-checksum) (exn-message e)))

  (test-case "a slot read or set is a 256-bit word, refused before any request when it is not"
    (for ([procedure+arguments (in-list `((,eth-get-storage-at (,addr 0 "latest"))
                                          (,anvil-set-storage-at (,addr 0 ,zero-word))))])
      (match-define (list procedure arguments) procedure+arguments)
      (define name (format "~a" (object-name procedure)))
      (check-equal? (sent-argument procedure 1 arguments max-word)
                    (string-append "0x" (make-string 64 #\f))
                    name)
      (for ([slot (in-list (list (add1 max-word) -1 "0x0"))])
        (check-true (refused-before-any-call? procedure 1 arguments slot) name))))

  (test-case "anvil sends a storage value given as a number as its word, and code given as bytes"
    (for ([value (list 255 word-255 (word->bytes 255) 0 zero-word (word->bytes 0))]
          [sent (list word-255 word-255 word-255 zero-word zero-word zero-word)])
      (check-equal? (sent-argument anvil-set-storage-at 2 (list addr 0 zero-word) value) sent
                    (format "~s" value)))
    (check-equal? (sent-argument anvil-set-storage-at 2 (list addr 0 zero-word) max-word)
                  (filled-hash #\f))
    (for ([code (list #"\x60\x2a" "0x602a" #"")]
          [sent (list "0x602a" "0x602a" "0x")])
      (check-equal? (sent-argument anvil-set-code 1 (list addr "0x00") code) sent
                    (format "~s" code)))
    (for ([value (list -1 (expt 2 256) 1.5 'x (make-bytes 31 0) (make-bytes 33 0))])
      (check-true (refused-before-any-call? anvil-set-storage-at 2 (list addr 0 zero-word) value)
                  (format "~s" value)))
    (for ([code (list 'x 42 "60" "0x602")])
      (check-true (refused-before-any-call? anvil-set-code 1 (list addr "0x00") code)
                  (format "~s" code))))

  (test-case "a hash argument is 32 bytes of hex in either case"
    (for* ([row (in-list hash-arguments)]
           [bad (in-list (list (substring a-hash 0 64) (string-append a-hash "aa") "0xaa" 'h
                               (string-append "0X" (substring a-hash 2))))])
      (match-define (list procedure position arguments) row)
      (check-true (refused-before-any-call? procedure position arguments bad)
                  (format "~a ~s" (object-name procedure) bad)))
    (define e (raised (lambda () (eth-get-transaction-receipt "0xaa"
                                                              #:provider (mock-provider (hash))))))
    (check-regexp-match #rx"^eth-get-transaction-receipt: not a hash: not 0x and 64 hex digits\n"
                        (exn-message e)))

  (test-case "an uppercase hash argument asks for the hash and accepts its answer"
    (define up-receipt (upcase-hex receipt-hash))
    (define up-block (upcase-hex mined-hash))
    (define up-transaction (upcase-hex transaction-hash))
    (for ([row (in-list `([,eth-get-transaction-receipt (,up-receipt) "eth_getTransactionReceipt"
                                                        (,up-receipt) ,receipt-json ,a-receipt]
                          [,wait-for-receipt (,up-receipt) "eth_getTransactionReceipt"
                                             (,up-receipt) ,receipt-json ,a-receipt]
                          [,eth-get-block-by-hash (,up-block #:full-transactions? #t)
                                                  "eth_getBlockByHash" (,up-block #t)
                                                  ,full-block-json ,a-block]
                          [,eth-get-transaction-by-hash (,up-transaction) "eth_getTransactionByHash"
                                                        (,up-transaction) ,transaction-info-json/0
                                                        ,a-transaction]
                          [,eth-get-transaction-by-block-hash-and-index
                           (,up-block 0) "eth_getTransactionByBlockHashAndIndex" (,up-block "0x0")
                           ,transaction-info-json/0 ,a-transaction]))])
      (match-define (list procedure arguments method params answer expected) row)
      (check-equal? (call-mocked procedure arguments method answer)
                    (list expected (list (cons method params)))
                    method)))

  (test-case "eth-accounts and eth-coinbase return checksummed addresses"
    (check-equal? (call-mocked eth-accounts '() "eth_accounts" (list (string-downcase checksummed)
                                                                     addr))
                  `((,checksummed "0x00000000000000000000000000000000000c0De0") (("eth_accounts"))))
    (check-equal? (call-mocked eth-coinbase '() "eth_coinbase" (upcase-hex checksummed))
                  `(,checksummed (("eth_coinbase")))))

  (test-case "an account that is not an address raises exn:fail:web3 naming the method"
    (for ([row (in-list `([,eth-accounts "eth_accounts" ("0x12")
                                         "eth_accounts: malformed account 0 from the node: \"0x12\""]
                          [,eth-accounts "eth_accounts" 42
                                         "eth_accounts: malformed account from the node: 42"]
                          [,eth-accounts "eth_accounts" null
                                         "eth_accounts: malformed account from the node: 'null"]
                          [,eth-coinbase "eth_coinbase" "0x12"
                                         "eth_coinbase: malformed coinbase from the node: \"0x12\""]
                          [,eth-coinbase "eth_coinbase" 42
                                         "eth_coinbase: malformed coinbase from the node: 42"]
                          [,eth-coinbase "eth_coinbase" null
                                         "eth_coinbase: malformed coinbase from the node: 'null"]))])
      (match-define (list procedure method answer message) row)
      (check-equal? (unexpected-message procedure '() method answer) message)))

  (test-case "an address from the node is respelt in EIP-55, whatever its case"
    (match-define (list receipt _)
      (call-mocked eth-get-transaction-receipt (list receipt-hash) "eth_getTransactionReceipt"
                   (hash-set receipt-json 'from wrong-checksum)))
    (check-equal? (receipt-from receipt) checksummed)
    (check-equal? (log-address (jsexpr->log (hash-set a-log 'address wrong-checksum)))
                  checksummed)
    (check-equal? (call-mocked eth-accounts '() "eth_accounts" (list addr wrong-checksum))
                  `((,(address->checksum-string addr) ,checksummed) (("eth_accounts"))))
    (check-equal? (call-mocked eth-coinbase '() "eth_coinbase" wrong-checksum)
                  `(,checksummed (("eth_coinbase")))))

  (test-case "eth-get-logs gives an address as the node spelt it"
    (define lowercase (string-downcase checksummed))
    (match-define (list logs _)
      (call-mocked eth-get-logs (list a-query) "eth_getLogs"
                   (list (hash-set a-log 'address lowercase))))
    (check-equal? (map (lambda (log) (hash-ref log 'address)) logs) (list lowercase)))

  (define object-endpoints
    `([,eth-call (,a-tx "latest") transaction]
      [,eth-estimate-gas (,a-tx) transaction]
      [,eth-create-access-list (,a-tx "latest") transaction]
      [,eth-send-transaction (,a-tx) transaction]
      [,eth-sign-transaction (,a-tx) transaction]
      [,debug-trace-call (,a-tx "latest" ,(hasheq)) transaction]
      [,trace-call (,a-tx ("trace") "latest") transaction]
      [,eth-get-logs (,a-query) filter]
      [,eth-new-filter (,a-query) filter]))

  (define (access-list-of address)
    (list (hasheq 'address address 'storageKeys (list zero-word))))

  (define object-changes
    `([transaction from ,wrong-checksum ,checksummed "an address"]
      [transaction to ,wrong-checksum null "an address"]
      [transaction to ,wrong-checksum ,(string-downcase checksummed) "an address"]
      [transaction accessList ,(access-list-of wrong-checksum) ,(access-list-of checksummed)
                   "an address"]
      [filter address ,wrong-checksum ,(upcase-hex checksummed) "an address or a list of addresses"]
      [filter address (,addr ,wrong-checksum) (,addr ,checksummed) "an address"]))

  (test-case "an object's addresses are address? values, checked before any call"
    (for* ([endpoint (in-list object-endpoints)]
           [change (in-list object-changes)])
      (match-define (list procedure (and arguments (cons object others)) kind) endpoint)
      (match-define (list change-kind key bad good noun) change)
      (when (eq? kind change-kind)
        (define name (format "~a ~a ~s" (object-name procedure) key bad))
        (define bad-object (hash-set object key bad))
        (define good-object (hash-set object key good))
        (check-true (refused-before-any-call? procedure 0 arguments bad-object) name)
        (define e (raised (lambda () (apply procedure bad-object others
                                            #:provider (mock-provider (hash))))))
        (match-define (list* head argument field _) (string-split (exn-message e) "\n"))
        (check-true (string-prefix? head (format "~a: not ~a: " (object-name procedure) noun))
                    (exn-message e))
        (check-equal? (list argument field) (list "  argument: 1st" (format "  field: ~a" key))
                      name)
        (check-equal? (sent-argument procedure 0 arguments good-object) good-object name))))

  (define (random-case prng hex)
    (list->string (for/list ([c (in-string hex)] [i (in-naturals)])
                    (if (and (> i 1) (zero? (random 2 prng))) (char-upcase c) c))))

  (define data-samples
    (let ([prng (seeded 1 0 6 2 0 0)])
      (for/list ([size (in-list (append (list 0 1 32 65 70) (for/list ([_ (in-range 40)])
                                                               (random 71 prng))))])
        (define bs (random-bytes prng size))
        (list bs (random-case prng (bytes->hex-string bs))))))

  (test-case "data from the node is bytes, whatever the case of its hex"
    (for ([sample (in-list data-samples)])
      (match-define (list bs answer) sample)
      (define name (format "~s" answer))
      (for ([row (in-list `([,eth-call (,a-tx "latest") "eth_call" ,answer]
                            [,eth-get-code (,addr "latest") "eth_getCode" ,answer]
                            [,eth-sign (,addr "0x68") "eth_sign" ,answer]
                            [,eth-sign-transaction (,a-tx) "eth_signTransaction" ,answer]
                            [,eth-sign-transaction (,a-tx) "eth_signTransaction"
                                                   ,(hasheq 'raw answer 'tx (hasheq))]))])
        (match-define (list procedure arguments method node-answer) row)
        (check-equal? (car (call-mocked procedure arguments method node-answer)) bs
                      (format "~a ~a" method name)))
      (check-equal? (car (call-mocked eth-get-raw-transaction-by-hash (list a-hash)
                                      "eth_getRawTransactionByHash" answer))
                    (and (positive? (bytes-length bs)) bs)
                    name)))

  (test-case "a storage word is 32 bytes, its leading zeros put back when the node drops them"
    (define prng (seeded 2 5 6 2 5 6))
    (for ([n (in-list (list 0 1 255 max-word (random-natural prng 32)))])
      (define digits (number->string n 16))
      (define odd-digits (if (odd? (string-length digits)) digits (string-append "0" digits)))
      (define answers
        (append (list (bytes->hex-string (word->bytes n)) (number->hex-string n)
                      (random-case prng (bytes->hex-string (word->bytes n))))
                (if (<= (string-length odd-digits) 64) (list (string-append "0x" odd-digits)) '())))
      (for ([answer (in-list answers)])
        (define word
          (car (call-mocked eth-get-storage-at (list addr 0 "latest") "eth_getStorageAt" answer)))
        (check-equal? word (word->bytes n) answer)
        (check-equal? (bytes->natural word) n answer))))

  (define data-arguments
    `([,eth-send-raw-transaction 0 ("0x")]
      [,eth-sign 1 (,addr "0x")]
      [,web3-sha3 0 ("0x")]
      [,anvil-set-code 1 (,addr "0x")]))

  (define transaction-endpoints
    (filter (match-lambda [(list _ _ kind) (eq? kind 'transaction)]) object-endpoints))

  (define (sent-field procedure arguments key value)
    (match-define (cons object others) arguments)
    (hash-ref (sent-argument procedure 0 arguments (hash-set object key value)) key))

  (test-case "data is sent as lowercase hex whether given as bytes or hex, and hex as given"
    (for ([sample (in-list data-samples)])
      (match-define (list bs mixed) sample)
      (define hex (bytes->hex-string bs))
      (for ([row (in-list data-arguments)])
        (match-define (list procedure position arguments) row)
        (define name (format "~a ~s" (object-name procedure) hex))
        (check-equal? (sent-argument procedure position arguments bs) hex name)
        (check-equal? (sent-argument procedure position arguments hex) hex name)
        (check-equal? (sent-argument procedure position arguments mixed) mixed name))
      (for* ([endpoint (in-list transaction-endpoints)]
             [key (in-list '(data input))])
        (match-define (list procedure arguments _) endpoint)
        (define name (format "~a ~a ~s" (object-name procedure) key hex))
        (check-equal? (sent-field procedure arguments key bs) hex name)
        (check-equal? (sent-field procedure arguments key hex) hex name)
        (check-equal? (sent-field procedure arguments key mixed) mixed name))
      (for ([endpoint (in-list transaction-endpoints)])
        (match-define (list procedure (and arguments (cons object _)) _) endpoint)
        (define name (format "~a ~s" (object-name procedure) hex))
        (check-equal? (sent-argument procedure 0 arguments (hash-set* object 'data bs 'input bs))
                      (hash-set* object 'data hex 'input hex)
                      name)
        (define mutable (hash-copy (hash-set object 'data bs)))
        (check-equal? (sent-argument procedure 0 arguments mutable) (hash-set object 'data hex) name)
        (check-equal? (hash-ref mutable 'data) bs name))))

  (define bad-data (list "0xabc" "0xzz" "abcd" 42 'x (string-append "0x" (make-string 65 #\a))))

  (test-case "data that is not bytes or an even number of hex digits blames the caller unsent"
    (for* ([row (in-list data-arguments)]
           [bad (in-list bad-data)])
      (match-define (list procedure position arguments) row)
      (check-true (refused-before-any-call? procedure position arguments bad)
                  (format "~a ~s" (object-name procedure) bad)))
    (for* ([endpoint (in-list transaction-endpoints)]
           [key (in-list '(data input))]
           [bad (in-list bad-data)])
      (match-define (list procedure (and arguments (cons object others)) _) endpoint)
      (define name (format "~a ~a ~s" (object-name procedure) key bad))
      (check-true (refused-before-any-call? procedure 0 arguments (hash-set object key bad)) name)
      (define e (raised (lambda () (apply procedure (hash-set object key bad) others
                                          #:provider (mock-provider (hash))))))
      (match-define (list* _ argument field _) (string-split (exn-message e) "\n"))
      (check-equal? (list argument field) (list "  argument: 1st" (format "  field: ~a" key))
                    name)))

  (test-case "a malformed answer is shown no longer than the error print width"
    (define answer (string-append "0x" (make-string 200001 #\a)))
    (define message (unexpected-message eth-call (list a-tx "latest") "eth_call" answer))
    (check-regexp-match #rx"^eth_call: malformed return data from the node: " message)
    (check-true (<= (string-length message) (+ 64 (error-print-width))) message)))

