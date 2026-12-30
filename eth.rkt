#lang racket/base

(require racket/contract
         (only-in racket/list append*)
         (only-in racket/match match)
         (only-in "address.rkt" checksum-address?)
         "eth/block.rkt"
         (only-in (submod "eth/block.rkt" internal) jsexpr->block-of jsexpr->fee-history-of)
         "eth/log.rkt"
         "eth/proof.rkt"
         (only-in (submod "eth/proof.rkt" internal) jsexpr->account-proof-of)
         "eth/receipt.rkt"
         "eth/transaction-info.rkt"
         (only-in (submod "eth/receipt.rkt" internal) jsexpr->receipt-of jsexpr->receipt/who)
         (only-in (submod "eth/transaction-info.rkt" internal)
                  jsexpr->transaction-info-in
                  jsexpr->transaction-info-of)
         (only-in "private/argument.rkt" address/c closed-call/c hash-argument/c)
         (only-in "private/eth-params.rkt"
                  block-param/c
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
         (only-in "private/field-contracts.rkt" bytes32/c hash-string/c)
         (only-in "private/node.rkt"
                  node-hash->string
                  node-natural
                  node-quantity->number
                  node-quantity?
                  raise-node-malformed)
         (only-in "private/record.rkt"
                  address-field
                  data-field
                  hash-field
                  list-field
                  read-field
                  record-field
                  word-field)
         "private/who.rkt"
         "rpc.rkt"
         (only-in "typed-data.rkt" typed-data->jsexpr)
         (only-in (submod "typed-data.rkt" internal) typed-data/c)
         (only-in "units.rkt" gwei->wei))

(provide (all-from-out "eth/block.rkt"
                       "eth/log.rkt"
                       "eth/proof.rkt"
                       "eth/receipt.rkt"
                       "eth/transaction-info.rkt")
         block-param/c
         block-param->string
         reward-percentiles/c
         storage-slot/c
         web3-client-version
         web3-sha3
         net-version
         net-listening
         net-peer-count
         eth-protocol-version
         eth-syncing
         eth-coinbase
         eth-chain-id
         eth-mining
         eth-hashrate
         eth-gas-price
         eth-blob-base-fee
         eth-fee-history
         eth-accounts
         eth-block-number
         eth-get-balance
         eth-get-storage-at
         eth-get-transaction-count
         eth-get-proof
         eth-get-block-transaction-count-by-hash
         eth-get-block-transaction-count-by-number
         eth-get-code
         eth-get-block-by-number
         eth-get-block-by-hash
         eth-get-block-receipts
         eth-get-transaction-by-block-hash-and-index
         eth-get-transaction-by-block-number-and-index
         eth-call
         eth-estimate-gas
         eth-create-access-list
         eth-send-transaction
         eth-send-raw-transaction
         eth-sign
         eth-sign-transaction
         eth-sign-typed-data-v4
         eth-get-transaction-by-hash
         eth-get-transaction-receipt
         eth-get-raw-transaction-by-hash
         eth-get-logs
         eth-new-filter
         eth-new-block-filter
         eth-new-pending-transaction-filter
         eth-get-filter-changes
         eth-get-filter-logs
         eth-uninstall-filter
         (contract-out
          [rename max-priority-fee eth-max-priority-fee-per-gas
                  (closed-call/c
                   (->* () (#:provider (or/c #f provider?)) exact-nonnegative-integer?))]
          [wait-for-receipt
           (->* (hash-argument/c)
                (#:timeout real? #:interval (or/c #f (>=/c 0)) #:provider (or/c #f provider?))
                receipt?)]))

(module* internal #f
  (provide call-with-priority-fee-fallback
           chain-id/who
           current-receipt-sleep
           pending-nonce-reader
           wait-for-receipt/who))

(define (quantity->number v)
  (and (node-quantity? v) (node-quantity->number 'quantity->number "quantity" v)))

(define ((nullable reader shape?) who v . arguments)
  (cond
    [(eq? v 'null) #f]
    [(shape? v) (apply reader who v arguments)]
    [else v]))

(define receipts-field (list-field (record-field jsexpr->receipt/who receipt?)))

(define (read-receipts who v _block)
  (read-field receipts-field who "receipts" v))

(define (count-or-null->number v)
  (if (eq? v 'null) 0 (quantity->number v)))

(define ((field-reader kind what) method raw . _arguments)
  (read-field kind method what raw))

(define (read-transaction-hash method raw _tx)
  (node-hash->string method "transaction hash" raw))

(define read-raw-data (field-reader data-field "raw transaction"))

(define (read-signed-transaction method raw _tx)
  (match raw
    [(hash-table ('raw data) _ ...) (read-raw-data method data)]
    [(? hash?) (raise-node-malformed method "raw transaction" raw)]
    [_ (read-raw-data method raw)]))

(define (read-raw-transaction method raw _tx-hash)
  (match raw
    [(or 'null "0x") #f]
    [_ (read-raw-data method raw)]))

(define-jsonrpc-endpoint web3_clientVersion (-> string?))
(define-jsonrpc-endpoint web3_sha3 (-> [data/c data->hex] hash-string/c)
  #:result-reader (field-reader hash-field "digest"))
(define-jsonrpc-endpoint net_version (-> string?))
(define-jsonrpc-endpoint net_listening (-> boolean?))
(define-jsonrpc-endpoint net_peerCount (-> exact-nonnegative-integer?)
  #:result-transform quantity->number)
(define-jsonrpc-endpoint eth_protocolVersion (-> string?))
(define-jsonrpc-endpoint eth_syncing (-> (or/c boolean? hash?)))
(define-jsonrpc-endpoint eth_coinbase (-> checksum-address?)
  #:result-reader (field-reader address-field "coinbase"))
(define-jsonrpc-endpoint eth_chainId (-> exact-nonnegative-integer?)
  #:result-transform quantity->number)
(define-jsonrpc-endpoint eth_mining (-> boolean?))
(define-jsonrpc-endpoint eth_hashrate (-> exact-nonnegative-integer?)
  #:result-transform quantity->number)
;; wei
(define-jsonrpc-endpoint eth_gasPrice (-> exact-nonnegative-integer?)
  #:result-transform quantity->number)
(define-jsonrpc-endpoint eth_maxPriorityFeePerGas (-> exact-nonnegative-integer?)
  #:result-transform quantity->number)
(define-jsonrpc-endpoint eth_blobBaseFee (-> exact-nonnegative-integer?)
  #:result-transform quantity->number)
(define-jsonrpc-endpoint eth_feeHistory
  (-> [exact-positive-integer? number->hex-string] [block-param/c block-param->string]
      [reward-percentiles/c percentiles->jsexpr] fee-history?)
  #:result-reader (nullable jsexpr->fee-history-of hash?))
(define-jsonrpc-endpoint eth_accounts (-> (listof checksum-address?))
  #:result-reader (field-reader (list-field address-field) "account"))
(define-jsonrpc-endpoint eth_blockNumber (-> exact-nonnegative-integer?)
  #:result-transform quantity->number)
;; wei
(define-jsonrpc-endpoint eth_getBalance
  (-> address/c [block-param/c block-param->string #:default "latest"] exact-nonnegative-integer?)
  #:result-transform quantity->number)
(define-jsonrpc-endpoint eth_getStorageAt
  (-> address/c [storage-slot/c number->hex-string]
      [block-param/c block-param->string #:default "latest"] bytes32/c)
  #:result-reader (field-reader word-field "storage word"))
(define-jsonrpc-endpoint eth_getTransactionCount
  (-> address/c [block-param/c block-param->string #:default "latest"] exact-nonnegative-integer?)
  #:result-transform quantity->number)
(define-jsonrpc-endpoint eth_getProof
  (-> address/c [(listof storage-slot/c) storage-slots->jsexpr]
      [block-param/c block-param->string #:default "latest"] account-proof?)
  #:result-reader jsexpr->account-proof-of)
(define-jsonrpc-endpoint eth_getBlockTransactionCountByHash
  (-> hash-argument/c exact-nonnegative-integer?)
  #:result-transform count-or-null->number)
(define-jsonrpc-endpoint eth_getBlockTransactionCountByNumber
  (-> [block-param/c block-param->string] exact-nonnegative-integer?)
  #:result-transform count-or-null->number)
(define-jsonrpc-endpoint eth_getCode
  (-> address/c [block-param/c block-param->string #:default "latest"] bytes?)
  #:result-reader (field-reader data-field "code"))
(define-jsonrpc-endpoint eth_getBlockByNumber
  (-> [block-param/c block-param->string] #:full-transactions? [boolean? #:default #f]
      (or/c #f block?))
  #:result-reader (nullable jsexpr->block-of hash?))
(define-jsonrpc-endpoint eth_getBlockByHash
  (-> hash-argument/c #:full-transactions? [boolean? #:default #f] (or/c #f block?))
  #:result-reader (nullable jsexpr->block-of hash?))
(define-jsonrpc-endpoint eth_getBlockReceipts
  (-> [block-param/c block-param->string] (or/c #f (listof receipt?)))
  #:result-reader (nullable read-receipts list?))
(define-jsonrpc-endpoint eth_getTransactionByBlockHashAndIndex
  (-> hash-argument/c [exact-nonnegative-integer? number->hex-string] (or/c #f transaction-info?))
  #:result-reader (nullable jsexpr->transaction-info-in hash?))
(define-jsonrpc-endpoint eth_getTransactionByBlockNumberAndIndex
  (-> [block-param/c block-param->string] [exact-nonnegative-integer? number->hex-string]
      (or/c #f transaction-info?))
  #:result-reader (nullable jsexpr->transaction-info-in hash?))

(define-jsonrpc-endpoint eth_call
  (-> [transaction-object/c transaction-object->jsexpr]
      [block-param/c block-param->string #:default "latest"] bytes?)
  #:result-reader (field-reader data-field "return data"))
(define-jsonrpc-endpoint eth_estimateGas
  (-> [transaction-object/c transaction-object->jsexpr] exact-nonnegative-integer?)
  #:result-transform quantity->number)
(define-jsonrpc-endpoint eth_createAccessList
  (-> [transaction-object/c transaction-object->jsexpr]
      [block-param/c block-param->string #:default "latest"] hash?))
(define-jsonrpc-endpoint eth_sendTransaction
  (-> [transaction-object/c transaction-object->jsexpr] hash-string/c)
  #:result-reader read-transaction-hash)
(define-jsonrpc-endpoint eth_sendRawTransaction (-> [data/c data->hex] hash-string/c)
  #:result-reader read-transaction-hash)
(define-jsonrpc-endpoint eth_sign (-> address/c [data/c data->hex] bytes?)
  #:result-reader (field-reader data-field "signature"))
(define-jsonrpc-endpoint eth_signTransaction
  (-> [transaction-object/c transaction-object->jsexpr] bytes?)
  #:result-reader read-signed-transaction)
(define-jsonrpc-endpoint eth_signTypedData_v4
  (-> address/c [typed-data/c typed-data->jsexpr] bytes?)
  #:result-reader (field-reader data-field "signature"))
(define-jsonrpc-endpoint eth_getTransactionByHash (-> hash-argument/c (or/c #f transaction-info?))
  #:result-reader (nullable jsexpr->transaction-info-of hash?))
(define-jsonrpc-endpoint eth_getTransactionReceipt (-> hash-argument/c (or/c #f receipt?))
  #:result-reader (nullable jsexpr->receipt-of hash?))
(define-jsonrpc-endpoint eth_getRawTransactionByHash (-> hash-argument/c (or/c #f bytes?))
  #:result-reader read-raw-transaction)
(define-jsonrpc-endpoint eth_getLogs (-> filter-object/c objects/c))

(define-jsonrpc-endpoint eth_newFilter (-> filter-object/c hex-string?))
(define-jsonrpc-endpoint eth_newBlockFilter (-> hex-string?))
(define-jsonrpc-endpoint eth_newPendingTransactionFilter (-> hex-string?))
(define-jsonrpc-endpoint eth_getFilterChanges (-> hex-string? (listof (or/c hex-string? hash?))))
(define-jsonrpc-endpoint eth_getFilterLogs (-> hex-string? objects/c))
(define-jsonrpc-endpoint eth_uninstallFilter (-> hex-string? boolean?))

(define (chain-id/who who provider)
  (node-natural who "chain id" (rpc-call "eth_chainId" '() #:provider provider) 64))

(define ((pending-nonce-reader who address provider))
  (node-natural who "transaction count"
                (rpc-call "eth_getTransactionCount" (list address "pending") #:provider provider)
                64))

(define history-blocks 10)
(define history-newest "pending")
(define history-percentiles '(5.0))
(define least-history-fee (gwei->wei 1))
(define most-history-fee (gwei->wei "1.5"))

(define (average-reward history)
  (match (filter positive? (append* (fee-history-reward history)))
    ['() 0]
    [rewards (round (/ (apply + rewards) (length rewards)))]))

(define (history-priority-fee who provider)
  (define raw
    (rpc-call "eth_feeHistory"
              (list (number->hex-string history-blocks) history-newest history-percentiles)
              #:provider provider))
  (define history
    (jsexpr->fee-history-of who raw history-blocks history-newest history-percentiles))
  (max least-history-fee (min most-history-fee (average-reward history))))

(define (loggable-prefix text)
  (match text
    [(pregexp #px"^(?:(?!\\p{Cc}|\\p{Zl}|\\p{Zp}).){0,200}" (list prefix)) prefix]))

(define (warn-of-fallback e)
  (define logger (current-logger))
  (when (log-level? logger 'warning 'web3)
    (log-message logger 'warning 'web3
                 (format "~a; using eth_feeHistory" (loggable-prefix (exn-message e))))))

;; The history is requested outside the handler: with-handlers runs its handlers with breaks
;; disabled, so a break could not end the request.
(define (call-with-priority-fee-fallback who provider ask)
  (match (with-handlers ([exn:fail:web3:rpc? values]) (ask))
    [(? exn? e)
     (warn-of-fallback e)
     (history-priority-fee who provider)]
    [fee fee]))

(define max-priority-fee
  (procedure-rename (lambda (#:provider [provider (current-provider)])
                      (call-with-priority-fee-fallback
                       "eth_feeHistory"
                       provider
                       (lambda () (eth-max-priority-fee-per-gas #:provider provider))))
                    'eth-max-priority-fee-per-gas))

(define first-receipt-wait 0.002)
(define longest-receipt-wait 0.25)
(define current-receipt-sleep (make-parameter sleep))

;; A node may answer eth_sendTransaction before the receipt is queryable.
(define (poll-receipt who tx-hash timeout interval provider)
  (define deadline (+ (current-inexact-milliseconds) (* 1000 timeout)))
  (let loop ([wait (or interval first-receipt-wait)])
    (define raw (rpc-call "eth_getTransactionReceipt" (list tx-hash) #:provider provider))
    (cond
      [(not (eq? raw 'null)) raw]
      [(> (current-inexact-milliseconds) deadline)
       (raise (exn:fail:web3
               (format "~a: no receipt for ~a after ~as" who tx-hash timeout)
               (current-continuation-marks)))]
      [else
       (define left (/ (- deadline (current-inexact-milliseconds)) 1000))
       ((current-receipt-sleep) (min wait (max 0 left)))
       (loop (or interval (min longest-receipt-wait (* 2 wait))))])))

(define/who (wait-for-receipt who
                              tx-hash
                              [read-receipt #:public jsexpr->receipt-of]
                              #:timeout [timeout 30.0]
                              #:interval [interval #f]
                              #:provider [provider (current-provider)])
  (read-receipt who (poll-receipt who tx-hash timeout interval provider) tx-hash))
