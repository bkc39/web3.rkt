#lang racket/base

;; replace-transaction and modify-transaction (#43): another transaction with the nonce of one that is
;; pending.  What they ask, what they refuse, and what they send, beside what web3.py sends.

(module+ test
  (require (only-in racket/contract exn:fail:contract:blame?)
           (only-in racket/list first last second)
           racket/match
           (only-in racket/string string-contains? string-prefix? string-split)
           rackunit
           web3
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "helpers/fees.rkt" json->fields)
           (only-in web3/private/fill [fill-transaction unchecked-fill])
           (only-in web3/private/replace
                    [modify-transaction unchecked-modify]
                    [modify-transaction/receipt unchecked-modify/receipt]
                    [replace-transaction unchecked-replace]
                    [replace-transaction/receipt unchecked-replace/receipt])
           (only-in web3/private/send [send-transaction/receipt unchecked-send/receipt])
           "helpers/mock.rkt"
           "helpers/replacements.rkt"
           (only-in "helpers/secrets.rkt" check-no-leak marker marker-hex marker-integer)
           (only-in "helpers/signers.rkt" key1 signer0)
           (only-in "util.rkt" anvil-alice anvil-bob anvil-carol check-blames-here filled-hash pick
                    raised seeded))

  (define signer1 (local-signer key1))
  (define both (list anvil-alice signer0))
  (define asked "eth_getTransactionByHash")

  (define legacy (signed #:price (* 10 gwei)))
  (define listed
    (signed #:price (* 10 gwei) #:listed (list (list anvil-bob (make-bytes 32 1)))))
  (define dynamic (signed))
  (define creation (signed #:to #f #:value 0 #:data #"\x60\x80"))

  ;; A replacement of `stx`, or of the JSON `json` a node gives for it.
  (define (replacing procedure stx from fields #:json [json (info-json stx)] #:node [node (pool json)]
                     . positional)
    (run-mock node
              (lambda ()
                (apply call-with-fields procedure fields (signed-transaction-hash stx) from
                       positional))))

  (define (replaced stx from . fields)
    (replacing replace-transaction stx from fields anvil-bob))
  (define (modified stx from . fields)
    (replacing modify-transaction stx from fields))

  ;; The fields sent, signed here or by the node, whatever the way.
  (define (normal object)
    (define (field key [default #f])
      (match (hash-ref object key #f)
        [(or #f 'null) default]
        [(? string? s) (string-downcase s)]
        [v v]))
    (hasheq 'to (field 'to)
            'value (field 'value "0x0")
            'data (field 'data "0x")
            'gas (field 'gas)
            'nonce (field 'nonce)
            'gas-price (field 'gasPrice)
            'priority (field 'maxPriorityFeePerGas)
            'cap (field 'maxFeePerGas)
            'listed (for/list ([entry (in-list (field 'accessList '()))])
                      (cons (string-downcase (hash-ref entry 'address))
                            (hash-ref entry 'storageKeys)))))

  (define (sent-object calls)
    (match (append (params-of calls "eth_sendTransaction") (raw-transactions calls))
      [(list (list (? hash? object))) (normal object)]
      [(list (? transaction? tx)) (normal (transaction->jsexpr tx #:from anvil-alice))]
      [(list) #f]))

  (define (check-refused result calls reason message [label message])
    (check-pred pair? (cons result calls) label)
    (check-pred exn:fail:web3:fill? result label)
    (when (exn:fail:web3:fill? result)
      (check-equal? (exn:fail:web3:fill-reason result) reason label)
      (check-equal? (exn-message result) message label)))

  ;;;; beside web3.py

  (define pending
    (for/hasheq ([row (in-list (replacement-vectors 'pending))])
      (values (first row) (second row))))

  (define refusals
    '(("Supplied gas price must exceed existing transaction gas price" gas-price)
      ("Supplied nonce in new_transaction must match the pending transaction" nonce)
      ("has already been mined" mined)
      ("Found legacy and EIP 1559 transaction values." type)))

  ;; The rows where this library parts from web3.py, by decision: what it does instead.
  (define caps (hasheq 'gas-price #f 'cap "0x29e8d6080" 'priority "0x430e2340"))
  (define departures
    (hash '(replace "dynamic, no fee") caps          ; type 2 stays type 2
          '(replace "another sender") 'sender        ; refused, not paid by another account
          '(modify "legacy, no fee") (hasheq 'gas-price "0x29e8d6080" 'value "0x6")
          '(modify "dynamic, no fee") (hash-set caps 'value "0x6")))

  (define (check-row kind row from)
    (match-define (list name old price given made) row)
    (define json (hash-ref pending old))
    (define to (match (hash-ref given 'to #f) [#f '()] [address (list '#:to address)]))
    (define fields
      (append to (json->fields (hash-remove (hash-remove given 'from) 'to) #:gas '#:gas-limit)))
    (define sender
      (match* (from (hash-ref given 'from #f))
        [(_ #f) from]
        [((? signer?) _) (local-signer (hex-string->secret-key (caddr anvil-keys)))]
        [(_ other) other]))
    (define-values (result calls)
      (parameterize ([current-gas-price-strategy (and price (lambda (_tx) price))])
        (run-mock (pool json)
                  (lambda ()
                    (apply call-with-fields
                           (if (eq? kind 'replace) replace-transaction modify-transaction)
                           fields
                           (hash-ref json 'hash)
                           sender
                           (if (eq? kind 'replace) (list anvil-bob) '()))))))
    (define label (format "~a ~a, from ~a" kind name from))
    (define expected
      (match* ((hash-ref departures (list kind name) #f) made)
        [((? symbol? reason) _) reason]
        [((? hash? changes) (? hash? object))
         (for/fold ([object (normal object)]) ([(key v) (in-hash changes)])
           (hash-set object key v))]
        [((? hash? changes) (list 'refused _ _))
         (for/fold ([object (normal (hash-set (hash-remove json 'gasPrice) 'data
                                              (hash-ref json 'input)))])
                   ([(key v) (in-hash changes)])
           (hash-set object key v))]
        [(#f (list 'refused _ message))
         (for/first ([row (in-list refusals)]
                     #:when (string-contains? message (first row)))
           (second row))]
        [(#f object) (normal object)]))
    (cond
      [(symbol? expected)
       (check-pred exn:fail:web3:fill? result label)
       (when (exn:fail:web3:fill? result)
         (check-equal? (exn:fail:web3:fill-reason result) expected label))
       (check-equal? (method-names calls) (list asked) label)]
      [else
       (check-pred pair? result label)
       (check-equal? (sent-object calls) expected label)]))

  (test-case "R1: web3.py's two functions, field by field, but for four rows"
    (define rows
      (for*/list ([kind (in-list '(replace modify))]
                  [row (in-list (replacement-vectors kind))])
        (cons kind row)))
    (check-equal? (length rows) 32)
    (for ([departure (in-hash-keys departures)])
      (check-not-false (member departure (map (lambda (row) (list (first row) (second row))) rows))
                       (format "~s" departure)))
    (for* ([row (in-list rows)]
           [from (in-list both)])
      (check-row (car row) (cdr row) from)))

  ;;;; requests

  (define estimate "eth_estimateGas")
  (define node-sends "eth_sendTransaction")
  (define raw-sends "eth_sendRawTransaction")
  (define id "eth_chainId")
  (define tip "eth_maxPriorityFeePerGas")
  (define block "eth_getBlockByNumber")

  (define both-fees `(#:max-fee-per-gas ,(* 12 gwei) #:max-priority-fee-per-gas ,(* 2 gwei)))

  (test-case "R2: the old transaction is read first, then only what a fee needs, then the usual send"
    (for ([row (in-list
                `((,replaced ,legacy ,anvil-alice () (,estimate ,node-sends))
                  (,replaced ,legacy ,signer0 () (,id ,estimate ,raw-sends))
                  (,replaced ,dynamic ,anvil-alice () (,tip ,block ,estimate ,node-sends))
                  (,replaced ,dynamic ,signer0 () (,tip ,block ,id ,estimate ,raw-sends))
                  (,replaced ,dynamic ,signer0 ,both-fees (,id ,estimate ,raw-sends))
                  (,replaced ,dynamic ,signer0 (#:max-fee-per-gas ,(* 12 gwei))
                             (,tip ,id ,estimate ,raw-sends))
                  (,replaced ,dynamic ,signer0 (#:max-priority-fee-per-gas ,(* 2 gwei))
                             (,block ,id ,estimate ,raw-sends))
                  (,replaced ,dynamic ,signer0 (#:gas-price ,(* 11 gwei)) (,id ,estimate ,raw-sends))
                  (,replaced ,legacy ,signer0 (#:gas-limit 21000) (,id ,raw-sends))
                  (,modified ,legacy ,anvil-alice () (,node-sends))
                  (,modified ,legacy ,signer0 () (,id ,raw-sends))
                  (,modified ,listed ,signer0 () (,id ,raw-sends))
                  (,modified ,dynamic ,anvil-alice () (,tip ,block ,node-sends))
                  (,modified ,dynamic ,signer0 () (,tip ,block ,id ,raw-sends))
                  (,modified ,dynamic ,signer0 ,both-fees (,id ,raw-sends))))])
      (match-define (list change stx from fields methods) row)
      (define-values (result calls) (apply change stx from fields))
      (define label (format "~a ~a ~s" stx from fields))
      (check-pred pair? result label)
      (check-equal? (first calls) (list asked (signed-transaction-hash stx)) label)
      (check-equal? (method-names calls) (cons asked methods) label)))

  (test-case "R3: the hash given back is the new transaction's"
    (for ([change (in-list (list replaced modified))])
      (define-values (by-node _calls) (change legacy anvil-alice))
      (check-equal? by-node (list (filled-hash #\c)))
      (define-values (by-signer calls) (change legacy signer0))
      (match-define (list (list raw)) (params-of calls raw-sends))
      (check-equal? by-signer
                    (list (signed-transaction-hash
                           (bytes->signed-transaction (hex-string->bytes raw)))))))

  ;;;; refusals

  (test-case "R4: what cannot be replaced is refused after one request, with nothing signed or sent"
    (define old (signed-transaction-hash dynamic))
    (define mined (info-json dynamic #:in 12))
    (for* ([row (in-list
                 `((replace-transaction ,replace-transaction (,anvil-bob))
                   (replace-transaction/receipt ,replace-transaction/receipt (,anvil-bob))
                   (modify-transaction ,modify-transaction ())
                   (modify-transaction/receipt ,modify-transaction/receipt ())))]
           [signs? (in-list '(#f #t))])
      (match-define (list who procedure positional) row)
      (define from (if signs? signer0 anvil-alice))
      (define other (if signs? signer1 anvil-bob))
      (define (check reason message #:json [json (info-json dynamic)] #:from [from from] . fields)
        (define-values (result calls)
          (run-mock (pool json)
                    (lambda () (apply call-with-fields procedure fields old from positional))))
        (check-refused result calls reason (format "~a: ~a" who message))
        (check-equal? calls (list (list asked old)) message))
      (check 'unknown #:json #f (format "no such transaction: the node has no transaction ~a" old))
      (check 'mined #:json mined (format "already mined: transaction ~a is in block 12" old))
      (check 'sender #:from other
             (format "wrong sender: transaction ~a is from ~a, not ~a" old anvil-alice anvil-bob))
      (check 'nonce (format "wrong nonce: #:nonce is 8, but transaction ~a has nonce 7" old)
             '#:nonce 8)))

  (test-case "R5: a gas price that is not above the old one's, or its fee cap, is refused here"
    (for* ([stx (in-list (list legacy listed dynamic))]
           [price (in-list (list 0 (* 10 gwei)))]
           [from (in-list both)])
      (define-values (result calls) (replaced stx from '#:gas-price price))
      (check-refused result calls 'gas-price
                     (format (string-append "replace-transaction: gas price too low: #:gas-price is ~a "
                                            "wei, not above the old transaction's ~a wei")
                             price (* 10 gwei)))
      (check-equal? (method-names calls) (list asked))))

  (test-case "R6: fields that never go together are a contract error, before any request"
    (for* ([change (in-list (list replaced modified))]
           [from (in-list both)]
           [fields (in-list `((#:type 2 #:gas-price 1)
                              (#:type 0 #:access-list ())
                              (#:gas-price 1 #:max-fee-per-gas 1)
                              (#:max-fee-per-gas 1 #:max-priority-fee-per-gas 2)))])
      (define-values (result calls) (apply change dynamic from fields))
      (check-pred exn:fail:contract? result (format "~s" fields))
      (check-equal? calls '() (format "~s" fields))))

  (test-case "R7: a field the old transaction's type does not have needs #:type"
    (define dynamic-hash (signed-transaction-hash dynamic))
    (define legacy-hash (signed-transaction-hash legacy))
    (for ([from (in-list both)])
      (for ([row (in-list
                  `((,dynamic (#:gas-price ,(* 11 gwei)) ,dynamic-hash 2 "#:type 2 takes no #:gas-price")
                    (,legacy ,both-fees ,legacy-hash 0 "#:type 0 takes no #:max-priority-fee-per-gas")
                    (,legacy (#:access-list ()) ,legacy-hash 0
                             "#:type 0 takes no #:access-list")))])
        (match-define (list stx fields old type conflict) row)
        (define-values (result calls) (apply modified stx from fields))
        (check-refused result calls 'type
                       (format "modify-transaction: wrong type: transaction ~a is type ~a: ~a" old type
                               conflict))
        (check-equal? (method-names calls) (list asked)))
      ;; and with it the type changes, either way
      (define-values (_up up-calls) (apply modified legacy from '#:type 2 both-fees))
      (check-equal? (hash-ref (sent-object up-calls) 'cap) (number->hex-string (* 12 gwei)))
      (define-values (_down down-calls) (modified dynamic from '#:type 0))
      (check-equal? (hash-ref (sent-object down-calls) 'gas-price) "0x29e8d6080")))

  (test-case "R8: a type this library cannot send is not modified, and can be replaced"
    (for* ([type (in-list '("0x3" "0x4"))]
           [from (in-list both)])
      (define json (hash-set (info-json dynamic) 'type type))
      (define-values (refusal calls) (replacing modify-transaction dynamic from '() #:json json))
      (check-refused refusal calls 'type
                     (format (string-append "modify-transaction: wrong type: transaction ~a is type ~a, "
                                            "which cannot be modified")
                             (signed-transaction-hash dynamic) (hex-string->number type)))
      (check-equal? (method-names calls) (list asked))
      (define-values (_result sent)
        (replacing replace-transaction dynamic from '() #:json json anvil-alice))
      (check-equal? (hash-ref (sent-object sent) 'cap) "0x29e8d6080")))

  ;;;; a node that lies

  (test-case "R9: a signer signs no field a node changed: the hash and the signature are checked"
    (define json (info-json dynamic))
    (for ([changed (in-list
                    (list (hash-set json 'to (string-downcase anvil-carol))
                          (hash-set json 'value "0x6")
                          (hash-set json 'input "0x0103")
                          (hash-set json 'gas "0xea61")
                          (hash-set json 'nonce "0x8")
                          (hash-set json 'maxFeePerGas "0x2540be401")
                          (hash-set json 'chainId "0x1")
                          (hash-set json 'r "0x1")
                          (hash-remove json 's)))])
      (define-values (result calls)
        (replacing modify-transaction dynamic signer0 '() #:json changed))
      (check-pred exn:fail:web3? result (format "~s" changed))
      (check-true (and (exn? result) (string-prefix? (exn-message result) "modify-transaction: "))
                  (format "~s" result))
      (check-equal? (method-names calls) (list asked)))
    ;; another account's transaction, said to be this one's
    (define stolen (signed #:from signer1))
    (define-values (result calls)
      (replacing modify-transaction stolen signer0 '()
                 #:json (hash-set (info-json stolen) 'from (string-downcase anvil-alice))))
    (check-pred exn:fail:web3? result)
    (check-equal? (method-names calls) (list asked)))

  (test-case "R10: an answer that is not the transaction asked for is the node's fault, and ends it"
    (define asked-hash (signed-transaction-hash dynamic))
    (for* ([answer (in-list (list (info-json legacy) "0x1" (hasheq)))]
           [change (in-list (list replaced modified))]
           [from (in-list both)])
      (define-values (result calls)
        (run-mock (pool #f #:sent tx-hash asked (lambda (_params) answer))
                  (lambda ()
                    (if (eq? change replaced)
                        (replace-transaction asked-hash from anvil-bob)
                        (modify-transaction asked-hash from)))))
      (check-pred exn:fail:web3? result)
      (check-equal? (method-names calls) (list asked))))

  ;;;; fees

  (define (eighth-more fee)
    (ceiling (* 9/8 fee)))

  ;; go-ethereum's rule, core/txpool/legacypool/list.go: both fees above the old ones, and at least
  ;; 110% of them, rounded down.
  (define (geth-takes? old-tip old-cap tip cap)
    (and (> cap old-cap)
         (> tip old-tip)
         (>= cap (quotient (* 110 old-cap) 100))
         (>= tip (quotient (* 110 old-tip) 100))))

  (define fee-sizes (list 1 2 7 8 9 10 100 1234567891 gwei (* 37 gwei) (expt 10 14)))

  (test-case "R11: the fees not given are an eighth above the old, or what a new transaction pays now"
    (define prng (seeded 43 5 1 8 2 7))
    (define (some-fee)
      (+ (pick prng fee-sizes) (random 5 prng)))
    (for ([_ (in-range 150)])
      (define old-tip (some-fee))
      (define old-cap (+ old-tip (some-fee)))
      (define tip-now (some-fee))
      (define base-now (some-fee))
      (define stx (signed #:priority old-tip #:cap old-cap))
      (define node
        (pool (info-json stx)
              tip (number->hex-string tip-now)
              block (hasheq 'number "0x1" 'baseFeePerGas (number->hex-string base-now))))
      (define-values (_result calls)
        (replacing modify-transaction stx signer0 '() #:node node))
      (match-define (list tx) (raw-transactions calls))
      (define new-tip (max tip-now (eighth-more old-tip)))
      (define label (format "~s" (list old-tip old-cap tip-now base-now)))
      (check-equal? (transaction-max-priority-fee-per-gas tx) new-tip label)
      (check-equal? (transaction-max-fee-per-gas tx)
                    (max (+ (* 2 base-now) new-tip) (eighth-more old-cap))
                    label)
      (check-true (geth-takes? old-tip old-cap (transaction-max-priority-fee-per-gas tx)
                               (transaction-max-fee-per-gas tx))
                  label)))

  (test-case "R12: one fee given is sent as it is, and the other is chosen"
    (for ([change (in-list (list replaced modified))])
      (define-values (_a tip-calls) (change dynamic signer0 '#:max-priority-fee-per-gas (* 9 gwei)))
      (match-define (list tip-given) (raw-transactions tip-calls))
      (check-equal? (transaction-max-priority-fee-per-gas tip-given) (* 9 gwei))
      (check-equal? (transaction-max-fee-per-gas tip-given) (eighth-more (* 10 gwei)))
      (define-values (_b cap-calls) (change dynamic signer0 '#:max-fee-per-gas (* 50 gwei)))
      (match-define (list cap-given) (raw-transactions cap-calls))
      (check-equal? (transaction-max-priority-fee-per-gas cap-given) (eighth-more gwei))
      (check-equal? (transaction-max-fee-per-gas cap-given) (* 50 gwei))
      ;; a cap below the priority fee chosen
      (define-values (refusal calls) (change dynamic signer0 '#:max-fee-per-gas gwei))
      (check-pred exn:fail:web3:fill? refusal)
      (when (exn:fail:web3:fill? refusal)
        (check-equal? (exn:fail:web3:fill-reason refusal) 'fee-cap))
      (check-equal? (method-names calls) (list asked tip))))

  (test-case "R13: fees given for type 2 are the node's to judge, and its refusal is a send's"
    (define low '(#:max-fee-per-gas 2 #:max-priority-fee-per-gas 1))
    (define words "replacement transaction underpriced")
    (define (refuse method)
      (lambda (_params) (raise-rpc-error method -32000 words)))
    (define node
      (pool (info-json dynamic) node-sends (refuse node-sends) raw-sends (refuse raw-sends)))
    (for* ([from (in-list both)]
           [row (in-list `((,replace-transaction ,anvil-bob) (,modify-transaction)))])
      (match-define (list* procedure positional) row)
      (define-values (result _calls)
        (apply replacing procedure dynamic from low #:node node positional))
      (define-values (plain _plain-calls)
        (run-mock node (lambda () (call-with-fields send-transaction low from anvil-bob))))
      (check-true (string-contains? (exn-message result) words))
      (check-equal? (exn-message result) (exn-message plain))
      (check-equal? (vector-ref (struct->vector result) 0) (vector-ref (struct->vector plain) 0))))

  (test-case "R21: an old fee that is not there, or that cannot be raised, is the node's fault"
    (define most (number->hex-string (sub1 (expt 2 256))))
    (for* ([row (in-list
                 `((,legacy gasPrice null #rx"malformed transaction gas price")
                   (,legacy gasPrice ,most #rx"malformed fee of the old transaction")
                   (,dynamic maxPriorityFeePerGas null
                             #rx"malformed transaction max priority fee per gas")
                   (,dynamic maxFeePerGas ,most #rx"malformed fee of the old transaction")))]
           [change (in-list (list replaced modified))])
      (match-define (list stx key answer message) row)
      (define json (hash-set (info-json stx) key answer))
      (define-values (result calls)
        (if (eq? change replaced)
            (replacing replace-transaction stx anvil-alice '() #:json json anvil-bob)
            (replacing modify-transaction stx anvil-alice '() #:json json)))
      (check-pred exn:fail:web3? result (format "~a ~a" key answer))
      (check-regexp-match message (exn-message result))
      (check-false (member node-sends (method-names calls)))))

  (test-case "R14: a chain with no base fee: type 2 is still raised, by an eighth"
    (for ([from (in-list both)])
      (define-values (_result calls)
        (replacing modify-transaction dynamic from '()
                   #:node (pool (info-json dynamic) block legacy-block)))
      (check-equal? (hash-ref (sent-object calls) 'cap) "0x29e8d6080")))

  ;;;; what is kept

  (test-case "R15: modify-transaction keeps every field not given, a creation's lack of one included"
    (define list-given (list (list anvil-carol)))
    (define fields
      `((to #:to ,anvil-carol ,(string-downcase anvil-carol))
        (value #:value 0 "0x0")
        (data #:data #"" "0x")
        (gas #:gas-limit 90000 "0x15f90")
        (nonce #:nonce 7 "0x7")
        (listed #:access-list ,list-given (,(list (string-downcase anvil-carol))))))
    (for* ([stx (in-list (list listed dynamic creation))]
           [from (in-list both)])
      (define (object-after . given)
        (define-values (_result calls) (apply modified stx from given))
        (sent-object calls))
      (define old (normal (hash-set (info-json stx) 'data (hash-ref (info-json stx) 'input))))
      (define kept (object-after))
      (define (without-fees object)
        (for/fold ([object object]) ([key '(gas-price priority cap)]) (hash-remove object key)))
      (check-equal? (without-fees kept) (without-fees old))
      (for ([row (in-list fields)])
        (match-define (list key kw given expected) row)
        (check-equal? (object-after kw given) (hash-set kept key expected) (format "~a" kw)))))

  (test-case "R16: a cancel is a transfer of nothing to the sender, for the gas of any send"
    (for ([from (in-list both)])
      (define-values (_result calls)
        (replacing replace-transaction dynamic from '() anvil-alice))
      (define object (sent-object calls))
      (check-equal? (list (hash-ref object 'to) (hash-ref object 'value) (hash-ref object 'data)
                          (hash-ref object 'gas) (hash-ref object 'nonce))
                    (list (string-downcase anvil-alice) "0x0" "0x" "0x1d8a8" "0x7"))
      (define-values (_cheap cheap-calls)
        (replacing replace-transaction dynamic from '(#:gas-limit 21000) anvil-alice))
      (check-equal? (hash-ref (sent-object cheap-calls) 'gas) "0x5208")))

  ;;;; keywords and contracts

  (define (keywords procedure)
    (define-values (_required allowed) (procedure-keywords procedure))
    allowed)

  (test-case "R17: the keywords are the one table's"
    (define fills (keywords unchecked-fill))
    (define waiting (keywords unchecked-send/receipt))
    (define (sorted kws) (sort kws keyword<?))
    (define (changing kws) (sorted (cons '#:to (remq '#:gas-margin kws))))
    (check-equal? (keywords unchecked-replace) fills)
    (check-equal? (keywords unchecked-replace/receipt) waiting)
    (check-equal? (keywords unchecked-modify) (changing fills))
    (check-equal? (keywords unchecked-modify/receipt) (changing waiting))
    ;; and the contracts take the same ones
    (for ([row (in-list
                `((,replace-transaction ,anvil-bob) (,replace-transaction/receipt ,anvil-bob)
                  (,modify-transaction) (,modify-transaction/receipt)))]
          [expected (in-list (list fills waiting (changing fills) (changing waiting)))])
      (match-define (list* procedure positional) row)
      (define e
        (raised (lambda ()
                  (keyword-apply procedure '(#:block) '("latest")
                                 (signed-transaction-hash dynamic) anvil-alice positional))))
      (match-define (list _ listed)
        (regexp-match #rx"expected: keywords ([^\n]*)" (exn-message e)))
      (check-equal? (sorted (for/list ([word (in-list (string-split listed " or "))])
                              (string->keyword (substring word 2))))
                    expected)))

  (test-case "R18: a value refused blames the caller, is described and never shown, before any request"
    (define node (mock-provider (hash)))
    (define hash-given (signed-transaction-hash dynamic))
    (check-blames-here (replace-transaction "0x12" signer0 anvil-bob #:provider node))
    (check-blames-here (replace-transaction hash-given "alice" anvil-bob #:provider node))
    (check-blames-here (replace-transaction hash-given signer0 "0x12" #:provider node))
    (check-blames-here (replace-transaction hash-given signer0 anvil-bob #:nonce -1 #:provider node))
    (check-blames-here (replace-transaction/receipt hash-given signer0 anvil-bob #:confirmations 0
                                                    #:provider node))
    (check-blames-here (modify-transaction "0x12" signer0 #:provider node))
    (check-blames-here (modify-transaction hash-given "alice" #:provider node))
    (check-blames-here (modify-transaction hash-given signer0 #:to "0x12" #:provider node))
    (check-blames-here (modify-transaction hash-given signer0 #:type 3 #:provider node))
    (check-blames-here (modify-transaction hash-given signer0 #:value -1 #:provider node))
    (check-blames-here (modify-transaction/receipt hash-given signer0 #:timeout "1" #:provider node))
    (for ([run (in-list
                (list (lambda () (replace-transaction hash-given marker anvil-bob #:provider node))
                      (lambda () (modify-transaction hash-given marker #:provider node))
                      (lambda () (modify-transaction hash-given signer0 #:to marker-hex #:provider node))
                      (lambda () (modify-transaction hash-given signer0 #:value (- marker-integer)
                                                     #:provider node))))])
      (define e (raised run))
      (check-pred exn:fail:contract:blame? e)
      (check-no-leak (exn-message e) "R18"))
    (check-equal? (mock-provider-calls node) '()))

  ;;;; a nonce manager

  (test-case "R19: a replacement leaves a nonce manager's next nonce as it was"
    (define sent '())
    (define answers (pool #f))
    ;; a node that has what it was sent, its count as it stood before any of it
    (define node
      (mock-provider
       (lambda (method params)
         (match method
           [(== asked)
            (for/first ([stx (in-list sent)]
                        #:when (equal? (signed-transaction-hash stx) (first params)))
              (info-json stx))]
           [(== raw-sends)
            (set! sent (cons (bytes->signed-transaction (hex-string->bytes (first params))) sent))
            (signed-transaction-hash (first sent))]
           [_ (match (hash-ref answers method)
                [(? procedure? answer) (answer params)]
                [answer answer])]))))
    (define manager (nonce-manager signer0))
    (define (send) (send-transaction manager anvil-bob #:gas-limit 21000 #:provider node))
    (define hashes (for/list ([_ (in-range 3)]) (send)))
    (define faster (modify-transaction (second hashes) manager #:provider node))
    (define cancel (replace-transaction (last hashes) manager anvil-alice #:provider node))
    (modify-transaction faster manager #:provider node)
    (send)
    (check-equal? (map (lambda (stx) (transaction-nonce (signed-transaction-transaction stx)))
                       (reverse sent))
                  '(0 1 2 1 2 1 3))
    (check-false (equal? cancel (last hashes))))

  ;;;; waiting

  (test-case "R20: the forms that wait wait for the new transaction, as any send does"
    (define (hash-polled calls) (first (last (params-of calls "eth_getTransactionReceipt"))))
    (for* ([from (in-list both)]
           [row (in-list `((,replace-transaction/receipt ,anvil-bob) (,modify-transaction/receipt)))])
      (match-define (list* procedure positional) row)
      (define-values (result calls) (apply replacing procedure dynamic from '() positional))
      (check-pred receipt? (first result))
      (define new-hash
        (match (params-of calls raw-sends)
          [(list (list raw))
           (signed-transaction-hash (bytes->signed-transaction (hex-string->bytes raw)))]
          [_ (filled-hash #\c)]))
      (check-equal? (hash-polled calls) new-hash)
      (check-equal? (receipt-transaction-hash (first result)) new-hash)
      (define-values (late _late-calls)
        (apply replacing procedure dynamic from '(#:timeout 0)
               #:node (pool (info-json dynamic) "eth_getTransactionReceipt" 'null) positional))
      (check-pred exn:fail:web3:sent? late)
      (define-values (reverted _reverted-calls)
        (apply replacing procedure dynamic from '()
               #:node (pool (info-json dynamic)
                            "eth_getTransactionReceipt"
                            (lambda (params) (hash-set failed 'transactionHash (first params)))
                            "eth_call" (reverting "eth_call"))
               positional))
      (check-pred exn:fail:web3:transaction? reverted))))
