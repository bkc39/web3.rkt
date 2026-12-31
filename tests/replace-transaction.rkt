#lang racket/base

;; replace-transaction and modify-transaction (#43): another transaction with the nonce of one that is
;; pending.  What they ask, what they refuse, and what they send, beside what web3.py sends.

(module+ test
  (require (only-in racket/contract exn:fail:contract:blame?)
           racket/match
           (only-in racket/string string-contains? string-prefix? string-split)
           rackunit
           web3
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "helpers/entry-points.rkt" both)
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
  (define signer2
    (match anvil-keys
      [(list _ _ key2 _ ...) (local-signer (hex-string->secret-key key2))]))
  (define asked "eth_getTransactionByHash")

  (define legacy (signed #:price (* 10 gwei)))
  (define listed
    (signed #:price (* 10 gwei) #:listed (list (list anvil-bob (make-bytes 32 1)))))
  (define dynamic (signed))
  (define creation (signed #:to #f #:value 0 #:data #"\x60\x80"))
  (define old-ones (list legacy listed dynamic creation))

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

  (define changers
    `((replace-transaction ,replace-transaction ,anvil-bob) (modify-transaction ,modify-transaction)))

  ;; The fields sent, signed here or by the node, whatever the way.  Fields that do not say their type
  ;; have the one a node gives them.
  (define (normal object)
    (define (field key [default #f])
      (match (hash-ref object key #f)
        [(or #f 'null) default]
        [(? string? s) (string-downcase s)]
        [v v]))
    (hasheq 'type (match (field 'type)
                    [(? string? hex) (hex-string->number hex)]
                    [#f (cond
                          [(field 'maxFeePerGas) 2]
                          [(field 'accessList) 1]
                          [else 0])]
                    [type type])
            'chain-id (field 'chainId)
            'to (field 'to)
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

  (define (check-refused result calls reason message)
    (check-pred exn:fail:web3:fill? result message)
    (when (exn:fail:web3:fill? result)
      (check-equal? (exn:fail:web3:fill-reason result) reason message)
      (check-equal? (exn-message result) message)))

  ;;;; beside web3.py

  (define pending
    (for/hasheq ([row (in-list (replacement-vectors 'pending))])
      (match-define (list name object) row)
      (values name object)))

  (define refusals
    '(("Supplied gas price must exceed existing transaction gas price" gas-price)
      ("Supplied nonce in new_transaction must match the pending transaction" nonce)
      ("has already been mined" mined)
      ("Found legacy and EIP 1559 transaction values." type)))

  ;; The rows where this library parts from web3.py, by decision: what it does instead.
  (define caps (hasheq 'type 2 'gas-price #f 'cap "0x29e8d6080" 'priority "0x430e2340"))
  (define departures
    (hash '(replace "dynamic, no fee") caps          ; type 2 stays type 2
          '(replace "another sender") 'sender        ; refused, not paid by another account
          '(modify "legacy, no fee") (hasheq 'gas-price "0x29e8d6080" 'value "0x6")
          '(modify "dynamic, no fee") (hash-set caps 'value "0x6")))

  ;; The vectors never say a chain id: a signer signs the old transaction's, and a node is told none.
  (define (check-row kind row from)
    (match-define (list name old price given made) row)
    (define json (hash-ref pending old))
    (define to (match (hash-ref given 'to #f) [#f '()] [address (list '#:to address)]))
    (define fields
      (append to (json->fields (hash-remove (hash-remove given 'from) 'to) #:gas '#:gas-limit)))
    (define sender
      (match* (from (hash-ref given 'from #f))
        [(_ #f) from]
        [((? signer?) _) signer2]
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
        [((? hash? changes) (? hash? object)) (changed (normal object) changes)]
        [((? hash? changes) (list 'refused _ _))
         (changed (normal (hash-set (hash-remove json 'gasPrice) 'data (hash-ref json 'input)))
                  changes)]
        [(#f (list 'refused _ message))
         (for/or ([row (in-list refusals)])
           (match-define (list words reason) row)
           (and (string-contains? message words) reason))]
        [(#f object) (normal object)]))
    (cond
      [(symbol? expected)
       (check-pred exn:fail:web3:fill? result label)
       (when (exn:fail:web3:fill? result)
         (check-equal? (exn:fail:web3:fill-reason result) expected label))
       (check-equal? (method-names calls) (list asked) label)]
      [else
       (check-pred pair? result label)
       (define chain-id (and (signer? from) (hash-ref json 'chainId)))
       (check-equal? (sent-object calls) (hash-set expected 'chain-id chain-id) label)]))

  (define (changed object changes)
    (for/fold ([object object]) ([(key v) (in-hash changes)])
      (hash-set object key v)))

  (test-case "R1: web3.py's two functions, field by field, but for four rows"
    (define kinds '(replace modify))
    (define names
      (for*/list ([kind (in-list kinds)]
                  [row (in-list (replacement-vectors kind))])
        (match-define (list* name _) row)
        (list kind name)))
    (check-equal? (length names) 32)
    (for ([departure (in-hash-keys departures)])
      (check-not-false (member departure names) (format "~s" departure)))
    (for* ([kind (in-list kinds)]
           [row (in-list (replacement-vectors kind))]
           [from (in-list both)])
      (check-row kind row from)))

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
      (match-define (list* read others) calls)
      (check-equal? read (list asked (signed-transaction-hash stx)) label)
      (check-equal? (method-names others) methods label)))

  (test-case "R3: the hash given back is the new transaction's"
    (for ([change (in-list (list replaced modified))])
      (define-values (by-node _calls) (change legacy anvil-alice))
      (check-equal? by-node (list (filled-hash #\c)))
      (define-values (by-signer calls) (change legacy signer0))
      (match-define (list (list raw)) (params-of calls raw-sends))
      (check-equal? by-signer (list (raw->hash raw)))))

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

  (define others-list (list (hasheq 'address (string-downcase anvil-carol) 'storageKeys '())))
  (define huge (number->hex-string (expt 2 200)))

  ;; What a node may say of `stx` that its hash, its signature or its sender gives the lie to.
  (define (covered stx)
    (append
     `((to ,(string-downcase anvil-carol)) (value "0x6") (input "0x0103") (gas "0xea61") (nonce "0x8")
       (chainId "0x1") (r "0x1") (s null) (from ,(string-downcase anvil-carol)))
     (match (type-of stx)
       [0 '((gasPrice "0x1") (type "0x1") (type "0x2"))]
       [1 `((gasPrice "0x1") (accessList ,others-list) (type "0x0") (type "0x2") (type null))]
       [2 `((maxFeePerGas "0x2540be401") (maxPriorityFeePerGas "0x1") (accessList ,others-list)
            (type "0x0") (type "0x1") (type null))])))

  ;; What it may add or change that nothing gives the lie to, since the type's hash does not cover it.
  (define (uncovered stx)
    (append
     `((maxFeePerBlobGas ,huge blobVersionedHashes (,(filled-hash #\1))))
     (match (type-of stx)
       [(or 0 1) `((maxFeePerGas ,huge maxPriorityFeePerGas "0x0")
                   (maxFeePerGas ,huge maxPriorityFeePerGas ,huge)
                   (maxFeePerGas ,huge)
                   (maxPriorityFeePerGas ,huge))]
       [2 `((gasPrice ,huge) (gasPrice null))])
     (match (type-of stx)
       [0 `((accessList ,others-list) (chainId null) (type null))]
       [_ '()])))

  (define (type-of stx)
    (transaction-type (signed-transaction-transaction stx)))

  (test-case "R9: a signer goes by what the old transaction's hash and signature hold for, no more"
    (define signers (list (lambda () signer0) (lambda () (nonce-manager signer0))))
    (define stolen (signed #:from signer1))
    (for* ([changer (in-list changers)]
           [signer (in-list signers)])
      (match-define (list* who procedure positional) changer)
      (define (run stx . changes)
        (apply replacing procedure stx (signer) '()
               #:json (apply hash-set* (info-json stx) changes)
               positional))
      (define (check-signs-nothing stx . changes)
        (define label (format "~a ~s ~s" who stx changes))
        (define-values (result calls) (apply run stx changes))
        (check-pred exn:fail:web3? result label)
        (check-true (and (exn? result) (string-prefix? (exn-message result) (format "~a: " who)))
                    label)
        (check-equal? (method-names calls) (list asked) label))
      (check-signs-nothing stolen 'from (string-downcase anvil-alice))
      (for ([stx (in-list old-ones)])
        (for ([changes (in-list (covered stx))])
          (apply check-signs-nothing stx changes))
        (define-values (_result honest) (run stx))
        (check-equal? (length (raw-transactions honest)) 1)
        (for ([changes (in-list (uncovered stx))])
          (define-values (_result calls) (apply run stx changes))
          (check-equal? calls honest (format "~a ~s ~s" who stx changes))))))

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
    (max (add1 fee) (ceiling (* 9/8 fee))))

  ;; go-ethereum's rule, core/txpool/legacypool/list.go: both fees above the old ones, and at least
  ;; 110% of them, rounded down.
  (define (geth-takes? old-tip old-cap tip cap)
    (and (> cap old-cap)
         (> tip old-tip)
         (>= cap (quotient (* 110 old-cap) 100))
         (>= tip (quotient (* 110 old-tip) 100))))

  (define fee-sizes (list 0 1 2 7 8 9 10 100 1234567891 gwei (* 37 gwei) (expt 10 14)))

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

  (define underpriced "replacement transaction underpriced")

  ;; A node that has `stx` pending and refuses what is sent in its place.
  (define (refusing stx)
    (define ((refuse method) _params)
      (raise-rpc-error method -32000 underpriced))
    (pool (info-json stx) node-sends (refuse node-sends) raw-sends (refuse raw-sends)))

  (test-case "R13: fees given for type 2 are the node's to judge, and its refusal is a send's"
    (define low '(#:max-fee-per-gas 2 #:max-priority-fee-per-gas 1))
    (define node (refusing dynamic))
    (for* ([from (in-list both)]
           [changer (in-list changers)])
      (match-define (list* _ procedure positional) changer)
      (define-values (result _calls)
        (apply replacing procedure dynamic from low #:node node positional))
      (define-values (plain _plain-calls)
        (run-mock node (lambda () (call-with-fields send-transaction low from anvil-bob))))
      (for ([refusal (in-list (list result plain))])
        (check-pred exn:fail:web3:rpc? refusal)
        (check-false (exn:fail:web3:rpc:revert? refusal))
        (check-true (string-contains? (exn-message refusal) underpriced)))
      (check-equal? (exn-message result) (exn-message plain))))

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
      ;; a node is told no chain id
      (define old
        (hash-set (normal (hash-set (info-json stx) 'data (hash-ref (info-json stx) 'input)))
                  'chain-id (and (signer? from) "0x7a69")))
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

  (test-case "R17: the keywords are the one table's"
    (define fills (keywords unchecked-fill))
    (define waiting (keywords unchecked-send/receipt))
    (define (changing kws) (sorted (cons '#:to (remq '#:gas-margin kws))))
    (check-equal? (keywords unchecked-replace) fills)
    (check-equal? (keywords unchecked-replace/receipt) waiting)
    (check-equal? (keywords unchecked-modify) (changing fills))
    (check-equal? (keywords unchecked-modify/receipt) (changing waiting))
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

  (test-case "R19: a replacement, or one refused, leaves a nonce manager's next nonce as it was"
    (define sent '())
    (define answers (pool #f))
    (define said values)
    ;; a node that has what it was sent, its count as it stood before any of it
    (define node
      (mock-provider
       (match-lambda**
        [((== asked) (list tx-hash))
         (for/first ([stx (in-list sent)]
                     #:when (equal? (signed-transaction-hash stx) tx-hash))
           (said (info-json stx)))]
        [((== raw-sends) (list raw))
         (set! sent (cons (bytes->signed-transaction (hex-string->bytes raw)) sent))
         (raw->hash raw)]
        [(method params)
         (match (hash-ref answers method)
           [(? procedure? answer) (answer params)]
           [answer answer])])))
    (define manager (nonce-manager signer0))
    (define (send) (send-transaction manager anvil-bob #:gas-limit 21000 #:provider node))
    (match-define (list _ second-hash third-hash) (for/list ([_ (in-range 3)]) (send)))
    (define faster (modify-transaction second-hash manager #:provider node))
    (define cancel (replace-transaction third-hash manager anvil-alice #:provider node))
    (modify-transaction faster manager #:provider node)
    (send)
    (check-not-equal? cancel third-hash)
    (set! said (lambda (json) (hash-set json 'nonce "0x9")))
    (check-pred exn:fail:web3?
                (raised (lambda () (modify-transaction faster manager #:provider node))))
    (check-pred exn:fail:web3?
                (raised (lambda () (replace-transaction cancel manager anvil-bob #:provider node))))
    (send)
    (check-equal? (map (lambda (stx) (transaction-nonce (signed-transaction-transaction stx)))
                       (reverse sent))
                  '(0 1 2 1 2 1 3 4)))

  ;;;; waiting

  (test-case "R20: the forms that wait wait for the new transaction, as any send does"
    (define polls "eth_getTransactionReceipt")
    (for* ([from (in-list both)]
           [row (in-list `((,replace-transaction/receipt ,anvil-bob) (,modify-transaction/receipt)))])
      (match-define (list* procedure positional) row)
      (define-values (result calls) (apply replacing procedure dynamic from '() positional))
      (match-define (list receipt) result)
      (check-pred receipt? receipt)
      (define new-hash
        (match (params-of calls raw-sends)
          [(list (list raw)) (raw->hash raw)]
          [_ (filled-hash #\c)]))
      (check-equal? (params-of calls polls) (list (list new-hash)))
      (check-equal? (receipt-transaction-hash receipt) new-hash)
      (define-values (late _late-calls)
        (apply replacing procedure dynamic from '(#:timeout 0)
               #:node (pool (info-json dynamic) polls 'null) positional))
      (check-pred exn:fail:web3:sent? late)
      (define-values (reverted _reverted-calls)
        (apply replacing procedure dynamic from '()
               #:node (pool (info-json dynamic)
                            polls (match-lambda [(list hash) (hash-set failed 'transactionHash hash)])
                            "eth_call" (reverting "eth_call"))
               positional))
      (check-pred exn:fail:web3:transaction? reverted)))

  ;;;; the old transaction's fees, type and chain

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

  (test-case "R22: a gas price not given is an eighth more, or a strategy's, not what the node asks"
    (define gas-price "eth_gasPrice")
    (define node (pool (info-json legacy) gas-price (number->hex-string (* 100 gwei))))
    (for* ([changer (in-list changers)]
           [from (in-list both)]
           [row (in-list `((#f "0x29e8d6080") (,(* 100 gwei) "0x174876e800")))])
      (match-define (list* _ procedure positional) changer)
      (match-define (list price expected) row)
      (define-values (_result calls)
        (parameterize ([current-gas-price-strategy (and price (lambda (_tx) price))])
          (apply replacing procedure legacy from '() #:node node positional)))
      (check-equal? (hash-ref (sent-object calls) 'gas-price) expected)
      (check-false (member gas-price (method-names calls)))))

  (test-case "R23: a strategy is given the sender and the recipient of the new transaction"
    (define (seen-by-strategy procedure stx from fields . positional)
      (define seen #f)
      (parameterize ([current-gas-price-strategy (lambda (tx) (set! seen tx) #f)])
        (apply replacing procedure stx from fields positional))
      (list (hash-ref seen 'from) (hash-ref seen 'to #f)))
    (for ([from (in-list both)])
      (check-equal? (seen-by-strategy replace-transaction legacy from '() anvil-carol)
                    (list anvil-alice anvil-carol))
      (check-equal? (seen-by-strategy modify-transaction legacy from '())
                    (list anvil-alice anvil-bob))
      (check-equal? (seen-by-strategy modify-transaction legacy from (list '#:to anvil-carol))
                    (list anvil-alice anvil-carol))))

  (test-case "R24: an old fee of 0 is raised by a wei where the node asks for none"
    (for* ([changer (in-list changers)]
           [from (in-list both)]
           [row (in-list `((,(signed #:price 0) (gas-price "0x1"))
                           (,(signed #:cap 0 #:priority 0) (priority "0x1") (cap "0x1"))
                           (,(signed #:cap gwei #:priority 0) (priority "0x1") (cap "0x430e2340"))))])
      (match-define (list* _ procedure positional) changer)
      (match-define (list* stx fees) row)
      (define node
        (pool (info-json stx) tip "0x0" block (hasheq 'number "0x1" 'baseFeePerGas "0x0")))
      (define-values (_result calls) (apply replacing procedure stx from '() #:node node positional))
      (for ([fee (in-list fees)])
        (match-define (list key expected) fee)
        (check-equal? (hash-ref (sent-object calls) key) expected))))

  (test-case "R25: a signer signs for the old transaction's chain, or for the one given"
    (define before-eip155 (signed #:chain-id #f #:price (* 10 gwei)))
    (define (run changer stx from fields)
      (match-define (list* _ procedure positional) changer)
      (apply replacing procedure stx from fields #:node (pool (info-json stx) id "0x1") positional))
    (for ([changer (in-list changers)])
      (match-define (list* who _) changer)
      (for ([stx (in-list old-ones)])
        (define-values (refusal calls) (run changer stx signer0 '()))
        (check-refused refusal calls 'chain-id
                       (format "~a: wrong chain: #:chain-id is 31337, but the node's chain is 1" who))
        (check-equal? (method-names calls)
                      (if (= (type-of stx) 2) (list asked tip block id) (list asked id)))
        (define-values (_result given-calls) (run changer stx signer0 '(#:chain-id 1)))
        (check-equal? (map transaction-chain-id (raw-transactions given-calls)) '(1))
        (define-values (_by-node node-calls) (run changer stx anvil-alice '()))
        (check-false (member id (method-names node-calls))))
      ;; signed for no chain, the old one names none, and the node's is taken
      (define-values (_result calls) (run changer before-eip155 signer0 '()))
      (check-equal? (map transaction-chain-id (raw-transactions calls)) '(1)))
    ;; the chain the node says, when the type cannot be checked
    (define blobs (hash-set (info-json dynamic) 'type "0x3"))
    (define-values (refusal calls)
      (replacing replace-transaction dynamic signer0 '() #:node (pool blobs id "0x1") anvil-bob))
    (check-refused refusal calls 'chain-id
                   (string-append "replace-transaction: wrong chain: #:chain-id is 31337, but the "
                                  "node's chain is 1")))

  (test-case "R26: an old transaction without a type has the one its fees say, but for a signer"
    (define (untyped stx) (hash-set (info-json stx) 'type 'null))
    (for ([changer (in-list changers)])
      (match-define (list* who procedure positional) changer)
      (define (run stx from)
        (apply replacing procedure stx from '() #:json (untyped stx) positional))
      (define-values (_capped capped-calls) (run dynamic anvil-alice))
      (define sent (sent-object capped-calls))
      (check-equal? (list (hash-ref sent 'type) (hash-ref sent 'cap)) (list 2 "0x29e8d6080"))
      (for ([from (in-list both)])
        (define-values (_priced priced-calls) (run legacy from))
        (define sent (sent-object priced-calls))
        (check-equal? (list (hash-ref sent 'type) (hash-ref sent 'gas-price)) (list 0 "0x29e8d6080")))
      (define-values (refusal calls) (run dynamic signer0))
      (check-equal? (method-names calls) (list asked))
      (check-pred exn:fail:web3? refusal)
      (check-equal? (exn-message refusal)
                    (format "~a: malformed transaction type from the node: 'null" who))))

  (test-case "R27: no gas price strategy is asked for fee caps, given or not"
    (define (never _tx) (error "a strategy was asked"))
    (for* ([changer (in-list changers)]
           [from (in-list both)]
           [fields (in-list `(() (#:max-fee-per-gas ,(* 12 gwei))))])
      (match-define (list* who procedure positional) changer)
      (define (sent-with strategy)
        (define-values (result calls)
          (parameterize ([current-gas-price-strategy strategy])
            (apply replacing procedure dynamic from fields positional)))
        (check-pred pair? result (format "~a from ~a ~s" who from fields))
        calls)
      (check-equal? (sent-with never) (sent-with #f))))

  (test-case "R28: a fee cap below the priority fee chosen is refused here, any other by the node"
    (define stx (signed #:priority gwei #:cap (* 3 gwei)))
    (define node (hash-set (refusing stx) tip (number->hex-string gwei)))
    (for* ([changer (in-list changers)]
           [from (in-list both)]
           [row (in-list '((1000000001 #f) (1100000000 #f) (1125000000 #t) (3000000000 #t)))])
      (match-define (list* who procedure positional) changer)
      (match-define (list cap sent?) row)
      (define label (format "~a from ~a, a cap of ~a" who from cap))
      (define-values (result calls)
        (apply replacing procedure stx from `(#:max-fee-per-gas ,cap) #:node node positional))
      (cond
        [sent?
         (check-pred exn:fail:web3:rpc? result label)
         (check-true (string-contains? (exn-message result) underpriced) label)
         (define object (sent-object calls))
         (check-equal? (list (hash-ref object 'priority) (hash-ref object 'cap))
                       (map number->hex-string (list 1125000000 cap))
                       label)]
        [else
         (check-refused result calls 'fee-cap
                        (format (string-append "~a: fee cap too low: #:max-fee-per-gas is ~a wei, "
                                               "below the priority fee of 1125000000 wei")
                                who cap))
         (check-equal? (method-names calls) (list asked tip) label)]))))
