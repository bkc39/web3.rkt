#lang racket/base

(require racket/contract/base
         (only-in racket/contract/combinator raise-blame-error)
         (only-in keccak keccak256)
         (only-in racket/match match match* struct*)
         (only-in racket/string string-contains? string-join)
         "abi.rkt"
         (submod "abi/description.rkt" private)
         (only-in (submod "abi/event.rkt" internal) no-where/c where-failure)
         (only-in (submod "abi/event-type.rkt" private) spec->abi-event/who)
         "address.rkt"
         (only-in "private/address.rkt" digest->address)
         (only-in "eth/receipt.rkt" receipt?)
         "event.rkt"
         (only-in (submod "event.rkt" internal) log-filter/who ordered-range?)
         (only-in "rlp.rkt" natural->rlp-scalar rlp-encode)
         "rpc.rkt"
         (only-in "transaction.rkt" transaction?)
         "private/abi-json.rkt"
         "private/bindings.rkt"
         "private/contract-call.rkt"
         (only-in "private/eth-params.rkt" block-param/c)
         "private/exn.rkt"
         (only-in "private/hex.rkt" hex-data-string?)
         (only-in "private/argument.rkt" address/c address-or/c)
         (only-in "private/contract-keywords.rkt"
                  contract-keyword/c
                  contract-procedure/c
                  define/options)
         (only-in "private/contracts.rkt" from/c provider/c)
         (only-in "private/opaque.rkt" describe-kind)
         "private/who.rkt")

(provide (struct-out exn:break:web3:sent)
         (struct-out exn:fail:web3:transaction)
         (struct-out exn:fail:web3:sent)
         define-contract
         contract-bindings-out
         (contract-out
          [current-account (parameter/c from/c)]
          [contract-call
           (contract-procedure/c call
                                 ([target target/c] [function (target) (function/c target)])
                                 ()
                                 any)]
          [contract-send
           (contract-procedure/c send
                                 ([target target/c] [function (target) (function/c target)])
                                 ()
                                 [_ receipt?])]
          [contract-estimate-gas
           (contract-procedure/c estimate
                                 ([target target/c] [function (target) (function/c target)])
                                 ()
                                 [_ exact-nonnegative-integer?])]
          [contract-fill
           (contract-procedure/c fill
                                 ([target target/c] [function (target) (function/c target)])
                                 ()
                                 [_ transaction?])]
          [contract-instance (->* (contract-abi? address/c)
                                  (#:provider (or/c #f provider?)
                                   #:from from/c)
                                  contract-instance?)]
          [contract-instance? (-> any/c boolean?)]
          [contract-instance-abi (-> contract-instance? contract-abi?)]
          [contract-instance-address (-> contract-instance? checksum-address?)]
          [contract-instance-provider (-> contract-instance? (or/c #f provider?))]
          [contract-instance-from (-> contract-instance? from/c)]
          [contract-logs
           (->i ([target target/c])
                ([event (target) (event/c target)]
                 #:where [where (event) (where/c event)]
                 #:from-block [from block-param/c]
                 #:to-block [to block-param/c]
                 #:chunk [chunk (or/c #f exact-positive-integer?)]
                 #:provider [provider provider/c])
                #:pre/name (from to) "#:from-block is after #:to-block"
                (ordered-range? from to)
                [_ (listof log?)])]
          [deploy-contract-instance
           (contract-procedure/c deploy
                                 ([d deployable-abi/c])
                                 (#:value [value (d) (value/c d)])
                                 [_ contract-instance?])]
          [read-contract-abi (->* () (input-port?) contract-abi?)]
          [file->contract-abi (-> path-string? contract-abi?)]
          [deploy-contract
           (contract-procedure/c deploy
                                 ([init-code init-code/c])
                                 ([constructor signature/c])
                                 [_ checksum-address?])]
          [deploy-contract/receipt
           (contract-procedure/c deploy
                                 ([init-code init-code/c])
                                 ([constructor signature/c])
                                 (values [_address checksum-address?] [_receipt receipt?]))]
          [deploy-contract/estimate-gas
           (contract-procedure/c estimate
                                 ([init-code init-code/c])
                                 ([constructor signature/c])
                                 [_ exact-nonnegative-integer?])]
          [deploy-contract/fill
           (contract-procedure/c fill
                                 ([init-code init-code/c])
                                 ([constructor signature/c])
                                 [_ transaction?])]
          [create-address (-> address/c nonce/c checksum-address?)]
          [create2-address (-> address/c salt/c init-code/c checksum-address?)]))

(define (count-of n what)
  (and (positive? n) (format "~a ~a~a" n what (if (= n 1) "" "s"))))

(define (write-instance i port _mode)
  (define d (contract-instance-abi i))
  (define counts
    (filter values
            (list (count-of (length (contract-abi-functions d)) "function")
                  (count-of (length (contract-abi-events d)) "event")
                  (count-of (length (contract-abi-errors d)) "error"))))
  (fprintf port "#<contract-instance ~a~a>"
           (contract-instance-address i)
           (if (null? counts) "" (string-append " " (string-join counts ", ")))))

(struct contract-instance (abi address provider from) #:transparent
  #:name contract-instance-struct
  #:constructor-name raw-contract-instance
  #:property prop:custom-write write-instance)

(define signature/c (or/c string? abi-signature?))
(define init-code/c
  (or/c bytes?
        (flat-named-contract '(and/c string? #px"^0x(?:[0-9a-fA-F]{2})*$") hex-data-string?)))
(define salt/c
  (or/c (and/c bytes? (property/c bytes-length (=/c 32))) (integer-in 0 (sub1 (expt 2 256)))))
(define nonce/c (integer-in 0 (- (expt 2 64) 2)))

(define target/c (address-or/c 'target/c contract-instance? "a contract instance"))

(define named-function/c
  (flat-named-contract 'named-function/c (or/c symbol? string? abi-signature?)))

(define signature-function/c
  (flat-named-contract 'signature-function/c
                       (or/c abi-signature? (and/c string? (lambda (s) (string-contains? s "("))))))

(define (function/c target)
  (if (contract-instance? target) named-function/c signature-function/c))

(define named-event/c (flat-named-contract 'named-event/c (or/c #f abi-event-spec/c symbol?)))

(define (event/c target)
  (if (contract-instance? target) named-event/c (or/c #f abi-event-spec/c)))

(define (supplied? v)
  (not (unsupplied-arg? v)))

(define (where/c event)
  (if (and (supplied? event) event) hash? no-where/c))

(define constructor-value/c
  (flat-contract-with-explanation
   (lambda (v)
     (or (eqv? v 0)
         (lambda (blame)
           (raise-blame-error blame v '("~a" given: "~a")
                              "the constructor is nonpayable; #:value must be 0"
                              (describe-kind v)))))
   #:name 'constructor-value/c))

(define (value/c d)
  (define amount/c (contract-keyword/c '#:value))
  (define constructor (and (contract-abi? d) (contract-abi-constructor d)))
  (if (and constructor (eq? (abi-constructor-state-mutability constructor) 'payable))
      amount/c
      (and/c amount/c constructor-value/c)))

(define deployable-abi/c
  (flat-named-contract 'deployable-abi/c
                       (lambda (v) (and (contract-abi? v) (contract-abi-bytecode v) #t))))

(define (contract-instance abi address #:provider [provider #f] #:from [from #f])
  (raw-contract-instance abi (address->checksum-string address) provider from))

(define unset (string->uninterned-symbol "unset"))

(define (given v default)
  (if (eq? v unset) (default) v))

(define (raise-abi-error who fmt . args)
  (raise (exn:fail:web3:abi (format "~a: ~a" who (apply format fmt args))
                            (current-continuation-marks))))

(define (check-value who f value)
  (when (and (positive? value)
             (abi-function? f)
             (not (eq? (abi-function-state-mutability f) 'payable)))
    (raise-abi-error who "~a is ~a; #:value must be 0"
                     (abi-signature-name f) (abi-function-state-mutability f))))

(define (run-at run who target function args options)
  (define-values (address f merged)
    (match target
      [(struct* contract-instance-struct ([abi d] [address address] [provider p] [from from]))
       (values address
               (if (abi-signature? function)
                   function
                   (resolve-function who d function (length args)))
               (options-within options (contract-abi-errors d) #:from from #:provider p))]
      [_ (values target function options)]))
  (check-value who f (hash-ref options '#:value 0))
  (run who address f args merged))

(define/options (contract-call who call options target function . args)
  (run-at call-function who target function args options))

(define/options (contract-send who send options target function . args)
  (run-at send-function who target function args options))

(define/options (contract-estimate-gas who estimate options target function . args)
  (run-at estimate-function who target function args options))

(define/options (contract-fill who fill options target function . args)
  (run-at fill-function who target function args options))

(define (target-event who target event)
  (match* (target event)
    [((struct* contract-instance-struct ([abi d])) (or (? symbol?) (? string?) (? abi-event?)))
     (resolve-event who d event)]
    [((struct* contract-instance-struct ([abi d])) _)
     (resolve-event who d (spec->abi-event/who who event))]
    [(_ _) (spec->abi-event/who who event)]))

(define/who (contract-logs who target [event #f]
                           #:where [where (hasheq)]
                           #:from-block [from "latest"]
                           #:to-block [to "latest"]
                           #:chunk [chunk #f]
                           #:provider [provider unset])
  (define e (and event (target-event who target event)))
  (define why (and e (where-failure e where)))
  (when why
    (raise-abi-error who "#:where ~a" why))
  (define-values (address events node)
    (match target
      [(struct* contract-instance-struct ([abi d] [address address] [provider p]))
       (values address
               (if e (list e) (contract-abi-events d))
               (given provider (lambda () (or p (current-provider)))))]
      [_ (values target (if e (list e) '()) (given provider current-provider))]))
  (get-logs (log-filter/who who
                            #:address address
                            #:event e
                            #:where where
                            #:from-block from
                            #:to-block to)
            #:events events
            #:chunk chunk
            #:provider node))

(define/options (deploy-contract-instance who deploy options d . args)
  (define provider (hash-ref options '#:provider #f))
  (define address
    (deploy-address who
                    (contract-abi-bytecode d)
                    (or (contract-abi-constructor d) "constructor()")
                    args
                    (options-within (hash-remove options '#:provider)
                                    (contract-abi-errors d)
                                    #:provider provider)))
  (contract-instance d address #:provider provider))

(define (read-contract-abi [in (current-input-port)])
  (read-contract-abi/who 'read-contract-abi in))

(define (file->contract-abi path)
  (file->contract-abi/who 'file->contract-abi path))

(define/options (deploy-contract/receipt who deploy options
                                         init-code [constructor "constructor()"] . args)
  (deploy-code who init-code constructor args options))

(define/options (deploy-contract who deploy options
                                 init-code [constructor "constructor()"] . args)
  (deploy-address who init-code constructor args options))

(define/options (deploy-contract/estimate-gas who estimate options
                                              init-code [constructor "constructor()"] . args)
  (estimate-deploy who init-code constructor args options))

(define/options (deploy-contract/fill who fill options
                                      init-code [constructor "constructor()"] . args)
  (fill-deploy who init-code constructor args options))

(define (create-address sender nonce)
  (digest->address
   (keccak256 (rlp-encode (list (hex-string->bytes sender) (natural->rlp-scalar nonce))))))

(define (create2-address deployer salt init-code)
  (define salt-bytes (if (bytes? salt) salt (word->bytes salt)))
  (digest->address
   (keccak256 (bytes-append #"\377"
                            (hex-string->bytes deployer)
                            salt-bytes
                            (keccak256 (init-code->bytes init-code))))))

(module* internal #f
  (provide contract-call/who
           contract-send/who
           deploy-contract/who
           receipt-timeout))
