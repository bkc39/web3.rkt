#lang racket/base

;; Structs by field name (#117): descriptions keep field names, arguments take
;; them, results are read by them, and what is positional does not change.
;; No node.

(module+ test
  (require (only-in racket/contract exn:fail:contract:blame?)
           racket/function
           racket/list
           racket/match
           rackunit
           web3
           "abi-gen.rkt"
           "helpers/mock.rkt"
           "helpers/secrets.rkt"
           "helpers/struct-fields.rkt"
           "util.rkt")

  (define-contract quoter
    "function quoteExactInputSingle((address tokenIn, address tokenOut, uint256 amountIn, uint24 fee, uint160 sqrtPriceLimitX96) params) view returns (uint256 amountOut, uint160 sqrtPriceX96After, uint32 initializedTicksCrossed, uint256 gasEstimate)")

  (define-namespace-anchor anchor)

  ;; The contract-abi that define-contract binds from items, expanded when run.
  (define (defined . items)
    (define ns (make-base-namespace))
    (namespace-attach-module (namespace-anchor->namespace anchor) 'web3 ns)
    (parameterize ([current-namespace ns])
      (namespace-require 'web3)
      (eval `(define-contract c ,@items))
      (eval 'c)))

  (define pair-type '(struct [id uint256] [label string]))
  (define (function-of specs [returns '()])
    (sexp->abi-item
     `(function f ,(for/list ([s (in-list specs)]) (list #f s))
                #:returns ,(for/list ([s (in-list returns)]) (list #f s)))))


  ;;;; descriptions

  (test-case "every form of a description keeps its field names"
    (define prng (seeded 1 1 7 0 0 1))
    (for ([_ (in-range 500)])
      (define-values (specs _values) (random-call prng))
      (define item (function-of specs specs))
      (check-equal? (map abi-parameter-type (abi-function-parameters item))
                    (map (compose1 abi-type nameless) specs))
      (check-equal? (string->abi-item (abi-item->string item)) item)
      (check-equal? (sexp->abi-item (abi-item->sexp item)) item)
      (check-equal? (jsexpr->abi-item (abi-item->jsexpr item)) item)
      (define event
        (sexp->abi-event `(event E ,(for/list ([s (in-list specs)]) (list #f s)))))
      (check-equal? (string->abi-event (abi-event->string event)) event)
      (check-equal? (sexp->abi-event (abi-event->sexp event)) event)
      (check-equal? (jsexpr->abi-item (abi-item->jsexpr event)) event)))

  (test-case "the canonical forms"
    (define item
      (abi-item (string-append "function f(tuple(uint256 id, (bool, address who) inner)[2][] calldata ps,"
                               " (uint256, string) q) external view returns ((uint256 id, string label) r)")))
    (check-equal? (abi-item->string item)
                  (string-append "function f((uint256 id, (bool, address who) inner)[2][] ps,"
                                 " (uint256,string) q) view returns ((uint256 id, string label) r)"))
    (check-equal? (abi-item->sexp item)
                  '(function f ([ps (array (array (struct [id uint256]
                                                          [inner (struct [#f bool] [who address])])
                                                  2))]
                                [q (tuple uint256 string)])
                             #:view
                             #:returns ([r (struct [id uint256] [label string])])))
    (check-equal? (hash-ref (first (hash-ref (abi-item->jsexpr "error E((uint256 id, string) p)")
                                             'inputs))
                            'components)
                  (list (hasheq 'name "id" 'type "uint256") (hasheq 'name "" 'type "string")))
    (check-equal? (format "~v" (abi-parameter "p" pair-type))
                  "(abi-parameter \"p\" '(struct (id uint256) (label string)))")
    (check-equal? (format "~v" (abi-parameter "p" '(tuple uint256 string)))
                  "(abi-parameter \"p\" (abi-tuple (list (abi-uint 256) (abi-string))))"))

  (test-case "a parameter gives its components, through arrays"
    (define p (abi-parameter "ps" "(uint256 id, (bool ok, address) inner)[2][]"))
    (define components (abi-parameter-components p))
    (check-equal? (map abi-parameter-name components) '("id" "inner"))
    (check-equal? (map abi-parameter-type components)
                  (map abi-type '(uint256 (tuple bool address))))
    (check-equal? (map abi-parameter-name (abi-parameter-components (second components))) '("ok" #f))
    (check-equal? (abi-parameter-components (abi-parameter "x" '(array uint256))) '())
    (define e (string->abi-event "event E((uint256 id, string label) indexed p)"))
    (check-equal? (map abi-parameter-name
                       (abi-event-parameter-components (first (abi-event-parameters e))))
                  '("id" "label")))

  (test-case "types, signatures, selectors and topics do not see field names"
    (define prng (seeded 1 1 7 0 0 2))
    (for ([_ (in-range 300)])
      (define-values (specs _values) (random-call prng))
      (define named (function-of specs specs))
      (define bare (function-of (map nameless specs) (map nameless specs)))
      (check-equal? (abi-signature-inputs named) (abi-signature-inputs bare))
      (check-equal? (abi-signature->string named #:outputs? #t)
                    (abi-signature->string bare #:outputs? #t))
      (check-equal? (function-selector named) (function-selector bare))
      (define (event specs) `(event E ,(for/list ([s (in-list specs)]) (list #f s))))
      (check-equal? (event-topic (event specs)) (event-topic (event (map nameless specs))))))

  (test-case "a name that is no parameter name is no name, and repeated names are kept"
    (check-equal? (abi-item "function f((uint256 tuple, bool ok) p)")
                  (abi-item '(function f ([p (struct [#f uint256] [ok bool])]))))
    (check-equal? (abi-item->string "function f((uint256 a, bool a) p)")
                  "function f((uint256 a, bool a) p)")
    (check-pred exn:fail:web3:abi:type?
                (raised (lambda () (abi-item '(function f ([p (struct [tuple uint256])])))))))

  (test-case "a type or a signature string still takes no field names"
    (for ([thunk (in-list (list (lambda () (abi-type "(uint256 id, string label)"))
                                (lambda () (abi-type pair-type))
                                (lambda () (string->abi-signature "f((uint256 id, string label))"))
                                (lambda () (encode-call "f((uint256 id, string label))" '(1 "x")))))])
      (check-pred exn:fail:web3:abi:type? (raised thunk))))

  (test-case "field names nested deeply are read, printed, compared and given to values in linear time"
    (define (nested depth)
      (for/fold ([p (hasheq 'name "x" 'type "uint256")]) ([_ (in-range depth)])
        (hasheq 'name "s" 'type "tuple[]" 'components (list p))))
    (define (trip depth)
      (define f (jsexpr->abi-item (hasheq 'type "function" 'name "f" 'outputs '()
                                          'inputs (list (nested depth)))))
      (define v (for/fold ([v 1]) ([_ (in-range depth)]) (list (list v))))
      (define named (abi-value->named (first (abi-function-parameters f)) v))
      (and (equal? (sexp->abi-item (abi-item->sexp f)) f)
           (equal? (string->abi-item (abi-item->string f)) f)
           (equal? (abi-value->named (first (abi-function-parameters f)) named) named)
           (positive? (string-length (format "~v" f)))))
    (define (time-of n depth)
      (for/fold ([least +inf.0]) ([_ (in-range 3)])
        (collect-garbage)
        (define start (current-process-milliseconds))
        (for ([_ (in-range n)]) (check-true (trip depth)))
        (min least (- (current-process-milliseconds) start))))
    (trip 500)
    (check-true (< (time-of 1 4000) (* 2 (max 1 (time-of 8 500))))))

  ;;;; arguments

  (test-case "Uniswap's V3 quoter takes its struct by name, with cast's call data"
    (define f (contract-abi-function quoter 'quoteExactInputSingle))
    (check-equal? (bytes->hex-string (encode-call f quote-struct)) quote-call-data)
    (check-equal? (bytes->hex-string (encode-call f quote-arguments)) quote-call-data)
    (define answer (abi-encode '(uint256 uint160 uint32 uint256) '(3000000000 7 1 21000)))
    (define-values (results calls)
      (run-mock (hash "eth_call" (bytes->hex-string answer))
                (lambda () (quoter-quote-exact-input-single token quote-struct))))
    (check-equal? results '(3000000000 7 1 21000))
    (check-equal? (hash-ref (second (first calls)) 'data) quote-call-data))

  (test-case "by name, by position and any mixture encode alike, as the signature does"
    (define prng (seeded 1 1 7 0 0 3))
    (for ([_ (in-range 500)])
      (define-values (specs vs) (random-call prng))
      (define f (function-of specs))
      (define expected (apply encode-call (abi-signature->string f) vs))
      (check-equal? (apply encode-call f vs) expected)
      (check-equal? (apply encode-call f (map by-name specs vs)) expected)
      (define (coin) (zero? (random 2 prng)))
      (check-equal? (apply encode-call f (map (lambda (s v) (by-name s v #:hash? coin)) specs vs))
                    expected)))

  (test-case "any hash with symbol keys will do"
    (define f (function-of (list pair-type)))
    (define expected (encode-call f '(1 "x")))
    (check-equal? (encode-call f (hash 'id 1 'label "x")) expected)
    (check-equal? (encode-call f (make-hasheq '((id . 1) (label . "x")))) expected)
    (check-pred exn:fail:web3:abi:value? (raised (lambda () (encode-call f (hash "id" 1 "label" "x"))))))

  (test-case "every entry point that has the names takes a struct by name"
    (define abi
      (contract-abi
       `((function get ([p ,pair-type]) #:view #:returns ([#f bool]))
         (function set ([p ,pair-type]))
         (constructor ([p ,pair-type]))
         (event Set ([p ,pair-type #:indexed])))
       #:bytecode "0x00"))
    (define instance (contract-instance abi token))
    (define by (hasheq 'id 1 'label "x"))
    (define created (hash-set mined 'contractAddress (string-downcase token)))
    (define (same use)
      (define (traffic v)
        (define-values (result calls)
          (run-mock (hash-set* (sending #:receipt created) "eth_call" (hex-word 1) "eth_getLogs" '())
                    (lambda () (use v))))
        (check-false (exn? result) (format "~s" result))
        (list result calls))
      (check-equal? (traffic by) (traffic '(1 "x"))))
    (define get (contract-abi-function abi 'get))
    (define set (contract-abi-function abi 'set))
    (same (lambda (v) (contract-call instance 'get v)))
    (same (lambda (v) (contract-call instance "get((uint256,string))" v)))
    (same (lambda (v) (contract-call token get v)))
    (same (lambda (v) (contract-send instance 'set v #:from anvil-alice)))
    (same (lambda (v) (contract-estimate-gas token set v #:from anvil-alice)))
    (same (lambda (v) (deploy-contract "0x00" (contract-abi-constructor abi) v #:from anvil-alice)))
    (same (lambda (v) (contract-instance-address
                       (deploy-contract-instance abi v #:from anvil-alice))))
    (same (lambda (v) (contract-logs instance 'Set #:where (hasheq 'p v))))
    (same (lambda (v) (contract-logs instance 'Set #:where (hasheq 'p (any-of v '(2 "y")))))))

  (test-case "event-topics takes an indexed struct by name, with the topic of its positional value"
    (define prng (seeded 1 1 7 0 0 4))
    (for ([_ (in-range 200)])
      (define spec (name-fields prng (random-abi-type prng)))
      (define v (random-abi-value prng (nameless spec)))
      (define event `(event E ([p ,spec #:indexed])))
      (check-equal? (event-topics event (hasheq 'p (by-name spec v)))
                    (list (event-topic event) (abi-value->topic (nameless spec) v)))))

  ;;;; refusals

  (struct refusal (item arguments path message) #:prefab)

  (define pair-f '(function f ([p (struct [id uint256] [label string])])))
  (define refusals
    `(#s(refusal ,pair-f (#hasheq((id . 1))) (0) "missing field: label\n")
      #s(refusal ,pair-f (#hasheq()) (0) "missing fields: id, label\n")
      #s(refusal ,pair-f (#hasheq((id . 1) (label . "x") (extra . 2))) (0) "unknown field: extra\n")
      #s(refusal ,pair-f (#hasheq((id . 1) (z . 2) (Label . "x"))) (0)
                 "missing field: label; unknown fields: Label, z\n")
      #s(refusal ,pair-f (#hash((id . 1) ("label" . "x"))) (0)
                 "missing field: label; 1 key that is not a field name\n")
      #s(refusal ,pair-f (,(hasheq (string->uninterned-symbol "id") 1 'label "x")) (0)
                 "missing field: id; 1 key that is not a field name\n")
      #s(refusal ,pair-f (,(hasheq 'id 1 'label "x" (string->unreadable-symbol "label") 2)) (0)
                 "^encode-call: 1 key that is not a field name\n")
      #s(refusal (function f ([p (struct [a uint8] [b uint8])] [n uint8]))
                 (#hasheq((a . 256) (b . 257)) 258) (0 0) "value: 256\n  at: argument 0, field a$")
      #s(refusal (function f ([p (struct [a uint8] [b uint8])] [n uint8]))
                 (#hasheq((a . 256)) 256) (0) "missing field: b\n")
      #s(refusal ,pair-f (#hasheq((id . -1) (label . "x"))) (0 0)
                 "out of range.*value: -1\n  at: argument 0, field id$")
      #s(refusal ,pair-f ((-1 "x")) (0 0) "value: -1\n  at: argument 0, index 0$")
      #s(refusal (function f ([a bool] [ps (array (struct [in (struct [id uint8])]))]))
                 (#t (((1)) #hasheq((in . #hasheq((id . 256)))))) (1 1 0 0)
                 "at: argument 1, index 1, field in, field id$")
      #s(refusal (function f ([p (tuple uint256 string)])) (#hasheq((id . 1) (label . "x"))) (0)
                 "expected a list of 2 values: the fields have no names\n")
      #s(refusal (function f ([p (struct [id uint256] [#f string])])) (#hasheq((id . 1))) (0)
                 "expected a list of 2 values: field 1 has no name\n")
      #s(refusal (function f ([p (struct [id uint256] [id string])])) (#hasheq((id . 1))) (0)
                 "expected a list of 2 values: two fields are named id\n")
      #s(refusal "f((uint256,string))" (#hasheq((id . 1) (label . "x"))) (0)
                 "expected a list of 2 values: the fields have no names\n")
      #s(refusal (function f ([n uint256])) (#hasheq((id . 1))) (0) "expected an exact integer\n")
      #s(refusal (function f ([ps (array (struct [id uint256]))])) (#hasheq((id . 1))) (0)
                 "expected a list\n")))

  (test-case "a struct that does not fit is refused by field, under the caller's name, unsent"
    (for ([row (in-list refusals)])
      (match-define (refusal item arguments path message) row)
      (define f (if (string? item) item (abi-item item)))
      (define e (raised (lambda () (apply encode-call f arguments))))
      (check-pred exn:fail:web3:abi:value? e message)
      (when (exn:fail:web3:abi:value? e)
        (check-equal? (exn:fail:web3:abi:value-path e) path message)
        (check-regexp-match (string-append "^encode-call: ") (exn-message e))
        (check-regexp-match message (exn-message e)))
      (define-values (result calls)
        (run-mock (sending) (lambda () (apply contract-send token f #:from anvil-alice arguments))))
      (check-regexp-match #rx"^contract-send: " (exn-message result))
      (check-equal? calls '())))

  ;; Whether every struct and array of spec has a list in v.
  (define (shaped? spec v)
    (match spec
      [(list-rest 'array e _) (and (list? v) (andmap (curry shaped? e) v))]
      [(cons 'struct (list (list _ ts) ...)) (and (list? v) (andmap shaped? ts v))]
      [_ #t]))

  (test-case "an error about a field gives the reason, type, value and path of the positional one"
    (define prng (seeded 1 1 7 0 0 5))
    (define (failure f vs)
      (match (raised (lambda () (apply encode-call f vs)))
        [(? exn:fail:web3:abi:value? e)
         (list (exn:fail:web3:abi:value-type e) (exn:fail:web3:abi:value-value e)
               (exn:fail:web3:abi:value-path e) (first (regexp-match #rx"^[^\n]*" (exn-message e))))]
        [other other]))
    ;; 'wrong fits no type.
    (define (spoil v)
      (match v
        [(cons _ _) #:when (list? v)
         (list-update v (random (length v) prng) spoil)]
        [_ 'wrong]))
    (for ([_ (in-range 300)])
      (define-values (specs vs) (random-call prng #:all? #t))
      (define f (function-of specs))
      (define spoiled (spoil vs))
      (when (for/and ([s (in-list specs)] [v (in-list spoiled)]) (shaped? s v))
        (check-equal? (failure f (map by-name specs spoiled)) (failure f spoiled)))))

  (test-case "no refusal prints a field's value or a key that is not a field name"
    (define f (function-of (list '(struct [id uint8] [key bytes32]))))
    (for ([v (in-list (list (hasheq 'key marker)
                            (hasheq 'id 1 'key marker 'other marker-hex)
                            (hash 'id 1 marker 2)
                            (hash 'id 1 marker-hex 2)
                            (hasheq 'id 1 (string->symbol marker-hex) 2)
                            (hasheq 'id 256 'key marker)))])
      (check-no-leak (exn-message (raised (lambda () (encode-call f v)))))
      (check-no-leak (exn-message (raised (lambda () (encode-call "f((uint8,bytes32))" v)))))
      (check-no-leak (exn-message (raised (lambda () (encode-call "f(uint8,uint8)" v)))))))

  ;;;; results

  (test-case "abi-value->named names every struct with distinctly named fields, and only those"
    (define prng (seeded 1 1 7 0 0 6))
    (for ([_ (in-range 500)])
      (define-values (specs vs) (random-call prng))
      (define f (function-of specs specs))
      (for ([p (in-list (abi-function-parameters f))] [s (in-list specs)] [v (in-list vs)])
        (define named (abi-value->named p v))
        (check-equal? named (by-name s v))
        (check-equal? (abi-value->named p named) named))
      (define results (decode-result f (apply abi-encode (list (map nameless specs) vs))))
      (define named (call-with-values (lambda () (apply abi-result->named f results)) list))
      (check-equal? named (map by-name specs results))
      (check-equal? (apply encode-call f named) (apply encode-call f vs))))

  (test-case "a named struct is an immutable hasheq"
    (define v (abi-value->named (abi-parameter "p" pair-type) (make-hash '((id . 1) (label . "x")))))
    (check-true (and (hash-eq? v) (immutable? v)))
    (check-equal? v (hasheq 'id 1 'label "x")))

  (test-case "results that do not fit are refused under the name called"
    (define f (function-of '() (list pair-type 'uint256)))
    (for ([row (in-list (list (list #rx"^abi-value->named: missing field: label\n"
                                    (lambda () (abi-value->named (abi-parameter #f pair-type)
                                                                 (hasheq 'id 1))))
                              (list #rx"^abi-value->named: expected a list of 2 values"
                                    (lambda () (abi-value->named (abi-parameter #f pair-type) '(1))))
                              (list #rx"^abi-result->named: expected 2 values, given 1"
                                    (lambda () (abi-result->named f '(1 "x"))))))])
      (define e (raised (second row)))
      (check-pred exn:fail:web3:abi:value? e)
      (check-regexp-match (first row) (exn-message e)))
    (check-exn exn:fail:contract:blame? (lambda () (abi-value->named "(uint256 id)" '(1))))
    (check-exn exn:fail:contract:blame? (lambda () (abi-result->named "f()((uint256))" '(1)))))

  (test-case "an event's structs are read by name, and an indexed one stays its hash"
    (define e
      (string->abi-event
       "event Paired((uint256 id, string label) indexed key, (uint256 id, string label) plain)"))
    (define topic (abi-value->topic '(tuple uint256 string) '(1 "x")))
    (define l
      (decode-log e (jsexpr->log (hasheq 'address token 'topics (list (event-topic e) topic)
                                         'data (bytes->hex-string
                                                (abi-encode '((tuple uint256 string)) '((2 "y"))))))))
    (check-equal? (event-log-arguments l) (list (indexed-hash topic) '(2 "y")))
    (check-equal? (event-log-ref l 'plain) '(2 "y"))
    (check-equal? (event-log-ref/named l 'plain) (hasheq 'id 2 'label "y"))
    (check-equal? (event-log-ref/named l 1) (event-log-ref/named l 'plain))
    (check-equal? (event-log-ref/named l 'key) (indexed-hash topic))
    (check-exn exn:fail:contract:blame? (lambda () (event-log-ref/named l 'id))))

  (test-case "a custom error's struct is read by name through its signature"
    (define refused (abi-item '(error Refused ([params (struct [ok bool] [amount int256])]))))
    (define r (decode-revert (encode-call refused (hasheq 'ok #t 'amount 0)) #:errors (list refused)))
    (check-equal? (abi-revert-arguments r) '((#t 0)))
    (check-equal? (map abi-value->named (abi-error-parameters (abi-revert-signature r))
                       (abi-revert-arguments r))
                  (list (hasheq 'ok #t 'amount 0))))

  ;;;; what must not newly raise

  (test-case "events that differ only in field names are one event to decode-logs"
    (define a "event E((uint256 id, string label) p)")
    (define b "event E((uint256,string) p)")
    (check-not-equal? (string->abi-event a) (string->abi-event b))
    (check-equal? (decode-logs (list a b) '()) '())
    (define l
      (jsexpr->log (hasheq 'address token 'topics (list (event-topic a))
                           'data (bytes->hex-string (abi-encode '((tuple uint256 string)) '((1 "x")))))))
    (define (read-as . events)
      (event-log-ref/named (first (decode-logs events (list l))) 'p))
    (check-equal? (read-as a b) (hasheq 'id 1 'label "x"))
    (check-equal? (read-as b a) '(1 "x")))

  (test-case "a function is found by its signature whatever its field names"
    (define f (abi-item `(function f ([p ,pair-type]))))
    (define d (contract-abi (list f)))
    (check-equal? (contract-abi-function d "f((uint256,string))") f)
    (check-equal? (contract-abi-function d (string->abi-signature "f((uint256,string))")) f))

  (test-case "an event among several of one signature is found without its field names"
    (define plain (abi-item `(event E ([p ,pair-type]))))
    (define indexed (abi-item `(event E ([p ,pair-type #:indexed]))))
    (define d (contract-abi (list plain indexed)))
    (check-equal? (contract-abi-event d "E((uint256,string) indexed p)") indexed)
    (check-equal? (contract-abi-event d "E((uint256,string) p)") plain)
    (check-equal? (contract-abi-event d indexed) indexed))

  ;;;; define-contract

  (test-case "field names change no bound procedure's name, arity or keywords"
    (define-contract bare
      (function quoteExactInputSingle ([params (tuple address address uint256 uint24 uint160)])
                #:view
                #:returns ([amountOut uint256] [sqrtPriceX96After uint160]
                           [initializedTicksCrossed uint32] [gasEstimate uint256])))
    (check-equal? (procedure-arity quoter-quote-exact-input-single)
                  (procedure-arity bare-quote-exact-input-single))
    (check-equal? (call-with-values (lambda () (procedure-keywords quoter-quote-exact-input-single)) list)
                  (call-with-values (lambda () (procedure-keywords bare-quote-exact-input-single)) list)))

  (test-case "define-contract keeps field names from strings and s-expressions"
    (define string-form "function get((uint256 id, string label)[] ps) view returns ((bool ok, address) r)")
    (define sexp-form
      '(function get ([ps (array (struct [id uint256] [label string]))])
                 #:view
                 #:returns ([r (struct [ok bool] [#f address])])))
    (for ([form (in-list (list string-form sexp-form))])
      (check-equal? (contract-abi-items (defined form)) (list (abi-item sexp-form)) (format "~s" form)))
    (define event-form '(event Paid ([p (struct [id uint256] [label string]) #:indexed])))
    (check-equal? (contract-abi-items (defined event-form)) (list (abi-item event-form))))

  (test-case "a declaration may be written over several lines (#154)"
    (define declared
      "function get(\n  (uint256 id, string label)[] ps,\r\n\taddress who\n) view returns (uint256)")
    (define one-line "function get((uint256 id, string label)[] ps, address who) view returns (uint256)")
    (check-equal? (abi-item declared) (abi-item one-line))
    (check-equal? (contract-abi-items (defined declared)) (list (abi-item one-line)))
    (check-equal? (string->abi-event "event\n\tE(\n uint256\ta\r\n)") (string->abi-event "event E(uint256 a)"))
    (check-equal? (abi-item "error\n  Refused(\n    (bool ok,\r\n\tint256 amount) p,\n    address who\n  )\n")
                  (abi-item "error Refused((bool ok, int256 amount) p, address who)"))
    (check-equal? (abi-type "( uint256 ,\n\tstring )") (abi-type "(uint256,string)"))
    (check-equal? (exn:fail:web3:abi:type-position
                   (raised (lambda () (abi-item "function f(\n  uint256 a,\n  uint7 b)"))))
                  27)))
