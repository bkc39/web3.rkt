#lang racket/base

;; The check of a hash against field names, and what named fields leave alone:
;; the public event parameter struct, JSON that names components oddly, and
;; where a syntax error in an item string is.

(module+ test
  (require racket/list
           racket/match
           rackunit
           web3
           (submod "../abi/type.rkt" private)
           "helpers/manual.rkt"
           "util.rkt")

  (test-case "names that can be keys, and why others cannot"
    (check-false (names-failure '(id label)))
    (check-equal? (names-failure '(#f #f)) "the fields have no names")
    (check-equal? (names-failure '(id #f #f)) "field 1 has no name")
    (check-equal? (names-failure '(id label id)) "two fields are named id"))

  (test-case "a hash's keys against the names"
    (check-false (keys-failure '(id label) (hasheq 'label 1 'id 2)))
    (check-equal? (keys-failure '(id label) (hasheq)) "missing fields: id, label")
    (check-equal? (keys-failure '(id) (hash 'id 1 'other 2 "id" 3 7 4))
                  "unknown field: other and 2 keys that are not field names")
    (check-equal? (keys-failure '(id) (hash 'id 1 "id" 3)) "1 key that is not a field name"))

  (test-case "a key is shown up to 63 characters"
    (define (failure-of n)
      (keys-failure '(id) (hasheq 'id 1 (string->symbol (make-string n #\a)) 2)))
    (check-equal? (failure-of 63) (string-append "unknown field: " (make-string 63 #\a)))
    (check-equal? (failure-of 64) "1 key that is not a field name"))

  (test-case "a hash inside another value is not printed either"
    (define h (hasheq 'secret 1))
    (for ([v (in-list (list h (list 1 (list h)) (cons 1 h) (vector h) (box (list h))))])
      (define e (raised (lambda () (abi-encode '(uint256) (list v)))))
      (check-regexp-match #rx"^abi-encode: expected an exact integer\n  type: uint256\n  at: argument 0$"
                          (exn-message e)))
    (check-regexp-match #rx"value: '#\\(1 2\\)"
                        (exn-message (raised (lambda () (abi-encode '(uint256) (list (vector 1 2)))))))
    (define cycle (read (open-input-string "#0=(1 . #0#)")))
    (check-false (holds-hash? cycle)))

  (define filled (string->abi-event "event Filled((uint256 id, string label) indexed key, uint8 n)"))

  (test-case "an event parameter with named fields is an abi-event-parameter of three fields"
    (define p (first (abi-event-parameters filled)))
    (check-pred abi-event-parameter? p)
    (check-equal? (match p [(abi-event-parameter name type indexed?) (list name type indexed?)])
                  (list "key" (abi-type "(uint256,string)") #t))
    (define copied (struct-copy abi-event-parameter p [name "other"]))
    (check-equal? copied (abi-event-parameter "other" "(uint256,string)" #t))
    (check-equal? (format "~v" p)
                  "(abi-event-parameter \"key\" '(struct (id uint256) (label string)) #t)")
    (check-equal? (abi-event-parameter-components (second (abi-event-parameters filled))) '())
    (check-equal? (map abi-parameter-name (abi-event-parameter-components copied)) '(#f #f)))

  (test-case "an event parameter takes field names from what an event is read from, never its constructor"
    (define event '(event E ([p (struct [a uint256]) #:indexed])))
    (define (names p)
      (map abi-parameter-name (abi-event-parameter-components p)))
    (for ([e (in-list (list (string->abi-event "event E((uint256 a) indexed p)")
                            (sexp->abi-event event)
                            (jsexpr->abi-item (abi-item->jsexpr event))))])
      (define p (first (abi-event-parameters e)))
      (check-equal? (names p) '("a"))
      (check-equal? (names (struct-copy abi-event-parameter p)) '(#f)))
    (check-equal? (names (abi-event-parameter "p" '(tuple uint256) #t)) '(#f))
    (for ([type (in-list '((struct [a uint256]) "(uint256 a)"))])
      (check-exn exn:fail:web3:abi:type? (lambda () (abi-event-parameter "p" type #t)))))

  (test-case "a component name in JSON that is no parameter name is no name"
    (for ([name (in-list '("" 42 null "a b" "tuple" "uint8"))])
      (define item
        (jsexpr->abi-item
         (hasheq 'type "error" 'name "E"
                 'inputs (list (hasheq 'name "p" 'type "tuple"
                                       'components (list (hasheq 'name name 'type "bool")))))))
      (check-equal? item (abi-item "error E((bool) p)") (format "~s" name))))

  (test-case "a struct form that is malformed is refused as a type"
    (for ([type (in-list '((struct) (struct [id]) (struct id) (struct ["id" uint256])
                           (struct [id uint256 #:indexed])))])
      (check-exn exn:fail:web3:abi:type? (lambda () (abi-parameter "p" type)) (format "~s" type))))

  (test-case "the manual's examples give what it shows"
    (check-manual-examples
     'struct-eval
     `(((void)
        (void)
        (void)
        (value #t)
        (raises ,(string-append "encode-call: missing fields: fee, sqrtPriceLimitX96;"
                                " unknown field: fees\n"
                                "  type: (address,address,uint256,uint24,uint160)\n"
                                "  fields: tokenIn, tokenOut, amountIn, fee, sqrtPriceLimitX96\n"
                                "  at: argument 0")))
       ((void)
        (value ,(list (hasheq 'id 1 'result (hasheq 'ok #t 'note "all"))
                      (hasheq 'id 2 'result (hasheq 'ok #f 'note "")))))
       ((void)
        (void)
        (value ((#t 0)))
        (value ,(list (hasheq 'zeroForOne #t 'amount 0))))
       ((void)
        (void)
        (value -7)))))

  ;; The syntax error of a module whose define-contract holds literal, and
  ;; the source text it is at.
  (define (error-of literal)
    (define text
      (string-append "(module m racket/base (require web3)\n  (define-contract c\n    " literal "))"))
    (define in (open-input-string text))
    (port-count-lines! in)
    (define form (parameterize ([read-accept-compiled #f]) (read-syntax 'm in)))
    (define e
      (raised (lambda ()
                (parameterize ([current-namespace (make-base-namespace)])
                  (expand (namespace-syntax-introduce form))))))
    (match-define (srcloc _ line column position span) (first ((exn:srclocs-accessor e) e)))
    (list line column (text-at text line column span)))

  ;; span characters from the line and column that an editor would show.
  (define (text-at text line column span)
    (define rest-of-line
      (substring (list-ref (regexp-split #rx"\r\n|\n" text) (sub1 line)) column))
    (substring rest-of-line 0 (min span (string-length rest-of-line))))

  (test-case "a mistake in a string is at its token, whatever ends the lines before it (#154)"
    (check-equal? (error-of "\"function f(\n uint256 a,\n   uint7 b)\"") '(5 3 "uint7"))
    (check-equal? (error-of "\"function f(\r\n uint256 a,\r\n   uint7 b)\"") '(5 3 "uint7"))
    (check-equal? (error-of "\"function f(uint256 a, uint7 b)\"") '(3 27 "uint7"))
    (check-equal? (error-of "\"function f(\n uint256 a\"") '(4 10 "\""))
    (check-equal? (error-of "\"error E(\n uint256 a,\n   uint7 b)\"") '(5 3 "uint7")))

  (test-case "a string written with escapes is blamed whole"
    (check-equal? (error-of "\"function f(\\n uint7 b)\"") '(3 4 "\"function f(\\n uint7 b)\""))))
