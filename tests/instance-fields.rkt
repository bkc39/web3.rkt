#lang racket/base

;; Which field names a contract instance knows, and what contract-logs says
;; of a #:where it refuses.  No node.

(module+ test
  (require racket/list
           racket/match
           rackunit
           web3
           "helpers/mock.rkt"
           "helpers/secrets.rkt"
           "util.rkt")

  (define instance
    (contract-instance
     (contract-abi '("function get((uint256 id, string label) p) view returns (uint256)"
                     "event Set((uint256 id, string label) indexed p, uint256 n)"
                     "event Moved(address indexed from, address indexed to, uint256 n)"))
     token))

  (define (answered use)
    (run-mock (hash "eth_call" (hex-word 1) "eth_getLogs" '()) use))
  (define (sent use)
    (define-values (result calls) (answered use))
    (check-false (exn? result) (format "~s" result))
    calls)
  (define (refused use)
    (define-values (result calls) (answered use))
    (check-equal? calls '())
    (check-pred exn:fail:web3:abi? result)
    (if (exn? result) (exn-message result) ""))

  (define by-abi (hasheq 'id 1 'label "x"))
  (define by-other (hasheq 'num 1 'text "x"))

  (test-case "a signature string given to an instance takes the names of the instance's ABI"
    (define (get signature v)
      (lambda () (contract-call instance signature v)))
    (check-equal? (sent (get "get((uint256,string))" by-abi)) (sent (get 'get '(1 "x"))))
    (check-regexp-match #rx"^contract-call: missing fields: id, label; .*\n  fields: id, label\n"
                        (refused (get "get((uint256,string))" by-other)))
    (check-regexp-match #rx"^contract-call: expected , or \\)"
                        (refused (get "get((uint256 num, string text))" by-other))))

  (test-case "an event's string given to an instance takes the names of the instance's ABI"
    (define other-names "event Set((uint256 num, string text) indexed p, uint256 n)")
    (define (logs event v)
      (lambda () (contract-logs instance event #:where (hasheq 'p v))))
    (for ([event (list other-names (string->abi-event other-names))])
      (check-equal? (sent (logs event by-abi)) (sent (logs 'Set '(1 "x"))))
      (check-regexp-match #rx"^contract-logs: missing fields: id, label; .*\n  fields: id, label\n"
                          (refused (logs event by-other)))))

  (test-case "an abi-function given to an instance keeps its own names"
    (define f (abi-item "function get((uint256 num, string text) p) view returns (uint256)"))
    (check-equal? (sent (lambda () (contract-call instance f by-other)))
                  (sent (lambda () (contract-call instance 'get '(1 "x")))))
    (check-regexp-match #rx"\n  fields: num, text\n"
                        (refused (lambda () (contract-call instance f by-abi)))))

  (struct where-refusal (event where message) #:prefab)

  (test-case "a refusal of #:where starts with contract-logs"
    (for ([row (in-list
                (list (where-refusal 'Moved (hasheq 'to "0x12") "expected a string of 0x")
                      (where-refusal 'Moved (hasheq 'to (any-of anvil-bob 7)) "expected a string of 0x")
                      (where-refusal 'Set (hasheq 'p (hasheq 'id 1)) "missing field: label\n")))])
      (match-define (where-refusal event where message) row)
      (check-regexp-match (string-append "^contract-logs: " message)
                          (refused (lambda () (contract-logs instance event #:where where))))))

  (test-case "contract-logs refuses a backwards range itself"
    (check-blames-here (contract-logs instance 'Moved #:from-block 10 #:to-block 9)))

  (test-case "a #:where with a wrong key names the key and never shows the hash"
    (define inner (hasheq 'id 1 'label marker-hex))
    (for ([row (in-list
                (list (where-refusal 'Set (hasheq 'kee inner) "kee")
                      (where-refusal 'Set (hasheq 'p inner 'n marker 'kee inner) "kee, n")
                      (where-refusal 'Set (hash marker-hex inner 'z 1)
                                     "z and 1 key that is not a parameter name")
                      (where-refusal 'Set (hash marker 1 marker-integer 2)
                                     "2 keys that are not parameter names")
                      (where-refusal 'Moved (hash 'to marker 1 marker)
                                     "to and 1 key that is not a parameter name")))])
      (match-define (where-refusal event where keys) row)
      (define message (refused (lambda () (contract-logs instance event #:where where))))
      (check-equal? message (format "contract-logs: #:where names no indexed parameter of ~a, or one twice: ~a"
                                    event keys))
      (check-no-leak message)))

  (test-case "a #:where without an event is refused and never shown"
    (for ([use (list (lambda () (contract-logs instance #:where (hasheq 'to marker-hex)))
                     (lambda () (log-filter #:where (hasheq 'to marker-hex))))])
      (define e (raised use))
      (check-pred exn:fail:contract? e)
      (check-no-leak (exn-message e)))))
