#lang racket/base

(module+ test
  (require (only-in racket/list remove-duplicates)
           racket/match
           rackunit
           web3
           (only-in "canned-node.rkt" answer call-with-canned-node failed-call raw)
           (only-in "helpers/manual.rkt" manual-text)
           (only-in "helpers/mock.rkt" failed reverting sending tx-hash)
           (only-in "util.rkt" anvil-alice anvil-bob raised))

  (define kinds
    (hash 'exn:fail:web3:rpc exn:fail:web3:rpc?
          'exn:fail:web3:transaction exn:fail:web3:transaction?
          'exn:fail:web3:transport exn:fail:web3:transport?
          'exn:fail:web3:http exn:fail:web3:http?
          'exn:fail:web3:sent exn:fail:web3:sent?
          'exn:fail:web3:unconfirmed exn:fail:web3:unconfirmed?))

  (define (kind-of e)
    (for/list ([(name kind?) (in-hash kinds)]
               #:when (kind? e))
      name))

  (define (manual-error-names)
    (match-define (list _ table)
      (regexp-match #px"@section\\[#:tag \"guide-errors\"\\].*?(@tabular\\[.*?)\n\n" (manual-text)))
    (map string->symbol
         (regexp-match* #px"@racket\\[(exn:[a-z0-9:-]+)\\]" table #:match-select cadr)))

  (define (sent-to answers)
    (raised (lambda ()
              (send-transaction/receipt anvil-alice anvil-bob
                                        #:provider (mock-provider answers)))))

  (define (provoked)
    (append
     (list (raised (lambda () (rpc-call "eth_noSuchMethod" '() #:provider (mock-provider (hash)))))
           (sent-to (hash-set (sending) "eth_estimateGas" (reverting "eth_estimateGas")))
           (sent-to (sending #:receipt failed #:replay (reverting "eth_call")))
           (sent-to (hash-set (sending) "eth_sendTransaction" "0x12"))
           (raised (lambda ()
                     (wait-for-receipt tx-hash #:timeout 0
                                       #:provider (mock-provider (sending #:receipt 'null))))))
     (call-with-canned-node (list (answer 500 '() "busy") (raw #""))
                            (lambda (p _seen) (list (failed-call p) (failed-call p))))))

  (test-case "the Errors table names exactly the exceptions its rows provoke"
    (define names
      (for/list ([e (in-list (provoked))])
        (match (kind-of e)
          [(list name) name]
          [_ (fail (format "~e is not of exactly one kind" e))])))
    (check-equal? (sort (remove-duplicates (manual-error-names)) symbol<?)
                  (sort (remove-duplicates names) symbol<?))))
