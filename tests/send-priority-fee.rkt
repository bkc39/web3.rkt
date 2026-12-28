#lang racket/base

(module+ test
  (require racket/list
           racket/match
           rackunit
           web3
           "canned-node.rkt"
           "helpers/entry-points.rkt"
           "helpers/fees.rkt"
           "helpers/mock.rkt"
           (only-in "helpers/signers.rkt" signer0)
           (only-in "util.rkt" anvil-alice anvil-bob check-blames-here pick seeded))

  (define asked '("eth_maxPriorityFeePerGas"))
  (define asked-history '("eth_feeHistory" "0xa" "pending" (5.0)))
  (define rewards (list 0 (gwei->wei "1.2") (gwei->wei "1.4")))
  (define fallback-fee (gwei->wei "1.3"))
  (define fallback (list 2 fallback-fee (+ fallback-fee (gwei->wei 2))))
  (define history (history-of rewards))

  (define (fill) (fill-transaction signer0 anvil-bob))

  (define ((failing raised-exn) _params) (raise (raised-exn)))
  (define (marks) (current-continuation-marks))

  (test-case "P1: the fee history gives the priority fee web3.py gives, for its request"
    (define rows (fee-vectors 'history))
    (check-true (< 70 (length rows)))
    (for ([row (in-list rows)])
      (match-define (list name rewards fee) row)
      (define answers (without-method (history-of rewards)))
      (define-values (asked-fee asked-calls) (run-mock answers eth-max-priority-fee-per-gas))
      (check-equal? asked-fee (list fee) name)
      (check-equal? asked-calls (list asked asked-history) name)
      (define-values (filled filled-calls) (run-mock answers fill))
      (check-equal? (fee-fields (first filled)) (list 2 fee (+ fee (gwei->wei 2))) name)
      (check-equal? (map first filled-calls)
                    '("eth_chainId" "eth_estimateGas" "eth_getTransactionCount" "eth_getBlockByNumber"
                      "eth_maxPriorityFeePerGas" "eth_feeHistory")
                    name)
      (check-equal? (last filled-calls) asked-history name)))

  (define node-errors
    (list (lambda () (exn:fail:web3:rpc "m" (marks) "m" -32601 "the method does not exist" #f))
          (lambda () (exn:fail:web3:rpc "m" (marks) "m" -32000 "execution error" #f))
          (lambda () (exn:fail:web3:rpc "m" (marks) "m" -32005 "limit exceeded" "0x"))
          (lambda () (exn:fail:web3:rpc "m" (marks) "m" 3 "execution reverted" "0x"))
          (lambda () (exn:fail:web3:rpc:http "m" (marks) "m" -32601 "refused" #f 403 '()))
          (lambda () (exn:fail:web3:rpc:http "m" (marks) "m" -32601 "refused" #f 503 '()))))

  (test-case "P2: a JSON-RPC error, whatever its code or status, leads to the fee history"
    (for ([node-error (in-list node-errors)])
      (define answers
        (hash-set (without-method history) "eth_maxPriorityFeePerGas" (failing node-error)))
      (define name (format "~s" (node-error)))
      (define-values (fee calls) (run-mock answers eth-max-priority-fee-per-gas))
      (check-equal? fee (list fallback-fee) name)
      (check-equal? calls (list asked asked-history) name)
      (define-values (filled filled-calls) (run-mock answers fill))
      (check-equal? (fee-fields (first filled)) fallback name)
      (check-equal? (fee-requests filled-calls) (list asked asked-history) name)))

  (test-case "P2: a node that refuses the method over HTTP, with any status, leads to the fee history"
    (for ([status (in-list '(200 400 403 404 500))])
      (define (refuse request)
        (answer status '() (error-body (hash-ref request 'id) -32601 "method not supported")))
      (define (tell request)
        (result-body (hash-ref request 'id) history))
      (call-with-canned-node
       (list refuse tell)
       (lambda (p _seen)
         (check-equal? (eth-max-priority-fee-per-gas #:provider p) fallback-fee
                       (format "~a" status))))))

  (define other-failures
    (list (lambda () (exn:fail:web3:transport "gone" (marks) "m" "node" 1 'response #f))
          (lambda () (exn:fail:web3:timeout "late" (marks) "m" "node" 1 'response #f 30))
          (lambda () (exn:fail:web3:http "busy" (marks) "m" "node" 1 503 '() #""))
          (lambda () (exn:fail:web3 "not JSON" (marks)))
          (lambda () (exn:fail "a bug" (marks)))))

  (test-case "P3: any other failure is raised as it was, and the history is not asked for"
    (for ([failure (in-list other-failures)])
      (define e (failure))
      (define answers
        (hash-set (without-method history) "eth_maxPriorityFeePerGas" (failing (lambda () e))))
      (for ([ask (in-list (list eth-max-priority-fee-per-gas fill))])
        (define-values (result calls) (run-mock answers ask))
        (check-eq? result e)
        (check-equal? (fee-requests calls) (list asked)))))

  (test-case "P3: an answer that is not a quantity is malformed, not a missing method"
    (for ([bad (in-list (list 'null #f "zz" "0x" 5 '() (hasheq) (number->hex-string (expt 2 256))))])
      (define answers (hash-set (without-method history) "eth_maxPriorityFeePerGas" bad))
      (define-values (filled calls) (run-mock answers fill))
      (check-equal? (exn-message filled)
                    (format "fill-transaction: malformed priority fee from the node: ~e" bad))
      (check-pred exn:fail:web3? filled)
      (check-equal? (fee-requests calls) (list asked))
      (define-values (asked-fee asked-calls) (run-mock answers eth-max-priority-fee-per-gas))
      (check-equal? (exn-message asked-fee)
                    (format "eth_maxPriorityFeePerGas: unexpected result ~e" bad))
      (check-equal? asked-calls (list asked))))

  (test-case "P4: every fill and send a signer signs falls back; one the node signs asks for no fee"
    (for-each-entry
     (lambda (name send _gas-keyword)
       (define-values (result calls) (run-mock (without-method history) (lambda () (send '()))))
       (when (exn? result) (raise result))
       (define filled (append (filter transaction? result) (raw-transactions calls)))
       (check-equal? (map fee-fields filled)
                     (if (member "eth_sendTransaction" (method-names calls)) '() (list fallback))
                     name)
       (check-equal? (fee-requests calls)
                     (if (null? filled) '() (list asked asked-history))
                     name))))

  (test-case "P4: a send falls back on its own provider, not on the current one"
    (define node (mock-provider (without-method history)))
    (define other (mock-provider (without-method history)))
    (parameterize ([current-provider other])
      (check-equal? (eth-max-priority-fee-per-gas #:provider node) fallback-fee)
      (for-each-entry
       (lambda (_name send _gas-keyword)
         (send (list '#:provider node)))))
    (check-equal? (mock-provider-calls other) '())
    (check-not-false (member asked-history (mock-provider-calls node))))

  (test-case "P5: a fill that has its priority fee, or takes none, asks for neither"
    (for ([fields (in-list '((#:max-priority-fee-per-gas 0)
                             (#:max-priority-fee-per-gas 5 #:max-fee-per-gas 9)
                             (#:gas-price 7)))])
      (define-values (_result calls)
        (run-mock (without-method history)
                  (lambda () (call-with-fields fill-transaction fields signer0 anvil-bob))))
      (check-equal? (fee-requests calls) '() (format "~s" fields)))
    (define-values (legacy calls) (run-mock (without-method history #:block legacy-block) fill))
    (check-equal? (fee-fields (first legacy)) (list 0 (gwei->wei 2)))
    (check-equal? (fee-requests calls) '(("eth_gasPrice"))))

  (test-case "P5: a fee cap below the fee the history gives is refused, as below the node's"
    (define-values (e _calls)
      (run-mock (without-method history)
                (lambda () (fill-transaction signer0 anvil-bob #:max-fee-per-gas (gwei->wei 1)))))
    (check-pred exn:fail:web3:fill? e)
    (check-eq? (exn:fail:web3:fill-reason e) 'fee-cap)
    (check-equal? (exn-message e)
                  (string-append "fill-transaction: fee cap too low: #:max-fee-per-gas is 1000000000 "
                                 "wei, below the node's priority fee of 1300000000 wei")))

  (define malformed-histories
    (list 'null #f "0x1" 5 '() (hasheq)
          (hash-remove history 'reward)
          (hash-set history 'reward 'null)
          (hash-set history 'reward '())
          (hash-set history 'reward '(() () ()))
          (hash-set history 'reward '(("0x1") ("0x1")))
          (hash-set history 'reward '(("0x1") ("0x1") ("0x1") ("0x1")))
          (hash-set history 'reward '(("0x1" "0x2") ("0x1" "0x2") ("0x1" "0x2")))
          (hash-set history 'reward '("0x1" "0x1" "0x1"))
          (hash-set history 'reward '((1) (2) (3)))
          (hash-set history 'reward '(("-0x1") ("0x1") ("0x1")))
          (hash-set history 'reward (list (list (number->hex-string (expt 2 256))) '("0x1") '("0x1")))
          (hash-set history 'reward (hasheq))
          (hash-remove history 'gasUsedRatio)
          (hash-set history 'baseFeePerGas '())))

  (test-case "P6: a malformed fee history raises exn:fail:web3 under the caller's name"
    (define calls-of
      `((#rx"^eth_feeHistory: malformed fee history" ,eth-max-priority-fee-per-gas)
        (#rx"^fill-transaction: malformed fee history" ,fill)
        (#rx"^contract-send: malformed fee history"
         ,(lambda () (contract-send token "f()" #:from signer0)))))
    (for* ([bad (in-list malformed-histories)]
           [row (in-list calls-of)])
      (match-define (list message ask) row)
      (define-values (e calls) (run-mock (without-method bad) ask))
      (define name (format "~s ~s" message bad))
      (check-pred exn:fail:web3? e name)
      (check-regexp-match message (if (exn? e) (exn-message e) "no error") name)
      (check-equal? (last calls) asked-history name)))

  (define (random-json prng depth)
    (match (random (if (zero? depth) 6 8) prng)
      [0 'null]
      [1 (pick prng (list #t #f))]
      [2 (random 3 prng)]
      [3 0.5]
      [4 (number->hex-string (random 100 prng))]
      [5 (pick prng (list "" "0x" "zz"))]
      [6 (for/list ([_ (in-range (random 4 prng))]) (random-json prng (sub1 depth)))]
      [7 (hasheq 'reward (random-json prng (sub1 depth)))]))

  (test-case "P6: whatever the node answers, the result is a fee from 1 to 1.5 gwei or exn:fail:web3"
    (define prng (seeded 8 5 2 8 1 2))
    (for ([_ (in-range 1000)])
      (define key (pick prng '(oldestBlock baseFeePerGas gasUsedRatio reward reward reward)))
      (define bad (hash-set history key (random-json prng 3)))
      (define-values (result _calls) (run-mock (without-method bad) eth-max-priority-fee-per-gas))
      (match result
        [(list fee) (check-true (<= (gwei->wei 1) fee (gwei->wei "1.5")) (format "~s" bad))]
        [e (check-pred exn:fail:web3? e (format "~s" bad))])))

  (test-case "P7: a node with neither method gives the fee history's own error"
    (for ([ask (in-list (list eth-max-priority-fee-per-gas fill))])
      (define-values (e calls) (run-mock (hash-remove (without-method history) "eth_feeHistory") ask))
      (check-pred exn:fail:web3:rpc? e)
      (check-equal? (exn-message e) "eth_feeHistory: Method not found")
      (check-equal? (exn:fail:web3:rpc-code e) -32601)
      (check-equal? (fee-requests calls) (list asked asked-history))))

  (define (warnings thunk #:logger [logger (current-logger)])
    (define receiver (make-log-receiver logger 'debug 'web3))
    (parameterize ([current-logger logger])
      (thunk))
    (let loop ()
      (match (sync/timeout 0 receiver)
        [#f '()]
        [(vector level message _data topic) (cons (list level message topic) (loop))])))

  (define (fell-back-with message)
    (list (list 'warning
                (format "web3: eth_maxPriorityFeePerGas: ~a; using eth_feeHistory" message)
                'web3)))
  (define fell-back (fell-back-with "Method not found"))

  (test-case "P8: falling back logs one warning on the topic web3, and nothing else does"
    (for ([ask (in-list (list eth-max-priority-fee-per-gas fill))])
      (check-equal? (warnings (lambda () (run-mock (without-method history) ask))) fell-back)
      (check-equal? (warnings (lambda () (run-mock (filling) ask))) '())))

  (test-case "P8: the warning goes to the logger that is current when the send falls back"
    (for ([ask (in-list (list eth-max-priority-fee-per-gas fill))])
      (define own (make-logger))
      (define (fall-back) (run-mock (without-method history) ask))
      (check-equal? (warnings (lambda ()
                                (check-equal? (warnings fall-back #:logger own) fell-back)))
                    '())))

  (test-case "P8: the warning has the error's message, up to a control character or 200 characters"
    (define x300 (make-string 300 #\x))
    (define (check-logged message logged)
      (define (refuse _params) (raise-rpc-error "eth_maxPriorityFeePerGas" -32601 message))
      (define answers (hash-set (without-method history) "eth_maxPriorityFeePerGas" refuse))
      (check-equal? (warnings (lambda () (run-mock answers eth-max-priority-fee-per-gas)))
                    (fell-back-with logged)
                    (format "~s" message)))
    (for ([end (in-list '("\n" "\r\n" "\v" "\f" "\0" "\t" "\e[2J" "\u7F" "\u85" "\u009B2J" "\u2028"
                          "\u2029"))])
      (check-logged (string-append "refusé 漢 " end x300) "refusé 漢 "))
    (define left (- 200 (string-length "eth_maxPriorityFeePerGas: ")))
    (check-logged (string-append x300 "\nrefused") (make-string left #\x)))

  (test-case "P9: a break ends the request for the fee history"
    (define asking (make-semaphore))
    (define (hold _params)
      (semaphore-post asking)
      (sync never-evt))
    (define node (mock-provider (without-method hold)))
    (for ([ask (in-list (list (lambda () (eth-max-priority-fee-per-gas #:provider node))
                              (lambda () (fill-transaction signer0 anvil-bob #:provider node))))])
      (define caller (breakable-thread ask))
      (check-not-false (sync/timeout 20 asking))
      (break-thread caller)
      (check-not-false (sync/timeout 20 (thread-dead-evt caller)))
      (kill-thread caller)))

  (test-case "P10: eth-max-priority-fee-per-gas has its own name, and takes only #:provider"
    (check-eq? (object-name eth-max-priority-fee-per-gas) 'eth-max-priority-fee-per-gas)
    (check-blames-here (eth-max-priority-fee-per-gas #:provider 5))
    (check-blames-here (eth-max-priority-fee-per-gas anvil-alice))
    (check-blames-here (eth-max-priority-fee-per-gas #:block "latest"))
    (define e
      (with-handlers ([values values])
        (parameterize ([current-provider #f]) (eth-max-priority-fee-per-gas))))
    (check-pred exn:fail:web3? e)
    (check-regexp-match #rx"^eth_maxPriorityFeePerGas: no provider" (exn-message e))))
