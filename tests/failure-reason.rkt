#lang racket/base

;; Why a mined transaction failed (#108), against mock providers: the trace's account of it, and when
;; the replay is asked instead.

(module+ test
  (require racket/match
           (only-in racket/string string-normalize-spaces)
           rackunit
           web3
           (only-in "helpers/manual.rkt" check-claims manual-text)
           "helpers/mock.rkt"
           (only-in "helpers/signers.rkt" signer0)
           (only-in "helpers/waits.rkt" call-without-waiting)
           (only-in "util.rkt" anvil-alice anvil-bob insufficient-balance))

  (define payload (bytes->hex-string insufficient-payload))
  (define failed-in-5 (hash-set failed 'contractAddress 'null))

  (define frame
    (hasheq 'type "CALL" 'from anvil-alice 'to anvil-bob 'gas "0x5208" 'gasUsed "0x5208" 'input "0x"))

  (define (trace error #:output [output #f] #:calls [calls #f])
    (define failed (hash-set frame 'error error))
    (define with-output (if output (hash-set failed 'output output) failed))
    (if calls (hash-set with-output 'calls calls) with-output))

  (define (overflow-replay _params)
    (raise-rpc-error "eth_call" -32003 "EVM error StackOverflow"))

  ;; Every path that waits, as (name signed? send).
  (define paths
    (list (list "send-transaction/receipt, a signer" #t
                (lambda (errors) (send-transaction/receipt signer0 anvil-bob #:errors errors)))
          (list "send-transaction/receipt, an address" #f
                (lambda (errors) (send-transaction/receipt anvil-alice anvil-bob #:errors errors)))
          (list "contract-send" #f
                (lambda (errors) (contract-send token "transfer(address,uint256)" anvil-bob 10
                                                #:from anvil-alice #:errors errors)))
          (list "deploy-contract" #t
                (lambda (errors) (deploy-contract #"\x60\x80" #:from signer0 #:errors errors)))))

  (match-define (list a-signer-path _ ...) paths)

  (define (failure path traced #:replay [replay overflow-replay])
    (match-define (list _ signed? send) path)
    (define answers
      ((if signed? filling sending) #:receipt failed-in-5 #:replay replay))
    (call-without-waiting
     (lambda ()
       (run-mock (if traced (hash-set answers "debug_traceTransaction" traced) answers)
                 (lambda () (send (list insufficient-balance)))))))

  (define (reason e)
    (match e
      [(exn:fail:web3:transaction message _ receipt revert halt)
       (check-equal? (receipt->jsexpr receipt)
                     (hash-set failed-in-5 'transactionHash (receipt-transaction-hash receipt)))
       (match-define (list _ ending) (regexp-match #rx" failed in block 5: (.*)$" message))
       (list revert halt ending)]
      [_ e]))

  (define (requests-after-receipt calls)
    (match calls
      [(list (list (not "eth_getTransactionReceipt") _ ...) ...
             (list "eth_getTransactionReceipt" _ ...)
             after ...)
       after]))

  (define decoded (decode-revert insufficient-payload #:errors (list insufficient-balance)))

  (test-case "T1: the trace is asked for, for the top call alone, and what it says is the reason"
    (for* ([path (in-list paths)]
           [row (in-list
                 `((,(trace "execution reverted" #:output payload)
                    (,decoded #f "reverted with InsufficientBalance(0, 5000)"))
                   (,(trace "execution reverted: custom error 0xcf479181" #:output payload)
                    (,decoded #f "reverted with InsufficientBalance(0, 5000)"))
                   (,(trace "execution reverted")
                    (,(decode-revert #"") #f "reverted with no revert data"))
                   (,(trace "out of gas") (#f out-of-gas "out of gas"))
                   (,(trace "contract address collision")
                    (#f address-collision "contract address collision"))
                   (,(trace "invalid opcode: INVALID")
                    (#f invalid-opcode "invalid opcode: INVALID"))))])
      (match-define (list answer expected) row)
      (match-define (list name _ _) path)
      (define-values (e calls) (failure path answer))
      (define label (format "~a: ~a" name (hash-ref answer 'error)))
      (check-equal? (reason e) expected label)
      (match (requests-after-receipt calls)
        [(list (list "debug_traceTransaction" asked options))
         (check-equal? asked (receipt-transaction-hash (exn:fail:web3:transaction-receipt e)) label)
         (check-equal? options
                       (hasheq 'tracer "callTracer" 'tracerConfig (hasheq 'onlyTopCall #t))
                       label)]
        [other (fail (format "~a: ~e" label other))])))

  (test-case "T2: the reason is the top call's, whatever the calls below it ended in"
    (define below (list (trace "out of gas") (trace "execution reverted" #:output "0xdeadbeef")))
    (for ([row (in-list `((,(trace "execution reverted" #:output payload #:calls below) ,decoded #f)
                          (,(trace "invalid jump destination" #:calls below) #f invalid-jump)))])
      (match-define (list answer revert halt) row)
      (define-values (e _calls) (failure a-signer-path answer))
      (check-equal? (list (exn:fail:web3:transaction-revert e) (exn:fail:web3:transaction-halt e))
                    (list revert halt)
                    (hash-ref answer 'error))))

  (define (refusing code message)
    (lambda (_params) (raise-rpc-error "debug_traceTransaction" code message)))

  (define (raising e)
    (lambda (_params) (raise e)))

  (define no-reasons
    (list #f
          (refusing -32601 "the method debug_traceTransaction does not exist/is not available")
          (refusing -32600 "Unsupported method: debug_traceTransaction")
          (refusing -32000 "required historical state unavailable (reexec=128)")
          (refusing -32000 "execution timeout")
          (raising (exn:fail:web3:http "x" (current-continuation-marks) "debug_traceTransaction"
                                       "node" 8545 403 '() #"forbidden"))
          (raising (exn:fail:web3:timeout "x" (current-continuation-marks) "debug_traceTransaction"
                                          "node" 8545 'response #f 30))
          (raising (exn:fail "a custom provider's" (current-continuation-marks)))
          'null 42 "0x" (hasheq) '()
          frame
          (hash-set (trace "out of gas") 'gasUsed "zz")
          (trace "words no table has")))

  (test-case "T3: a node that gives no reason is asked for the replay, whatever its refusal"
    (for* ([path (in-list paths)]
           [traced (in-list no-reasons)])
      (match-define (list name _ _) path)
      (define label (format "~a: ~e" name traced))
      (define-values (e calls) (failure path traced))
      (check-equal? (reason e) '(#f stack-overflow "EVM error StackOverflow") label)
      (check-equal? (method-names (requests-after-receipt calls))
                    '("debug_traceTransaction" "eth_call")
                    label)
      (define-values (reverted _calls) (failure path traced #:replay (reverting "eth_call")))
      (check-equal? (reason reverted) (list decoded #f "reverted with InsufficientBalance(0, 5000)")
                    label)
      (define-values (passes _passes) (failure path traced #:replay "0x"))
      (check-equal? (reason passes) '(#f #f "replaying it did not fail") label)))

  (test-case "T4: a transaction that succeeded has nothing traced or replayed"
    (define node (mock-provider (filling)))
    (send-transaction/receipt signer0 anvil-bob #:provider node)
    (match-define (list _ ... last-asked) (method-names (mock-provider-calls node)))
    (check-equal? last-asked "eth_getTransactionReceipt"))

  (test-case "T5: malformed revert data is a revert that no error names"
    (define cut (subbytes insufficient-payload 0 20))
    (define-values (e _calls)
      (failure a-signer-path (trace "execution reverted" #:output (bytes->hex-string cut))))
    (match-define (list revert halt _) (reason e))
    (check-equal? (list (abi-revert-signature revert) (abi-revert-data revert) halt)
                  (list #f cut #f)))

  (test-case "T6: a break while the trace is asked for ends the send with its hash"
    (define (break-here _params)
      (break-thread (current-thread))
      (sync/timeout 10 never-evt))
    (define-values (e calls) (failure a-signer-path break-here))
    (check-pred exn:break:web3:sent? e)
    (check-false (member "eth_call" (method-names calls))))

  (test-case "T7: exn->halt and exn->abi-revert read the traced reason"
    (define-values (reverted _r)
      (failure a-signer-path (trace "execution reverted" #:output payload)))
    (define-values (halted _h) (failure a-signer-path (trace "out of gas")))
    (check-equal? (map exn->abi-revert (list reverted halted)) (list decoded #f))
    (check-equal? (map exn->halt (list reverted halted)) '(#f out-of-gas)))

  (test-case "T8: the manual says how the message ends, for each account of the failure"
    (define reverted "reverted with InsufficientBalance(0, 5000)")
    (for ([row (in-list `((,(trace "execution reverted" #:output payload) ,overflow-replay ,reverted)
                          (,(trace "out of gas") ,overflow-replay "out of gas")
                          (#f ,(reverting "eth_call") ,reverted)
                          (#f ,overflow-replay "EVM error StackOverflow")
                          (#f "0x" "replaying it did not fail")))])
      (match-define (list traced replay expected) row)
      (define-values (e _calls) (failure a-signer-path traced #:replay replay))
      (match-define (list _ _ ending) (reason e))
      (check-equal? ending expected (format "~e, ~e" traced replay)))
    (check-claims (string-normalize-spaces (manual-text))
                  (list (string-append
                         "After a revert the message ends with @litchar{reverted with} and the "
                         "revert, and after a halt with the tracer's words.")
                        (string-append
                         "The message then ends in the same way after a revert, with the node's "
                         "words after a halt, and with @litchar{replaying it did not fail} when the "
                         "replay passes."))
                  #:not '("call tracer, and the message ends with the tracer's words"
                          "at its block, and the message ends with the node's words"))))
