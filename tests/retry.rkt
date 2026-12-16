#lang racket/base

;; Retries: retry-policy, retry-provider and the HTTP provider's #:retry,
;; against mock providers and canned-node.rkt's node.  Only the break test
;; waits for a backoff: the sleep and the jitter's random source are parameters.

(module+ test
  (require (only-in racket/file file->string)
           racket/list
           racket/match
           (only-in racket/string string-contains?)
           rackunit
           web3
           (only-in (submod web3/private/retry internal)
                    current-retry-random
                    current-retry-sleep
                    read-methods)
           "canned-node.rkt"
           (only-in "util.rkt" check-blames-here raised))

  (define r 0.25)

  ;; The value of `thunk`, or what it raised, and the delays it slept.
  (define (run thunk #:random [random (lambda () r)])
    (define slept '())
    (define outcome
      (parameterize ([current-retry-sleep (lambda (d) (set! slept (cons d slept)))]
                     [current-retry-random random])
        (with-handlers ([exn:fail? values]) (thunk))))
    (values outcome (reverse slept)))

  (define (http-failure status [headers '()])
    (exn:fail:web3:http (format "eth_chainId: node.example:443 answered HTTP ~a" status)
                        (current-continuation-marks)
                        "eth_chainId" "node.example" 443 status headers #""))

  (define (rpc-http-failure status)
    (exn:fail:web3:rpc:http "eth_chainId: busy" (current-continuation-marks)
                            "eth_chainId" -32005 "busy" #f status '()))

  (define (transport-failure stage)
    (exn:fail:web3:transport "eth_chainId: failed" (current-continuation-marks)
                             "eth_chainId" "node.example" 443 stage #f))

  (define (timeout-failure stage)
    (exn:fail:web3:timeout "eth_chainId: timed out" (current-continuation-marks)
                           "eth_chainId" "node.example" 443 stage #f 30))

  ;; A mock that raises each failure in turn, then answers "0x1".
  (define (failing . failures)
    (define left failures)
    (mock-provider (lambda (_method _params)
                     (match left
                       ['() "0x1"]
                       [(cons e more)
                        (set! left more)
                        (raise e)]))))

  (define (calls p)
    (length (mock-provider-calls p)))

  (define (request p [method "eth_chainId"] #:policy [policy (retry-policy)])
    (rpc-call method '() #:provider (retry-provider p policy)))

  (define (backoff k)
    (* 0.125 (expt 2 (sub1 k)) (- 1 (* 0.5 r))))

  (test-case "R1: 429 twice and then an answer returns the answer after 3 calls"
    (define node (failing (http-failure 429) (http-failure 429)))
    (define-values (outcome slept) (run (lambda () (request node))))
    (check-equal? outcome "0x1")
    (check-equal? (calls node) 3)
    (check-equal? slept (list (backoff 1) (backoff 2))))

  (test-case "R2: #:jitter 0 sleeps 0.125, 0.25, 0.5 and 1.0, and the 5th failure is raised"
    (define last-failure (http-failure 503))
    (define node (apply failing (append (for/list ([_ 4]) (http-failure 503)) (list last-failure))))
    (define-values (outcome slept) (run (lambda () (request node #:policy (retry-policy #:jitter 0)))))
    (check-eq? outcome last-failure)
    (check-equal? (calls node) 5)
    (check-equal? slept '(0.125 0.25 0.5 1.0)))

  (test-case "R3: each retryable kind is retried, each other failure is tried once"
    (for ([e (list (http-failure 429) (http-failure 502) (http-failure 503) (http-failure 504)
                   (rpc-http-failure 429) (rpc-http-failure 503)
                   (transport-failure 'request) (transport-failure 'response)
                   (transport-failure 'body))])
      (define node (failing e))
      (check-true (retryable-exn? e))
      (check-equal? (call-with-values (lambda () (run (lambda () (request node)))) list)
                    (list "0x1" (list (backoff 1)))
                    (exn-message e))
      (check-equal? (calls node) 2))
    (for ([e (list (http-failure 500) (http-failure 400) (http-failure 401) (http-failure 403)
                   (rpc-http-failure 500)
                   (transport-failure 'connect) (transport-failure 'tls) (transport-failure 'pool)
                   (timeout-failure 'response) (timeout-failure 'body) (timeout-failure 'pool)
                   (exn:fail:web3:rpc "eth_chainId: busy" (current-continuation-marks)
                                      "eth_chainId" -32005 "busy" #f)
                   (exn:fail:web3 "eth_chainId: the answer is not JSON" (current-continuation-marks))
                   (exn:fail "another failure" (current-continuation-marks)))])
      (define node (failing e))
      (check-false (retryable-exn? e))
      (define-values (outcome slept) (run (lambda () (request node))))
      (check-eq? outcome e)
      (check-equal? slept '())
      (check-equal? (calls node) 1)))

  (test-case "R4: methods other than reads are tried once"
    (for ([method '("eth_sendRawTransaction" "eth_sendTransaction" "eth_newFilter"
                    "eth_getFilterChanges" "evm_mine" "foo_bar")])
      (define e (http-failure 503))
      (define node (failing e))
      (check-false (read-method? method))
      (define-values (outcome slept) (run (lambda () (request node method))))
      (check-eq? outcome e method)
      (check-equal? (list (calls node) slept) '(1 ()) method)))

  (test-case "a method that sends is tried once under a policy that accepts every method"
    (define everything (retry-policy #:retry-method? (lambda (_) #t)))
    (for ([row (in-list '(("eth_sendRawTransaction" 1) ("eth_sendTransaction" 1)
                          ("personal_signAndSendTransaction" 1) ("wallet_sendCalls" 1)
                          ("evm_mine" 2)))])
      (match-define (list method tries) row)
      (define node (failing (http-failure 503)))
      (run (lambda () (request node method #:policy everything)))
      (check-equal? (calls node) tries method)))

  (define (after-header value #:max-delay [max-delay 30])
    (define e (http-failure 503 (list (cons "retry-after" value))))
    (define node (failing e))
    (define-values (outcome slept)
      (run (lambda () (request node #:policy (retry-policy #:max-delay max-delay)))))
    (list outcome slept (calls node) e))

  (test-case "R5: Retry-After 2 sleeps 2, 120 above #:max-delay raises at once, a date is ignored"
    (check-equal? (take (after-header "2") 3) '("0x1" (2.0) 2))
    (match-define (list outcome slept tries e) (after-header "120"))
    (check-eq? outcome e)
    (check-equal? (list slept tries) '(() 1))
    (check-equal? (take (after-header "Wed, 21 Oct 2015 07:28:00 GMT") 3)
                  (list "0x1" (list (backoff 1)) 2)))

  (define many-digits (make-string 100000 #\9))

  (test-case "Retry-After: spaces, leading zeros, any length and its first value are read"
    (define many-zeros (string-append (make-string 100000 #\0) "3"))
    (for ([row (in-list `((" 3 " (3.0))
                          ("0003" (3.0))
                          ("0" (,(backoff 1)))
                          (,many-zeros (3.0))
                          ("-1" (,(backoff 1)))
                          ("1.5" (,(backoff 1)))
                          ("+2" (,(backoff 1)))
                          ("" (,(backoff 1)))
                          (,(string-append "x" many-digits) (,(backoff 1)))))])
      (match-define (list value slept) row)
      (check-equal? (take (after-header value) 3) (list "0x1" slept 2)
                    (substring value 0 (min 10 (string-length value)))))
    (define first-wins (http-failure 503 '(("retry-after" . "2") ("retry-after" . "9"))))
    (define-values (outcome slept) (run (lambda () (request (failing first-wins)))))
    (check-equal? (list outcome slept) '("0x1" (2.0))))

  (test-case "Retry-After: a wait above #:max-delay, however long, raises at once"
    (for ([value (list "31" many-digits)])
      (match-define (list outcome slept tries e) (after-header value))
      (check-eq? outcome e)
      (check-equal? (list slept tries) '(() 1)))
    (check-equal? (take (after-header "30") 3) '("0x1" (30.0) 2))
    (check-equal? (take (after-header many-digits #:max-delay +inf.0) 3) '("0x1" (+inf.0) 2)))

  (test-case "a large #:attempts and #:max-delay +inf.0 keep the delays numbers"
    (define (delays backoff)
      (define node (apply failing (make-list 2000 (http-failure 503))))
      (define-values (outcome slept)
        (run (lambda ()
               (request node #:policy (retry-policy #:attempts 2001 #:backoff backoff
                                                    #:max-delay +inf.0 #:jitter 0)))))
      (check-equal? outcome "0x1")
      slept)
    (define growing (delays 0.125))
    (check-equal? (length growing) 2000)
    (check-true (andmap (lambda (d) (and (real? d) (<= 0 d))) growing))
    (check-equal? (last growing) +inf.0)
    (check-equal? (remove-duplicates (delays 0.0)) '(0))
    (check-equal? (remove-duplicates (delays 0)) '(0)))

  (test-case "R10: success on the first attempt sleeps nothing"
    (define node (failing))
    (define-values (outcome slept) (run (lambda () (request node))))
    (check-equal? (list outcome slept (calls node)) '("0x1" () 1)))

  (test-case "#:attempts 1 tries once; #:retry-method? and #:retry-exn? decide"
    (define e (http-failure 503))
    (define-values (once slept) (run (lambda () (request (failing e) #:policy (retry-policy #:attempts 1)))))
    (check-equal? (list (eq? once e) slept) '(#t ()))
    (define-values (own _slept) (run (lambda () (request (failing (http-failure 500)) "foo_bar"
                                                    #:policy (retry-policy
                                                              #:retry-method? (lambda (_) #t)
                                                              #:retry-exn? (lambda (_) #t))))))
    (check-equal? own "0x1"))

  (test-case "breaks are never retried, whatever #:retry-exn? says"
    (define node
      (mock-provider (lambda (_method _params)
                       (let/ec k (raise (exn:break "break" (current-continuation-marks) k))))))
    (check-exn exn:break?
               (lambda ()
                 (run (lambda () (request node #:policy (retry-policy #:retry-exn? (lambda (_) #t)))))))
    (check-equal? (calls node) 1))

  (test-case "R7: retry-provider passes provider-close through, and wraps any provider"
    (struct counting (closed requests)
      #:mutable
      #:methods gen:provider
      [(define (provider-request p _method _params)
         (set-counting-requests! p (add1 (counting-requests p)))
         (if (= (counting-requests p) 1) (raise (http-failure 503)) "0x2"))
       (define (provider-close p)
         (set-counting-closed! p #t))])
    (define inner (counting #f 0))
    (define p (retry-provider inner))
    (check-true (retry-provider? p))
    (check-true (provider? p))
    (check-false (retry-provider? inner))
    (define-values (outcome slept) (run (lambda () (rpc-call "eth_blockNumber" '() #:provider p))))
    (check-equal? (list outcome (counting-requests inner)) '("0x2" 2))
    (provider-close p)
    (check-true (counting-closed inner))
    (check-equal? (provider-close (retry-provider (mock-provider (hash)))) (void)))

  (test-case "jitter does not draw from the current pseudo-random generator"
    (define (seeded-draws retried?)
      (define node (if retried? (failing (http-failure 503) (http-failure 503)) (failing)))
      (random-seed 7)
      (define before (random))
      (define outcome (parameterize ([current-retry-sleep void]) (request node)))
      (list before outcome (random) (random)))
    (check-equal? (seeded-draws #t) (seeded-draws #f)))

  (test-case "the default jitter makes each delay from half to all of the backoff"
    (define node (apply failing (make-list 4 (http-failure 503))))
    (define slept '())
    (parameterize ([current-retry-sleep (lambda (d) (set! slept (cons d slept)))])
      (check-equal? (request node) "0x1"))
    (for ([d (in-list (reverse slept))]
          [full (in-list '(0.125 0.25 0.5 1.0))])
      (check-true (< (/ full 2) d full) (format "~a of ~a" d full))))

  (test-case "a break while waiting between attempts ends the request at once"
    (define waiting (make-semaphore))
    (define node (failing (http-failure 503)))
    (define (wait seconds)
      (semaphore-post waiting)
      (sleep seconds))
    (define t
      (parameterize ([current-retry-sleep wait])
        (breakable-thread (lambda () (request node #:policy (retry-policy #:backoff 3600))))))
    (sync waiting)
    (break-thread t)
    (within 5 (lambda () (await-end t)))
    (check-equal? (calls node) 1))

  (test-case "a break while #:retry-exn? decides ends the request"
    (define deciding (make-semaphore))
    (define release (make-semaphore))
    (define node (failing (http-failure 503)))
    (define (slow _e)
      (semaphore-post deciding)
      (sync release)
      #t)
    (define t (breakable-thread (lambda () (request node #:policy (retry-policy #:retry-exn? slow)))))
    (sync deciding)
    (break-thread t)
    (define ended? (or (sync/timeout 5 (thread-dead-evt t)) (thread-dead? t)))
    (semaphore-post release)
    (await-end t)
    (check-not-false ended?)
    (check-equal? (calls node) 1))

  (test-case "R11: refused policies blame the caller and describe what they refuse"
    (check-blames-here (retry-policy #:attempts 0))
    (check-blames-here (retry-policy #:jitter 2))
    (check-blames-here (retry-policy #:backoff -1))
    (check-blames-here (retry-policy #:max-delay +nan.0))
    (check-blames-here (retry-policy #:retry-method? "s3cr3t"))
    (check-blames-here (retry-policy #:retry-exn? (lambda () #t)))
    (check-blames-here (retry-provider "s3cr3t"))
    (check-blames-here (retry-provider (mock-provider (hash)) "s3cr3t"))
    (check-blames-here (read-method? 'eth_call))
    (check-blames-here (retryable-exn? "s3cr3t"))
    (check-blames-here (url->http-provider "http://127.0.0.1:1/" #:retry 5))
    (for ([thunk (list (lambda () (retry-policy #:backoff "s3cr3t"))
                       (lambda () (retry-policy #:retry-method? "s3cr3t"))
                       (lambda () (retry-policy #:attempts "s3cr3t"))
                       (lambda () (retry-provider "s3cr3t"))
                       (lambda () (retryable-exn? "s3cr3t"))
                       (lambda () (url->http-provider "http://user:s3cr3t@127.0.0.1:1/"
                                                      #:retry "s3cr3t")))])
      (define e (raised thunk))
      (check-pred exn:fail:contract? e)
      (check-false (string-contains? (exn-message e) "s3cr3t") (exn-message e))))

  (test-case "R9: the manual's table of reads and read-method? agree both ways"
    (define manual (file->string (collection-file-path "scribblings/web3.scrbl" "web3")))
    (match-define (list _ table)
      (regexp-match #px"@defproc\\[\\(read-method\\?(.*?)@defproc\\[\\(retryable-exn\\?" manual))
    (define shown (regexp-match* #px"@tt\\{([a-z0-9]+_[A-Za-z0-9]+)\\}" table #:match-select cadr))
    (check-equal? shown read-methods)
    (for ([m (in-list shown)])
      (check-true (read-method? m) m))
    (for ([m (in-list '("eth_sendRawTransaction" "eth_newBlockFilter" "eth_uninstallFilter"
                        "eth_sign" "anvil_mine" "ETH_CHAINID" "eth_chainId " ""))])
      (check-false (read-method? m) m)))

  (test-case "every eth_get endpoint web3/eth binds is a read, but eth_getFilterChanges"
    (dynamic-require 'web3/eth #f)
    (define-values (variables syntaxes) (module->exports 'web3/eth))
    (define methods
      (for*/list ([phase (in-list (append variables syntaxes))]
                  [export (in-list (cdr phase))]
                  #:when (regexp-match? #rx"^eth-get-" (symbol->string (car export))))
        (match-define (list* prefix verb words) (regexp-split #rx"-" (symbol->string (car export))))
        (apply string-append prefix "_" verb (map string-titlecase words))))
    (check-not-false (member "eth_getTransactionByBlockNumberAndIndex" methods))
    (for ([m (in-list (remove "eth_getFilterChanges" methods))])
      (check-true (read-method? m) m)))

  (test-case "the manual's retry example gives what it shows"
    (define busy 2)
    (define node
      (mock-provider
       (lambda (method _params)
         (cond
           [(zero? busy) "0x1"]
           [else
            (set! busy (sub1 busy))
            (raise (exn:fail:web3:http "eth_chainId: busy" (current-continuation-marks)
                                       method "node.example" 443 503 '() #""))]))))
    (check-equal? (rpc-call "eth_chainId" '() #:provider (retry-provider node (retry-policy #:backoff 0)))
                  "0x1")
    (check-equal? (calls node) 3))

  ;;;; the HTTP provider

  (define (counts seen)
    (define-values (requests _connections) (seen))
    (length requests))

  (define (busy request)
    (answer 503 '() "<p>busy</p>"))

  (define (retrying url)
    (url->http-provider url #:retry (retry-policy)))

  (test-case "R6: #:retry #f tries once; by default a 503 and then an answer gives the answer"
    (call-with-canned-node
     (list busy (echo-id "0x1"))
     (lambda (p seen)
       (check-equal? (exn:fail:web3:http-status (failed-call p)) 503)
       (check-equal? (counts seen) 1))
     #:connect (lambda (url) (url->http-provider url #:retry #f)))
    (call-with-canned-node
     (list busy (echo-id "0x1"))
     (lambda (p seen)
       (define-values (outcome slept) (run (lambda () (rpc-call "eth_chainId" '() #:provider p))))
       (check-equal? (list outcome slept (counts seen)) (list "0x1" (list (backoff 1)) 2)))
     #:connect (lambda (url) (url->http-provider url))))

  (test-case "a Retry-After header from the node sets the wait"
    (call-with-canned-node
     (list (answer 503 '("Retry-After: 2") "") (echo-id "0x1"))
     (lambda (p seen)
       (define-values (outcome slept) (run (lambda () (rpc-call "eth_chainId" '() #:provider p))))
       (check-equal? (list outcome slept (counts seen)) '("0x1" (2.0) 2)))
     #:connect retrying))

  (test-case "every retryable answer and drop of the node is retried, each with a request id of its own"
    (for ([reply (list (answer 429 '("Retry-After: 0") "")
                       (answer 502 '() "")
                       busy
                       (answer 504 '() "")
                       (lambda (request)
                         (answer 503 '() (error-body (hash-ref request 'id) -32005 "busy")))
                       (raw #"")
                       (raw #"HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\n{\"jsonrpc\""))])
      (call-with-canned-node
       (list reply (echo-id "0x1"))
       (lambda (p seen)
         (define-values (outcome _slept) (run (lambda () (rpc-call "eth_chainId" '() #:provider p))))
         (check-equal? outcome "0x1")
         (define-values (requests _connections) (seen))
         (check-equal? (length (remove-duplicates (map (lambda (q) (hash-ref q 'id)) requests))) 2))
       #:connect retrying)))

  (test-case "retry-provider over an HTTP provider whose own retries are off"
    (call-with-canned-node
     (list busy busy (echo-id "0x1"))
     (lambda (p seen)
       (define-values (outcome slept)
         (run (lambda () (rpc-call "eth_chainId" '() #:provider (retry-provider p)))))
       (check-equal? (list outcome (length slept) (counts seen)) '("0x1" 2 3)))))

  (test-case "a provider whose custodian is shut down while it waits raises the next attempt's failure"
    (define owner (make-custodian))
    (call-with-canned-node
     (list busy (echo-id "0x1"))
     (lambda (p seen)
       (define slept 0)
       (define outcome
         (parameterize ([current-retry-sleep (lambda (_)
                                               (set! slept (add1 slept))
                                               (custodian-shutdown-all owner))])
           (with-handlers ([exn:fail? values]) (rpc-call "eth_chainId" '() #:provider p))))
       (check-pred exn:fail:web3:transport? outcome)
       (check-eq? (exn:fail:web3:transport-stage outcome) 'connect)
       (check-equal? (list slept (counts seen)) '(1 1)))
     #:connect (lambda (url) (parameterize ([current-custodian owner]) (retrying url)))))

  (test-case "waiting between attempts holds no connection"
    (define waiting (make-semaphore))
    (define resume (make-semaphore))
    (call-with-canned-node
     (list busy (echo-id "0x2") (echo-id "0x1"))
     (lambda (p seen)
       (define outcome (box #f))
       (define t
         (thread (lambda ()
                   (parameterize ([current-retry-sleep (lambda (_)
                                                         (semaphore-post waiting)
                                                         (semaphore-wait resume))])
                     (set-box! outcome (with-handlers ([exn:fail? values])
                                         (rpc-call "eth_chainId" '() #:provider p)))))))
       (sync waiting)
       (check-equal? (rpc-call "eth_chainId" '() #:provider p) "0x2")
       (semaphore-post resume)
       (await-end t)
       (check-equal? (unbox outcome) "0x1")
       (check-equal? (counts seen) 3))
     #:connect (lambda (url) (url->http-provider url #:max-connections 1 #:retry (retry-policy)))))

  (test-case "each attempt has a deadline of its own"
    (call-with-canned-node
     (list busy (echo-id "0x1"))
     (lambda (p seen)
       (define outcome
         (parameterize ([current-retry-sleep (lambda (_) (sleep 3))])
           (with-handlers ([exn:fail? values]) (rpc-call "eth_chainId" '() #:provider p))))
       (check-equal? (list outcome (counts seen)) '("0x1" 2)))
     #:connect (lambda (url) (url->http-provider url #:timeout 2 #:retry (retry-policy))))))
