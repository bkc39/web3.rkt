#lang racket/base

;; The provider of a node start-anvil starts (#167).  The node is tests/canned-node.rkt's, and the
;; anvil that start-anvil runs a script that only sleeps, so these laws need no anvil.

(module+ test
  (require (only-in racket/file display-lines-to-file)
           racket/match
           racket/tcp
           rackunit
           web3
           (only-in "bounded.rkt" call-bounded)
           "canned-node.rkt"
           (only-in "helpers/mock.rkt" call-with-fields)
           (only-in "helpers/temporary.rkt" with-temporary-directory)
           (only-in "util.rkt" check-blames-here raised))

  (require/expose web3/rpc (http-provider-timeout))

  (define (sleeping-anvil dir)
    (define path (build-path dir "anvil"))
    (display-lines-to-file '("#!/bin/sh" "exec sleep 600") path)
    (file-or-directory-permissions path #o755)
    path)

  (define chain-id (echo-id "0x7a69"))

  ;; proc on a node started on a canned one that answers as replies say once it has started.
  (define (call-with-started-node replies fields proc #:custodian [custodian (current-custodian)])
    (with-temporary-directory (dir)
      (call-with-canned-node
       (cons chain-id replies)
       (lambda (canned _seen)
         (define node
           (parameterize ([current-custodian custodian])
             (call-with-fields start-anvil
                               (list* '#:path (sleeping-anvil dir) '#:port (node-port canned)
                                      fields))))
         (dynamic-wind void
                       (lambda () (proc node))
                       (lambda ()
                         (stop-anvil node)
                         (provider-close (anvil-provider node))))))))

  (define (node-timeout . fields)
    (call-with-started-node '() fields
                            (lambda (node) (http-provider-timeout (anvil-provider node)))))

  (test-case "P1: #:request-timeout is the timeout of the node's provider, 30 when not given"
    (check-equal? (node-timeout) 30)
    (for ([seconds (in-list '(#f 1/2 90 600.0 +inf.0))])
      (check-equal? (node-timeout '#:request-timeout seconds) seconds)))

  (test-case "P2: with-anvil takes it too"
    (with-temporary-directory (dir)
      (call-with-canned-node
       (list chain-id)
       (lambda (canned _seen)
         (check-false (with-anvil (#:path (sleeping-anvil dir) #:port (node-port canned)
                                   #:request-timeout #f)
                        (http-provider-timeout (current-provider))))))))

  (test-case "P3: a request the node does not answer ends after #:request-timeout"
    (define never (make-semaphore))
    (call-with-started-node
     (list (held (make-semaphore) never chain-id)) '(#:request-timeout 0.2)
     (lambda (node)
       (define e (raised (lambda () (rpc-call "evm_mine" '() #:provider (anvil-provider node)))))
       (check-pred exn:fail:web3:timeout? e)
       (check-equal? (exn:fail:web3:timeout-seconds e) 0.2))))

  (test-case "P4: a node starts whatever its request timeout: starting is under #:timeout alone"
    (check-equal? (node-timeout '#:request-timeout 1e-6) 1e-6))

  ;; call-bounded ends a start that never returns.
  (test-case "P5: a node that takes a connection and never answers is given up after #:timeout"
    (define silent (tcp-listen 0 16 #t "127.0.0.1"))
    (define-values (_host port _remote _remote-port) (tcp-addresses silent #t))
    (with-temporary-directory (dir)
      (define path (sleeping-anvil dir))
      (for ([fields (in-list '(() (#:request-timeout #f)))])
        (define outcome
          (call-bounded #:seconds 15
                        (lambda ()
                          (call-with-fields start-anvil
                                            (list* '#:path path '#:port port '#:timeout 0.3
                                                   fields)))))
        (check-match outcome
                     (list 'raised (exn:fail:web3 (regexp #rx"^start-anvil: no response after 0.3s")
                                                  _)))))
    (tcp-close silent))

  (test-case "P6: starting leaves no connection open"
    (define custodian (make-custodian))
    (call-with-started-node '() '() #:custodian custodian
                            (lambda (_node) (check-equal? (open-ports custodian) 0))))

  (test-case "P7: a request timeout that is not #f or a positive real number blames the caller"
    (for ([seconds (in-list '(0 -1 +nan.0 "30"))])
      (check-blames-here (start-anvil #:request-timeout seconds)))
    (check-blames-here (with-anvil (#:request-timeout 0) (void))))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping the anvil provider's anvil test: anvil not found")]
    [else
     (test-case "P8: an anvil whose provider has no request timeout answers"
       (with-anvil (#:request-timeout #f)
         (check-equal? (eth-chain-id) 31337)))]))
