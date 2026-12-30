#lang racket/base

;;   (with-anvil ()                       ; fresh node, current-provider set
;;     (eth-accounts))
;;
;;   (define node (start-anvil #:hardfork "osaka"))
;;   (with-provider (anvil-provider node) ...)
;;   (stop-anvil node)

(require racket/contract
         racket/file
         (only-in racket/match match)
         racket/tcp
         syntax/parse/define
         "eth.rkt"
         (only-in "private/argument.rkt" address/c argument/c)
         (only-in "private/eth-params.rkt" data/c data->hex)
         (only-in "private/field-contracts.rkt" bytes32/c uint256/c)
         (only-in "private/hex.rkt" bytes->hex natural->bytes)
         (only-in "private/http-options.rkt" default-request-timeout timeout/c)
         (only-in "private/trace-endpoints.rkt" debug-trace-call debug-trace-transaction)
         "rpc.rkt")

(provide anvil-set-code
         anvil-set-balance
         anvil-set-storage-at
         anvil-mine
         anvil-impersonate-account
         anvil-stop-impersonating-account
         evm-snapshot
         evm-revert
         debug-trace-call
         debug-trace-transaction
         current-anvil-path
         (struct-out anvil)
         (rename-out [checked-start-anvil start-anvil])
         stop-anvil
         anvil-running?
         with-anvil)

;;;; anvil / hardhat-style methods

(define (storage-value->hex value)
  (match value
    [(? exact-integer?) (bytes->hex (natural->bytes value 32))]
    [(? bytes?) (bytes->hex value)]
    [(? string?) value]))

(define storage-value/c
  (argument/c '(or/c uint256/c bytes32/c hex-string?) "a storage value"
              (flat-contract-predicate (or/c uint256/c bytes32/c hex-string?))
              (lambda (v)
                (cond
                  [(string? v) "not 0x and hex digits"]
                  [(bytes? v) "not 32 bytes"]
                  [(exact-integer? v) (if (negative? v) "negative" "2^256 or more")]
                  [else "neither an exact integer, bytes nor a string"]))))

(define-jsonrpc-endpoint anvil_setCode (-> address/c [data/c data->hex] void?)
  #:result-transform void)
(define-jsonrpc-endpoint anvil_setBalance
  (-> address/c [exact-nonnegative-integer? number->hex-string] void?)
  #:result-transform void)
(define-jsonrpc-endpoint anvil_setStorageAt
  (-> address/c [storage-slot/c number->hex-string]
      [storage-value/c storage-value->hex] void?)
  #:result-transform void)
(define-jsonrpc-endpoint anvil_mine (-> void?)
  #:result-transform void)
(define-jsonrpc-endpoint anvil_impersonateAccount (-> address/c void?)
  #:result-transform void)
(define-jsonrpc-endpoint anvil_stopImpersonatingAccount (-> address/c void?)
  #:result-transform void)
(define-jsonrpc-endpoint evm_snapshot (-> hex-string?))
(define-jsonrpc-endpoint evm_revert (-> hex-string? boolean?))

;;;; processes

;; Which anvil binary to run: $WEB3_ANVIL, else `anvil` on PATH.  An empty
;; WEB3_ANVIL counts as unset.
(define current-anvil-path
  (make-parameter (let ([env (getenv "WEB3_ANVIL")])
                    (if (and env (not (string=? env "")))
                        env
                        (find-executable-path "anvil")))))

(struct anvil (process port log-file provider))

(define (anvil-running? a)
  (eq? 'running (subprocess-status (anvil-process a))))

(define (free-port)
  (define listener (tcp-listen 0 4 #t "127.0.0.1"))
  (define-values (_host port _rhost _rport) (tcp-addresses listener #t))
  (tcp-close listener)
  port)

;; Start anvil on 127.0.0.1 and return once it answers RPC.  The process is
;; registered with the current custodian (shutting it down kills anvil) and
;; killed when Racket exits.  Output goes to a log file.
(define (start-anvil #:path [path (current-anvil-path)]
                     #:port [port (free-port)]
                     #:hardfork [hardfork #f]
                     #:args [args '()]
                     #:timeout [timeout 20.0]
                     #:request-timeout [request-timeout default-request-timeout])
  (unless path
    (raise (exn:fail:web3 "start-anvil: anvil not found; set WEB3_ANVIL or current-anvil-path"
                          (current-continuation-marks))))
  (define log-file (make-temporary-file "web3-anvil-~a.log"))
  (define log-out (open-output-file log-file #:exists 'truncate))
  (define-values (proc _stdout stdin _stderr)
    (parameterize ([current-subprocess-custodian-mode 'kill])
      (apply subprocess log-out #f 'stdout path
             "--host" "127.0.0.1"
             "--port" (number->string port)
             (append (if hardfork (list "--hardfork" hardfork) '()) args))))
  (close-output-port stdin)
  (close-output-port log-out)
  (plumber-add-flush! (current-plumber)
                      (lambda (_handle)
                        (when (eq? 'running (subprocess-status proc))
                          (subprocess-kill proc #t))))
  (define deadline (+ (current-inexact-milliseconds) (* 1000 timeout)))
  (define url (format "http://127.0.0.1:~a" port))
  (let loop ()
    (define left (/ (- deadline (current-inexact-milliseconds)) 1000))
    (cond
      [(not (eq? 'running (subprocess-status proc)))
       (raise (exn:fail:web3 (format "start-anvil: anvil exited during startup:\n~a"
                                     (file->string log-file))
                             (current-continuation-marks)))]
      [(not (positive? left))
       (subprocess-kill proc #t)
       (raise (exn:fail:web3 (format "start-anvil: no response after ~as; log: ~a" timeout log-file)
                             (current-continuation-marks)))]
      [(answers? url left)
       (anvil proc port log-file (url->http-provider url #:timeout request-timeout))]
      [else
       (sleep 0.02)
       (loop)])))

(define-module-boundary-contract checked-start-anvil start-anvil
  (->* () (#:path (or/c #f path-string?)
           #:port (integer-in 1 65535)
           #:hardfork (or/c #f string?)
           #:args (listof string?)
           #:timeout real?
           #:request-timeout timeout/c)
       anvil?)
  #:name-for-blame start-anvil)

(define (call-with-closing-provider provider proc)
  (dynamic-wind
    void
    (lambda () (proc provider))
    (lambda () (provider-close provider))))

(define (answers? url seconds)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (call-with-closing-provider (url->http-provider url #:timeout seconds #:retry #f)
                                (lambda (provider) (eth-chain-id #:provider provider) #t))))

(define (stop-anvil a)
  (when (anvil-running? a)
    (subprocess-kill (anvil-process a) #t)
    (subprocess-wait (anvil-process a))))

;; (with-anvil (start-anvil-option ...) body ...)
;; Runs body with a fresh anvil as current-provider, stopping it afterwards.
(define-syntax-parse-rule (with-anvil (option ...) body:expr ...+)
  (let ([node (checked-start-anvil option ...)])
    (dynamic-wind
      void
      (lambda () (with-provider (anvil-provider node) body ...))
      (lambda () (stop-anvil node)))))
