#lang racket/base

;; Bytes sent twice are one transaction, so they may be sent again; what the node then answers is
;; read by whether an earlier attempt may have arrived.

(require racket/match
         (only-in keccak keccak256)
         "exn.rkt"
         (only-in "hex.rkt" bytes->hex hex->bytes hex-data-string?)
         (only-in "sent.rkt" certainly-unsent? sent-transaction))

(provide call-resending
         raw-send-method
         resendable-hash)

(module* internal #f
  (provide already-known-messages))

(define raw-send-method "eth_sendRawTransaction")

(define already-known-messages
  '("already known" "transaction already imported" "known transaction"))

(define (already-known? e)
  (match e
    [(struct* exn:fail:web3:rpc ([rpc-message (? string? message)]))
     (and (member (string-downcase message) already-known-messages) #t)]
    [_ #f]))

;; The bytes of a blob transaction, type 3, carry the blobs, which its hash leaves out; those of a
;; type not known here may do the like.
(define (hash-covers-bytes? raw)
  (regexp-match? #rx#"^[\1\2\4\300-\377]" raw))

(define (resendable-hash params)
  (match params
    [(list (? hex-data-string? (app hex->bytes (? hash-covers-bytes? raw))))
     (bytes->hex (keccak256 raw))]
    [_ #f]))

(define (node-has? tx-hash look-up)
  (match (with-handlers ([exn:fail? (lambda (_) #f)])
           (look-up tx-hash))
    [(hash-table ('hash (? string? hash)) _ ...) (string-ci=? hash tx-hash)]
    [_ #f]))

(define (call-resending tx-hash attempt retry look-up)
  (define may-have-arrived? #f)
  (define (arrived-earlier? e)
    (and may-have-arrived? (already-known? e)))
  (define (unsent-but-may-have-arrived-earlier? e)
    (and may-have-arrived? (certainly-unsent? e)))
  (define (attempt/noting-arrival)
    (with-handlers ([arrived-earlier? (lambda (_) tx-hash)]
                    [exn:fail? (lambda (e)
                                 (unless (certainly-unsent? e)
                                   (set! may-have-arrived? #t))
                                 (raise e))])
      (attempt)))
  (define (look-up-or-raise-sent e)
    (cond
      [(and (exn:fail:web3:rpc? e) (node-has? tx-hash look-up)) tx-hash]
      [else (raise ((sent-transaction (string->symbol raw-send-method) tx-hash #f) e))]))
  ;; `with-handlers*`, so that a break ends the look-up.
  (with-handlers* ([unsent-but-may-have-arrived-earlier? look-up-or-raise-sent])
    (retry attempt/noting-arrival)))
