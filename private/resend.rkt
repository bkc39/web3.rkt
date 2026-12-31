#lang racket/base

;; Bytes sent twice are one transaction, so they may be sent again; what the node then answers is
;; read by whether an earlier attempt may have arrived.

(require racket/match
         (only-in keccak keccak256)
         "exn.rkt"
         (only-in "hex.rkt" bytes->hex hex->bytes hex-data-string?)
         (only-in "sent.rkt" certainly-unsent? sent-transaction))

(provide call-resending
         resent-hash)

(module* internal #f
  (provide already-known-messages))

(define already-known-messages
  '("already known" "transaction already imported" "known transaction"))

(define (already-known? e)
  (match e
    [(struct* exn:fail:web3:rpc ([rpc-message (? string? message)]))
     (and (member (string-downcase message) already-known-messages) #t)]
    [_ #f]))

;; The bytes of a blob transaction, type 3, carry the blobs, which its hash leaves out; those of a
;; type not known here may do the like.
(define (hash-covers? raw)
  (match raw
    [(regexp #rx#"^[\1\2\4\300-\377]") #t]
    [_ #f]))

;; The hash of the transaction a request sends, when the request may be made again, or #f.
(define (resent-hash method params)
  (match* (method params)
    [("eth_sendRawTransaction" (list (? hex-data-string? (app hex->bytes (? hash-covers? raw)))))
     (bytes->hex (keccak256 raw))]
    [(_ _) #f]))

(define (node-has? tx-hash look-up)
  (match (with-handlers ([exn:fail? (lambda (_) #f)])
           (look-up tx-hash))
    [(hash-table ('hash (? string? hash)) _ ...) (string-ci=? hash tx-hash)]
    [_ #f]))

;; `retry` makes the attempt it is given until one succeeds or no other is to be made.
(define (call-resending tx-hash attempt retry look-up)
  (define may-have-arrived? #f)
  (define (attempt-noted)
    (with-handlers ([(lambda (e) (and may-have-arrived? (already-known? e))) (lambda (_) tx-hash)]
                    [exn:fail?
                     (lambda (e)
                       (unless (certainly-unsent? e)
                         (set! may-have-arrived? #t))
                       (raise e))])
      (attempt)))
  (define (unsent-after-arrival e)
    (if (and (exn:fail:web3:rpc? e) (node-has? tx-hash look-up))
        tx-hash
        (raise ((sent-transaction 'eth_sendRawTransaction tx-hash #f) e))))
  ;; `with-handlers*`, so that a break ends the look-up.
  (with-handlers* ([(lambda (e) (and may-have-arrived? (certainly-unsent? e))) unsent-after-arrival])
    (retry attempt-noted)))
