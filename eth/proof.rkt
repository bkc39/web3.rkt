#lang racket/base

(require (only-in "../private/node.rkt" raise-node-malformed)
         "../private/record.rkt")

(define (write-storage-proof proof port _mode)
  (fprintf port "#<storage-proof slot ~a value ~a>"
           (storage-proof-slot proof)
           (storage-proof-value proof)))

(define-node-record storage-proof #:noun "storage proof" #:printer write-storage-proof
  [slot quantity-field #:key key]
  [value quantity-field]
  [nodes (list-field data-field) #:key proof])

(define (write-account-proof proof port _mode)
  (fprintf port "#<account-proof ~a nonce ~a balance ~a storage proofs ~a>"
           (account-proof-address proof)
           (account-proof-nonce proof)
           (account-proof-balance proof)
           (length (account-proof-storage-proofs proof))))

(define-node-record account-proof #:noun "account proof" #:printer write-account-proof
  [address address-field]
  [balance quantity-field]
  [nonce uint64-field]
  [code-hash hash-field #:key codeHash]
  [storage-hash hash-field #:key storageHash]
  [nodes (list-field data-field) #:key accountProof]
  [storage-proofs (list-field (record-field jsexpr->storage-proof/who storage-proof?))
                  #:key storageProof])

(define (misplaced-index storage-proofs slots)
  (for/first ([storage-proof (in-list storage-proofs)]
              [slot (in-list slots)]
              [index (in-naturals)]
              #:unless (= (storage-proof-slot storage-proof) slot))
    index))

(define (jsexpr->account-proof-of who v address slots _block)
  (define proof (jsexpr->account-proof/who who v))
  (define storage-proofs (account-proof-storage-proofs proof))
  (cond
    [(not (string-ci=? (account-proof-address proof) address))
     (raise-node-malformed who "account proof address" (hash-ref v 'address))]
    [(not (= (length storage-proofs) (length slots)))
     (raise-node-malformed who "account proof storage proofs" (hash-ref v 'storageProof))]
    [(misplaced-index storage-proofs slots)
     => (lambda (index)
          (raise-node-malformed
           who
           (format "storage proof slot in account proof storage proofs ~a" index)
           (hash-ref (storage-proof->jsexpr (list-ref storage-proofs index)) 'key)))]
    [else proof]))

(module* internal #f
  (provide account-proof-fields
           account-proof-noun
           jsexpr->account-proof-of
           jsexpr->account-proof/who
           jsexpr->storage-proof/who
           storage-proof-fields
           storage-proof-noun))
