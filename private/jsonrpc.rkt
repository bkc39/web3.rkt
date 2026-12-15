#lang racket/base

;; JSON-RPC answers: the envelope, error objects, and how an HTTP answer
;; becomes a result or an exception.

(require (only-in json bytes->jsexpr jsexpr?)
         racket/match
         "exn.rkt"
         "http.rkt")

(provide answer->result
         checked-response
         raise-rpc-error)

(define (raise-rpc-error method code message [data #f])
  (raise (exn:fail:web3:rpc (format "~a: ~a" method message)
                            (current-continuation-marks)
                            method
                            code
                            message
                            data)))

;; Messages name the host and port only: the URL may carry an API key, and
;; the body is the node's.
(define (answer->result method host port id answer)
  (match-define (http-answer status headers body) answer)
  (define where (format "~a:~a" host port))
  (define response (body->jsexpr body))
  (cond
    [(<= 200 status 299)
     (match response
       [(list response) (response->result method (checked-response method where id response))]
       [#f (raise-web3-error method "the answer from ~a is not JSON" where)])]
    [(match response
       [(list response) (and (not (envelope-problem id response)) (error-object response))]
       [#f #f])
     => (lambda (e) (raise-error-object method e #:status status #:headers headers))]
    [else
     (raise (exn:fail:web3:http (format "~a: ~a answered HTTP ~a" method where status)
                                (current-continuation-marks)
                                method
                                host
                                port
                                status
                                headers
                                (subbytes body 0 (min 1024 (bytes-length body)))))]))

(define (body->jsexpr body)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (match (bytes->jsexpr body)
      [(? eof-object?) #f]
      [response (list response)])))

;; The JSON-RPC envelope of an answer to request `id`, whatever carried it.
(define (checked-response method where id response)
  (match (envelope-problem id response)
    [#f response]
    [problem (raise-web3-error method "the answer from ~a ~a" where problem)]))

(define (envelope-problem id response)
  (cond
    [(not (and (hash? response) (or (hash-has-key? response 'result) (error-object response))))
     "is not a JSON-RPC response"]
    [(not (answers? id response)) (format "does not answer request ~a" id)]
    [else #f]))

(define (error-object response)
  (match (hash-ref response 'error 'null)
    ['null #f]
    [e e]))

;; JSON-RPC lets an error carry a null id when the request's was unreadable.
(define (answers? id response)
  (match (hash-ref response 'id 'null)
    [(== id) #t]
    ['null (and (error-object response) #t)]
    [_ #f]))

(define (response->result method response)
  (match (error-object response)
    [#f (hash-ref response 'result)]
    [e (raise-error-object method e)]))

;; Nodes do not always send well-formed error objects; keep what fits the
;; exn:fail:web3:rpc fields.
(define (raise-error-object method e #:status [status #f] #:headers [headers '()])
  (define (field key ok?)
    (define v (if (hash? e) (hash-ref e key #f) #f))
    (and (ok? v) v))
  (define code (field 'code exact-integer?))
  (define message (or (field 'message string?) (format "~a" e)))
  (define data (field 'data jsexpr?))
  (cond
    [status
     (raise (exn:fail:web3:rpc:http (format "~a: ~a" method message)
                                    (current-continuation-marks)
                                    method code message data status headers))]
    [else (raise-rpc-error method code message data)]))
