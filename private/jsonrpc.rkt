#lang racket/base

(require (only-in json bytes->jsexpr jsexpr?)
         racket/match
         "exn.rkt"
         "http.rkt")

(provide answer->reply
         raise-rpc-error
         reply->result)

(define kept-body-length 1024)

(define no-message "the node sent an error without a message")

(define (raise-rpc-error method code message [data #f])
  (raise (exn:fail:web3:rpc (format "~a: ~a" method message)
                            (current-continuation-marks)
                            method
                            code
                            message
                            data)))

;; Run while the connection is held: an answer out of step with its
;; request raises here, so the caller drops the connection.  A 2xx answer
;; becomes its JSON-RPC response; any other stays as it is.
(define (answer->reply method host port id answer)
  (match-define (http-answer status _headers body) answer)
  (define reply (if (<= 200 status 299) (body->jsexpr body) answer))
  (define problem
    (cond
      [(http-answer? reply) #f]
      [(eof-object? reply) "is not JSON"]
      [else (envelope-problem id reply)]))
  (when problem
    (raise-web3-error method "the answer from ~a:~a ~a" host port problem))
  reply)

(define (reply->result method host port id reply)
  (cond
    [(http-answer? reply) (raise-status-error method host port id reply)]
    [(error-object reply) => (lambda (e) (raise-error-object method e))]
    [else (hash-ref reply 'result)]))

(define (raise-status-error method host port id answer)
  (match-define (http-answer status headers body) answer)
  (define response (body->jsexpr body))
  (define e (and (not (envelope-problem id response)) (error-object response)))
  (cond
    [(hash? e) (raise-http-error-object method e status headers)]
    [else
     (raise (exn:fail:web3:http (format "~a: ~a:~a answered HTTP ~a" method host port status)
                                (current-continuation-marks)
                                method
                                host
                                port
                                status
                                headers
                                (subbytes body 0 (min kept-body-length (bytes-length body)))))]))

(define (body->jsexpr body)
  (with-handlers ([exn:fail? (lambda (_) eof)])
    (bytes->jsexpr body)))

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

;; Nodes do not always send well-formed error objects; keep what fits the
;; exn:fail:web3:rpc fields.
(define (error-fields e)
  (define (field key ok?)
    (define v (if (hash? e) (hash-ref e key #f) #f))
    (and (ok? v) v))
  (values (field 'code exact-integer?)
          (cond
            [(field 'message string?) => values]
            [(string? e) e]
            [else no-message])
          (field 'data jsexpr?)))

(define (raise-error-object method e)
  (define-values (code message data) (error-fields e))
  (raise-rpc-error method code message data))

(define (raise-http-error-object method e status headers)
  (define-values (code message data) (error-fields e))
  (raise (exn:fail:web3:rpc:http (format "~a: ~a" method message)
                                 (current-continuation-marks)
                                 method code message data status headers)))
