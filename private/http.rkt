#lang racket/base

;; One HTTP/1.1 exchange over a connection the caller holds, through
;; net/http-client.  A failure says how far the exchange got, judged by
;; what the connection's input port saw rather than by which exception
;; the client raised: those differ between Racket versions.

(require (only-in file/gunzip gunzip-through-ports inflate)
         (only-in net/http-client
                  http-conn
                  http-conn-abandon!
                  http-conn-close!
                  http-conn-live?
                  http-conn-open!
                  http-conn-recv!
                  http-conn-send!)
         (only-in openssl ports->ssl-ports ssl-abandon-port)
         (only-in racket/list filter-map)
         (only-in racket/port make-input-port/read-to-peek open-output-nowhere port->bytes)
         (only-in racket/tcp tcp-abandon-port tcp-connect)
         racket/match)

(provide (struct-out exn:fail:http)
         (struct-out exn:fail:http:garbled)
         (struct-out http-answer)
         connection?
         close-connection!
         open-connection
         connection-reusable?
         http-exchange!)

;; `stage` is 'connect, 'tls, 'request, 'response or 'body; `cause` is the
;; exception from the socket, or #f.
(struct exn:fail:http exn:fail (stage cause))
(struct exn:fail:http:garbled exn:fail ())

;; `headers` pairs lowercase names with latin-1 values, in the order received.
(struct http-answer (status headers body))

(struct connection (conn in watch))

;; What the connection's input port has met since the exchange began.
(struct watch (ended? cause) #:mutable)

(define (fail stage cause)
  (raise (exn:fail:http (format "HTTP exchange failed at stage ~a" stage)
                        (current-continuation-marks)
                        stage
                        cause)))

(define (garbled)
  (raise (exn:fail:http:garbled "not an HTTP answer" (current-continuation-marks))))

;;;; the watched port

(define (ended! w cause)
  (set-watch-ended?! w #t)
  (when cause (set-watch-cause! w cause))
  eof)

;; A read error reaches the client as an end of file, so its body readers
;; stop instead of raising in a thread of their own.
(define (watched-port in w)
  (make-input-port/read-to-peek
   (object-name in)
   (lambda (bs)
     (with-handlers ([exn:fail? (lambda (e) (ended! w e))])
       (match (read-bytes-avail!* bs in)
         [(? eof-object?) (ended! w #f)]
         [0 (wrap-evt in (lambda (_) 0))]
         [n n])))
   #f
   (lambda () (close-input-port in))))

;;;; connections

(define (open-connection host port ssl-context)
  (define-values (tcp-in tcp-out)
    (with-handlers ([exn:fail? (lambda (e) (fail 'connect e))])
      (tcp-connect host port)))
  (define-values (in out abandon)
    (cond
      [ssl-context
       (define-values (ssl-in ssl-out) (tls-handshake host ssl-context tcp-in tcp-out))
       (values ssl-in ssl-out ssl-abandon-port)]
      [else (values tcp-in tcp-out tcp-abandon-port)]))
  (define w (watch #f #f))
  (define watched (watched-port in w))
  (define conn (http-conn))
  (http-conn-open! conn host #:port port #:ssl? (list (and ssl-context #t) watched out abandon))
  (connection conn watched w))

(define (tls-handshake host ssl-context in out)
  (with-handlers ([(lambda (_) #t)
                   (lambda (e)
                     (tcp-abandon-port in)
                     (tcp-abandon-port out)
                     (if (exn:fail? e) (fail 'tls e) (raise e)))])
    (ports->ssl-ports in out
                      #:mode 'connect
                      #:context ssl-context
                      #:hostname host
                      #:close-original? #t
                      #:shutdown-on-close? #f)))

;; An idle connection has nothing to read: a byte or an end of file there
;; means the node has closed it, or will.
(define (connection-reusable? c)
  (and (http-conn-live? (connection-conn c))
       (not (with-handlers ([exn:fail? (lambda (_) #t)])
              (byte-ready? (connection-in c))))))

;; Closing flushes, which fails on a broken connection; abandoning it
;; releases the socket anyway.
(define (close-connection! c)
  (define conn (connection-conn c))
  (with-handlers ([exn:fail? (lambda (_) (http-conn-abandon! conn))])
    (http-conn-close! conn))
  (close-input-port (connection-in c)))

;;;; one exchange

;; The client's body readers run in threads of its own, which on some
;; Racket versions die printing body bytes: their error port is discarded.
(define (http-exchange! c path request-headers data)
  (match-define (connection conn _in w) c)
  (set-watch-ended?! w #f)
  (set-watch-cause! w #f)
  (parameterize ([current-error-port (open-output-nowhere)])
    (at-stage c 'request
              (lambda ()
                (http-conn-send! conn path #:method #"POST" #:headers request-headers #:data data)))
    (define-values (status-line header-lines body-in)
      (at-stage c 'response
                (lambda () (http-conn-recv! conn #:method #"POST" #:content-decode '()))))
    (define status (status-line->status status-line))
    (unless status
      (close-connection! c)
      (garbled))
    (define body (at-stage c 'body (lambda () (port->bytes body-in))))
    (when (and (watch-ended? w) (framed? header-lines))
      (close-connection! c)
      (fail 'body (watch-cause w)))
    (define answer-headers (header-lines->headers header-lines))
    (http-answer status answer-headers (decode-body c answer-headers body))))

;; A failure after the port met an end of file is the connection's; one
;; before is the answer's.
(define (at-stage c stage thunk)
  (define w (connection-watch c))
  (with-handlers ([exn:fail?
                   (lambda (e)
                     (close-connection! c)
                     (cond
                       [(eq? stage 'request) (fail stage e)]
                       [(watch-ended? w) (fail stage (watch-cause w))]
                       [else (garbled)]))])
    (thunk)))

(define (status-line->status line)
  (match (regexp-match #px#"^HTTP/[0-9](?:[.][0-9])? ([1-9][0-9]{2})(?: |$)" line)
    [(list _ digits) (string->number (bytes->string/latin-1 digits))]
    [#f #f]))

;; With a length or chunked framing, an end of file while reading the
;; body cuts it short, whatever the bytes read parse as.
(define (framed? header-lines)
  (for/or ([line (in-list header-lines)])
    (regexp-match? #rx#"^(?i:content-length|transfer-encoding):" line)))

(define (header-lines->headers lines)
  (filter-map (lambda (line)
                (match (regexp-match #rx#"^([^:]+):[ \t]*(.*?)[ \t]*$" line)
                  [(list _ name value)
                   (cons (string-downcase (bytes->string/latin-1 name))
                         (bytes->string/latin-1 value))]
                  [#f #f]))
              lines))

(define (decode-body c headers body)
  (define decode
    (match (assoc "content-encoding" headers)
      [(cons _ (regexp #rx"^(?i:gzip)$")) gunzip-bytes]
      [(cons _ (regexp #rx"^(?i:deflate)$")) inflate-bytes]
      [_ #f]))
  (cond
    [(or (not decode) (zero? (bytes-length body))) body]
    [(with-handlers ([exn:fail? (lambda (_) #f)]) (decode body))]
    [else
     (close-connection! c)
     (fail 'body #f)]))

;; gunzip stops quietly at the end of a truncated stream; the trailer's
;; length, modulo 2^32, tells.
(define (gunzip-bytes bs)
  (define out (open-output-bytes))
  (gunzip-through-ports (open-input-bytes bs) out)
  (define decoded (get-output-bytes out))
  (define n (bytes-length bs))
  (and (>= n 18)
       (= (bitwise-and (bytes-length decoded) #xffffffff)
          (integer-bytes->integer bs #f #f (- n 4) n))
       decoded))

(define (inflate-bytes bs)
  (define out (open-output-bytes))
  (inflate (open-input-bytes bs) out)
  (get-output-bytes out))
