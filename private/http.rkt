#lang racket/base

(require (only-in file/gunzip gunzip-through-ports)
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
         (only-in racket/port make-input-port/read-to-peek open-output-nowhere)
         (only-in racket/tcp tcp-abandon-port tcp-connect)
         racket/match
         syntax/parse/define
         (for-syntax racket/base))

(provide (struct-out exn:fail:exchange)
         (struct-out exn:fail:exchange:garbled)
         (struct-out http-answer)
         connection?
         open-connection
         connection-reusable?
         http-exchange!)

(struct exn:fail:exchange exn:fail (stage cause))
(struct exn:fail:exchange:garbled exn:fail:exchange ())

(struct http-answer (status headers body))

(struct connection (conn in watching [alarm #:mutable] [expired? #:mutable]))

(struct watch (ended? cause) #:mutable)

(define (fail stage cause)
  (raise (exn:fail:exchange (format "HTTP exchange failed at stage ~a" stage)
                            (current-continuation-marks)
                            stage
                            cause)))

(define (garbled)
  (raise (exn:fail:exchange:garbled "not an HTTP answer"
                                    (current-continuation-marks)
                                    'response
                                    #f)))

;;;; the watched port

(define (ended! watching cause)
  (define w (unbox watching))
  (set-watch-ended?! w #t)
  (when cause (set-watch-cause! w cause))
  eof)

;; A read error reaches the client as an end of file, so its body readers
;; stop instead of raising in a thread of their own.
(define (watched-port in watching)
  (make-input-port/read-to-peek
   (object-name in)
   (lambda (bs)
     (with-handlers ([exn:fail? (lambda (e) (ended! watching e))])
       (match (read-bytes-avail!* bs in)
         [(? eof-object?) (ended! watching #f)]
         [0 (wrap-evt in (lambda (_) 0))]
         [n n])))
   #f
   (lambda () (close-input-port in))))

;;;; the deadline

;; One per attempt, in a thread under the connection's custodian, which it
;; shuts down when `deadline` passes or the caller dies.  `state` goes from
;; 'armed to 'stopped by the caller or to 'fired by the alarm, never both.
(struct alarm (thread state))

(define (start-alarm deadline)
  (define caller (current-thread))
  (define custodian (current-custodian))
  (define state (box 'armed))
  (alarm (thread (lambda ()
                   (sync (death-evt caller)
                         (if deadline (alarm-evt deadline #t) never-evt))
                   (when (box-cas! state 'armed 'fired)
                     (custodian-shutdown-all custodian))))
         state))

;; On Racket 8.8 a thread's death event can stay unready after it dies,
;; while `thread-dead?` is right.
(define (death-evt t)
  (guard-evt
   (lambda ()
     (if (thread-dead? t)
         always-evt
         (choice-evt (thread-dead-evt t)
                     (replace-evt (alarm-evt (+ (current-inexact-milliseconds) 50))
                                  (lambda (_) (death-evt t))))))))

;; Whether the alarm had fired.
(define (stop-alarm! a)
  (cond
    [(box-cas! (alarm-state a) 'armed 'stopped)
     (kill-thread (alarm-thread a))
     #f]
    [else #t]))

;;;; connections

;; A custodian shutdown does not wake a blocked `tcp-connect`, so the
;; connection is made in a thread of its own under the connection's
;; custodian, which a shutdown kills.  Only the caller writes to the node.
(define (open-connection host port ssl-context deadline)
  (define a (start-alarm deadline))
  (define stage (box 'connect))
  (define opened (box #f))
  (define done (make-semaphore))
  (define opener
    (thread (lambda ()
              (set-box! opened
                        (with-handlers ([(lambda (_) #t) (lambda (e) (lambda () (raise e)))])
                          (define c (connect host port ssl-context stage))
                          (lambda () c)))
              (semaphore-post done))))
  (sync done (death-evt opener))
  (match (unbox opened)
    [#f (fail (unbox stage) #f)]
    [result
     (define c (result))
     (set-connection-alarm! c a)
     c]))

(define (connect host port ssl-context stage)
  (define-values (tcp-in tcp-out)
    (with-handlers ([exn:fail? (lambda (e) (fail 'connect e))])
      (tcp-connect host port)))
  (define-values (in out abandon)
    (cond
      [ssl-context
       (set-box! stage 'tls)
       (define-values (ssl-in ssl-out) (tls-handshake host ssl-context tcp-in tcp-out))
       (values ssl-in ssl-out ssl-abandon-port)]
      [else (values tcp-in tcp-out tcp-abandon-port)]))
  (define watching (box (watch #f #f)))
  (define watched (watched-port in watching))
  (define conn (http-conn))
  (http-conn-open! conn host #:port port #:ssl? (list (and ssl-context #t) watched out abandon))
  (connection conn watched watching #f #f))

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
  (and (not (connection-expired? c))
       (http-conn-live? (connection-conn c))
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

(define-syntax-parse-rule (with-stage c:expr stage:expr body:expr ...+)
  (with-handlers ([exn:fail? (lambda (e) (stage-failed c stage e))])
    body ...))

;; Racket 8.8's client gives an empty body where later ones raise on a
;; body they cannot read: an empty body is what both then answer.
(define (stage-failed c stage e)
  (define w (unbox (connection-watching c)))
  (close-connection! c)
  (cond
    [(eq? stage 'request) (fail stage e)]
    [(watch-ended? w) (fail stage (watch-cause w))]
    [(custodian-shut-down? (current-custodian)) (fail stage e)]
    [(eq? stage 'response) (garbled)]
    [else #""]))

;; An answer read whole is returned even when the alarm fires as it ends;
;; the connection is then not reused.
(define (http-exchange! c path request-headers data deadline)
  (define a (or (connection-alarm c) (start-alarm deadline)))
  (set-connection-alarm! c #f)
  (dynamic-wind
    void
    (lambda () (exchange! c path request-headers data))
    (lambda ()
      (when (stop-alarm! a)
        (set-connection-expired?! c #t)))))

;; The client's body readers run in threads of its own, which on some
;; Racket versions die printing body bytes: their error port is discarded.
(define (exchange! c path request-headers data)
  (match-define (connection conn _in watching _alarm _expired?) c)
  (define give-up (custodian-shut-down-evt))
  (set-box! watching (watch #f #f))
  (parameterize ([current-error-port (open-output-nowhere)])
    (with-stage c 'request
      (http-conn-send! conn path
                       #:method #"POST"
                       #:headers request-headers
                       #:content-decode '(gzip)
                       #:data data))
    (define-values (status header-lines body-in) (final-answer c))
    (define body (read-body c body-in give-up))
    (define w (unbox watching))
    (when (and (watch-ended? w) (framed? header-lines))
      (close-connection! c)
      (fail 'body (watch-cause w)))
    (define headers (header-lines->headers header-lines))
    (http-answer status headers (decode-body headers body))))

(define (custodian-shut-down-evt)
  (with-handlers ([exn:fail:contract? (lambda (_) always-evt)])
    (make-custodian-box (current-custodian) #t)))

;; The client copies the body through a thread under the current
;; custodian, so a shutdown stops the copy short of the end of the body.
;; `read-bytes-avail!-evt` on the client's body port never becomes ready
;; once its pipe is full: the port itself is the event.
(define (read-body c in give-up)
  (define buffer (make-bytes 4096))
  (define out (open-output-bytes))
  (define body
    (with-stage c 'body
      (let read-more ()
        (match (read-bytes-avail!* buffer in)
          [(? eof-object?) (get-output-bytes out)]
          [0 (and (eq? (sync in give-up) in) (read-more))]
          [n
           (write-bytes buffer out 0 n)
           (read-more)]))))
  (unless body
    (close-connection! c)
    (fail 'body #f))
  body)

(define (final-answer c)
  (define-values (status-line header-lines body-in)
    (with-stage c 'response
      (http-conn-recv! (connection-conn c) #:method #"POST" #:content-decode '())))
  (define status (status-line->status status-line))
  (cond
    [(or (not status) (= status 101))
     (close-connection! c)
     (garbled)]
    [(< status 200) (final-answer c)]
    [else (values status header-lines body-in)]))

(define (status-line->status line)
  (match (regexp-match #px#"^HTTP/[0-9](?:[.][0-9])? ([1-9][0-9]{2})(?: |$)" line)
    [(list _ digits) (string->number (bytes->string/latin-1 digits))]
    [#f #f]))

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

(define (gzipped? headers)
  (match (assoc "content-encoding" headers)
    [(cons _ encoding) (string-ci=? encoding "gzip")]
    [#f #f]))

(define (decode-body headers body)
  (if (gzipped? headers)
      (with-handlers ([exn:fail? (lambda (_) body)])
        (gunzip-bytes body))
      body))

(define (gunzip-bytes bs)
  (define out (open-output-bytes))
  (gunzip-through-ports (open-input-bytes bs) out)
  (get-output-bytes out))
