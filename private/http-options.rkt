#lang racket/base

(require (only-in net/base64 base64-encode)
         (only-in net/url string->url url-host url-port url-scheme)
         (only-in openssl
                  ssl-client-context?
                  ssl-load-verify-source!
                  ssl-make-client-context
                  ssl-seal-context!
                  ssl-set-ciphers!
                  ssl-set-verify!
                  ssl-set-verify-hostname!)
         (only-in racket/contract unsupplied-arg?)
         (only-in racket/list check-duplicates)
         racket/match
         (only-in "argument.rkt" argument/c)
         (only-in "exn.rkt" raise-web3-error))

(provide ca-file/c
         ca-file->ssl-context
         headers/c
         host-and-port
         http-url/c
         max-connections/c
         request-header-lines
         request-target
         ssl-context/c
         timeout/c)

(define (refusal/c name noun refusal)
  (argument/c name noun (lambda (v) (not (refusal v))) refusal))

;;;; URLs

(define (string->url/maybe v)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (string->url v)))

(define (url-user-info url-string)
  (match (regexp-match #rx"^[^:/?#]*://(?=[^/?#@])([^:/?#@]*)(?::([^/?#@]*))?@" url-string)
    [(list _ user password) (cons (percent-decode user) (percent-decode (or password "")))]
    [#f #f]))

(define (percent-decode s)
  (regexp-replace* #rx#"%([0-9a-fA-F][0-9a-fA-F])"
                   (string->bytes/utf-8 s)
                   (lambda (_ hex) (bytes (string->number (bytes->string/latin-1 hex) 16)))))

(define (host-shaped? host)
  (or (regexp-match? #px"^[-.0-9A-Za-z_]+$" host)
      (regexp-match? #px"^[.0-9A-Fa-f]*:[.0-9:A-Fa-f]*$" host)))

(define (http-url-refusal v)
  (define printable? (and (string? v) (regexp-match? #px"^[!-~]*$" v)))
  (define u (and printable? (string->url/maybe v)))
  (define host (and u (url-host u)))
  (define port (and u (url-port u)))
  (define user-info (and u (url-user-info v)))
  (cond
    [(not (string? v)) "not a string"]
    [(not printable?) "it has a character that must be percent-encoded"]
    [(not u) "not a URL"]
    [(not (member (url-scheme u) '("http" "https"))) "its scheme is neither http nor https"]
    [(member host '(#f "")) "it has no host"]
    [(not (host-shaped? host)) "its host is not a host name or address"]
    [(and port (not (<= 1 port 65535))) "its port is not between 1 and 65535"]
    [(and user-info (regexp-match? #rx#":" (car user-info))) "its user name contains a colon"]
    [else #f]))

(define http-url/c (refusal/c 'http-url/c "an http or https URL" http-url-refusal))

(define (https-url? url-string)
  (equal? "https" (url-scheme (string->url url-string))))

(define (request-target url-string)
  (match (regexp-match #rx"^[^:/?#]*://[^/?#]*([^#]*)" url-string)
    [(list _ (and target (regexp #rx"^/"))) target]
    [(list _ target) (string-append "/" target)]))

(define (host-and-port host port)
  (define bracketed (if (regexp-match? #rx":" host) (string-append "[" host "]") host))
  (if port (format "~a:~a" bracketed port) bracketed))

(define (host-header url-string)
  (define u (string->url url-string))
  (define port (url-port u))
  (define default-port (if (https-url? url-string) 443 80))
  (cons "Host" (host-and-port (url-host u) (and port (not (= port default-port)) port))))

;;;; headers

(define reserved-headers
  '("accept-encoding" "connection" "content-length" "host" "transfer-encoding"))

(define (token? s)
  (regexp-match? #px"^[-!#$%&'*+.^_`|~0-9A-Za-z]+$" s))

;; A name that is not a token is described, never shown: it may be a whole header line.
(define (header-refusal credentials? name value)
  (define lower (string-downcase name))
  (cond
    [(not (token? name)) "a header name is not an HTTP token"]
    [(member lower reserved-headers) (format "header ~s is the provider's own" name)]
    [(and credentials? (equal? lower "authorization"))
     (format "header ~s is given and the URL carries credentials" name)]
    [(not (string? value)) (format "the value of header ~s is not a string" name)]
    [(not (regexp-match? #px"^[\t -~]*$" value))
     (format "the value of header ~s has a character other than printable ASCII, a space or a tab"
             name)]
    [else #f]))

(define (headers-refusal credentials? v)
  (define names (and (hash? v) (immutable? v) (hash-keys v)))
  (define sorted (and names (andmap string? names) (sort names string<?)))
  (cond
    [(not names) "not an immutable hash table"]
    [(not sorted) "a header name is not a string"]
    [(for/or ([name (in-list sorted)])
       (header-refusal credentials? name (hash-ref v name)))]
    [(check-duplicates sorted string-ci=?)
     => (lambda (name) (format "header ~s is given twice, ignoring case" name))]
    [else #f]))

(define (headers/c url-string)
  (define credentials? (and (url-user-info url-string) #t))
  (refusal/c 'headers/c "request headers" (lambda (v) (headers-refusal credentials? v))))

;; The caller's Content-Type replaces the default, and net/http-client adds its Host and its
;; User-Agent only when no line names one.
(define (request-header-lines url-string headers)
  (define given
    (for/hash ([(name value) (in-hash headers)])
      (values (string-downcase name) (cons name value))))
  (define content-type (hash-ref given "content-type" '("Content-Type" . "application/json")))
  (define authorization
    (match (url-user-info url-string)
      [#f '()]
      [(cons user password)
       (define credentials (bytes-append user #":" password))
       (list (cons "Authorization"
                   (string-append "Basic "
                                  (bytes->string/latin-1 (base64-encode credentials #"")))))]))
  (define others
    (sort (for/list ([(lower header) (in-hash given)]
                     #:unless (equal? lower "content-type"))
            header)
          string<?
          #:key car))
  (for/list ([header (in-list (list* (host-header url-string) content-type
                                     (append authorization others)))])
    (string->bytes/utf-8 (string-append (car header) ": " (cdr header)))))

;;;; the other arguments

(define max-connections/c
  (argument/c 'max-connections/c "a count of connections" exact-positive-integer?
              (lambda (_) "not an exact positive integer")))

(define timeout/c
  (argument/c 'timeout/c "a timeout"
              (lambda (v) (or (not v) (and (real? v) (positive? v))))
              (lambda (_) "neither #f nor a positive real number")))

(define (ssl-context/c url-string)
  (define https? (https-url? url-string))
  (refusal/c 'ssl-context/c "a TLS context"
             (lambda (v)
               (cond
                 [(not https?) "given with an http URL"]
                 [(not (ssl-client-context? v)) "not a client context"]
                 [else #f]))))

;;;; certificate authorities

(define (ca-file-refusal url-string ssl-context v)
  (cond
    [(not v) #f]
    [(not (path-string? v)) "not a path or a string"]
    [(not (unsupplied-arg? ssl-context)) "given together with #:ssl-context"]
    [(not (https-url? url-string)) "given with an http URL"]
    [else #f]))

(define (ca-file/c url-string ssl-context)
  (refusal/c 'ca-file/c "a certificate authority file"
             (lambda (v) (ca-file-refusal url-string ssl-context v))))

;; OpenSSL loads an unreadable directory without complaint.
(define (readable? path)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (and (memq 'read (file-or-directory-permissions path)) #t)))

;; What ssl-secure-client-context applies, with path in place of the default sources.  The openssl
;; library sets its minimum of TLS 1.2 on no other context; this one takes OpenSSL's own minimum.
(define (ca-file->ssl-context path)
  (define complete (path->complete-path path))
  (define context (ssl-make-client-context 'auto))
  (define loaded?
    (and (readable? complete)
         (with-handlers ([exn:fail? (lambda (_) #f)])
           (ssl-load-verify-source! context
                                    (if (directory-exists? complete)
                                        (list 'directory complete)
                                        complete))
           #t)))
  (unless loaded?
    (raise-web3-error 'url->http-provider "cannot read the certificate authority file ~a" path))
  (ssl-set-verify! context #t)
  (ssl-set-verify-hostname! context #t)
  (ssl-set-ciphers! context "DEFAULT:!aNULL:!eNULL:!LOW:!EXPORT:!SSLv2")
  (ssl-seal-context! context)
  context)
