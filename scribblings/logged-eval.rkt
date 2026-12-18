#lang racket/base

(require (only-in racket/file file->list make-directory*)
         (only-in racket/function negate)
         (only-in racket/match == match)
         (only-in racket/path file-name-from-path path-only)
         (only-in racket/port with-output-to-string)
         (only-in racket/pretty pretty-write)
         ;; whole-module: define-runtime-path needs bindings only-in strips
         racket/runtime-path
         (only-in racket/sandbox call-in-sandbox-context)
         (only-in scribble/example close-eval make-base-eval))

(provide chapter-log
         close-logged-eval
         current-logs-directory
         docs-mode
         log-recorded-with
         make-logged-eval
         record-command)

(define-runtime-path default-logs-directory "logs")

(define current-logs-directory (make-parameter default-logs-directory))

(define record-command "racket scribblings/record.rkt")

(define (chapter-log chapter [dir (current-logs-directory)])
  (build-path dir (string-append chapter ".rktd")))

(define (docs-mode)
  (match (getenv "WEB3_DOCS")
    [(or #f "replay") 'replay]
    ["record" 'record]
    ["live" 'live]
    [other
     (raise-user-error 'web3-docs
                       "WEB3_DOCS is ~s; want live, record or replay (the default when unset)"
                       other)]))

(struct ledger (log recording [pending #:mutable] [problem #:mutable]))

(define ledgers (make-weak-hasheq))

(define (keep-ledger! ev l)
  (hash-set! ledgers ev l)
  ev)

(define (record-again log)
  (format "record it again with `~a ~a`"
          record-command
          (path->string (path-replace-extension (file-name-from-path log) #""))))

(define (ledger-fail! l message)
  (set-ledger-problem! l (or (ledger-problem l) message))
  (raise-user-error 'web3-docs "~a" message))

(define (recording-path log)
  (path-replace-extension log #".rktd.recording"))

(define (log-entries log)
  (match (file->list log)
    [(cons (list 'recorded-with _) entries) entries]
    [entries entries]))

(define (log-recorded-with log)
  (match (file->list log)
    [(cons (list 'recorded-with by) _) by]
    [_ #f]))

(define (recorded-entries log)
  (cond
    [(file-exists? log) (log-entries log)]
    [else (raise-user-error 'web3-docs "~a does not exist; ~a" log (record-again log))]))

(define (make-logged-eval mode log make-live #:recorded-with [recorded-with #f])
  (match mode
    ['live (make-live)]
    ['record
     (define ev (make-live))
     (recording-eval ev
                     (ledger log (recording-path log) '() #f)
                     (and recorded-with (recorded-with ev)))]
    ['replay (replaying-eval (ledger log #f (recorded-entries log) #f))]))

(define (close-logged-eval ev)
  (close-eval ev)
  (define l (hash-ref ledgers ev #f))
  (hash-remove! ledgers ev)
  (match l
    [(ledger _ recording _ (? string? problem))
     (discard-recording recording)
     (raise-user-error 'web3-docs "~a" problem)]
    [(ledger log #f (cons (cons expr _) _) #f)
     (raise-user-error 'web3-docs
                       "~a has evaluations no example replayed, from ~.s on; ~a"
                       log
                       expr
                       (record-again log))]
    [(ledger log (? path? recording) _ #f)
     (rename-file-or-directory recording log #t)
     ""]
    [_ ""]))

(define (discard-recording recording)
  (when (and recording (file-exists? recording))
    (delete-file recording)))

(struct recorded (text)
  #:transparent
  #:property prop:custom-write
  (lambda (v out _mode) (write-string (recorded-text v) out)))

(define (form->expr form)
  (match (syntax->datum (datum->syntax #f form))
    [(cons '#%top-interaction expr) expr]
    [expr expr]))

(define (output-since port start)
  (bytes->string/utf-8 (get-output-bytes port #f start) #\?))

(define (call-with-captured-output proc)
  (define out (current-output-port))
  (define err (current-error-port))
  (define out-start (file-position out))
  (define err-start (file-position err))
  (proc (lambda () (list (output-since out out-start) (output-since err err-start)))))

(define (print->string v)
  (with-output-to-string (lambda () ((current-print) v))))

(define (raised->message e)
  (if (exn? e)
      (exn-message e)
      (format "uncaught exception: ~s" e)))

(define (append-entry! log entry)
  (with-output-to-file log #:exists 'append (lambda () (pretty-write entry))))

(define ((recording-handler l live-eval) form)
  (call-with-captured-output
   (lambda (captured)
     (define (record! result)
       (append-entry! (ledger-recording l) (list* (form->expr form) result (captured))))
     (define (record-raise! raised)
       (record! (list 'raise (raised->message raised)))
       (raise raised))
     (define results
       (with-handlers ([(negate exn:break?) record-raise!])
         (parameterize ([current-eval live-eval])
           (call-with-values (lambda () (live-eval form)) list))))
     (record! (cons 'values (map print->string results)))
     (apply values results))))

(define (recording-eval ev l recorded-with)
  (define recording (ledger-recording l))
  (make-directory* (path-only recording))
  (with-output-to-file recording
    #:exists 'truncate
    (lambda ()
      (when recorded-with
        (pretty-write (list 'recorded-with recorded-with)))))
  (call-in-sandbox-context ev (lambda () (current-eval (recording-handler l (current-eval)))))
  (keep-ledger! ev l))

(define ((replaying-handler l) form)
  (define expr (form->expr form))
  (match (ledger-pending l)
    [(cons (list (== expr) result out err) rest)
     (set-ledger-pending! l rest)
     (write-string out (current-output-port))
     (write-string err (current-error-port))
     (match result
       [(cons 'values texts) (apply values (map recorded texts))]
       [(list 'raise message) (raise (exn:fail message (current-continuation-marks)))])]
    [_
     (ledger-fail! l
                   (format "~a has no recorded evaluation of ~.s next; ~a"
                           (ledger-log l)
                           expr
                           (record-again (ledger-log l))))]))

(define (replaying-eval l)
  (define ev (make-base-eval))
  (call-in-sandbox-context ev
                           (lambda ()
                             (current-print write)
                             (current-eval (replaying-handler l))))
  (keep-ledger! ev l))
