#lang racket/base

(module+ test
  (require (only-in racket/file file->bytes file->list file->string file->value)
           (only-in racket/list append-map remove-duplicates)
           (only-in racket/match match match* match-define)
           (only-in racket/path path-has-extension?)
           (only-in racket/port with-output-to-string)
           (only-in racket/pretty pretty-write)
           ;; whole-module: define-runtime-path needs bindings only-in strips
           racket/runtime-path
           (only-in racket/string string-contains? string-join string-split)
           (only-in racket/tcp tcp-connect)
           rackunit
           (only-in web3/account hex-string->secret-key secret-key->address)
           (only-in web3/anvil current-anvil-path)
           (only-in "../scribblings/logged-eval.rkt"
                    chapter-log
                    current-logs-directory
                    log-recorded-with
                    record-command)
           (only-in "../scribblings/record.rkt" anvil-chapters record-chapter record-chapters)
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "helpers/temporary.rkt" with-temporary-directory))

  (define-runtime-path utils-path "../scribblings/utils.rkt")

  (define logs-dir (current-logs-directory))

  (define strict? (equal? (getenv "WEB3_RECORDINGS") "strict"))

  (define (log-names dir)
    (sort (for/list ([path (in-list (directory-list dir))]
                     #:when (path-has-extension? path #".rktd"))
            (path->string (path-replace-extension path #"")))
          string<?))

  (define committed (log-names logs-dir))

  (define all-text
    (string-downcase
     (string-join (map (lambda (name) (file->string (chapter-log name logs-dir))) committed))))

  (define (secret-key-address hex)
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (secret-key->address (hex-string->secret-key (string-append "0x" hex)))))

  (define (write-log! path . entries)
    (with-output-to-file path #:exists 'truncate (lambda () (for-each pretty-write entries))))

  (define (entry-or-nothing entries)
    (match entries
      [(cons entry _) entry]
      ['() 'nothing]))

  (define (first-difference was now [at 0])
    (match* (was now)
      [('() '()) #f]
      [((cons w was-rest) (cons n now-rest))
       #:when (equal? w n)
       (first-difference was-rest now-rest (add1 at))]
      [(_ _) (list at (entry-or-nothing was) (entry-or-nothing now))]))

  (define (recording-difference name was now #:strict? strict?)
    (define was-by (log-recorded-with was))
    (define now-by (log-recorded-with now))
    (define same-anvil? (equal? was-by now-by))
    (define difference (and same-anvil? (first-difference (file->list was) (file->list now))))
    (define again (format "record it again with `~a ~a`" record-command name))
    (cond
      [(and (not same-anvil?) strict?)
       (format "~a was recorded with ~a, not ~a; ~a" was was-by now-by again)]
      [(not same-anvil?)
       (printf "skipping the comparison of ~a: it was recorded with ~a, not ~a\n"
               name
               was-by
               now-by)
       #f]
      [difference
       (match-define (list at was-entry now-entry) difference)
       (format "~a differs from a new recording at entry ~a\n  was: ~s\n  now: ~s\n~a"
               was
               at
               was-entry
               now-entry
               again)]
      [else #f]))

  (define (wide-lines-of log expr texts)
    (for*/list ([text (in-list texts)]
                [line (in-list (string-split text "\n"))]
                #:when (> (string-length line) 80))
      (format "~a shows a line of ~a characters for ~s" log (string-length line) expr)))

  (define (wide-lines log)
    (append-map (lambda (entry)
                  (match entry
                    [(list expr (cons 'values texts) out err)
                     (wide-lines-of log expr (list* out err texts))]
                    [(list expr (list 'raise message) out err)
                     (wide-lines-of log expr (list out err message))]
                    [_ '()]))
                (file->list log)))

  (define (write-chapter! path name . forms)
    (with-output-to-file path
      #:exists 'truncate
      (lambda ()
        (write `(module chapter scribble/manual/lang
                  (#%module-begin
                   doc
                   (require (file ,(path->string utils-path)))
                   (define ev (make-anvil-eval ,name))
                   (examples #:eval ev #:label #f ,@forms)
                   (close-eval ev)))))))

  (define (port-refused? port [tries 50])
    (define refused?
      (with-handlers ([exn:fail:network? (lambda (_) #t)])
        (define-values (in out) (tcp-connect "127.0.0.1" port))
        (close-input-port in)
        (close-output-port out)
        #f))
    (cond
      [refused? #t]
      [(zero? tries) #f]
      [else
       (sleep 0.1)
       (port-refused? port (sub1 tries))]))

  (test-case "every log belongs to a chapter that records it"
    (check-equal? committed (sort (hash-keys (anvil-chapters)) string<?)))

  (test-case "no log holds a host, a local path or a secret key but anvil's"
    (for ([needle (in-list '("127.0.0.1" "localhost" "/home/" "/tmp/" "/nix/" "/build/"
                             "/Users/" "/var/folders/" "/private/"))])
      (check-false (string-contains? all-text (string-downcase needle)) needle))
    (define published (map (lambda (key) (substring key 2)) anvil-keys))
    (for ([hex (in-list (remove-duplicates
                         (regexp-match* #px"(?<![0-9a-f])[0-9a-f]{64}(?![0-9a-f])" all-text)))]
          #:unless (member hex published))
      (define address (secret-key-address hex))
      (check-false (and address (string-contains? all-text (string-downcase address)))
                   (format "~a is the secret key of ~a, which the logs use" hex address))))

  (test-case "no recorded value, printed output or error message is wider than 80 characters"
    (for* ([name (in-list committed)]
           [problem (in-list (wide-lines (chapter-log name logs-dir)))])
      (fail problem)))

  (test-case "a wide line names the log and the expression"
    (with-temporary-directory (dir)
      (define log (chapter-log "wide" dir))
      (write-log! log
                  '(recorded-with "anvil/v0.0.0")
                  '((+ 1 2) (values "3\n") "" "")
                  `((make-string 81 #\x) (values ,(format "~s\n" (make-string 81 #\x))) "" "")
                  `((display "short") (values "") ,(make-string 81 #\y) "")
                  `((car 1) (raise ,(string-append "car: short\n" (make-string 82 #\z))) "" ""))
      (check-equal? (wide-lines log)
                    (list (format "~a shows a line of 83 characters for ~s"
                                  log
                                  '(make-string 81 #\x))
                          (format "~a shows a line of 81 characters for ~s"
                                  log
                                  '(display "short"))
                          (format "~a shows a line of 82 characters for ~s" log '(car 1))))))

  (test-case "a log recorded with another anvil fails a strict comparison"
    (with-temporary-directory (dir)
      (define was (chapter-log "was" dir))
      (define now (chapter-log "now" dir))
      (write-log! was '(recorded-with "anvil/v0.0.0") '((+ 1 2) (values "3\n") "" ""))
      (write-log! now '(recorded-with "anvil/v1.0.0") '((+ 1 2) (values "3\n") "" ""))
      (check-regexp-match
       (regexp (string-append "was recorded with anvil/v0.0.0, not anvil/v1.0.0; "
                              "record it again with `racket scribblings/record.rkt guide-x`$"))
       (recording-difference "guide-x" was now #:strict? #t))
      (define skipped
        (with-output-to-string
          (lambda () (check-false (recording-difference "guide-x" was now #:strict? #f)))))
      (check-equal? skipped
                    (string-append "skipping the comparison of guide-x: "
                                   "it was recorded with anvil/v0.0.0, not anvil/v1.0.0\n"))))

  (test-case "logs of different lengths differ at the first entry one of them lacks"
    (with-temporary-directory (dir)
      (define short (chapter-log "short" dir))
      (define long (chapter-log "long" dir))
      (write-log! short '(recorded-with "anvil/v1.0.0") '((+ 1 2) (values "3\n") "" ""))
      (write-log! long
                  '(recorded-with "anvil/v1.0.0")
                  '((+ 1 2) (values "3\n") "" "")
                  '((+ 3 4) (values "7\n") "" ""))
      (define shorter (recording-difference "guide-x" long short #:strict? #t))
      (define longer (recording-difference "guide-x" short long #:strict? #t))
      (check-regexp-match #rx"differs from a new recording at entry 2\n" shorter)
      (check-true
       (string-contains? shorter "was: ((+ 3 4) (values \"7\\n\") \"\" \"\")\n  now: nothing\n"))
      (check-regexp-match #rx"was: nothing\n  now: \\(\\(\\+ 3 4\\)" longer)
      (check-regexp-match #rx"record it again with `racket scribblings/record.rkt guide-x`$" longer)
      (check-false (recording-difference "guide-x" long long #:strict? #t))))

  (cond
    [(not (current-anvil-path))
     (displayln "skipping the recordings: anvil not found (set WEB3_ANVIL or use `nix develop`)")]
    [else
     (test-case "recording again gives the committed logs"
       (with-temporary-directory (dir)
         (record-chapters #:into dir)
         (check-equal? (log-names dir) committed)
         (for ([name (in-list committed)])
           (define problem
             (recording-difference name
                                   (chapter-log name logs-dir)
                                   (chapter-log name dir)
                                   #:strict? strict?))
           (when problem
             (fail problem)))))

     (test-case "a chapter with no log yet records"
       (with-temporary-directory (dir)
         (define scrbl (build-path dir "chapter.scrbl"))
         (write-chapter! scrbl "guide-new" '(+ 1 2))
         (record-chapter scrbl dir)
         (check-match (file->list (chapter-log "guide-new" dir))
                      (list (list 'recorded-with _) '((+ 1 2) (values "3\n") "" "")))))

     (test-case "a record stopped by its last example keeps the log and stops its anvil"
       (with-temporary-directory (dir)
         (define scrbl (build-path dir "chapter.scrbl"))
         (define log (chapter-log "guide-new" dir))
         (define endpoint (build-path dir "endpoint"))
         (write-chapter! scrbl "guide-new" '(+ 1 2))
         (record-chapter scrbl dir)
         (define before (file->bytes log))
         (write-chapter! scrbl
                         "guide-new"
                         `(with-output-to-file ,(path->string endpoint)
                            (lambda () (write (http-provider-url (current-provider)))))
                         '(car 1))
         (check-exn #rx"car: contract violation" (lambda () (record-chapter scrbl dir)))
         (check-equal? (file->bytes log) before)
         (check-equal? (for/list ([path (in-list (directory-list dir))]
                                  #:when (path-has-extension? path #".recording"))
                         path)
                       '())
         (match-define (list _ port) (regexp-match #px":([0-9]+)$" (file->value endpoint)))
         (check-true (port-refused? (string->number port)))))]))
