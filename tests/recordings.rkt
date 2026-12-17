#lang racket/base

(module+ test
  (require (only-in racket/file file->list file->string)
           (only-in racket/list index-where remove-duplicates)
           (only-in racket/path path-has-extension?)
           (only-in racket/string string-contains? string-join)
           rackunit
           (only-in web3/account hex-string->secret-key secret-key->address)
           (only-in web3/anvil current-anvil-path)
           (only-in "../scribblings/logged-eval.rkt"
                    current-logs-directory
                    log-recorded-with
                    record-command)
           (only-in "../scribblings/record.rkt" anvil-chapters record-chapters)
           (only-in "helpers/accounts.rkt" anvil-keys)
           (only-in "helpers/temporary.rkt" with-temporary-directory))

  (define logs-dir (current-logs-directory))

  (define (log-names dir)
    (sort (for/list ([path (in-list (directory-list dir))]
                     #:when (path-has-extension? path #".rktd"))
            (path->string (path-replace-extension path #"")))
          string<?))

  (define (log-path dir name)
    (build-path dir (string-append name ".rktd")))

  (define committed (log-names logs-dir))

  (define all-text
    (string-downcase (string-join (map (lambda (name) (file->string (log-path logs-dir name)))
                                       committed))))

  (define (secret-key-address hex)
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (secret-key->address (hex-string->secret-key (string-append "0x" hex)))))

  (test-case "every log belongs to a chapter that records it"
    (check-equal? committed (sort (hash-keys (anvil-chapters)) string<?)))

  (test-case "no log holds a host, a local path or a secret key but anvil's"
    (for ([needle (in-list '("127.0.0.1" "localhost" "/home/" "/tmp/" "/nix/" "/build/"))])
      (check-false (string-contains? all-text needle) needle))
    (define published (map (lambda (key) (substring key 2)) anvil-keys))
    (for ([hex (in-list (remove-duplicates
                         (regexp-match* #px"(?<![0-9a-f])[0-9a-f]{64}(?![0-9a-f])" all-text)))]
          #:unless (member hex published))
      (define address (secret-key-address hex))
      (check-false (and address (string-contains? all-text (string-downcase address)))
                   (format "~a is the secret key of ~a, which the logs use" hex address))))

  (define (check-log-recorded-again name dir)
    (define was (log-path logs-dir name))
    (define now (log-path dir name))
    (define was-by (log-recorded-with was))
    (define now-by (log-recorded-with now))
    (cond
      [(not (equal? was-by now-by))
       (printf "skipping the comparison of ~a: it was recorded with ~a, not ~a\n"
               name was-by now-by)]
      [else
       (define was-entries (file->list was))
       (define now-entries (file->list now))
       (define at
         (or (index-where (map cons was-entries now-entries)
                          (lambda (pair) (not (equal? (car pair) (cdr pair)))))
             (and (not (= (length was-entries) (length now-entries)))
                  (min (length was-entries) (length now-entries)))))
       (when at
         (check-equal? (entry-at now-entries at)
                       (entry-at was-entries at)
                       (format (string-append "~a differs from a new recording at entry ~a; "
                                              "record it again with `~a ~a`")
                               was
                               at
                               record-command
                               name)))]))

  (define (entry-at entries at)
    (if (< at (length entries))
        (list-ref entries at)
        'nothing))

  (test-case "recording again gives the committed logs"
    (cond
      [(not (current-anvil-path))
       (displayln "skipping the recordings: anvil not found (set WEB3_ANVIL or use `nix develop`)")]
      [else
       (with-temporary-directory (dir)
         (record-chapters #:into dir)
         (check-equal? (log-names dir) committed)
         (for ([name (in-list committed)])
           (check-log-recorded-again name dir)))])))
