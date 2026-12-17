#lang racket/base

(module+ test
  (require (only-in racket/file file->bytes file->list file->string make-directory*)
           (only-in racket/path path-only)
           ;; whole-module: define-runtime-path needs bindings only-in strips
           racket/runtime-path
           rackunit
           (only-in racket/sandbox get-error-output get-output)
           (only-in scribble/core nested-flow part style)
           (only-in scribble/example examples make-base-eval)
           (only-in scribble/html-render render-mixin)
           (only-in scribble/render render)
           (only-in web3/anvil current-anvil-path)
           (only-in "../scribblings/logged-eval.rkt"
                    close-logged-eval
                    docs-mode
                    log-recorded-with
                    make-logged-eval)
           (only-in "../scribblings/record.rkt" anvil-chapters record-chapters)
           (only-in "../scribblings/utils.rkt" module-example)
           (only-in "helpers/temporary.rkt" with-temporary-directory))

  (define-runtime-path utils-path "../scribblings/utils.rkt")

  (define (sample ev)
    (examples #:eval ev
              #:label #f
              (define words '("alpha" "beta" "gamma"))
              (map string-length words)
              (printf "~a words\n" (length words))
              (eprintf "and a warning\n")
              (values 1 "two" #\3)
              (build-list 40 (lambda (i) (* i i)))
              (eval:error (vector-ref (list->vector words) 3))))

  (define (render->string block dir)
    (render (list (part #f '() '("Sample") (style #f '()) '() (list block) '()))
            (list "sample")
            #:render-mixin render-mixin
            #:dest-dir dir)
    (file->string (build-path dir "sample.html")))

  (define (logged mode log)
    (make-logged-eval mode log make-base-eval #:recorded-with (lambda (_ev) "sample/v1")))

  (define (rendered mode log dir)
    (define ev (logged mode log))
    (define page (render->string (sample ev) dir))
    (check-equal? (close-logged-eval ev) "")
    page)

  (define (record-log! log . exprs)
    (define recorder (logged 'record log))
    (for ([expr (in-list exprs)])
      (with-handlers ([exn:fail? void])
        (recorder expr)))
    (close-logged-eval recorder))

  (define (call-with-log proc)
    (with-temporary-directory (dir)
      (proc (build-path dir "logs" "sample.rktd") dir)))

  (define (call-with-docs-mode value thunk)
    (define environment (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! environment #"WEB3_DOCS" (and value (string->bytes/utf-8 value)))
    (parameterize ([current-environment-variables environment])
      (thunk)))

  (define (docs-mode-for value)
    (call-with-docs-mode value docs-mode))

  (test-case "a recorded chapter replays to the page a live one renders"
    (call-with-log
     (lambda (log dir)
       (define live (rendered 'live log (build-path dir "live")))
       (define recorded (rendered 'record log (build-path dir "record")))
       (define replayed (rendered 'replay log (build-path dir "replay")))
       (check-equal? recorded live)
       (check-equal? replayed live)
       (check-regexp-match #rx"3 words" replayed)
       (check-regexp-match #rx"and a warning" replayed)
       (check-regexp-match #rx"vector-ref: index is out of range" replayed))))

  (define (two-programs ev)
    (list (module-example #:eval ev
                          #:file "first.rkt"
                          (printf "  first  of two\n")
                          (eprintf "warned\n"))
          (module-example #:eval ev
                          #:file "quiet.rkt"
                          (define quiet #t))))

  (define (rendered-programs mode log dir)
    (define ev (logged mode log))
    (define blocks (two-programs ev))
    (check-equal? (close-logged-eval ev) "")
    (values blocks (render->string (nested-flow (style #f '()) (apply append blocks)) dir)))

  (test-case "two module examples in a chapter record and replay, each under its file's name"
    (call-with-log
     (lambda (log dir)
       (define-values (_recorded-blocks recorded)
         (rendered-programs 'record log (build-path dir "r")))
       (define-values (_replayed-blocks replayed)
         (rendered-programs 'replay log (build-path dir "p")))
       (check-equal? replayed recorded)
       (check-equal? (for/list ([entry (in-list (cdr (file->list log)))]) (car entry))
                     '((module first racket/base
                         (printf "  first  of two\n")
                         (eprintf "warned\n"))
                       (require 'first)
                       (module quiet racket/base (define quiet #t))
                       (require 'quiet))))))

  (test-case "a module example shows its output's spaces and errors, and no box for no output"
    (call-with-log
     (lambda (log dir)
       (define-values (blocks page) (rendered-programs 'live log dir))
       (check-regexp-match (string-append "\"hspace\">&nbsp;&nbsp;</span>"
                                          "<span class=\"RktOut\">first</span>"
                                          "<span class=\"hspace\">&nbsp;&nbsp;</span>")
                           page)
       (check-regexp-match #rx"\"RktErr\">warned<" page)
       (check-equal? (map length blocks) '(2 1)))))

  (test-case "a log starts with what recorded it, one entry per form after it"
    (call-with-log
     (lambda (log _dir)
       (record-log! log '(+ 1 2) '(display "hi"))
       (check-equal? (log-recorded-with log) "sample/v1")
       (check-equal? (file->list log)
                     '((recorded-with "sample/v1")
                       ((+ 1 2) (values "3\n") "" "")
                       ((display "hi") (values "") "hi" ""))))))

  (test-case "a replay prints what was printed and shows the values"
    (define form '(begin (display "out") (eprintf "err") (values 1 'two)))
    (call-with-log
     (lambda (log _dir)
       (record-log! log form)
       (define ev (logged 'replay log))
       (define shown
         (call-with-values (lambda () (ev form))
                           (lambda results (map (lambda (v) (format "~a" v)) results))))
       (check-equal? shown '("1\n" "'two\n"))
       (check-equal? (get-output ev) "out")
       (check-equal? (get-error-output ev) "err")
       (check-equal? (close-logged-eval ev) ""))))

  (test-case "a raised error replays as the same message"
    (call-with-log
     (lambda (log _dir)
       (record-log! log '(car 1))
       (define ev (logged 'replay log))
       (check-exn (lambda (e)
                    (equal? (exn-message e)
                            "car: contract violation\n  expected: pair?\n  given: 1"))
                  (lambda () (ev '(car 1)))))))

  (test-case "a changed form stops the replay and names the form and the command"
    (call-with-log
     (lambda (log _dir)
       (record-log! log '(+ 1 2))
       (define ev (logged 'replay log))
       (check-exn (regexp (string-append
                           "has no recorded evaluation of \\(\\+ 1 3\\) next; "
                           "record it again with `racket scribblings/record.rkt sample`"))
                  (lambda () (ev '(+ 1 3)))))))

  (test-case "evaluations no example replayed fail the chapter's close"
    (call-with-log
     (lambda (log _dir)
       (record-log! log '(+ 1 2) '(+ 3 4))
       (define ev (logged 'replay log))
       (ev '(+ 1 2))
       (check-exn #rx"has evaluations no example replayed, from \\(\\+ 3 4\\) on; record it again"
                  (lambda () (close-logged-eval ev))))))

  (test-case "a changed form inside eval:error fails the chapter's close"
    (call-with-log
     (lambda (log _dir)
       (record-log! log '(+ 1 2))
       (define ev (logged 'replay log))
       (examples #:eval ev #:label #f (eval:error (+ 1 3)))
       (check-exn #rx"has no recorded evaluation of \\(\\+ 1 3\\) next; record it again"
                  (lambda () (close-logged-eval ev))))))

  (test-case "an eval:check replays as it was recorded"
    (call-with-log
     (lambda (log _dir)
       (define recorder (logged 'record log))
       (examples #:eval recorder #:label #f (eval:check (+ 1 2) 3))
       (check-equal? (close-logged-eval recorder) "")
       (define ev (logged 'replay log))
       (examples #:eval ev #:label #f (eval:check (+ 1 2) 3))
       (check-equal? (close-logged-eval ev) ""))))

  (test-case "a replay never runs the expression"
    (call-with-log
     (lambda (log _dir)
       (make-directory* (path-only log))
       (with-output-to-file log
         (lambda () (write '((begin (exit 7) 'done) (values "'done\n") "" ""))))
       (define ev (logged 'replay log))
       (check-equal? (format "~a" (ev '(begin (exit 7) 'done))) "'done\n"))))

  (test-case "a record stopped by an example raising keeps the log as it was"
    (call-with-log
     (lambda (log _dir)
       (record-log! log '(+ 1 2))
       (define before (file->bytes log))
       (define ev (logged 'record log))
       (check-exn #rx"exception raised in example"
                  (lambda () (examples #:eval ev (+ 1 2) (car 1))))
       (check-equal? (file->bytes log) before))))

  (test-case "a replay of a chapter with no log names the command"
    (call-with-log
     (lambda (log _dir)
       (check-exn #rx"sample.rktd does not exist; record it again with `racket scribblings/record"
                  (lambda () (logged 'replay log))))))

  (test-case "a chapter whose log does not exist does not compile for replay"
    (check-exn (regexp (string-append "guide-nowhere.rktd does not exist; record it with "
                                      "`racket scribblings/record.rkt guide-nowhere`"))
               (lambda ()
                 (call-with-docs-mode
                  #f
                  (lambda ()
                    (parameterize ([current-namespace (make-base-namespace)])
                      (expand `(module chapter racket/base
                                 (require (file ,(path->string utils-path)))
                                 (make-anvil-eval "guide-nowhere")))))))))

  (test-case "WEB3_DOCS picks the mode, replay when unset"
    (check-equal? (docs-mode-for #f) 'replay)
    (check-equal? (docs-mode-for "replay") 'replay)
    (check-equal? (docs-mode-for "record") 'record)
    (check-equal? (docs-mode-for "live") 'live))

  (test-case "any other WEB3_DOCS is refused with the values it may take"
    (check-exn #rx"^web3-docs: WEB3_DOCS is \"Live\"; want live, record or replay"
               (lambda () (docs-mode-for "Live"))))

  (test-case "chapters are found in regular files only"
    (with-temporary-directory (dir)
      (with-output-to-file (build-path dir "chapter.scrbl")
        (lambda () (write '(define ev (make-anvil-eval "guide-x")))))
      (make-file-or-directory-link "someone@host.1234:1" (build-path dir ".#chapter.scrbl"))
      (check-equal? (hash-keys (anvil-chapters dir)) '("guide-x"))))

  (test-case "a chapter whose call gives a directory is found"
    (with-temporary-directory (dir)
      (with-output-to-file (build-path dir "chapter.scrbl")
        (lambda () (write '(define ev (make-anvil-eval "guide-x" #:directory here)))))
      (check-equal? (hash-keys (anvil-chapters dir)) '("guide-x"))))

  (test-case "a chapter whose call breaks a line after the name is found"
    (with-temporary-directory (dir)
      (with-output-to-file (build-path dir "chapter.scrbl")
        (lambda () (display "(make-anvil-eval\n   \"guide-x\")")))
      (check-equal? (hash-keys (anvil-chapters dir)) '("guide-x"))))

  (test-case "recording without anvil says so"
    (parameterize ([current-anvil-path #f])
      (check-exn #rx"^record: anvil not found; put it on PATH or set WEB3_ANVIL$"
                 (lambda () (record-chapters)))))

  (test-case "recording a chapter no file uses names the chapters"
    (parameterize ([current-anvil-path "anvil"])
      (define chapters (sort (hash-keys (anvil-chapters)) string<?))
      (check-exn (regexp (string-append "^"
                                        (regexp-quote
                                         (format "record: no chapter records ~s; the chapters are ~s"
                                                 "nowhere"
                                                 chapters))
                                        "$"))
                 (lambda () (record-chapters '("nowhere")))))))
