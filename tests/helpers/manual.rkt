#lang racket/base

(require (only-in racket/contract exn:fail:contract:blame?)
         (only-in racket/file file->string)
         racket/match
         (only-in racket/path path-has-extension? path-only)
         (only-in racket/string string-split string-trim)
         rackunit
         (only-in scribble/example make-base-eval))

(provide check-manual-blocks
         check-manual-examples
         manual-text
         wide-example-lines)

(define (check-manual-blocks blocks)
  (define ev (make-base-eval '(require web3 (only-in keccak keccak256))))
  (for* ([block (in-list blocks)]
         [entry (in-list block)])
    (match-define (list form expectation) entry)
    (check-form ev form expectation)))

(define (check-manual-examples evaluator expectations)
  (define blocks (manual-examples evaluator))
  (check-equal? (map length blocks) (map length expectations) "forms in each example")
  (when (equal? (map length blocks) (map length expectations))
    (check-manual-blocks (map (lambda (forms outcomes) (map list forms outcomes))
                              blocks expectations))))

(define (manual-examples evaluator)
  (define manual (manual-text))
  (define start (pregexp (string-append "@examples\\[#:eval " (regexp-quote evaluator) "\\s")))
  (for/list ([position (in-list (regexp-match-positions* start manual))])
    (example-forms (open-input-string (substring manual (cdr position))))))

(define include-section #px"@include-section\\[\"([^\"]+)\"\\]")

(define (manual-text)
  (define root (collection-file-path "web3.scrbl" "web3" "scribblings"))
  (define-values (text reached) (inline-includes root))
  (define unreached (remove* reached (scrbl-files (path-only root))))
  (unless (null? unreached)
    (error 'manual-text "not included in the manual: ~a" unreached))
  text)

;; Document order, which manual-examples relies on: an evaluator's examples run in that order.
(define (inline-includes path)
  (define text (file->string path))
  (match-define (cons before afters) (regexp-split include-section text))
  (for/fold ([inlined before]
             [reached (list (simplify-path path))])
            ([file (in-list (regexp-match* include-section text #:match-select cadr))]
             [after (in-list afters)])
    (define-values (inner inner-reached) (inline-includes (build-path (path-only path) file)))
    (values (string-append inlined inner after) (append reached inner-reached))))

(define (scrbl-files dir)
  (for/list ([path (in-directory dir)]
             #:when (path-has-extension? path #".scrbl"))
    (simplify-path path)))

(define (example-forms in)
  (regexp-match #px"^\\s*" in)
  (match (peek-char in)
    [#\] '()]
    [_ (cons (unwrap-error (read in)) (example-forms in))]))

(define (unwrap-error form)
  (match form
    [`(eval:error ,inner) inner]
    [_ form]))

(define (outcome ev form)
  (with-handlers ([exn:fail? values])
    (ev form)))

(define (check-form ev form expectation)
  (define name (format "~s" form))
  (define result (outcome ev form))
  (match expectation
    ['(void) (check-pred void? result name)]
    [`(prints ,text) (check-equal? (format "~a" result) text name)]
    [`(value ,v) (check-equal? result v name)]
    [`(raises ,message)
     (check-pred exn:fail? result name)
     (when (exn:fail? result)
       (check-equal? (exn-message result) message name))]
    [`(blames ,who)
     (check-pred exn:fail:contract:blame? result name)
     (when (exn:fail? result)
       (check-regexp-match
        (pregexp (format "^~a: contract violation" (regexp-quote (symbol->string who))))
        (exn-message result)
        name))]))

(define example-block #px"@(examples|module-example)\\[")

;; A form is typeset from its own column; `examples` puts "> " before it.
(define (wide-example-lines path #:width [width 76])
  (define text (file->string path))
  (for*/list ([block (in-list (regexp-match-positions* example-block text #:match-select values))]
              [stx (in-list (example-syntaxes path text (cdar block)))]
              [widest (in-value (widest-line text stx (block-prompt text block)))]
              #:when (> widest width))
    (format "~a: a line of ~a characters in ~.s" path widest (syntax->datum stx))))

(define (block-prompt text block)
  (match-define (list _ (cons start end)) block)
  (if (equal? (substring text start end) "examples") 2 0))

(define (example-syntaxes path text start)
  (define in (open-input-string text))
  (port-count-lines! in)
  (read-string start in)
  (let loop ()
    (regexp-match #px"^(?:\\s|;[^\n]*)*" in)
    (match (peek-char in)
      [#\] '()]
      [_
       (define stx (read-syntax path in))
       (cond
         [(keyword? (syntax-e stx))
          (read-syntax path in)
          (loop)]
         [else (cons (unwrap-error-syntax stx) (loop))])])))

(define (unwrap-error-syntax stx)
  (match (syntax->list stx)
    [(list (app syntax-e 'eval:error) inner) inner]
    [_ stx]))

(define (widest-line text stx prompt)
  (define start (sub1 (syntax-position stx)))
  (define column (syntax-column stx))
  (define source
    (string-append (make-string column #\space)
                   (substring text start (+ start (syntax-span stx)))))
  (for/fold ([widest 0])
            ([line (in-list (string-split source "\n" #:trim? #f))])
    (max widest (+ prompt (- (string-length (string-trim line #:left? #f)) column)))))
