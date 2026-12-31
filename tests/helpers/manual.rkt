#lang racket/base

(require (only-in racket/contract exn:fail:contract:blame?)
         (only-in racket/file file->string)
         racket/match
         (only-in racket/path find-relative-path path-has-extension? path-only)
         (only-in racket/sandbox sandbox-namespace-specs)
         (only-in racket/string string-contains? string-normalize-spaces)
         rackunit
         (only-in scribble/example make-base-eval)
         (only-in scribble/render render)
         (prefix-in text: (only-in scribble/text-render render-mixin))
         (only-in "temporary.rkt" with-temporary-directory))

(provide check-claims
         check-manual-blocks
         check-manual-examples
         manual-evaluator-files
         manual-page-forms
         manual-text
         rendered-page
         wide-example-lines)

(define-namespace-anchor anchor)

;; The evaluator shares this namespace's instance of web3, so a value it gives is equal? to the
;; one a test builds.
;; `definitions` are what the manual's own evaluator starts with beyond its requires.
(define (manual-evaluator [definitions '()])
  (parameterize ([current-namespace (namespace-anchor->empty-namespace anchor)])
    (dynamic-require 'web3 #f)
    (parameterize ([sandbox-namespace-specs (append (sandbox-namespace-specs) '(web3))])
      (apply make-base-eval '(require racket/match web3) definitions))))

(define (check-manual-blocks blocks [definitions '()])
  (define ev (manual-evaluator definitions))
  (for* ([block (in-list blocks)]
         [entry (in-list block)])
    (match-define (list form expectation) entry)
    (check-form ev form expectation)))

(define (check-manual-examples evaluator expectations [definitions '()])
  (define blocks (manual-examples evaluator))
  (check-equal? (map length blocks) (map length expectations) "forms in each example")
  (when (equal? (map length blocks) (map length expectations))
    (check-manual-blocks (map (lambda (forms outcomes) (map list forms outcomes))
                              blocks expectations)
                         definitions)))

(define (manual-examples evaluator)
  (for/list ([block (in-list (code-blocks 'manual (manual-text)))]
             #:when (and (equal? (code-block-kind block) "examples")
                         (eq? (hash-ref (code-block-options block) '#:eval #f) evaluator)))
    (map (lambda (stx) (evaluated-form (syntax->datum stx))) (code-block-forms block))))

(define (manual-root)
  (path-only (collection-file-path "web3.scrbl" "web3" "scribblings")))

(define (manual-evaluator-files evaluator)
  (define root (manual-root))
  (sort (for/list ([path (in-list (scrbl-files root))]
                   #:when (for/or ([block (in-list (code-blocks path (file->string path)))])
                            (eq? (hash-ref (code-block-options block) '#:eval #f) evaluator)))
          (path->string (find-relative-path root path)))
        string<?))

(define include-section #px"@include-section\\[\"([^\"]+)\"\\]")

(define (manual-text)
  (define root (collection-file-path "web3.scrbl" "web3" "scribblings"))
  (define-values (text reached) (inline-includes root))
  (define unreached (remove* reached (scrbl-files (path-only root))))
  (unless (null? unreached)
    (error 'manual-text "not included in the manual: ~a" unreached))
  text)

(define (check-claims text claims #:not [falsehoods '()])
  (for ([claim (in-list claims)])
    (check-true (string-contains? text claim) claim))
  (for ([falsehood (in-list falsehoods)])
    (check-false (string-contains? text falsehood) falsehood)))

;; What a reader sees of a page whose examples need no other page, with its lines joined.
(define (rendered-page path)
  (with-temporary-directory (dir)
    (render (list (dynamic-require (build-path (manual-root) path) 'doc)) '("page")
            #:render-mixin text:render-mixin #:dest-dir dir #:quiet? #t)
    (string-normalize-spaces (file->string (build-path dir "page.txt")))))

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

(define (outcome ev form)
  (with-handlers ([exn:fail? values])
    (call-with-values (lambda () (ev form)) list)))

(define (check-form ev form expectation)
  (define name (format "~s" form))
  (define result (outcome ev form))
  (match expectation
    ['(void) (check-equal? result (list (void)) name)]
    [`(prints ,text)
     (check-equal? (and (list? result) (map (lambda (v) (format "~a" v)) result)) (list text) name)]
    [`(value ,v) (check-equal? result (list v) name)]
    [`(values ,vs ...) (check-equal? result vs name)]
    [`(raises ,(? string? message))
     (check-pred exn:fail? result name)
     (when (exn:fail? result)
       (check-equal? (exn-message result) message name))]
    [`(raises ,(? regexp? pattern))
     (check-pred exn:fail? result name)
     (when (exn:fail? result)
       (check-regexp-match pattern (exn-message result) name))]
    [`(blames ,who)
     (check-pred exn:fail:contract:blame? result name)
     (when (exn:fail? result)
       (check-regexp-match
        (pregexp (format "^~a: contract violation" (regexp-quote (symbol->string who))))
        (exn-message result)
        name))]))

;; options maps a keyword to its value, or to #t for a keyword that takes none.
(struct code-block (kind options forms))

(define code-block-start #px"@(examples|module-example|racketblock|racketmod)\\[")

(define flag-keywords
  '(#:once #:no-inset #:no-prompt #:result-only #:no-result #:hidden #:preserve-source-locations))

(define (code-blocks source text)
  (for/list ([found (in-list (regexp-match-positions* code-block-start text
                                                      #:match-select values))])
    (match-define (list (cons _ start) (cons kind-start kind-end)) found)
    (define in (open-input-string text))
    (port-count-lines! in)
    (read-string start in)
    (read-block-items (substring text kind-start kind-end) source in)))

(define (read-block-items kind source in)
  (let loop ([options (hasheq)] [forms '()])
    (regexp-match #px"^(?:\\s|;[^\n]*|#\\|.*?\\|#)*" in)
    (define stx (and (not (equal? (peek-char in) #\])) (read-syntax source in)))
    (define datum (and stx (syntax-e stx)))
    (cond
      [(not stx) (code-block kind options (reverse forms))]
      [(memq datum flag-keywords) (loop (hash-set options datum #t) forms)]
      [(keyword? datum)
       (loop (hash-set options datum (syntax->datum (read-syntax source in))) forms)]
      [else (loop options (cons stx forms))])))

(define (evaluated-form form)
  (match form
    [`(eval:error ,inner) inner]
    [`(eval:alts ,_shown ,evaluated) evaluated]
    [`(eval:check ,inner ,_expected) inner]
    [_ form]))

;; The forms, as shown, of a page's blocks of one kind, such as "examples" or "racketblock".
(define (manual-page-forms path kind)
  (for*/list ([block (in-list (code-blocks path (file->string path)))]
              #:when (equal? (code-block-kind block) kind)
              [stx (in-list (code-block-forms block))])
    (syntax->datum (shown-form stx))))

(define (shown-form stx)
  (match (syntax->list stx)
    [(list (app syntax-e (or 'eval:error 'eval:alts 'eval:check)) shown _ ...) shown]
    [_ stx]))

(define width-limit 76)
(define prompt-width 2)

(define (prompt-of block)
  (match block
    [(code-block "examples" options _) (if (hash-ref options '#:no-prompt #f) 0 prompt-width)]
    [_ 0]))

;; A form is typeset from its own column, each part at its source column, and a string
;; literal on one line, however many lines it spans in the source.
(define (wide-example-lines path)
  (define text (file->string path))
  (for*/list ([block (in-list (code-blocks path text))]
              [stx (in-list (map shown-form (code-block-forms block)))]
              [widest (in-value (widest-line text stx (prompt-of block)))]
              #:when (> widest width-limit))
    (format "~a: a line of ~a characters in ~.s" path widest (syntax->datum stx))))

(define (widest-line text stx prompt)
  (define origin (syntax-column stx))
  (for/fold ([widest 0])
            ([token (in-list (tokens stx))])
    (match-define (cons start width) token)
    (max widest (+ prompt (- (+ (column-at text start) width) origin)))))

;; Each atom and each closing delimiter, as its start in the text and its typeset width.
(define (tokens stx)
  (define start (sub1 (syntax-position stx)))
  (match (syntax-e stx)
    [(? string? s) (list (cons start (string-length (format "~s" s))))]
    [(or (? pair? items) (? vector? (app vector->list items)))
     (cons (cons (+ start (syntax-span stx) -1) 1)
           (apply append (map tokens (improper->list items))))]
    [_ (list (cons start (syntax-span stx)))]))

(define (improper->list items)
  (match items
    [(cons item rest) (cons item (improper->list rest))]
    ['() '()]
    [last (list last)]))

(define (column-at text index)
  (let loop ([i index])
    (if (or (zero? i) (char=? (string-ref text (sub1 i)) #\newline))
        (- index i)
        (loop (sub1 i)))))
