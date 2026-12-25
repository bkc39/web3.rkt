#lang racket/base

;; EIP-712's struct types, unchecked: their declarations as s-expressions and as JSON, the strings
;; and hashes they have, and `refuse`, the one raiser of exn:fail:web3:typed-data.  An rpath is a
;; refusal's path from its end to its start.

(require (only-in keccak keccak256)
         (only-in racket/list filter-map remove-duplicates)
         (only-in racket/match match match-define)
         (only-in racket/string string-append* string-join)
         (only-in "../abi/type.rkt"
                  abi-address abi-fixed-bytes abi-string abi-type? abi-uint)
         (prefix-in abi: (only-in (submod "../abi/type.rkt" private) type->sexp type->string))
         (only-in (submod "../abi/type.rkt" private)
                  abi-identifier/c array-length? elementary names-failure names-text)
         (only-in "argument.rkt" shown)
         (only-in "exn.rkt" exn:fail:web3:typed-data))

(provide (struct-out array-type)
         (struct-out field)
         check-declared
         declare-domain
         domain-fields
         domain-name
         given-text
         jsexpr->struct-types
         refuse
         sexp->struct-types
         struct-fields
         struct-type->string
         struct-type-hash
         struct-types->jsexpr
         struct-types->sexp
         type->string
         type-hashes)

;; A type is an elementary abi-type, a struct's name, or an array, whose size is #f when any.
(struct array-type (element size) #:transparent)
(struct field (name type) #:transparent)

;; Struct types are an immutable hash from their names to their fields.
(define (struct-fields types name)
  (hash-ref types name #f))

(define domain-name 'EIP712Domain)

(define domain-fields
  (list (field 'name (abi-string))
        (field 'version (abi-string))
        (field 'chainId (abi-uint 256))
        (field 'verifyingContract (abi-address))
        (field 'salt (abi-fixed-bytes 32))))

(define (declare-domain types fields)
  (hash-set types domain-name fields))

;;;; refusals

(define line-length 200)

(define (clipped line)
  (define n (string-length line))
  (if (<= n line-length)
      line
      (string-append (substring line 0 97) " ... " (substring line (- n 98)))))

(define (given-text v)
  (if (eq? v 'null) "null" (shown v)))

(define (path->text path)
  (define (step->string step)
    (format (if (symbol? step) "field ~a" "index ~a") step))
  (match path
    ['() "the document"]
    [(list 'types (? symbol? name)) (format "types, ~a" name)]
    [(list 'types (? symbol? name) i) (format "types, ~a, field ~a" name i)]
    [(cons start steps) (string-join (cons (symbol->string start) (map step->string steps)) ", ")]))

(define (refuse who reason rpath #:type [type #f] #:fields [names #f] #:given [given #f])
  (define path (reverse rpath))
  (define lines
    (list (format "~a: ~a" who reason)
          (and type (format "  type: ~a" type))
          (and names (format "  fields: ~a" (names-text names)))
          (and given (format "  given: ~a" given))
          (format "  at: ~a" (path->text path))))
  (raise (exn:fail:web3:typed-data (string-join (map clipped (filter values lines)) "\n")
                                   (current-continuation-marks)
                                   path)))

;;;; names

(define (matches? name pattern)
  (and (symbol? name) (symbol-interned? name) (regexp-match? pattern (symbol->string name))))

(define (identifier-with-colons? v)
  (matches? v #px"^[A-Za-z_$][A-Za-z0-9_$:]*$"))

;; The names of Solidity's types, and what looks like one.
(define built-in-pattern
  (pregexp (string-append "^(?:address|bool|string|function|bytes[0-9]*|u?int[0-9]*"
                          "|u?fixed(?:[0-9]+x[0-9]+)?)$")))

(define (built-in? name)
  (matches? name built-in-pattern))

(define (struct-name? v)
  (and (identifier-with-colons? v) (not (built-in? v))))

;; A name that is asked for and not declared, or that is a built-in type's, is said only when
;; short: a longer one could be a secret or its text.  A declared name is said at any length.
(define (short? name)
  (<= (string-length (symbol->string name)) 63))

(define (check-struct-name who name given rpath)
  (cond
    [(not (identifier-with-colons? name))
     (refuse who "not a struct type's name" rpath #:given (given-text given))]
    [(built-in? name)
     (refuse who
             (format "~a cannot name a struct type" (if (short? name) name "a built-in type"))
             rpath)]))

(define (check-field-name who name given rpath)
  (unless (and (symbol? name) (symbol-interned? name) (abi-identifier/c (symbol->string name)))
    (refuse who "not a field name" rpath #:given (given-text given))))

(define (sayable? name)
  (and (identifier-with-colons? name) (short? name)))

(define (undeclared-reason name)
  (if (sayable? name)
      (format "no struct type ~a is declared" name)
      "no such struct type is declared"))

(define (check-declared who types name given rpath)
  (unless (struct-fields types name)
    (refuse who (undeclared-reason name) rpath
            #:given (and (not (sayable? name)) (given-text given)))))

;;;; reading types

;; The type that s names, in arrays of these sizes, innermost first; sizes is #f when one is not a
;; size.
(define (named-type who s sizes declared? given rpath)
  (define base (or (elementary s) (string->symbol s)))
  (cond
    [(member s '("uint" "int"))
     (refuse who (format "~a is not a type in EIP-712; write ~a256" s s) rpath)]
    [(not (and sizes (or (abi-type? base) (struct-name? base))))
     (refuse who "not a type" rpath #:given (given-text given))]
    [(eq? base domain-name) (refuse who "EIP712Domain is the domain's type only" rpath)]
    [(or (abi-type? base) (declared? base))
     (for/fold ([t base]) ([size (in-list sizes)])
       (array-type t size))]
    [else (refuse who (undeclared-reason base) rpath)]))

(define (size-text? s)
  (or (string=? s "")
      (and (regexp-match? #px"^[1-9][0-9]{0,19}$" s) (array-length? (string->number s)))))

;; A name has at most 63 characters and a size at most 20 digits.  The pattern stops there, so a
;; long string is refused without being walked.
(define (string->type who s declared? rpath)
  (match s
    [(pregexp #px"^([A-Za-z0-9_$:]{0,63})((?:\\[[0-9]{0,20}\\])*)$" (list _ base suffixes))
     (define texts (regexp-match* #rx"\\[([0-9]*)\\]" suffixes #:match-select cadr))
     (define sizes (and (andmap size-text? texts) (map string->number texts)))
     (named-type who base sizes declared? s rpath)]
    [_ (refuse who "not a type" rpath #:given (given-text s))]))

(define (sexp->type who v declared? rpath)
  ;; above holds the forms v is in.
  (let read-type ([v v] [above (hasheq)])
    (define (read-element element)
      (read-type element (hash-set above v #t)))
    (match v
      [_ #:when (hash-ref above v #f) (refuse who "the type contains itself" rpath)]
      [(and (? symbol?) (? symbol-interned?))
       (named-type who (symbol->string v) '() declared? v rpath)]
      [(? string?) (string->type who v declared? rpath)]
      [(list 'array element) (array-type (read-element element) #f)]
      [(list 'array element (? array-length? size)) (array-type (read-element element) size)]
      [_ (refuse who "not a type" rpath #:given (given-text v))])))

;;;; reading declarations

(define (sexp->field who form declared? rpath)
  (match form
    [(list name type)
     (check-field-name who name name rpath)
     (field name (sexp->type who type declared? rpath))]
    [_ (refuse who "expected [field-name type]" rpath #:given (given-text form))]))

(define (jsexpr->field who j declared? rpath)
  (define (member-ref key)
    (and (hash? j) (hash-ref j key #f)))
  (define name (member-ref 'name))
  (define type (member-ref 'type))
  (unless (and (string? name) (string? type))
    (refuse who "expected an object with a name and a type, both strings" rpath
            #:given (given-text j)))
  (define symbol (string->symbol name))
  (check-field-name who symbol name rpath)
  (field symbol (string->type who type declared? rpath)))

(define (check-domain-fields who fields rpath)
  (when (null? fields)
    (refuse who "the domain has no fields" rpath))
  (for ([f (in-list fields)] [i (in-naturals)])
    (define name (field-name f))
    (define expected (findf (lambda (known) (eq? (field-name known) name)) domain-fields))
    (cond
      [(not expected)
       (refuse who
               (format "not a field of EIP712Domain: its fields are ~a"
                       (names-text (map field-name domain-fields)))
               (cons i rpath))]
      [(not (equal? f expected))
       (refuse who
               (format "the domain's ~a is ~a" name (type->string (field-type expected)))
               (cons i rpath))])))

(define (read-fields who name body declared? read-field)
  (define rpath (list name 'types))
  (unless (list? body)
    (refuse who "expected an array of fields" rpath #:given (given-text body)))
  (define fields
    (for/list ([form (in-list body)] [i (in-naturals)])
      (read-field who form declared? (cons i rpath))))
  (define why (and (pair? fields) (names-failure (map field-name fields))))
  (when why
    (refuse who why rpath))
  (when (eq? name domain-name)
    (check-domain-fields who fields rpath))
  fields)

(define (read-struct-types who names bodies read-field)
  (define declared (for/hasheq ([name (in-list names)]) (values name #t)))
  (define (declared? name)
    (hash-ref declared name #f))
  (for/hasheq ([name (in-list names)] [body (in-list bodies)])
    (values name (read-fields who name body declared? read-field))))

(define (sexp->struct-types who declarations)
  (for/fold ([seen (hasheq)] #:result (void)) ([form (in-list declarations)] [i (in-naturals)])
    (match form
      [(cons name (? list?))
       (check-struct-name who name name (list i 'types))
       (when (hash-ref seen name #f)
         (refuse who (format "two struct types are named ~a" name) (list name 'types)))
       (hash-set seen name #t)]
      [_ (refuse who "expected (name [field-name type] ...)" (list i 'types)
                 #:given (given-text form))]))
  (match-define (list (cons names bodies) ...) declarations)
  (read-struct-types who names bodies sexp->field))

(define (jsexpr->struct-types who j)
  (define rpath '(types))
  (unless (hash? j)
    (refuse who "expected an object" rpath #:given (given-text j)))
  (for ([key (in-hash-keys j)] #:unless (symbol? key))
    (refuse who "not a struct type's name" rpath #:given (given-text key)))
  (define names (sort (hash-keys j) symbol<?))
  (for ([name (in-list names)])
    (check-struct-name who name (symbol->string name) rpath))
  (read-struct-types who names (map (lambda (name) (hash-ref j name)) names) jsexpr->field))

;;;; writing

(define (type->string t)
  (define out (open-output-string))
  (let write-type ([t t])
    (match t
      [(array-type element size)
       (write-type element)
       (fprintf out "[~a]" (or size ""))]
      [(? symbol? name) (write-string (symbol->string name) out)]
      [_ (write-string (abi:type->string t) out)]))
  (get-output-string out))

(define (type->sexp t)
  (match t
    [(array-type element #f) (list 'array (type->sexp element))]
    [(array-type element size) (list 'array (type->sexp element) size)]
    [(? symbol? name) name]
    [_ (abi:type->sexp t)]))

(define (declared-names types)
  (define others (remq domain-name (hash-keys types)))
  (define sorted (sort others symbol<?))
  (if (struct-fields types domain-name) (cons domain-name sorted) sorted))

(define (struct-types->sexp types)
  (for/list ([name (in-list (declared-names types))])
    (cons name
          (for/list ([f (in-list (struct-fields types name))])
            (list (field-name f) (type->sexp (field-type f)))))))

(define (struct-types->jsexpr types)
  (for/hasheq ([(name fields) (in-hash types)])
    (values name
            (for/list ([f (in-list fields)])
              (hasheq 'name (symbol->string (field-name f)) 'type (type->string (field-type f)))))))

;;;; the EIP's encodeType and typeHash

(define (struct-named-by t)
  (match t
    [(array-type element _) (struct-named-by element)]
    [(? symbol? name) name]
    [_ #f]))

;; text is the struct's own part of a type string; references are the structs its fields name.
(struct declaration (text references))

(define (declare types name)
  (define fields (struct-fields types name))
  (define members
    (for/list ([f (in-list fields)])
      (format "~a ~a" (type->string (field-type f)) (field-name f))))
  (declaration (format "~a(~a)" name (string-join members ","))
               (remove-duplicates (filter-map (lambda (f) (struct-named-by (field-type f))) fields)
                                  eq?)))

;; A procedure from a struct's name to its declaration, which it writes once.
(define (declarations types)
  (define written (make-hasheq))
  (lambda (name) (hash-ref! written name (lambda () (declare types name)))))

;; The structs whose declarations name's type string holds, and left less its length.  Stops when
;; that is negative.
(define (reach declared name left)
  (let visit ([pending (list name)] [seen (hasheq)] [left left])
    (match pending
      [_ #:when (negative? left) (values '() left)]
      ['() (values (hash-keys seen) left)]
      [(cons next others) #:when (hash-ref seen next #f) (visit others seen left)]
      [(cons next others)
       (match-define (declaration text references) (declared next))
       (visit (append references others) (hash-set seen next #t) (- left (string-length text)))])))

(define (type-string declared name reached)
  (define others (sort (remq name reached) symbol<?))
  (string-append* (map (lambda (n) (declaration-text (declared n))) (cons name others))))

(define (string-hash s)
  (keccak256 (string->bytes/utf-8 s)))

(define (struct-type->string types name)
  (define declared (declarations types))
  (define-values (reached _left) (reach declared name +inf.0))
  (type-string declared name reached))

(define (struct-type-hash types name)
  (string-hash (struct-type->string types name)))

;; The type strings of linked structs grow with the square of their number.
(define max-type-strings-length 1048576)

;; The type hashes of root and of every struct it reaches, by name.
(define (type-hashes who types root)
  (define declared (declarations types))
  (define (reach-within name left)
    (define-values (reached still-left) (reach declared name left))
    (when (negative? still-left)
      (refuse who
              (format "the type strings have more than ~a characters in all" max-type-strings-length)
              '(types)))
    (values reached still-left))
  (define-values (names _root-left) (reach-within root max-type-strings-length))
  (define-values (reached-by _left)
    (for/fold ([reached-by (hasheq)] [left max-type-strings-length]) ([name (in-list names)])
      (define-values (reached still-left) (reach-within name left))
      (values (hash-set reached-by name reached) still-left)))
  (for/hasheq ([(name reached) (in-hash reached-by)])
    (values name (string-hash (type-string declared name reached)))))
