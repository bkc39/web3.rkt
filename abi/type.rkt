#lang racket/base

(require racket/contract/base
         (only-in racket/list check-duplicates index-of make-list partition range)
         (only-in racket/match match match* match-define struct*)
         (only-in racket/string string-join)
         "../private/exn.rkt"
         (only-in "../private/hex.rkt" address-hex-string?))

(provide
 (struct-out exn:fail:web3:abi)
 (struct-out exn:fail:web3:abi:type)
 (struct-out exn:fail:web3:abi:value)
 (struct-out exn:fail:web3:abi:decode)
 abi-signature-spec/c
 abi-type-spec/c
 (contract-out
  (struct abi-uint ([bits abi-int-bits/c]))
  (struct abi-int ([bits abi-int-bits/c]))
  (struct abi-address ())
  (struct abi-bool ())
  (struct abi-fixed-bytes ([size abi-fixed-bytes-size/c]))
  (struct abi-bytes ())
  (struct abi-string ())
  (struct abi-array ([element abi-type-spec/c]))
  (struct abi-fixed-array ([element abi-type-spec/c] [length abi-array-length/c]))
  (struct abi-tuple ([components (non-empty-listof abi-type-spec/c)]))
  (struct abi-signature ([name abi-identifier/c]
                         [inputs (listof abi-type-spec/c)]
                         [outputs (or/c #f (listof abi-type-spec/c))]))
  [abi-type? (-> any/c boolean?)]
  [abi-type (-> abi-type-spec/c abi-type?)]
  [string->abi-type (-> string? abi-type?)]
  [sexp->abi-type (-> (or/c symbol? pair?) abi-type?)]
  [abi-type->string (-> abi-type-spec/c string?)]
  [abi-type->sexp (-> abi-type-spec/c (or/c symbol? pair?))]
  [abi-type-dynamic? (-> abi-type-spec/c boolean?)]
  [abi-type-static-size (-> abi-type-spec/c (or/c #f exact-positive-integer?))]
  [abi-value? (-> abi-type-spec/c any/c boolean?)]
  [abi-value/c (-> abi-type-spec/c flat-contract?)]
  [string->abi-signature (-> string? abi-signature?)]
  [abi-signature->string (->* (abi-signature?) (#:outputs? boolean?) string?)]))

;;;; contracts

(define abi-type-spec/c
  (flat-named-contract 'abi-type-spec/c
                       (lambda (v) (or (abi-type? v) (string? v) (symbol? v) (pair? v)))))

(define abi-signature-spec/c
  (flat-named-contract 'abi-signature-spec/c (lambda (v) (or (string? v) (abi-signature? v)))))

(define abi-int-bits/c
  (flat-named-contract 'abi-int-bits/c
                       (lambda (v) (and (exact-integer? v) (<= 8 v 256) (zero? (remainder v 8))))))

(define abi-fixed-bytes-size/c
  (flat-named-contract 'abi-fixed-bytes-size/c
                       (lambda (v) (and (exact-integer? v) (<= 1 v 32)))))

(define abi-array-length/c (integer-in 1 (sub1 (expt 2 64))))

(define array-length? (flat-contract-predicate abi-array-length/c))

;; The end of the identifier that starts at index i of s, or #f.  A loop: Racket 8.8 takes
;; seconds to match [A-Za-z0-9_$]* against a million characters.
(define (identifier-end s i)
  (define n (string-length s))
  (define (start? c)
    (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (memv c '(#\_ #\$))))
  (and (< i n)
       (start? (string-ref s i))
       (or (for/first ([j (in-range (add1 i) n)]
                       #:unless (let ([c (string-ref s j)])
                                  (or (start? c) (char<=? #\0 c #\9))))
             j)
           n)))

(define abi-identifier/c
  (flat-named-contract 'abi-identifier/c
                       (lambda (v) (and (string? v) (eqv? (identifier-end v 0) (string-length v))))))

;;;; structs

(struct abi-uint (bits) #:transparent)
(struct abi-int (bits) #:transparent)
(struct abi-address () #:transparent)
(struct abi-bool () #:transparent)
(struct abi-fixed-bytes (size) #:transparent)
(struct abi-bytes () #:transparent)
(struct abi-string () #:transparent)
(struct abi-array (element) #:transparent
  #:guard (lambda (element who) (abi-type/who who element)))
(struct abi-fixed-array (element length) #:transparent
  #:guard (lambda (element k who) (values (abi-type/who who element) k)))
(struct abi-tuple (components) #:transparent
  #:guard (lambda (components who) (types/who who components)))
(struct abi-signature (name inputs outputs) #:transparent
  #:guard (lambda (name inputs outputs who)
            (values name (types/who who inputs) (and outputs (types/who who outputs)))))

(define (abi-type? v)
  (or (abi-uint? v) (abi-int? v) (abi-address? v) (abi-bool? v) (abi-fixed-bytes? v)
      (abi-bytes? v) (abi-string? v) (abi-array? v) (abi-fixed-array? v) (abi-tuple? v)))

;;;; field names

;; The names of a struct's fields are beside its type, in a parameter, and
;; never in it.  A type's fields are #f where nothing in it is named, a
;; tuple's a list of (cons name fields), one per component, name a symbol or
;; #f, and an array's its element's.

(define (tuple-fields names fields)
  (and (or (ormap values names) (ormap values fields))
       (map cons names fields)))

(define (no-fields ts)
  (make-list (length ts) #f))

(define (component-names fields n)
  (if fields (map car fields) (make-list n #f)))

(define (component-fields fields n)
  (if fields (map cdr fields) (make-list n #f)))

;; Why names cannot be a hash's keys, or #f.
(define (names-failure names)
  (cond
    [(not (ormap values names)) "the fields have no names"]
    [(index-of names #f) => (lambda (i) (format "field ~a has no name" i))]
    [(check-duplicates names eq?) => (lambda (name) (format "two fields are named ~a" name))]
    [else #f]))

(define (field-name? key)
  (and (symbol? key)
       (symbol-interned? key)
       (regexp-match? #px"^[A-Za-z_$][A-Za-z0-9_$]{0,62}$" (symbol->string key))))

(define (names-text names)
  (string-join (map symbol->string names) ", "))

(define (listed what names)
  (format "~a field~a: ~a" what (if (null? (cdr names)) "" "s") (names-text names)))

;; keys, a non-empty list, in words: the names, sorted, as shown writes them,
;; and a count of the others.  A key that is not a name may be data, so it is
;; never shown.
(define (keys-text keys noun shown)
  (define-values (names others) (partition field-name? keys))
  (define counted
    (match (length others)
      [0 #f]
      [1 (format "1 key that is not a ~a name" noun)]
      [n (format "~a keys that are not ~a names" n noun)]))
  (string-join
   (filter values (list (and (pair? names) (shown (sort names symbol<?))) counted))
   " and "))

;; Why the keys of h are not exactly names, distinct symbols, or #f.
(define (keys-failure names h)
  (define expected (for/hasheq ([name (in-list names)]) (values name #t)))
  (define missing (filter (lambda (name) (not (hash-has-key? h name))) names))
  (define extra (for/list ([key (in-hash-keys h)] #:unless (hash-ref expected key #f)) key))
  (define parts
    (filter values
            (list (and (pair? missing) (listed "missing" missing))
                  (and (pair? extra)
                       (keys-text extra "field" (lambda (names) (listed "unknown" names)))))))
  (and (pair? parts) (string-join parts "; ")))

;;;; errors

;; Whether v is or holds a hash, whose values may be data: an error must not
;; print it.
(define (holds-hash? v)
  (define seen (make-hasheq))
  (define (new? v)
    (begin0 (not (hash-ref seen v #f))
      (hash-set! seen v #t)))
  (let loop ([v v])
    (cond
      [(hash? v) #t]
      [(pair? v) (and (new? v) (or (loop (car v)) (loop (cdr v))))]
      [(vector? v) (and (new? v) (for/or ([x (in-vector v)]) (loop x)))]
      [(box? v) (and (new? v) (loop (unbox v)))]
      [else #f])))

(define (raise-abi-type-error who reason input position [form #f])
  (define where
    (cond
      [position (format "\n  at: position ~a" position)]
      [form (format "\n  form: ~s" form)]
      [else ""]))
  (raise (exn:fail:web3:abi:type (format "~a: ~a: ~s~a" who reason input where)
                                 (current-continuation-marks)
                                 input
                                 position)))

;; Why value does not fit type, a type or a list of them.  steps lead to
;; value: an index below a list, (cons index name) below a hash.  names are
;; the fields of a struct whose hash has the wrong keys, or #f.
(struct mismatch (reason type value steps names))

(define (raise-abi-value-error who failure)
  (match-define (struct* mismatch ([reason reason] [type type] [value value] [steps steps]
                                   [names names]))
    failure)
  (raise (exn:fail:web3:abi:value
          (string-append
           (format "~a: ~a\n  type: ~a" who reason (type-label type))
           (if names (format "\n  fields: ~a" (names-text names)) "")
           (if (holds-hash? value) "" (format "\n  value: ~e" value))
           (format "\n  at: ~a" (steps-label steps)))
          (current-continuation-marks)
          type
          value
          (map (lambda (step) (if (pair? step) (car step) step)) steps))))

(define (type-label t)
  (if (list? t)
      (written (lambda (out) (write-types t out)))
      (type->string t)))

(define (steps-label steps)
  (define (step-label step)
    (match step
      [(cons _ name) (format "field ~a" name)]
      [i (format "index ~a" i)]))
  (match steps
    ['() "the argument list"]
    [(cons i steps) (string-join (cons (format "argument ~a" i) (map step-label steps)) ", ")]))

;;;; reading types

(define (elementary token)
  (match token
    ["address" (abi-address)]
    ["bool" (abi-bool)]
    ["string" (abi-string)]
    ["bytes" (abi-bytes)]
    ["uint" (abi-uint 256)]
    ["int" (abi-int 256)]
    [(pregexp #px"^(u?)int([1-9][0-9]{0,2})$" (list _ u (app string->number bits)))
     #:when (and (<= bits 256) (zero? (remainder bits 8)))
     (if (string=? u "u") (abi-uint bits) (abi-int bits))]
    [(pregexp #px"^bytes([1-9][0-9]?)$" (list _ (app string->number size)))
     #:when (<= size 32)
     (abi-fixed-bytes size)]
    [_ #f]))

(define (elementary-failure token)
  (cond
    [(string=? token "") "expected a type"]
    [(regexp-match? #px"^(?:function|u?fixed(?:[0-9]+x[0-9]+)?)$" token) "not supported"]
    [else "not an ABI type"]))

(define (skip-spaces s i)
  (if (and (< i (string-length s)) (char-whitespace? (string-ref s i)))
      (skip-spaces s (add1 i))
      i))

;; Reads goal from start and returns it, its fields and the index just
;; after it.  Positions are string indices; the string's length means the
;; input ended early.  With name?, each tuple component may be followed by
;; white space and an identifier: its name, when name? holds of it.
(define (read-abi-text who s goal start name?)
  (define n (string-length s))
  (define (fail reason position)
    (raise-abi-type-error who reason s position))
  (define (char-at i)
    (and (< i n) (string-ref s i)))
  (define (skip i)
    (skip-spaces s i))
  (define (read-type i)
    (define-values (base fields j) (read-base i))
    (define-values (t end) (read-suffixes base j))
    (values t fields end))
  (define (read-base i)
    (define j (or (identifier-end s i) i))
    (define token (substring s i j))
    (define k (skip j))
    (cond
      [(eqv? (char-at i) #\() (read-tuple i)]
      [(and (string=? token "tuple") (eqv? (char-at k) #\()) (read-tuple k)]
      [(string=? token "tuple") (fail "expected (" k)]
      [(and (string=? token "address") (> k j) (regexp-match? #px"^payable(?![A-Za-z0-9_$])" s k))
       (fail "not an ABI type; write address" k)]
      [(elementary token) => (lambda (t) (values t #f j))]
      [else (fail (elementary-failure token) i)]))
  (define (read-suffixes t i)
    (define length-end
      (match (regexp-match-positions #px"^[1-9][0-9]*\\]" s (min (add1 i) n))
        [(list (cons _ end)) end]
        [#f #f]))
    (define k (and length-end (string->number (substring s (add1 i) (sub1 length-end)))))
    (cond
      [(not (eqv? (char-at i) #\[)) (values t i)]
      [(eqv? (char-at (add1 i)) #\]) (read-suffixes (abi-array t) (+ i 2))]
      [(and k (array-length? k)) (read-suffixes (abi-fixed-array t k) length-end)]
      [else (fail "expected an array length from 1 to 2^64-1" (add1 i))]))
  (define (read-tuple i)
    (define-values (ts fields j) (read-list i #f))
    (values (abi-tuple ts) fields j))
  (define (read-component i)
    (define-values (t fields j) (read-type i))
    (define k (skip j))
    (define name-end (and name? (> k j) (identifier-end s k)))
    (define word (and name-end (substring s k name-end)))
    (values t
            fields
            (and word (name? word) (string->symbol word))
            (if name-end (skip name-end) j)))
  ;; "(" T ("," T)* ")" from the "(" at i; "()" only when empty-ok?.
  (define (read-list i empty-ok?)
    (define start (skip (add1 i)))
    (cond
      [(and empty-ok? (eqv? (char-at start) #\))) (values '() #f (add1 start))]
      [else
       (let loop ([at start] [ts '()] [names '()] [fieldss '()])
         (define-values (t fields name j) (read-component at))
         (define k (skip j))
         (match (char-at k)
           [#\, (loop (skip (add1 k)) (cons t ts) (cons name names) (cons fields fieldss))]
           [#\) (values (reverse (cons t ts))
                        (tuple-fields (reverse (cons name names)) (reverse (cons fields fieldss)))
                        (add1 k))]
           [#f (fail "expected , or )" n)]
           [_ (fail "expected , or )" j)]))]))
  (define (read-signature i)
    (define name-end (identifier-end s i))
    (define open (and name-end (skip name-end)))
    (cond
      [(not name-end) (fail "expected a function name" i)]
      [(not (eqv? (char-at open) #\()) (fail "expected (" open)]
      [else
       (define-values (inputs _input-fields inputs-end) (read-list open #t))
       (define outputs-start (skip inputs-end))
       (define-values (outputs _output-fields end)
         (if (eqv? (char-at outputs-start) #\()
             (read-list outputs-start #t)
             (values #f #f inputs-end)))
       (values (abi-signature (substring s i name-end) inputs outputs) #f end)]))
  (match goal
    ['type (read-type start)]
    ['signature (read-signature start)]))

(define (read-whole who s goal name?)
  (define-values (result fields end) (read-abi-text who s goal (skip-spaces s 0) name?))
  (cond
    [(= (skip-spaces s end) (string-length s)) (values result fields)]
    [else (raise-abi-type-error who "unexpected text" s end)]))

(define (read-abi-type who s start name?)
  (read-abi-text who s 'type start name?))

(define (string->type who s)
  (define-values (t _fields) (read-whole who s 'type #f))
  t)

(define (string->signature who s)
  (define-values (sig _fields) (read-whole who s 'signature #f))
  sig)

;; v's type and its fields.  Without name? there is no struct form.
(define (sexp->type+fields who v name? [input v])
  (define (fail reason form)
    (raise-abi-type-error who reason input #f form))
  (define (read-field f)
    (match f
      [(list name type)
       (unless (or (not name) (and (symbol? name) (name? (symbol->string name))))
         (fail "not a parameter name" name))
       (define-values (t fields) (loop type))
       (values name t fields)]
      [_ (fail "expected [name type], with name a symbol or #f" f)]))
  (define (loop v)
    (match v
      [(? symbol? (app symbol->string (app elementary (? abi-type? t)))) (values t #f)]
      [(? symbol?) (fail (elementary-failure (symbol->string v)) v)]
      [(list 'array e)
       (define-values (t fields) (loop e))
       (values (abi-array t) fields)]
      [(list 'array e (? array-length? k))
       (define-values (t fields) (loop e))
       (values (abi-fixed-array t k) fields)]
      [(list 'tuple es ..1)
       (define-values (ts fieldss)
         (for/lists (ts fieldss) ([e (in-list es)]) (loop e)))
       (values (abi-tuple ts) (tuple-fields (no-fields ts) fieldss))]
      [(list 'struct fs ..1)
       #:when name?
       (define-values (names ts fieldss)
         (for/lists (names ts fieldss) ([f (in-list fs)]) (read-field f)))
       (values (abi-tuple ts) (tuple-fields names fieldss))]
      [_ (fail "not an ABI type" v)]))
  (loop v))

(define (type+fields who spec name?)
  (cond
    [(abi-type? spec) (values spec #f)]
    [(string? spec) (read-whole who spec 'type name?)]
    [else (sexp->type+fields who spec name?)]))

(define (abi-type/who who spec)
  (define-values (t _fields) (type+fields who spec #f))
  t)

(define (types/who who specs)
  (map (lambda (spec) (abi-type/who who spec)) specs))

;;;; writing types

;; With fields, a tuple is written with the names they give its components.
(define (write-type t out [fields #f])
  (match t
    [(struct* abi-uint ([bits n])) (fprintf out "uint~a" n)]
    [(struct* abi-int ([bits n])) (fprintf out "int~a" n)]
    [(struct* abi-address ()) (write-string "address" out)]
    [(struct* abi-bool ()) (write-string "bool" out)]
    [(struct* abi-fixed-bytes ([size n])) (fprintf out "bytes~a" n)]
    [(struct* abi-bytes ()) (write-string "bytes" out)]
    [(struct* abi-string ()) (write-string "string" out)]
    [(struct* abi-array ([element e])) (write-type e out fields) (write-string "[]" out)]
    [(struct* abi-fixed-array ([element e] [length k]))
     (write-type e out fields)
     (fprintf out "[~a]" k)]
    [(struct* abi-tuple ([components cs])) (write-types cs out fields)]))

(define (write-types ts out [fields #f])
  (define names (component-names fields (length ts)))
  (define separator (if (ormap values names) ", " ","))
  (write-string "(" out)
  (for ([t (in-list ts)]
        [name (in-list names)]
        [fields (in-list (component-fields fields (length ts)))]
        [i (in-naturals)])
    (unless (zero? i) (write-string separator out))
    (write-type t out fields)
    (when name (fprintf out " ~a" name)))
  (write-string ")" out))

(define (written write)
  (define out (open-output-string))
  (write out)
  (get-output-string out))

(define (type->string t [fields #f])
  (written (lambda (out) (write-type t out fields))))

(define (type->sexp t [fields #f])
  (match t
    [(struct* abi-array ([element e])) `(array ,(type->sexp e fields))]
    [(struct* abi-fixed-array ([element e] [length k])) `(array ,(type->sexp e fields) ,k)]
    [(struct* abi-tuple ([components cs]))
     (define names (component-names fields (length cs)))
     (define types (map type->sexp cs (component-fields fields (length cs))))
     (if (ormap values names) `(struct ,@(map list names types)) `(tuple ,@types))]
    [_ (string->symbol (type->string t))]))

(define (abi-signature->string sig #:outputs? [outputs? #f])
  (match-define (struct* abi-signature ([name name] [inputs inputs] [outputs outputs])) sig)
  (written (lambda (out)
             (write-string name out)
             (write-types inputs out)
             (when (and outputs? outputs)
               (write-types outputs out)))))

;;;; layout

;; Sizes of composite types are cached per node, so each node is measured
;; once however deep it is nested.
(define static-sizes (make-weak-hasheq))

(define (static-size t)
  (match t
    [(or (struct* abi-bytes ()) (struct* abi-string ()) (struct* abi-array ())) #f]
    [(or (struct* abi-fixed-array ()) (struct* abi-tuple ()))
     (hash-ref! static-sizes t (lambda () (composite-static-size t)))]
    [_ 32]))

(define (composite-static-size t)
  (match t
    [(struct* abi-fixed-array ([element e] [length k]))
     (define size (static-size e))
     (and size (* k size))]
    [(struct* abi-tuple ([components cs]))
     (define sizes (map static-size cs))
     (and (andmap values sizes) (apply + sizes))]))

(define (dynamic? t)
  (not (static-size t)))

;;;; values

(define (integer-failure v signed? bits)
  (define lo (if signed? (- (expt 2 (sub1 bits))) 0))
  (define hi (sub1 (expt 2 (if signed? (sub1 bits) bits))))
  (define bounds
    (cond
      [(<= bits 64) (format "from ~a to ~a" lo hi)]
      [signed? (format "from -2^~a to 2^~a-1" (sub1 bits) (sub1 bits))]
      [else (format "from 0 to 2^~a-1" bits)]))
  (cond
    [(not (exact-integer? v)) "expected an exact integer"]
    [(<= lo v hi) #f]
    [else (format "out of range: expected an integer ~a" bounds)]))

;; Why v is not a value of t, neither an array nor a tuple, or #f.
(define (elementary-value-failure t v address-ok?)
  (match* (t v)
    [((struct* abi-uint ([bits n])) _) (integer-failure v #f n)]
    [((struct* abi-int ([bits n])) _) (integer-failure v #t n)]
    [((struct* abi-address ()) (? address-hex-string?))
     (and (not (address-ok? v)) "mixed case that is not the address's EIP-55 checksum")]
    [((struct* abi-address ()) _) "expected a string of 0x and 40 hex digits"]
    [((struct* abi-bool ()) _) (and (not (boolean? v)) "expected #t or #f")]
    [((struct* abi-fixed-bytes ([size n])) _)
     (and (not (and (bytes? v) (= (bytes-length v) n)))
          (format "expected a byte string of length ~a" n))]
    [((struct* abi-bytes ()) _) (and (not (bytes? v)) "expected a byte string")]
    [((struct* abi-string ()) _) (and (not (string? v)) "expected a string")]))

(define (list-length-reason n)
  (format "expected a list of ~a values" n))

;; vs as values of ts with every struct a list, or the mismatch of the first
;; part that does not fit.  fieldss are the fields of ts.
(define (positional-values ts fieldss vs #:address-ok? [address-ok? any-address?])
  (let/ec return
    (define (value t fields v rsteps)
      (define (fail reason #:names [names #f])
        (return (mismatch reason t v (reverse rsteps) names)))
      (define (elements e k)
        (unless (and (list? v) (or (not k) (= (length v) k)))
          (fail (if k (list-length-reason k) "expected a list")))
        (for/list ([x (in-list v)] [i (in-naturals)])
          (value e fields x (cons i rsteps))))
      (define (components cs)
        (define n (length cs))
        (define names (component-names fields n))
        (define-values (xs steps)
          (cond
            [(hash? v)
             (cond
               [(names-failure names)
                => (lambda (why) (fail (format "~a: ~a" (list-length-reason n) why)))]
               [(keys-failure names v) => (lambda (why) (fail why #:names names))]
               [else
                (values (for/list ([name (in-list names)]) (hash-ref v name))
                        (for/list ([name (in-list names)] [i (in-naturals)]) (cons i name)))])]
            [(and (list? v) (= (length v) n)) (values v (range n))]
            [else (fail (list-length-reason n))]))
        (for/list ([c (in-list cs)]
                   [fields (in-list (component-fields fields n))]
                   [x (in-list xs)]
                   [step (in-list steps)])
          (value c fields x (cons step rsteps))))
      (match t
        [(struct* abi-array ([element e])) (elements e #f)]
        [(struct* abi-fixed-array ([element e] [length k])) (elements e k)]
        [(struct* abi-tuple ([components cs])) (components cs)]
        [_
         (define reason (elementary-value-failure t v address-ok?))
         (if reason (fail reason) v)]))
    (cond
      [(= (length ts) (length vs))
       (for/list ([t (in-list ts)] [fields (in-list fieldss)] [v (in-list vs)] [i (in-naturals)])
         (value t fields v (list i)))]
      [else
       (mismatch (format "expected ~a values, given ~a" (length ts) (length vs)) ts vs '() #f)])))

;; v, a value of t, folded from its elementary values up: (leaf type v) at
;; each elementary value, (node type results) at each array and tuple.
(define (fold-abi-value leaf node t v)
  (let loop ([t t] [v v])
    (match t
      [(or (struct* abi-array ([element e])) (struct* abi-fixed-array ([element e])))
       (node t (map (lambda (x) (loop e x)) v))]
      [(struct* abi-tuple ([components cs])) (node t (map loop cs v))]
      [_ (leaf t v)])))

(define (map-abi-value f t v)
  (fold-abi-value f (lambda (_ vs) vs) t v))

(define (any-address? _address)
  #t)

;; v, a positional value of t, with each struct whose names can be keys as a
;; hash by name.
(define (named-value t fields v)
  (match t
    [_ #:when (not fields) v]
    [(or (struct* abi-array ([element e])) (struct* abi-fixed-array ([element e])))
     (map (lambda (x) (named-value e fields x)) v)]
    [(struct* abi-tuple ([components cs]))
     (define names (component-names fields (length cs)))
     (define vs (map named-value cs (component-fields fields (length cs)) v))
     (if (names-failure names) vs (make-immutable-hasheq (map cons names vs)))]))

(define (value-of-type? t v)
  (not (mismatch? (positional-values (list t) '(#f) (list v)))))

;;;; the public conversions

(define (abi-type spec)
  (abi-type/who 'abi-type spec))

(define (string->abi-type s)
  (string->type 'string->abi-type s))

(define (sexp->abi-type v)
  (abi-type/who 'sexp->abi-type v))

(define (abi-type->string spec)
  (type->string (abi-type/who 'abi-type->string spec)))

(define (abi-type->sexp spec)
  (type->sexp (abi-type/who 'abi-type->sexp spec)))

(define (abi-type-dynamic? spec)
  (dynamic? (abi-type/who 'abi-type-dynamic? spec)))

(define (abi-type-static-size spec)
  (static-size (abi-type/who 'abi-type-static-size spec)))

(define (abi-value? spec v)
  (value-of-type? (abi-type/who 'abi-value? spec) v))

(define (abi-value/c spec)
  (define t (abi-type/who 'abi-value/c spec))
  (flat-named-contract `(abi-value/c ,(type->string t))
                       (lambda (v) (value-of-type? t v))))

(define (string->abi-signature s)
  (string->signature 'string->abi-signature s))

;; The readers and checks under their caller's name, for web3/abi.
(module* private #f
  (provide abi-identifier/c
           abi-type/who
           array-length?
           component-fields
           component-names
           dynamic?
           elementary
           elementary-failure
           elementary-value-failure
           fold-abi-value
           holds-hash?
           identifier-end
           keys-failure
           keys-text
           list-length-reason
           map-abi-value
           (struct-out mismatch)
           named-value
           names-failure
           names-text
           no-fields
           positional-values
           raise-abi-type-error
           raise-abi-value-error
           read-abi-type
           sexp->type+fields
           skip-spaces
           static-size
           string->signature
           string->type
           tuple-fields
           type->sexp
           type+fields
           type->string
           type-label
           types/who))
