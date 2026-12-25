#lang scribble/manual
@(require "../utils.rkt")

@title[#:tag "typed-data"]{Typed Data}

@defmodule[web3/typed-data]

@guide-introduction["guide-messages"]

Typed data, @hyperlink["https://eips.ethereum.org/EIPS/eip-712"]{EIP-712}: a message with named
and typed fields, and the 32-byte digest that is signed for it.  A digest covers a @deftech{domain},
which says which contract on which chain the message is for, and the message.
@racket[sign-typed-data] signs it and @racket[typed-data-signed-by?] checks a signature of it; see
@secref["account-typed-data"].

@deftech{Struct types} are a list of declarations, each a name and its fields in order.

@racketgrammar*[#:literals (array)
                [types (declaration ...)]
                [declaration (struct-name [field-name type] ...)]
                [type elementary
                      struct-name
                      (array type)
                      (array type size)
                      string]]

@racket[_elementary] is @racketresult[address], @racketresult[bool], @racketresult[string],
@racketresult[bytes], @racketresult[bytes1] to @racketresult[bytes32], or @racketresult[uint8] to
@racketresult[uint256] and @racketresult[int8] to @racketresult[int256] in steps of 8;
@racketresult[uint] and @racketresult[int] are not types here.  A string is a type as
@racket[encode-type] writes it: @racket["Person[2][]"] is @racket[(array (array Person 2))].
Structs may refer to each other and to themselves.  A field's name is letters, digits,
@litchar{_} and @litchar{$}, and does not start with a digit; a struct's may also have
@litchar{:} after its first character, and is not one that Solidity's types have or that looks like
one, such as @racketresult[uint7] or @racketresult[function].

The @racket[encode-type] strings of a message's primary type and of every struct it refers to,
directly or not, have at most 1048576 characters in all; @racket[hash-struct] counts from the type
it is given.

The @tech{domain}'s type is @racketresult[EIP712Domain].  Its fields are among

@tabular[#:sep @hspace[2]
         (list (list @racketresult[name] @racketresult[string])
               (list @racketresult[version] @racketresult[string])
               (list @racketresult[chainId] @racketresult[uint256])
               (list @racketresult[verifyingContract] @racketresult[address])
               (list @racketresult[salt] @racketresult[bytes32]))]

and it has at least one.  When it is not declared, it has the fields its value has, in this order.
When it is, the order declared is the one hashed.  No other struct may refer to it.  The value of a
domain whose type is not declared is a hash, not a list.

A struct's value is a hash whose keys are exactly its fields' names, or a list in the order they
are declared.  An array's is a list.  Other values are as for @racket[encode-call].  A struct
inside another may be absent, @racket[#f], which hashes as 32 zero bytes.

@defproc[(typed-data [types list?]
                     [primary-type symbol?]
                     [domain (or/c hash? list?)]
                     [message (or/c hash? list?)])
         typed-data?]{
A @racket[message] of the struct type @racket[primary-type], for @racket[domain].  @racket[types]
are @tech{struct types}.  Raises @racket[exn:fail:web3:typed-data] when a declaration is not
valid, or a value is not of its type.  Two are @racket[equal?] when their types, primary types,
domains and messages are.

@examples[#:eval typed-data-eval
          (define permit
            (typed-data
             '((Permit [owner address]
                       [spender address]
                       [value uint256]
                       [nonce uint256]
                       [deadline uint256]))
             'Permit
             (hash 'name "USD Coin"
                   'version "2"
                   'chainId 1
                   'verifyingContract
                   "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48")
             (hash 'owner "0xf39Fd6e51aad88F6F4ce6aB8827279cffFb92266"
                   'spender "0x70997970C51812dc3A010C7d01b50e0d17dc79C8"
                   'value (units->wei "25" 6)
                   'nonce 0
                   'deadline 1767225600)))
          permit]}

@defproc[(typed-data? [v any/c]) boolean?]{
Whether @racket[v] is a value that @racket[typed-data] or @racket[jsexpr->typed-data] made.}

@deftogether[(@defproc[(typed-data-types [data typed-data?]) list?]
              @defproc[(typed-data-primary-type [data typed-data?]) symbol?]
              @defproc[(typed-data-domain [data typed-data?]) hash?]
              @defproc[(typed-data-message [data typed-data?]) hash?])]{
The parts of @racket[data], which @racket[typed-data] takes back.  The types are s-expressions
without strings, @racketresult[EIP712Domain] first and the others sorted by name.  Structs are
immutable hashes by field name, and addresses are in their EIP-55 form.

@examples[#:eval typed-data-eval
          (car (typed-data-types permit))
          (hash-ref (typed-data-message permit) 'value)]}

@defproc[(hash-typed-data [data typed-data?]) digest/c]{
The digest that @racket[sign-typed-data] signs: the keccak-256 hash of @racketvalfont{#"\x19\x01"},
@racket[(typed-data-domain-separator data)] and the message's @racket[hash-struct].

@examples[#:eval typed-data-eval
          (bytes->hex-string (hash-typed-data permit))]}

@defproc[(typed-data-domain-separator [data typed-data?])
         (and/c bytes? (property/c bytes-length (=/c 32)))]{
The @racket[hash-struct] of the @tech{domain}, which contracts give as
@tt{DOMAIN_SEPARATOR()}.}

@defproc[(encode-type [types list?] [name symbol?]) string?]{
The declaration of the struct @racket[name] as it is hashed, followed by those of the structs it
refers to, directly or not, sorted by name.  Its keccak-256 hash is the @tt{TYPEHASH} in a
contract's source.

@examples[#:eval typed-data-eval
          (define mail-types
            '((Mail [from Person] [to Person] [contents string])
              (Person [name string] [wallet address])))
          (encode-type mail-types 'Mail)]}

@defproc[(hash-struct [types list?] [name symbol?] [value (or/c hash? list?)])
         (and/c bytes? (property/c bytes-length (=/c 32)))]{
The hash of @racket[value], a struct @racket[name].

@examples[#:eval typed-data-eval
          (define cow
            '("Cow" "0xCD2a3d9F938E13CD947Ec05AbC7FE734Df8DD826"))
          (bytes->hex-string (hash-struct mail-types 'Person cow))
          (eval:error (hash-struct mail-types 'Person (hash 'name "Cow")))]}

@defproc[(jsexpr->typed-data [j any/c]) typed-data?]{
Reads the JSON object that wallets and @tt{eth_signTypedData_v4} take, as @racket[read-json]
gives it: an object with @tt{types}, @tt{primaryType}, @tt{domain} and @tt{message}.  Raises
@racket[exn:fail:web3:typed-data] for anything else.

An integer is an exact integer, or a string of its decimal digits or of @tt{0x} and hex digits.
Bytes are @tt{0x} and two hex digits a byte, exactly as many as the type has.  A struct is an
object with every field declared and no other, or @tt{null} below the message.  Other members of
the outer object, and of a field's declaration, are ignored.

@examples[#:eval typed-data-eval
          (define j
            (hasheq
             'types (hasheq 'Vote (list (hasheq 'name "id" 'type "uint256")))
             'primaryType "Vote"
             'domain (hasheq 'name "Board" 'chainId 1)
             'message (hasheq 'id "0x2a")))
          (typed-data-message (jsexpr->typed-data j))
          (define wrong (hash-set j 'message (hasheq 'id "forty-two")))
          (eval:error (jsexpr->typed-data wrong))]}

@defproc[(typed-data->jsexpr [data typed-data?]) hash?]{
The JSON object of @racket[data], which @racket[jsexpr->typed-data] reads back as an equal value.
It always declares @racketresult[EIP712Domain].  An integer beyond 2@superscript{53} - 1 either way
is a string of decimal digits, since JavaScript's numbers would round it; bytes are lowercase hex.

@examples[#:eval typed-data-eval
          (hash-ref (typed-data->jsexpr permit) 'message)]}

@defstruct*[(exn:fail:web3:typed-data exn:fail:web3)
            ([path (listof (or/c symbol? exact-nonnegative-integer?))])]{
A declaration that is not valid, or a value that is not of its type.  @racket[path] says where: a
list that starts with @racket['types], @racket['primaryType], @racket['domain] or
@racket['message], or, from @racket[encode-type] and @racket[hash-struct], @racket['name] or
@racket['value], and goes on with field names and indices, counted from 0.  It is empty for a JSON
document that is not an object or lacks a member.  The message names the place and the type, and
shows a value only when it is a string of @tt{0x} and at most 40 hex digits.

@examples[#:eval typed-data-eval
          (define (path-of j)
            (with-handlers ([exn:fail:web3:typed-data?
                             exn:fail:web3:typed-data-path])
              (jsexpr->typed-data j)))
          (path-of wrong)]}
