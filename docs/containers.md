# Containers

What `ref` and `$` answer for each kind of container. How a chain of keys is
followed, and what a missing key does to the rest of it, is in the
[Usage Guide](usage.md); how each container is changed is in
[Setting Places](setting-places.md).

| Section | Keys, or what it covers |
|---|---|
| [Which Kind of List](#which-kind-of-list) | How `ref` tells the three kinds of list apart |
| [Property Lists](#property-lists) | symbol, string |
| [Association Lists](#association-lists) | symbol, string |
| [Other Lists](#other-lists) | symbol, string |
| [Hash Tables](#hash-tables) | any object |
| [Vectors and Arrays](#vectors-and-arrays) | integer, sequence of integers |
| [CLOS Objects](#clos-objects) | symbol, string |
| [Symbols](#symbols) | symbol, string |
| [Packages](#packages) | symbol, string |
| [Series](#series) | integer, sequence of integers, series, function |
| [What Isn't Supported](#what-isnt-supported) | Structures by slot, lists by index, pathnames, string and integer keys in association lists |

The examples run in order in the package `genref-user` of the
[front page](index.md), and give what is shown on SBCL 2.6.11.

---

## Which Kind of List

A list has no type of its own to say how it is meant, so `ref` goes by its
shape, in this order:

1. **Property list:** a proper list of an even number of elements, with a
   symbol in every key position. The empty list counts as one.
2. **Association list:** a proper list whose every element is a cons.
3. **Any other proper list** is searched by element.

A short list of symbols can therefore be taken for a property list, when it
has an even number of them:

```lisp
($ '(x y z) 'y)
;; => (Y Z)
($ '(x y) 'y)
;; => NIL
```

`nil` as a container is always the empty list, never the symbol, so any symbol
or string looked up in it answers `nil`.

## Property Lists

A key is a symbol or a string. The keyword of that name is looked for first,
so `:a`, `a` and `"A"` all find a value stored under `:a`:

```lisp
(defparameter *plist* '(:a 1 :b 2 c 3))
;; => *PLIST*
($ *plist* :a)
;; => 1
($ *plist* 'a)
;; => 1
($ *plist* "A")
;; => 1
```

If the list has no such keyword, a symbol is then looked for as it is. A
keyword or a string finds only keywords:

```lisp
($ *plist* 'c)
;; => 3
($ *plist* :c)
;; => NIL
($ *plist* "C")
;; => NIL
```

A keyword that is there answers even when its value is `nil`, and another
symbol of the same name is passed over:

```lisp
($ '(:a nil a 7) 'a)
;; => NIL
```

A missing key answers `nil`.

## Association Lists

A symbol finds the pair with that same symbol, compared with `eql`, and
answers the pair's `cdr`. Unlike in a property list, a keyword and another
symbol of the same name are different keys:

```lisp
(defparameter *alist* '((a . 1) (b . 2) (:c . 3)))
;; => *ALIST*
($ *alist* 'a)
;; => 1
($ *alist* :a)
;; => NIL
($ *alist* :c)
;; => 3
```

A string finds the symbol of that name in the current package, `*package*`,
so in `genref-user` it doesn't find a keyword, and in another package it may
not find `a`:

```lisp
($ *alist* "A")
;; => 1
($ *alist* "C")
;; => NIL
(let ((*package* (find-package "KEYWORD")))
  (list ($ *alist* "A") ($ *alist* "C")))
;; => (NIL 3)
```

Since the answer is the `cdr`, a pair written as a list answers the rest of
that list:

```lisp
($ '((a 1 2) (b 3 4)) 'b)
;; => (3 4)
```

A missing key answers `nil`. Pairs whose keys are strings or numbers can't
be found; see [What Isn't Supported](#what-isnt-supported).

## Other Lists

In a proper list that is neither of the above, `ref` looks for the first
element that matches the key, and answers the tail of the list from there,
or `nil`:

```lisp
($ '(1 b 2 c) 'b)
;; => (B 2 C)
($ '(1 b 2 c) 'd)
;; => NIL
```

A symbol matches the same symbol. A string matches a symbol, a string or a
character of that name, without regard to case:

```lisp
($ '(1 "Two" three) "two")
;; => ("Two" THREE)
($ '(1 "Two" three) "Three")
;; => (THREE)
```

Lists have to be proper: a dotted list may signal an error, and a circular
one never answers, because `ref` walks the whole list to find its shape.

## Hash Tables

The key is any object, looked up as `gethash` does, so the table's test
decides what matches. For string keys, make the table with the test `equal`
or `equalp`:

```lisp
(defparameter *table* (make-hash-table :test 'equal))
;; => *TABLE*
(setf (gethash "D" *table*) 4
      (gethash :e *table*) nil)
;; => NIL
($ *table* "D")
;; => 4
```

A missing key answers `:not-found`, so `nil` always means a key whose value
is `nil`:

```lisp
($ *table* :e)
;; => NIL
($ *table* :d)
;; => :NOT-FOUND
```

## Vectors and Arrays

A vector takes an index. Strings and bit vectors are vectors too:

```lisp
($ (vector 10 20 30) 2)
;; => 30
($ "abc" 0)
;; => #\a
```

An array of any other rank takes its indices together, as one list or
vector, and not as separate keys:

```lisp
(defparameter *grid* (make-array '(2 2) :initial-contents '((1 2) (3 4))))
;; => *GRID*
($ *grid* '(1 0))
;; => 3
($ *grid* #(1 1))
;; => 4
($ *grid* 1 0)
;; signals error
```

An index out of range is passed on to `aref`. For a vector, that signals an
error on every Lisp in the library's CI, though the standard's
[entry for `aref`](https://www.lispworks.com/documentation/HyperSpec/Body/f_aref.htm)
doesn't promise one.

## CLOS Objects

An instance of a class made with `defclass` takes the name of a slot, as a
symbol or a string:

```lisp
(defclass server ()
  ((host :initarg :host :accessor host)
   (port :initarg :port)
   (owner)))

(defparameter *server* (make-instance 'server :host "alpha" :port 8080))
;; => *SERVER*
($ *server* 'host)
;; => "alpha"
($ *server* 'port)
;; => 8080
($ *server* "PORT")
;; => 8080
```

- **As a symbol,** the key must be the slot's own name, so from another
  package write it with its package prefix. A keyword doesn't stand for it.
- **As a string,** the key finds the slot whatever the current package is.

If there is a generic function of one argument with the slot's name, and it
has a method for the object, as `host` has, `ref` calls it, so methods you
add to an accessor are run. If that returns `nil`, or there is no such
function, the answer is the slot's value.

An unbound slot answers `:not-bound`, and a name that isn't a slot signals
an error:

```lisp
($ *server* 'owner)
;; => :NOT-BOUND
($ *server* :host)
;; signals error
($ *server* "host")
;; signals error
```

## Symbols

A symbol answers from its property list. The key is a symbol or a string, and
the property looked for is always the keyword of that name:

```lisp
(setf (get 'widget :colour) :red
      (get 'widget 'size) 3)
;; => 3
($ 'widget :colour)
;; => :RED
($ 'widget 'colour)
;; => :RED
($ 'widget "COLOUR")
;; => :RED
```

So a property stored under a symbol that isn't a keyword isn't found this
way, though it is through the symbol's [package](#packages):

```lisp
($ 'widget 'size)
;; => NIL
```

A missing property answers `nil`.

## Packages

A package takes a symbol or a string, looks for a symbol of that name in the
package, and answers an object that stands for it, called a *pseudosymbol*
here. The next key asks for one part of it:

| Key | Answers |
|---|---|
| `:name` | the symbol's name |
| `:package` | its home package, or `nil` if it has none |
| `:package-name` | the name of its home package, or `nil` if it has none |
| `:value` | its value as a variable, or `:not-bound` |
| `:function` | its global function definition, or `:not-bound` |
| any other symbol | the value of that property on its property list, or `nil` |

```lisp
(defparameter *limit* 10)
;; => *LIMIT*
(defparameter *here* (find-package "GENREF-USER"))
;; => *HERE*
($ *here* '*limit* :value)
;; => 10
($ *here* '*limit* :function)
;; => :NOT-BOUND
($ *here* '*limit* :package-name)
;; => "GENREF-USER"
($ *here* 'widget 'size)
;; => 3
($ *here* 'widget :colour)
;; => :RED
```

The first five are recognized by name, so `value` does as well as `:value`.
A string can stand for any key in the table, and then always names a keyword:
`"VALUE"` for `:value`, or `"COLOUR"` for the property `:colour`.

Only the name of the first key counts, so any package's symbol will do, or a
string with the name's exact case. It finds every symbol accessible in the
package: its own, exported or not, and those it inherits. If there is none of
that name, the answer is `:not-found`, and nothing is interned:

```lisp
($ *here* :*limit* :value)
;; => 10
($ *here* "*LIMIT*" :value)
;; => 10
($ *here* "CAR" :package-name)
;; => "COMMON-LISP"
($ *here* "*limit*")
;; => :NOT-FOUND
```

The container has to be the package itself, from `find-package`; the name of
a package is only a symbol or a string to `ref`. The value is the symbol's
global or dynamic value, never that of a lexical variable. A pseudosymbol
that you keep holds the value and function from when you asked for it, and
doesn't follow later changes to the symbol.

## Series

A series from the [SERIES](https://quickdocs.org/series) library answers
another series, made of the elements the key chooses:

| Key | Chooses |
|---|---|
| integer | the element at that index |
| list or vector of integers | the elements at those indices |
| series of integers | the same, so a range can come from `series:scan-range` |
| function | the elements for which it returns true |

```lisp
(defparameter *letters* (series:scan '(a b c d)))
;; => *LETTERS*
(ref *letters* 1)
;; => #Z(B)
(ref *letters* '(0 2))
;; => #Z(A C)
(ref *letters* (series:scan-range :from 1 :upto 2))
;; => #Z(B C)
(ref (series:scan '(1 2 3 4)) #'evenp)
;; => #Z(2 4)
```

- **The answer is always a series,** even for one index. Collect it to get at
  the elements.
- **Give indices in increasing order.** An index that is negative, or isn't
  larger than the one before it, ends the lookup, so `'(2 0 3)` chooses only
  the third element. An index past the end chooses nothing.
- **A predicate is a function object,** such as `#'evenp`, not the symbol
  `evenp`.
- **An endless series is fine** with an integer, or a list or vector of
  them: the lookup ends by the largest index. With a function or a series of
  integers it goes on for as long as the series does.

```lisp
(ref *letters* '(2 0 3))
;; => #Z(C)
(series:collect (ref *letters* 1))
;; => (B)
(series:collect (ref (series:scan-range :from 10) '(0 5)))
;; => (10 15)
```

### Lookups That Fuse

SERIES fuses a series expression: it turns a chain of its functions into a
single loop, which makes no series in between. It decides that when it
expands the code, from the functions it recognizes, and `ref` isn't one of
them, because `ref` finds out what its container is only when it runs. **A
series passed through `ref` is never fused** with the expression around it.
The answer is right all the same, but SERIES warns when it compiles the
form, and the lookup takes more time and memory.

Three functions do the same lookups and can be fused:

| Function | Same answer as |
|---|---|
| [`series-ref`](api-reference.md#entry-series-ref) | `ref` with an integer |
| [`series-ref-all`](api-reference.md#entry-series-ref-all) | `ref` with a list or vector of integers |
| [`series-ref-if`](api-reference.md#entry-series-ref-if) | `ref` with a function |

```lisp
(series:collect (series-ref (series:scan-range :from 10) 5))
;; => (15)
(series:collect-sum
 (series-ref-if (series:scan-range :from 1 :upto 1000) #'evenp))
;; => 250500
```

- **A series held in a variable** is fused only if the variable is bound with
  SERIES's own `let`, which its package doesn't export. The standard `let`
  gives the same answer, unfused.
- **There is none for a series of integers.** Use `ref`, or `series-ref-all`
  with a list.
- **Called through `funcall` or `apply`,** they answer the same, unfused.
- **On ABCL they aren't fused.** Its compiler breaks the part of SERIES that
  they need, in 1.9.0 and 1.9.2 at least, so there they are ordinary
  functions with the same answers.

```lisp
(series::let ((numbers (series:scan-range :from 0 :upto 9)))
  (series:collect (series-ref-all numbers '(2 3 5 7))))
;; => (2 3 5 7)
```

### Telling a Series Apart

`series-p` tells a series from any other object:

```lisp
(series-p *letters*)
;; => T
```

## What Isn't Supported

- **Structures by slot name.** Use your own method, as in
  [Supporting Your Own Types](usage.md#supporting-your-own-types). A structure
  given an integer, a sequence, a function or another structure as its key
  answers one of `:not-series-element`, `:not-series-elements`,
  `:not-series-choice` and `:not-series-object`, because series are
  structures and share those methods. A string is a sequence, so a string
  key answers `:not-series-elements`.
- **Lists by index.** `($ list 0)` signals an error; use `nth`.
- **Association lists with string or number keys.** A string always stands
  for a symbol, so `(("host" . 1))` answers `nil` for `"host"`, and an integer
  signals an error. A hash table with the test `equal` takes such keys.
- **Pathnames.**

```lisp
($ '(1 2 3) 0)
;; signals error
($ '(("host" . 1)) "host")
;; => NIL
```

---

Copyright &copy; 2022&ndash;2026, "the Phoeron" Colin J.E. Lupton. Released under the MIT License.

Back to the [GENERALIZED-REFERENCE User Manual](index.md)
