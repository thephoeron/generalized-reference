# GENERALIZED-REFERENCE

[![Quicklisp](https://quickdocs.org/badge/generalized-reference.svg)](https://quickdocs.org/generalized-reference)
[![CI](https://github.com/thephoeron/generalized-reference/actions/workflows/ci.yml/badge.svg)](https://github.com/thephoeron/generalized-reference/actions/workflows/ci.yml)
[![MIT License](https://img.shields.io/badge/license-MIT-blue.svg)](./LICENSE)

Generalized reference over structured data by pairwise reduction of arbitrary
place identifiers for Common Lisp.

## About

The interface is simple and minimalist by design, primarily intended for
streamlined work with hierarchical data, such as that imported automatically
from another language or format that may not follow Lisp style conventions and
best-practices. Support is also included for the SERIES library because I happen
to use it a lot.

Inspired by, and an alternative to, the [ACCESS][] library, and [SERAPEUM][]'s
`vref` and `href` forms.

[ACCESS]: https://github.com/sharplispers/access
[SERAPEUM]: https://github.com/ruricolist/serapeum

## Installing

`GENERALIZED-REFERENCE` is in [Quicklisp](https://www.quicklisp.org/beta/):

```lisp
(ql:quickload "generalized-reference")
```

For changes made since Quicklisp's last release, add
[Ultralisp](https://ultralisp.org/), which follows this repository, to
Quicklisp:

```lisp
(ql-dist:install-dist "http://dist.ultralisp.org/" :prompt nil)
```

In a new session, the same `ql:quickload` loads the latest version. Quicklisp
then takes any other library that Ultralisp has from there too. If you would
rather not, clone this repository into `~/quicklisp/local-projects/`, and the
same form loads your copy instead.

## Usage

Reference a place by the sequence of place identifiers in descending order,
using the `ref` function or the `$` convenience macro. Both read places, and
both can be used with `setf` to change them: see [Setting Places](#setting-places).

Support is included for the following types:

- symbols in a package, by symbol or name: `ref` answers a pseudosymbol whose
  `:name`, `:package`, `:package-name`, `:value`, `:function` and p-list
  properties can be referenced in turn (dynamic values only; a lexical binding
  has no symbol value to read)
- symbol p-list values, by symbol or name, looked up under the keyword of that
  name
- CLOS objects and slot values, by slot name as symbol or string, with or
  without accessor functions
- hash-tables by key
- p-lists by key
- a-lists by key
- other proper lists by element: `ref` answers the tail of the list that
  starts at the first matching element
- vectors by index
- arrays by indices
- series objects by selection, index, range, or function-key. SERIES can't
  fuse a call to `ref`, but it can fuse `series-ref`, `series-ref-all` and
  `series-ref-if`, which look up an index, a list or vector of indices, and a
  predicate: see [Lookups That Fuse][]

[Lookups That Fuse]: https://thephoeron.github.io/generalized-reference/containers.html#lookups-that-fuse

Pathname components, structs by slot key and proper lists by index are not
supported yet.

When a symbol or string names nothing, `ref` interns nothing: it answers
`NIL` (or `:NOT-FOUND` for a package or hash table) instead. As a container,
`NIL` is the empty list, never the symbol.

To extend for your custom data types, specialize the generic function `%ref`,
and `(setf %ref)` to make them SETF-able.

## User Manual

The [GENERALIZED-REFERENCE User Manual](https://thephoeron.github.io/generalized-reference/)
covers each kind of container, setting places, and support for your own types,
and has an [API reference](https://thephoeron.github.io/generalized-reference/api-reference.html)
with an entry for each of the four exported names. Its sources are in
[`docs/`](docs/index.md).

## Examples

In your favourite REPL:

```lisp
(ql:quickload :generalized-reference)

(use-package :generalized-reference)
```

### Association Lists

Association Lists allow lookups by quoted-symbol or name-string. Note that the
name-string is case-sensitive, and names a symbol only where that symbol is
accessible in the current package (`*PACKAGE*`): the lookups below are made
with `*PACKAGE*` set to the package that read `*ALIST*`.

A keyword finds only a pair stored under that same keyword: unlike in a
Property List, `:a` doesn't stand for `a`.

```lisp
(defparameter *alist* '((a . 1) (b . 2) (c . 3)))

($ *alist* 'a)
=> 1

($ *alist* "A")
=> 1

($ *alist* :a)
=> NIL

($ *alist* "a")
=> NIL
```

### Property Lists

Property Lists allow lookups by keyword-symbol, quoted-symbol, or name-string.
Note that the name-string is case-sensitive.

```lisp
(defparameter *plist* '(:a 1 :b 2 :c 3))

($ *plist* :a)
=> 1

($ *plist* 'a)
=> 1

($ *plist* "A")
=> 1

($ *plist* "a")
=> NIL
```

### Hash Tables

Hash Tables currently support lookup by their internal hash-key. To allow lookup
for string-based hash-keys, remember to set the equality test to `equal` when
defining the hash table.

When a hash-key isn't found in a hash table, `ref` returns the keyword symbol
`:NOT-FOUND`, while returning `NIL` means the hash-key is present in the table
but has its value set to `NIL`.

The table in this example uses `equal` comparison for hash-key lookups, so the
string key `"D"` can be found.

```lisp
(defparameter *hash* (make-hash-table :test 'equal))

(setf (gethash :a *hash*) 1
      (gethash :b *hash*) 2
      (gethash :c *hash*) 3
      (gethash "D" *hash*) 4)

($ *hash* :a)
=> 1

($ *hash* "D")
=> 4

($ *hash* :d)
=> :NOT-FOUND
```

### Vectors

Vectors allow lookup by index.

```lisp
(defparameter *vector* (vector 1 2 3 4))

($ *vector* 0)
=> 1
```

### Arrays

Arrays allow lookup by a list of indices.

```lisp
(defparameter *array* (make-array '(2 2) :initial-contents '((1 2) (3 4))))

($ *array* '(0 0))
=> 1

($ *array* '(1 1))
=> 4
```

## Setting Places

`(setf (ref ...))` and `(setf ($ ...))` change the place that the same
references read, and answer the new value:

- An existing key, element, slot or property is changed in place.
- A key missing from a p-list or a-list is added at the front, as
  `(setf getf)` adds one, and the grown list is stored back into whatever held
  it: a variable, another list, a hash table or a slot. So even an empty list
  grows, and a missing p-list or a-list level in the middle of a chain becomes
  a new p-list.
- A missing key given as a string becomes a keyword in a p-list, and a symbol
  in `*PACKAGE*` in an a-list. Only writes make symbols; reading still interns
  nothing. A missing key given as a symbol goes in as given.
- Hash tables add missing keys; vectors and arrays are set by index, as with
  `aref`.
- A CLOS slot is set through a `(setf name)` generic function when one has a
  method for the object, and with `(setf slot-value)` otherwise.
- A symbol's p-list is set under the keyword of the name, which is made if it
  doesn't exist.
- Through a package's pseudosymbol, `:value`, `:function` and p-list
  properties set the real symbol. `:name`, `:package` and `:package-name`
  can't be set.

A key can only be added when the first argument is itself a place, such as a
variable or an accessor form, because adding makes a new list that has to be
stored somewhere. Changing an existing key works either way.

Series, structures and plain lists can't be set through `ref`, and neither can
a level below one that answered `:NOT-FOUND` or `:NOT-BOUND`: each signals an
error and changes nothing.

```lisp
(defparameter *config* (list :name "demo"))

(setf ($ *config* :name) "live")
=> "live"

(setf ($ *config* :port) 8080)
*config*
=> (:PORT 8080 :NAME "live")

(setf ($ *config* :db :host) "localhost")
*config*
=> (:DB (:HOST "localhost") :PORT 8080 :NAME "live")

(setf ($ *config* "USER") "admin")
*config*
=> (:USER "admin" :DB (:HOST "localhost") :PORT 8080 :NAME "live")
```

To make your own data types SETF-able, specialize the generic function
`(setf %ref)`, which takes the new value, the object and the place identifier,
and answers the new value.

## Running the Tests

The tests use [cl-falsify][], which `ql:quickload` fetches with them.
Load the library first, because Quicklisp's index doesn't list its test system:

```lisp
(ql:quickload "generalized-reference")
(ql:quickload "generalized-reference/test")
(asdf:test-system "generalized-reference")
```

Each test states the prediction it could falsify and records its seed, so any
failure can be replayed. Passing results mean the predictions survived the
trials run: they are corroborated, not proven.

[cl-falsify]: https://github.com/thephoeron/cl-falsify

## Platform Support

CI runs the test suite on GitHub Actions for every push and pull request that
changes Lisp code, a system definition or the CI itself, on Ubuntu 24.04
(x86-64), with each Lisp installed from its most recent binary release:

| Implementation | Version | Result |
|----------------|---------|--------|
| SBCL | 2.6.11 (sbcl.org binary release) | passes: 69 tests, 6079 trials |
| Clozure CL | 1.14 (binary release) | passes: 69 tests, 6079 trials |
| ECL | 21.2.1 (Ubuntu's package; ECL publishes no Linux binaries) | passes: 69 tests, 6079 trials |
| ABCL | 1.9.2 (abcl.org binary release, on OpenJDK 17.0.21.1) | passes: 69 tests, 6079 trials |
| CLISP | 2.49.93+ (Ubuntu's package 1:2.49.20210628.gitde01f0f-3.1build3) | passes: 69 tests, 6079 trials |
| CMUCL | 21f (common-lisp.net binary release) | passes: 69 tests, 6079 trials |

Clasp is not in CI for now: the dependency series does not compile on the
Clasp 3.0.1 nightly ([#10][]).

[#10]: https://github.com/thephoeron/generalized-reference/issues/10

Only SBCL's result decides whether a CI run passes; each of the others shows
its own pass or fail. GCL is not tested, because Quicklisp does not support it.

Locally, 1.4.0 passes all tests on SBCL 2.6.11, ECL 21.2.1, CLISP 2.49.93+ and
ABCL 1.9.2 (x86-64 Linux). It has not been run on LispWorks. On ABCL,
`series-ref`, `series-ref-all` and `series-ref-if` give the same answers but
aren't fused, because its compiler breaks the part of SERIES that they need.

Release 1.0.3 was also reported to build on macOS with LispWorks 8.0.1,
Allegro CL 10.1, Clozure CL 1.12.1, GNU CLISP 2.49.92 and ABCL 1.9.0, and not to
build on CLASP CL 1.0.0; these have not been rechecked since.

## About this release

Releases 1.0.4 (bug fixes, the cl-falsify test suite and CI), 1.1.0 (SETF
of `ref` and `$`), 1.2.0 (fewer dependencies, more Lisps in CI) and 1.4.0
(string keys for symbols and packages, series lookups that SERIES can fuse, and
the user manual) were written by Claude (Anthropic's AI model), orchestrated by
"the Phoeron" Colin J.E. Lupton, who maintains the library. See
[CHANGELOG.md](./CHANGELOG.md).

## License

Copyright &copy; 2022--2026, "the Phoeron" Colin J.E. Lupton

Released under the MIT License. See [generalized-reference/LICENSE](./LICENSE)
for more information.
