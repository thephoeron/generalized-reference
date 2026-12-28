# Changelog

All notable changes to generalized-reference are recorded here. The format
follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions
follow [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [1.4.0] - 2026-12-28

`ref` and `$` now take a string for a symbol's property and for a symbol in a
package, and treat `NIL` as the empty list. Three new functions look things up
in a series and can be fused by the SERIES library. No existing exported name,
lambda list or class changes. There was no release 1.3.0.

### Added

- `series-ref`, `series-ref-all` and `series-ref-if` look up an index, a list
  or vector of indices, and a predicate in a series. They answer as `ref` does,
  but SERIES can fuse them into the expression around them, which it can't do
  with `ref`. On ABCL they aren't fused, because its compiler breaks the part
  of SERIES that they need.
- A package takes a string: `($ (find-package :cl) "CAR" :function)`. It finds
  any symbol accessible in the package, internal and inherited ones included,
  by its exact name, answers `:NOT-FOUND` for a name the package doesn't have,
  and interns nothing. `(setf ($ package "NAME" :value) ...)` follows from it.
- A user manual in `docs/`, with an API reference.
- A docstring for every package, class, slot, function, macro, method and
  variable that lacked one, in the library and its tests. Slot accessors are
  documented by their slots.

### Fixed

- A string key on a symbol signalled an error, though the README promised
  properties by name. It now reads and sets the property under the keyword of
  that name; setting makes the keyword if it doesn't exist.
- `NIL` as a container was taken for the symbol. `(setf (%ref nil :key) 1)`
  wrote on `NIL`'s own property list, and references below a missing key, such
  as `($ '(:a 1) :missing :key)`, then read it. It now signals an error, as it
  does for any other list without the key. `(setf (ref ...))` was not affected.
- In a property list holding both `:a` and `a`, reading by `a` passed over the
  keyword when its value was `NIL`, but setting didn't, so a `NIL` set by `a`
  read back as the other value. Reading now takes the keyword whenever the
  list has it.
- A symbol with no home package signalled an error when looked up in a package
  where it is accessible. Its `:package` and `:package-name` now answer `NIL`,
  and its other parts answer as usual. Its parts can't be set, and the error
  says why.
- Looking up an index, or a list or vector of indices, in an endless series
  never returned. It now ends by the largest index.
- The README said that association lists don't support lookup by keyword. A
  keyword finds a pair stored under that keyword.
- The docstrings were checked against the code. Those of `ref`, `$` and `%ref`
  now say what a key may be, what a missing one answers, and that `ref` and
  `$` are SETF-able; several internal ones left out an error, a `NIL` answer
  or a limit.

### Changed

These calls answer differently as a result:

- `($ symbol "NAME")` and `(setf ($ symbol "NAME") value)` no longer signal an
  error.
- `($ package "NAME")` no longer signals an error, or, on SBCL, answers
  `:NOT-SERIES-ELEMENTS`.
- `($ table :missing "KEY")` answers `NIL` in place of an error, as
  `($ table :missing :key)` already did.
- `($ nil :key)` always answers `NIL`. The property list of the symbol `NIL`
  can still be read through its package.
- `($ '(:a nil a 7) 'a)` answers `NIL`, not 7.
- `($ package symbol)` no longer signals an error for a symbol with no home
  package.
- `($ series index)` and `($ series indices)` answer for an endless series.
- A package that uses this one and has its own symbol `series-ref`,
  `series-ref-all` or `series-ref-if` has to shadow it.
- A program that defined its own methods on `%ref` for a symbol or a package
  and a string, or for `null`, replaces the library's.

## [1.2.0] - 2026-12-15

generalized-reference now depends only on closer-mop, alexandria and series,
so it loads on more Lisps. Every lookup and every SETF answers as it did in
1.1.0.

### Removed

- The dependencies serapeum, trivial-types and split-sequence; bordeaux-threads,
  which serapeum brought in, no longer loads either. Code that uses serapeum
  (such as its `dict`) and relied on generalized-reference to load it must now
  load serapeum itself.

### Changed

- The list tests that came from trivial-types (`proper-list-p`,
  `property-list-p` and the `property-list` type) are now defined inside
  generalized-reference, unexported, and answer as before. Vectors are read
  with `aref` in place of serapeum's `vref`.
- CI runs on CLISP and CMUCL again, now that their dependency failures (#5,
  #6) are gone. The test `package-symbol-cells` no longer assumes that every
  external COMMON-LISP symbol has COMMON-LISP as its home package, which is
  false on CLISP ([#9][]).
- The README's hash table example builds its table with `make-hash-table`.

### Known issues

- Clasp stays out of CI: series does not compile on the Clasp 3.0.1 nightly
  ([#10][]).

[#9]: https://github.com/thephoeron/generalized-reference/issues/9
[#10]: https://github.com/thephoeron/generalized-reference/issues/10

## [1.1.0] - 2026-12-15

`ref` and `$` are now SETF-able ([#1][]). Every lookup answers as it did in
1.0.4; the additions below only give meaning to forms that were errors before.

### Added

- `(setf (ref ...))` and `(setf ($ ...))` change the place the same references
  read, and answer the new value.
- A key missing from a p-list or a-list is added at the front, as
  `(setf getf)` adds one, and the grown list is stored back into the place that
  held it, so an empty list grows and a missing p-list or a-list level in the
  middle of a chain becomes a new p-list. Adding needs the first argument to be
  a place; with any other form it signals an error.
- A missing key given as a string becomes a keyword in a p-list and a symbol in
  `*PACKAGE*` in an a-list, on writes only. Reads still intern nothing.
- Hash tables add missing keys; vectors and arrays are set by index.
- CLOS slots are set through a `(setf name)` generic function that has a
  method for the object, and with `(setf slot-value)` otherwise.
- Symbol p-lists are set under the keyword of the name.
- Through a package's pseudosymbol, `:value`, `:function` and p-list
  properties set the real symbol; `:name`, `:package` and `:package-name`
  signal an error.
- Series, structures, plain lists, and a level below one that answered
  `:NOT-FOUND` or `:NOT-BOUND` signal an error and change nothing.
- The generic function `(setf %ref)`, to specialize for your own types.
- Fifteen tests in a new `setf-places` suite, and eleven SETF breaks in
  `t/tools/deliberate-breaks.lisp`, each caught by those tests.

### Changed

- `t/tools/coverage.lisp` recompiles the tests under coverage, so the SETF
  expander's work at compile time is counted.

[#1]: https://github.com/thephoeron/generalized-reference/issues/1

## [1.0.4] - 2026-12-15

Every change below turns an error, or a wrong lookup, into the answer the
README describes; lookups that worked in 1.0.3 answer as before.

### Fixed

- A proper list whose elements are not all conses was taken for an a-list,
  because `trivial-types:association-list` ignores its element type, so
  `(ref '(x y z) 'y)` signalled `TYPE-ERROR`. Such lists are now searched by
  element and answer the tail from the match, as the plain-list branch always
  meant to.
- A plain-list lookup that found nothing signalled an error instead of
  answering `NIL`.
- Referencing a symbol in a package signalled `UNBOUND-VARIABLE` or
  `UNDEFINED-FUNCTION` when the symbol had no value or no function; the
  pseudosymbol now holds `:NOT-BOUND` for that cell. A symbol the package does
  not have answers `:NOT-FOUND` instead of signalling.
- A CLOS slot with no accessor of the same name signalled
  `UNDEFINED-FUNCTION`, and an unrelated function or macro sharing the slot's
  name was called. The slot is now read through a one-argument generic
  function only when it has a method for the object, and with `SLOT-VALUE`
  otherwise.
- A slot named by a string was interned in `*PACKAGE*`, so slots of classes
  defined in other packages were never found. The name is now matched against
  the object's own slots.
- A series referenced by an integer index signalled `TYPE-ERROR`.
- Lookups by string or by a symbol with no keyword of the same name interned
  new symbols in `*PACKAGE*` and `KEYWORD`. Lookups now intern nothing.

### Added

- A test suite on [cl-falsify](https://github.com/thephoeron/cl-falsify): 39
  tests, every exported symbol covered, 100% of branches reached on SBCL
  (`sb-cover`). Run it with `(asdf:test-system "generalized-reference")`.
- GitHub Actions CI on SBCL, Clozure CL, ECL and ABCL. Clasp, CLISP and CMUCL
  are left out until serapeum and bordeaux-threads load there (#4, #5, #6).

### Changed

- The README now lists only what `ref` supports: places are not SETF-able,
  and pathnames, structs by slot key and lists by index are not supported yet.

## [1.0.3] - 2022-07-02

- Earlier history is in the Git log.
