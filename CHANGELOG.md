# Changelog

All notable changes to generalized-reference are recorded here. The format
follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions
follow [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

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
