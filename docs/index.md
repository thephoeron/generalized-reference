# GENERALIZED-REFERENCE User Manual

GENERALIZED-REFERENCE reads and sets places inside nested data with one
operator. Give `ref`, or its shorthand `$`, a container and the keys that
lead down to a place, whatever each level is made of:

```lisp
(defparameter *config*
  (list :name "demo"
        :servers (vector (list :host "alpha" :port 8080)
                         (list :host "beta" :port 8081))))
;; => *CONFIG*
($ *config* :servers 1 :host)
;; => "beta"
(setf ($ *config* :servers 1 :port) 9090)
;; => 9090
($ *config* :servers 1)
;; => (:HOST "beta" :PORT 9090)
```

It suits data that arrives already nested, such as data imported from
another language or format, where property lists, vectors, hash tables and
objects end up inside each other.

| Page | Covers |
|---|---|
| [Usage Guide](usage.md) | How a reference is followed, how keys are named, what a missing key answers, paths kept as data, and support for your own types |
| [Containers](containers.md) | What each kind of container takes as a key, and what it answers |
| [Setting Places](setting-places.md) | `setf` with `ref` and `$`: what changes in place, what grows, and what can't be set |
| [API Reference](api-reference.md) | An entry for each of the seven exported names, with tested examples |

## Installing

GENERALIZED-REFERENCE is in [Quicklisp](https://www.quicklisp.org/beta/):

```lisp
(ql:quickload "generalized-reference")
```

Quicklisp's dist of 2026-12-26 ships version 1.2.0. This manual describes
version 1.4.0, which adds string keys for symbols and packages, treats `nil` as
the empty list, and adds series lookups that the SERIES library can fuse. Until
a Quicklisp dist has it, clone the
[repository](https://github.com/thephoeron/generalized-reference) into
`~/quicklisp/local-projects/`, and the same form loads your copy.

The library depends on closer-mop, alexandria and
[series](https://quickdocs.org/series), which Quicklisp loads with it.

The package is `generalized-reference`, with the nicknames `gen-ref`,
`genref` and `gref`. It exports only `ref`, `$`, `%ref`, `series-p`,
`series-ref`, `series-ref-all` and `series-ref-if`, so a package can use it
whole:

```lisp
(defpackage #:genref-user
  (:use #:cl #:generalized-reference))
(in-package #:genref-user)
```

Conventions used on every page:

- `;; =>` gives the values of the form above it, separated by commas, and
  `;; signals` gives a type of the condition that form signals. A definition
  whose value doesn't matter has neither.
- Each page's examples run in order in a fresh image, in the package
  `genref-user` above, and give what is shown on SBCL 2.6.11. The README
  lists [the other Lisps](https://github.com/thephoeron/generalized-reference#platform-support)
  that the test suite runs on.
- Data that an example changes is made with functions such as `list` and
  `vector`, never quoted, because the consequences of modifying a
  [literal object](https://www.lispworks.com/documentation/HyperSpec/Body/03_ga.htm)
  are undefined.

## Authors

GENERALIZED-REFERENCE was created by
["the Phoeron" Colin J.E. Lupton](https://github.com/thephoeron), who
maintains it. This manual was written by Claude (Anthropic), under his
orchestration.

---

Copyright &copy; 2022&ndash;2026, "the Phoeron" Colin J.E. Lupton. Released under the MIT License; see [`LICENSE`](https://github.com/thephoeron/generalized-reference/blob/main/LICENSE).

Back to [//thephoeron.github.io/](https://thephoeron.github.io/)
