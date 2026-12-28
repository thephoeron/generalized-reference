# Usage Guide

| Section | Covers |
|---|---|
| [Following a Reference](#following-a-reference) | How `ref` and `$` walk down through nested data |
| [Naming Keys](#naming-keys) | Symbols, strings and integers as keys, and when case and package matter |
| [When Nothing Is There](#when-nothing-is-there) | What a missing key answers, and what the rest of the reference then does |
| [Paths as Data](#paths-as-data) | Keeping a sequence of keys in a list |
| [Supporting Your Own Types](#supporting-your-own-types) | Methods on `%ref` and `(setf %ref)` |

The examples run in order in the package `genref-user` of the
[front page](index.md), and give what is shown on SBCL 2.6.11.

---

## Following a Reference

The first argument to `ref` is a container, and each argument after it is a
key. `ref` looks the first key up in the container, the second key up in the
answer, and so on, and returns the last answer:

```lisp
(defparameter *library*
  (list :name "City Library"
        :shelves (vector (list :topic "Lisp" :books (list :count 12))
                         (list :topic "Logic" :books (list :count 7)))))
;; => *LIBRARY*
(ref *library* :shelves 0 :books :count)
;; => 12
```

That is `reduce` over the arguments with the generic function `%ref`, which
takes one container and one key, so the call above means the same as this
one:

```lisp
(%ref (%ref (%ref (%ref *library* :shelves) 0) :books) :count)
;; => 12
```

The levels don't have to be alike. Each one is looked up by the rules for
what it is, which [Containers](containers.md) gives one by one.

`$` is a macro that expands to `ref` with the same arguments:

```lisp
(macroexpand-1 '($ *library* :shelves 0))
;; => (REF *LIBRARY* :SHELVES 0), T
($ *library* :shelves 1 :topic)
;; => "Logic"
```

Both also work with `setf`; see [Setting Places](setting-places.md).

## Naming Keys

What a key may be depends on the container:

| Container | Keys |
|---|---|
| Property list | symbol, string |
| Association list | symbol, string |
| Any other proper list | symbol, string |
| Hash table | any object |
| Vector | integer, or a sequence of one integer |
| Array | sequence of integers |
| CLOS object | symbol, string |
| Symbol | symbol, string |
| Package | symbol, string |
| Series | integer, sequence of integers, series, function |

**Strings are matched with their case.** The reader upcases symbol names by
default, so the string for `:topic` is `"TOPIC"`:

```lisp
($ *library* "NAME")
;; => "City Library"
($ *library* "name")
;; => NIL
```

The one exception is a list that is neither a property list nor an
association list, where a string is matched without its case.

**Some lookups depend on the current package.** A string names a key of an
association list only if `*package*` has a symbol of that name. A string
that names a slot is looked for in `*package*` first, and then among the
object's own slots by name alone, so slots are found from any package.

**Reading never makes a symbol.** When a string names no existing symbol,
the lookup answers that nothing is there, and interns nothing.

## When Nothing Is There

A missing key doesn't answer the same thing everywhere:

| Container | A missing key answers |
|---|---|
| Property list, association list, other proper list, symbol | `nil` |
| Hash table, package | `:not-found` |
| CLOS object | `:not-bound` for an unbound slot; signals an error for no such slot |
| Vector, array | whatever `aref` does with an index out of range: normally an error |
| Series | a series without that element |

```lisp
(defparameter *stock* (make-hash-table))
;; => *STOCK*
(setf (gethash :nails *stock*) nil)
;; => NIL
($ *stock* :nails)
;; => NIL
($ *stock* :screws)
;; => :NOT-FOUND
```

`nil` from a property list or an association list doesn't tell a missing key
from a key whose value is `nil`.

**The rest of the reference carries on from that answer.** `nil` is the
empty list, so further symbols and strings answer `nil` again, and a
reference through a missing branch ends quietly:

```lisp
($ *library* :annex :books :count)
;; => NIL
```

`:not-found` and `:not-bound` are symbols, so a further symbol or string is
looked up on *their* property lists, and the answer is `nil`, not
`:not-found`:

```lisp
($ *stock* :screws :size)
;; => NIL
($ *stock* :screws "SIZE")
;; => NIL
```

A key that no method takes signals an error. That includes an integer after
a missing key, since neither `nil` nor a symbol takes one:

```lisp
($ *library* :annex 0)
;; signals error
($ *stock* :screws 0)
;; signals error
```

So check for `:not-found` one level at a time when the difference between a
missing entry and an empty one matters.

## Paths as Data

`ref` is a function, so a path can be kept in a list and applied:

```lisp
(defparameter *first-count* '(:shelves 0 :books :count))
;; => *FIRST-COUNT*
(apply #'ref *library* *first-count*)
;; => 12
(mapcar (lambda (n) (ref *library* :shelves n :topic)) '(0 1))
;; => ("Lisp" "Logic")
```

`$` is a macro, so it can't be passed to `apply` or `mapcar`; use `#'ref`.

## Supporting Your Own Types

`ref` handles any type that `%ref` has a method for. The method takes the
container and one key, and returns what is there. A structure, for one, has
no method for a symbol key until you write it:

```lisp
(defstruct point (x 0) (y 0))
(defparameter *shape* (list :corner (make-point :x 3 :y 4)))
;; => *SHAPE*
($ *shape* :corner :x)
;; signals error
(defmethod %ref ((store point) (key symbol))
  (ecase key
    (:x (point-x store))
    (:y (point-y store))))

($ *shape* :corner :x)
;; => 3
```

To let `setf` change it too, add a method on `(setf %ref)`, which takes the
new value first and returns it:

```lisp
(defmethod (setf %ref) (value (store point) (key symbol))
  (ecase key
    (:x (setf (point-x store) value))
    (:y (setf (point-y store) value))))

(setf ($ *shape* :corner :x) 30)
;; => 30
($ *shape* :corner :x)
;; => 30
```

Specialize the methods on your own class or structure. A method on two
standard types, such as `list` and `integer`, changes what `ref` does for
every library in the image.

An instance of a class made with `defclass` needs no method: its slots are
already keys, as [CLOS Objects](containers.md#clos-objects) shows.

---

Copyright &copy; 2022&ndash;2026, "the Phoeron" Colin J.E. Lupton. Released under the MIT License.

Back to the [GENERALIZED-REFERENCE User Manual](index.md)
