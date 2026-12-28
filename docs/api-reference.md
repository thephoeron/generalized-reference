# API Reference

Every name the `generalized-reference` package exports has an entry on this
page, seven in all. The package has the nicknames `gen-ref`, `genref` and
`gref`. Each entry gives its **kind**, its **syntax**, what it does and
returns, and an **example**, run against version 1.4.0.

| Entry | Kind | Summary |
|---|---|---|
| [`ref`](#entry-ref) | function, `setf`-able | Follows a sequence of keys into nested data |
| [`$`](#entry-dollar) | macro, `setf`-able | Shorthand for `ref` |
| [`%ref`](#entry-percent-ref) | generic function, `setf`-able | Looks up one key in one container; specialize it for your own types |
| [`series-p`](#entry-series-p) | function | Tells whether an object is a series |
| [`series-ref`](#entry-series-ref) | series function | The element of a series at an index |
| [`series-ref-all`](#entry-series-ref-all) | series function | The elements of a series at several indices |
| [`series-ref-if`](#entry-series-ref-if) | series function | The elements of a series that a function accepts |

A **series function** can be called like any other, and the SERIES library
can also fuse calls to it: see
[Lookups That Fuse](containers.md#lookups-that-fuse).

The examples run in order in the package `genref-user` of the
[front page](index.md), and give what is shown on SBCL 2.6.11.

---

<a id="entry-ref"></a>

## ref

**Kind:** function, usable with `setf`.

**Syntax:** `(ref container &rest keys)` and
`(setf (ref container key &rest keys) value)`

Looks the first key up in CONTAINER, the next key up in the answer, and so
on, and returns the last answer. With no keys, it returns CONTAINER. Called
with no arguments at all, it signals an error. Its own lambda list is
`(&rest references)`, so the container is the first of the references.

What each key may be, and what a missing one answers, depends on the
container it is looked up in:

| Container | Keys | Missing key |
|---|---|---|
| [Property list](containers.md#property-lists) | symbol, string | `nil` |
| [Association list](containers.md#association-lists) | symbol, string | `nil` |
| [Other proper list](containers.md#other-lists) | symbol, string; answers a tail of the list | `nil` |
| [Hash table](containers.md#hash-tables) | any object | `:not-found` |
| [Vector, array](containers.md#vectors-and-arrays) | integer for a vector; sequence of integers for either | as `aref`, normally an error |
| [CLOS object](containers.md#clos-objects) | symbol, string | `:not-bound`, or an error for no such slot |
| [Symbol](containers.md#symbols) | symbol, string | `nil` |
| [Package](containers.md#packages) | symbol, string | `:not-found` |
| [Series](containers.md#series) | integer, sequence of integers, series, function; answers a series | an empty series |

A key of any other type signals an error, unless you have written a method
on [`%ref`](#entry-percent-ref) for it.

With `setf`, it changes the place that the same reference reads, and returns
VALUE. At least one key is required. Subforms are evaluated once each, from
left to right. [Setting Places](setting-places.md) has the rules for adding
keys and for what can't be set.

```lisp
(defparameter *order*
  (list :id 7 :lines (vector (list :item "nail" :count 100))))
;; => *ORDER*
(ref *order* :lines 0 :item)
;; => "nail"
(ref *order* :lines 0 :price)
;; => NIL
(setf (ref *order* :lines 0 :count) 250)
;; => 250
(ref *order* :lines 0 :count)
;; => 250
(ref *order*)
;; => (:ID 7 :LINES #((:ITEM "nail" :COUNT 250)))
(ref)
;; signals error
```

<a id="entry-dollar"></a>

## $

**Kind:** macro, usable with `setf`.

**Syntax:** `($ container &rest keys)` and
`(setf ($ container key &rest keys) value)`

Expands to a call to [`ref`](#entry-ref) with the same arguments, and means
exactly the same. Being a macro, it can't be passed to `apply`, `funcall` or
`mapcar`; pass `#'ref` instead.

```lisp
(macroexpand-1 '($ *order* :id))
;; => (REF *ORDER* :ID), T
($ *order* :id)
;; => 7
(setf ($ *order* :id) 8)
;; => 8
($ *order* :id)
;; => 8
```

<a id="entry-percent-ref"></a>

## %ref

**Kind:** generic function, with a `setf` generic function.

**Syntax:** `(%ref alice rabbit-hole)` and
`(setf (%ref alice rabbit-hole) value)`

Looks up one key, RABBIT-HOLE, in one container, ALICE, and returns what is
there. `ref` calls it once for each key. It is exported for you to write
methods on, so that `ref` and `$` handle your own types; to read data, call
`ref`.

| Method | Lambda list | Returns |
|---|---|---|
| Reading | `(%ref (store your-type) (key key-type))` | what KEY names in STORE |
| Setting | `((setf %ref) value (store your-type) (key key-type))` | VALUE, after changing STORE |

The library has methods for each container in the table under
[`ref`](#entry-ref). The method on `standard-object` applies to every
instance of a class made with `defclass`; a method on your class takes
precedence over it.

`(setf (%ref ...))` is the lower-level operation: it changes a container but
can't store a new one, so it signals an error for a key that a property list
or an association list doesn't have. Use `(setf (ref ...))` to add one.

```lisp
(defclass temperature ()
  ((celsius :initarg :celsius :accessor celsius)))

(defmethod %ref ((store temperature) (key (eql :fahrenheit)))
  "The temperature in degrees Fahrenheit."
  (+ 32 (* 9/5 (celsius store))))

(defmethod (setf %ref) (value (store temperature) (key (eql :fahrenheit)))
  "Set the temperature from VALUE, in degrees Fahrenheit."
  (setf (celsius store) (* 5/9 (- value 32)))
  value)

(defparameter *readings*
  (list :oven (make-instance 'temperature :celsius 200)))
;; => *READINGS*
($ *readings* :oven :fahrenheit)
;; => 392
(setf ($ *readings* :oven :fahrenheit) 212)
;; => 212
($ *readings* :oven 'celsius)
;; => 100
(setf (%ref *readings* :fridge) nil)
;; signals error
```

<a id="entry-series-p"></a>

## series-p

**Kind:** function.

**Syntax:** `(series-p obj)`

Returns `t` if OBJ is a series from the
[SERIES](https://quickdocs.org/series) library, and `nil` otherwise. A list
or a vector isn't a series until it is scanned into one.

```lisp
(series-p (series:scan '(1 2 3)))
;; => T
(series-p '(1 2 3))
;; => NIL
```

<a id="entry-series-ref"></a>

## series-ref

**Kind:** series function.

**Syntax:** `(series-ref series index)`

Returns a series of the one element of SERIES at INDEX, an integer counted
from 0. The series is empty if there is no such element. SERIES may be
endless. `(ref series index)` returns the same, but can't be fused.

```lisp
(series-ref (series:scan '(a b c d)) 1)
;; => #Z(B)
(series:collect (series-ref (series:scan-range :from 10) 5))
;; => (15)
(series:collect (series-ref (series:scan '(a b c d)) 9))
;; => NIL
```

<a id="entry-series-ref-all"></a>

## series-ref-all

**Kind:** series function.

**Syntax:** `(series-ref-all series indices)`

Returns a series of the elements of SERIES at INDICES, a list or vector of
integers in increasing order. An index past the end chooses nothing. Neither
do an index that is negative or isn't larger than the one before it, and all
those after it. SERIES may be endless, because the lookup ends by the largest
index. `(ref series indices)` returns the same, but can't be fused.

```lisp
(series:collect (series-ref-all (series:scan '(a b c d)) '(0 2 9)))
;; => (A C)
(series:collect (series-ref-all (series:scan-range :from 10) #(0 5)))
;; => (10 15)
(series:collect (series-ref-all (series:scan '(a b c d)) '(2 0 3)))
;; => (C)
```

<a id="entry-series-ref-if"></a>

## series-ref-if

**Kind:** series function.

**Syntax:** `(series-ref-if series predicate)`

Returns a series of the elements of SERIES for which the function PREDICATE
returns true, in order. It ends where SERIES does, so on an endless series it
never ends. `(ref series predicate)` returns the same, but can't be fused.

```lisp
(series:collect (series-ref-if (series:scan '(1 2 3 4)) #'evenp))
;; => (2 4)
(series:collect-sum (series-ref-if (series:scan-range :from 1 :upto 9) #'oddp))
;; => 25
```

---

Copyright &copy; 2022&ndash;2026, "the Phoeron" Colin J.E. Lupton. Released under the MIT License.

Back to the [GENERALIZED-REFERENCE User Manual](index.md)
