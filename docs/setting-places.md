# Setting Places

`(setf (ref container key...) value)` changes the place that the same
reference reads, and returns the value. `$` works the same way in place of
`ref`, and so do `incf`, `push`, `rotatef` and the other macros that change
places.

| Section | Covers |
|---|---|
| [Changing What Is There](#changing-what-is-there) | Existing keys, elements, slots and properties |
| [Adding What Is Missing](#adding-what-is-missing) | How property lists, association lists and hash tables grow |
| [When the Container Must Be a Place](#when-the-container-must-be-a-place) | Why some first arguments can't take a new key |
| [Changing From the Old Value](#changing-from-the-old-value) | `incf`, `push` and missing keys |
| [Objects and Symbols](#objects-and-symbols) | Slots, property lists and packages |
| [What Can't Be Set](#what-cant-be-set) | The forms that signal an error |

The examples run in order in the package `genref-user` of the
[front page](index.md), and give what is shown on SBCL 2.6.11.

---

## Changing What Is There

An existing key is found as reading finds it, and its value is changed
inside the container it is in, which stays the same object:

```lisp
(defparameter *config*
  (list :name "demo" :sizes (vector 1 2 3) :users (list (cons 'ann 1))))
;; => *CONFIG*
(setf ($ *config* :name) "live")
;; => "live"
(setf ($ *config* :sizes 0) 10)
;; => 10
(setf ($ *config* :users 'ann) 5)
;; => 5
*config*
;; => (:NAME "live" :SIZES #(10 2 3) :USERS ((ANN . 5)))
```

Anything else that shares the container sees the change. That is also why a
quoted constant shouldn't be changed: make the data with `list`, `cons`,
`vector` or `copy-tree` instead.

## Adding What Is Missing

**Property lists and association lists** take a missing key at the front, as
`(setf getf)` adds one. The longer list is a new one, which is stored back
into whatever held the old one: a variable, another list, a vector, a hash
table or a slot.

```lisp
(defparameter *server* (list :host "alpha"))
;; => *SERVER*
(setf ($ *server* :port) 8080)
;; => 8080
*server*
;; => (:PORT 8080 :HOST "alpha")
(defparameter *ages* (list (cons 'ann 41)))
;; => *AGES*
(setf ($ *ages* 'bob) 37)
;; => 37
*ages*
;; => ((BOB . 37) (ANN . 41))
```

**An empty list becomes a property list,** and so does each missing level
on the way down, so a whole branch can be made at once:

```lisp
(setf ($ *server* :tls :files :key) "alpha.pem")
;; => "alpha.pem"
*server*
;; => (:TLS (:FILES (:KEY "alpha.pem")) :PORT 8080 :HOST "alpha")
```

To start an association list instead, put its first pair in yourself.

**A missing key is stored as you give it** when it is a symbol. When it is a
string, it becomes a keyword in a property list, and a symbol in the current
package in an association list. Setting is the only thing that makes symbols;
reading never does.

```lisp
(setf ($ *server* "OWNER") "ops")
;; => "ops"
(setf ($ *ages* "CAT") 9)
;; => 9
(list (first *server*) (first *ages*))
;; => (:OWNER (CAT . 9))
```

So a key added to a property list as a plain symbol is found by that symbol,
but not by the keyword or string of the same name. Keywords are the safer
choice.

**Hash tables** take a missing key as `(setf gethash)` does. **Vectors and
arrays** don't grow: an index out of range is an error, as it is with
`aref`.

```lisp
(defparameter *table* (make-hash-table :test 'equal))
;; => *TABLE*
(setf ($ *table* "alpha") (list :port 8080))
;; => (:PORT 8080)
(setf ($ *table* "alpha" :host) "10.0.0.1")
;; => "10.0.0.1"
($ *table* "alpha")
;; => (:HOST "10.0.0.1" :PORT 8080)
```

A missing hash table entry isn't filled in on the way down, as a missing
list level is; see [What Can't Be Set](#what-cant-be-set).

## When the Container Must Be a Place

Adding a key to a list makes a new list, which has to be stored somewhere.
So when the list is the first argument itself, that argument has to be a
place: a variable, a standard accessor form such as `(car cell)`, or a call
to an operator from a package other than `common-lisp`, which is taken to
have a `setf` of its own. With anything else, adding signals an error, while
changing a key that is there still works:

```lisp
(defparameter *cell* (list (list :a 1)))
;; => *CELL*
(setf ($ (car *cell*) :b) 2)
;; => 2
*cell*
;; => ((:B 2 :A 1))
(setf ($ (identity (car *cell*)) :a) 10)
;; => 10
(setf ($ (identity (car *cell*)) :c) 3)
;; signals error
*cell*
;; => ((:B 2 :A 10))
```

The same holds for a function's parameter: it is a variable, so it grows,
but the caller's variable still holds the old list.

```lisp
(defun add-port (server)
  "Add a port to SERVER, and return the longer list."
  (setf ($ server :port) 80)
  server)

(let ((server (list :host "beta")))
  (list (add-port server) server))
;; => ((:PORT 80 :HOST "beta") (:HOST "beta"))
```

## Changing From the Old Value

Macros such as `incf` and `push` read the place before they set it:

```lisp
(defparameter *counts* (list :hits 1 :log '()))
;; => *COUNTS*
(incf ($ *counts* :hits))
;; => 2
(push "start" ($ *counts* :log))
;; => ("start")
*counts*
;; => (:HITS 2 :LOG ("start"))
```

A missing key reads as `nil` from a list, which suits `push`. From a hash
table it reads as `:not-found`, which `push` takes for the tail of a list
and `incf` for a number, so give the entry a value first:

```lisp
(push "start" ($ *table* :log))
;; => ("start" . :NOT-FOUND)
(setf ($ *table* :log) '())
;; => NIL
(push "start" ($ *table* :log))
;; => ("start")
```

## Objects and Symbols

**A CLOS slot** is set through the generic function `(setf name)`, where
`name` is the slot's name, if it has a method for the value and the object,
so methods you add to an accessor are run. Otherwise the slot is set
directly.

```lisp
(defclass account ()
  ((owner :initarg :owner :accessor owner)
   (balance :initarg :balance)))

(defmethod (setf owner) :before (value (account account))
  "Refuse an owner that isn't a string."
  (check-type value string))

(defparameter *account* (make-instance 'account :owner "ann" :balance 0))
;; => *ACCOUNT*
(setf ($ *account* 'balance) 100)
;; => 100
(setf ($ *account* 'owner) :nobody)
;; signals type-error
(list ($ *account* 'owner) ($ *account* 'balance))
;; => ("ann" 100)
```

**A symbol's property list** is set under the keyword of the key's name,
where reading looks for it. A keyword that doesn't exist yet is made:

```lisp
(setf ($ 'widget 'colour) :red)
;; => :RED
(get 'widget :colour)
;; => :RED
(setf ($ 'widget "SIZE") 3)
;; => 3
(get 'widget :size)
;; => 3
```

**Through a package,** `:value`, `:function` and properties change the
symbol itself. `:name`, `:package` and `:package-name` can't be set, and
neither can any part of a symbol that has no home package.

```lisp
(defparameter *limit* 10)
;; => *LIMIT*
(setf ($ (find-package "GENREF-USER") '*limit* :value) 20)
;; => 20
*limit*
;; => 20
(incf ($ (find-package "GENREF-USER") "*LIMIT*" :value))
;; => 21
```

## What Can't Be Set

Each of these signals an error and changes nothing:

- **A series, or a structure** that you haven't written a method for. See
  [Supporting Your Own Types](usage.md#supporting-your-own-types).
- **A list that is neither a property list nor an association list.**
- **A key below a missing hash table entry, a missing symbol of a package,
  or an unbound slot.** Set that level first.
- **A slot that the object doesn't have.**

```lisp
(defparameter *plain* (list 1 2 3))
;; => *PLAIN*
(setf ($ *plain* 'x) 9)
;; signals error
(setf ($ *table* "beta" :port) 8081)
;; signals error
(setf ($ *table* "beta") (list :port 8081))
;; => (:PORT 8081)
($ *table* "beta" :port)
;; => 8081
```

---

Copyright &copy; 2022&ndash;2026, "the Phoeron" Colin J.E. Lupton. Released under the MIT License.

Back to the [GENERALIZED-REFERENCE User Manual](index.md)
