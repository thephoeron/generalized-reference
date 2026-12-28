;; Copyright (c) 2022, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :cl-user)

(defpackage generalized-reference
  (:nicknames gen-ref genref gref)
  (:use c2cl series)
  (:shadowing-import-from series
           #:series)
  (:import-from alexandria
           #:ensure-function
           #:ensure-symbol
           #:make-keyword
           #:string-designator)
  (:export #:ref
           #:$
           #:%ref
           #:series-p
           #:series-ref
           #:series-ref-all
           #:series-ref-if)
  (:documentation "Read and set places in nested data by any sequence of keys: REF and its
shorthand $, both SETF-able; %REF, to specialize for your own types; SERIES-P;
and SERIES-REF, SERIES-REF-ALL and SERIES-REF-IF, the lookups in a series that
the SERIES library can fuse."))

(in-package :generalized-reference)

(defun series-p (obj)
  "T if OBJ is a series from the SERIES library, NIL otherwise."
  (typecase obj
    (series t)
    (otherwise nil)))

;;; Lookups that SERIES can fuse.  SERIES merges a chain of calls into one loop
;;; when it expands them, so it has to know then that a function takes and
;;; answers a series; REF only finds out when it runs.  These functions, which
;;; REF calls for a series, are defined with SERIES's own DEFUN, and the
;;; declaration OPTIMIZABLE-SERIES-FUNCTION records it.  OFF-LINE-PORT says that
;;; elements are read from the input without one being answered for each.
;;;
;;; ABCL (1.9.0 and 1.9.2) miscompiles a part of SERIES that this needs, a
;;; MULTIPLE-VALUE-CALL in SERIES::DESTARRIFY-1, and stops with an error.  Without
;;; the declaration they are ordinary functions: the same answers, unfused.

(series::defun series-ref (series index)
  "A series of the one element of SERIES at INDEX, or an empty series if there
is none.  It ends there, so SERIES may be endless.  REF gives the same answer,
but the SERIES library can fuse calls to this function, except on ABCL."
  #-abcl (declare (optimizable-series-function) (type (series t) series) (off-line-port series))
  (subseries series index (1+ index)))

(series::defun series-ref-all (series indices)
  "A series of the elements of SERIES at INDICES, a list or vector of integers
in increasing order.  An index past the end chooses nothing, and neither do an
index that is negative or isn't larger than the one before it and all those
after it.  It ends by the largest index, so SERIES may be endless.  REF gives
the same answer, but the SERIES library can fuse calls to this function,
except on ABCL."
  #-abcl (declare (optimizable-series-function) (type (series t) series) (off-line-port series 0))
  (choose (mask (scan 'list (coerce indices 'list)))
          (subseries series 0 (1+ (reduce #'max indices :initial-value -1)))))

(series::defun series-ref-if (series predicate)
  "A series of the elements of SERIES for which the function PREDICATE is true,
in order.  It ends where SERIES does, so on an endless series it never ends.
REF gives the same answer, but the SERIES library can fuse calls to this
function, except on ABCL."
  #-abcl (declare (optimizable-series-function) (type (series t) series) (off-line-port series))
  (choose-if predicate series))

;;; Name lookups that never intern.  A symbol that doesn't exist yet can't
;;; be a key of existing data, so FIND-SYMBOL gives the same answers as
;;; INTERN did in 1.0.3, without adding symbols to *PACKAGE* or KEYWORD.

(defun find-keyword (name)
  "The keyword named by the string designator NAME, or NIL if none exists.
The second value is true when it exists."
  (multiple-value-bind (symbol status) (find-symbol (string name) :keyword)
    (values symbol (and status t))))

(defun find-name (name)
  "The symbol named by the string NAME accessible in *PACKAGE*, or NIL if none
exists.  The second value is true when it exists."
  (multiple-value-bind (symbol status) (find-symbol name)
    (values symbol (and status t))))

;;; List shapes.  Until 1.1.0 these came from TRIVIAL-TYPES; they answer as
;;; its PROPER-LIST-P and PROPERTY-LIST-P did.

(defun proper-list-p (object)
  "True if OBJECT is a proper list: NIL, or conses ending in NIL.  Never
returns for a circular list."
  (loop (typecase object
          (null (return t))
          (cons (setf object (cdr object)))
          (t (return nil)))))

(defun property-list-p (object)
  "True if OBJECT is a proper list of alternating symbol keys and values, NIL
included.  Never returns for a circular list whose keys are all symbols."
  (loop (typecase object
          (null (return t))
          (cons (unless (and (symbolp (car object)) (consp (cdr object)))
                  (return nil))
                (setf object (cddr object)))
          (t (return nil)))))

(deftype property-list ()
  "A list that PROPERTY-LIST-P accepts."
  '(and list (satisfies property-list-p)))

(defun proper-alist-p (object)
  "True if OBJECT is a proper list whose every element is a cons, NIL included.
Never returns for a circular list."
  (and (proper-list-p object) (every #'consp object)))

(defun reader-applies-p (name object)
  "True if NAME names a generic function of one required argument with a
method applicable to OBJECT, as a slot reader is."
  (when (and (fboundp name) (not (macro-function name)))
    (let ((function (fdefinition name)))
      (and (typep function 'generic-function)
           (let ((lambda-list (generic-function-lambda-list function)))
             (= 1 (or (position-if (lambda (x) (member x lambda-list-keywords)) lambda-list)
                      (length lambda-list))))
           (compute-applicable-methods function (list object))
           t))))

(defclass pseudosymbol ()
  ((name :type string-designator :initarg :name :accessor pseudosymbol-name
         :documentation "The symbol's name.")
   (pkg-name :type (or string-designator nil) :initarg :package-name :accessor pseudosymbol-package-name
             :documentation "The name of the symbol's home package, or NIL if it has none.")
   (value-slot :initarg :value :accessor pseudosymbol-value
               :documentation "The symbol's value as a dynamic variable, or :NOT-BOUND.")
   (function-slot :initarg :function :accessor pseudosymbol-function
                  :documentation "The symbol's global function definition, or :NOT-BOUND.")
   (plist :type property-list :initarg :plist :accessor pseudosymbol-plist
          :documentation "The symbol's property list, as SYMBOL-PLIST gives it."))
  (:documentation "What %REF answers for a symbol in a package: the parts of the symbol, which
the next key chooses from.  The value and function are those it had when it
was looked up; setting a part through SETF of REF changes the symbol too."))

(defgeneric %ref (alice rabbit-hole)
  (:documentation "Look up one key, RABBIT-HOLE, in one container, ALICE, and answer what is
there.  REF calls it once for each key.  Specialize it on your own type, and
on the type of its keys, to make REF and $ read that type; specialize
(SETF %REF) to make them set it.  A container and key that no method takes
signal an error."))

(defun home-package-name (symbol)
  "The name of SYMBOL's home package, or NIL if it has none."
  (let ((home (symbol-package symbol)))
    (and home (package-name home))))

(defmethod %ref ((pkg package) (sym symbol))
  "The pseudosymbol of the symbol in PKG with the same name as SYM, or
:NOT-FOUND.  Finds internal and inherited symbols too, and interns nothing."
  (multiple-value-bind (the-sym status) (find-symbol (symbol-name sym) pkg)
    (if (null status)
        :not-found
        (make-instance 'pseudosymbol
          :name (symbol-name the-sym)
          :package-name (home-package-name the-sym)
          :value (if (boundp the-sym) (symbol-value the-sym) :not-bound)
          :function (if (fboundp the-sym) (symbol-function the-sym) :not-bound)
          :plist (symbol-plist the-sym)))))

(defmethod %ref ((pkg package) (name string))
  "The pseudosymbol of the symbol in PKG with the exact name NAME, or
:NOT-FOUND.  Finds internal and inherited symbols too, and interns nothing."
  ;; The method above uses only the symbol's name, and MAKE-SYMBOL interns nothing.
  (%ref pkg (make-symbol name)))

(defmethod %ref ((psym pseudosymbol) (sym symbol))
  "The part of PSYM that SYM names, in whatever package SYM is: NAME, PACKAGE,
PACKAGE-NAME, VALUE or FUNCTION.  PACKAGE and PACKAGE-NAME answer NIL for a
symbol with no home package.  Any other SYM answers the property stored under
that same symbol, or NIL."
  (case (find-keyword (symbol-name sym))
    (:name (pseudosymbol-name psym))
    (:package (let ((name (pseudosymbol-package-name psym)))
                ;; NIL would name a package called "NIL".
                (and name (find-package name))))
    (:package-name (pseudosymbol-package-name psym))
    (:value (pseudosymbol-value psym))
    (:function (pseudosymbol-function psym))
    (otherwise (getf (pseudosymbol-plist psym) sym))))

(defmethod %ref ((psym pseudosymbol) (sym-name string))
  "The part or property of PSYM under the keyword named SYM-NAME, or NIL if
there is no such keyword."
  (multiple-value-bind (keyword found) (find-keyword sym-name)
    (if found (%ref psym keyword) nil)))

;; Disable pathname and file reference, it still needs some work

;; (defmethod %ref ((store pathname) (fragment string))
;;   (let ((rabbit-hole (mapcar #'make-keyword (split-sequence "/" fragment))))
;;     (with-open-file (f store :direction :input)
;;       (reduce #'getf (%ref (read f) (car rabbit-hole)) (cdr rabbit-hole)))))

(defmethod %ref ((store standard-object) (slot-name symbol))
  "The value of the slot SLOT-NAME in STORE, or :NOT-BOUND.  It is read through
the generic function SLOT-NAME if that takes one argument and has a method
for STORE, and with SLOT-VALUE if not, or if that answers NIL.  A name that
isn't a slot goes to SLOT-MISSING, which signals an error by default."
  (if (slot-boundp store slot-name)
      (or (and (reader-applies-p slot-name store)
               (funcall slot-name store))
          (slot-value store slot-name))
      :not-bound))

(defmethod %ref ((store standard-object) (slot-name string))
  "As for a symbol, with the slot named SLOT-NAME: the slot whose name is that
symbol in *PACKAGE*, or else the first of that name from any package."
  (let ((slots (mapcar #'slot-definition-name (class-slots (class-of store)))))
    (%ref store
          (multiple-value-bind (symbol found) (find-name slot-name)
            (cond ((and found (member symbol slots)) symbol)
                  ((find slot-name slots :key #'symbol-name :test #'string=))
                  ;; No such slot: SLOT-BOUNDP signals SLOT-MISSING as in 1.0.3.
                  (t (make-symbol slot-name)))))))

(defmethod %ref ((store hash-table) (hash-key t))
  "The value of HASH-KEY in STORE, or :NOT-FOUND, with GETHASH's second value."
  (gethash hash-key store :not-found))

;; NIL as a container is the empty list, not the symbol: without these, the
;; methods on SYMBOL would take it, and answer from NIL's own property list.

(defmethod %ref ((store null) (key symbol))
  "NIL, because the empty list has no keys."
  nil)

(defmethod %ref ((store null) (key string))
  "NIL, because the empty list has no keys."
  nil)

(defmethod %ref ((store list) (key symbol))
  "In a p-list, the value under the keyword of KEY's name if STORE has it, even
if that is NIL, or else under KEY itself; in an a-list, the CDR of the pair
whose key is KEY; in any other proper list, the tail that starts at KEY.  NIL
if KEY is missing."
  (cond ((property-list-p store) (cadr (plist-key store key)))
        ((proper-alist-p store) (cdr (assoc key store)))
        (t (let ((position (position key store :test #'equalp)))
             (and position (nthcdr position store))))))

(defmethod %ref ((store list) (key string))
  "In a p-list, the value under the keyword named KEY; in an a-list, the CDR of
the pair whose key is the symbol of that name in *PACKAGE*; in any other
proper list, the tail that starts at the first symbol, string or character
of that name, ignoring case.  NIL if KEY is missing.  Interns nothing."
  (cond ((property-list-p store)
         (multiple-value-bind (keyword found) (find-keyword key)
           (and found (getf store keyword))))
        ((proper-alist-p store)
         (multiple-value-bind (symbol found) (find-name key)
           (and found (cdr (assoc symbol store)))))
        (t (let ((position (position key store
                                     :test (lambda (key element)
                                             (and (typep element 'string-designator)
                                                  (string-equal key element))))))
             (and position (nthcdr position store))))))

(defmethod %ref ((store vector) (index integer))
  "The element of STORE at INDEX, as by AREF."
  (aref store index))

(defmethod %ref ((store array) (indices sequence))
  "The element of STORE at INDICES, one for each dimension, as by AREF."
  (apply #'aref store (coerce indices 'list)))

(defmethod %ref ((store symbol) (prop symbol))
  "The property of STORE under the keyword of PROP's name, or NIL."
  (multiple-value-bind (keyword found) (find-keyword (symbol-name prop))
    (and found (get store keyword))))

(defmethod %ref ((store symbol) (prop string))
  "The property of STORE under the keyword named PROP, or NIL."
  (multiple-value-bind (keyword found) (find-keyword prop)
    (and found (get store keyword))))

(defmethod %ref ((store structure-object) (selection structure-object))
  "If STORE is a series, a series of its elements at the indices in SELECTION,
a series of increasing integers; otherwise :NOT-SERIES-OBJECT.  Ends only where
STORE does."
  (if (series-p store)
      (choose (mask selection) store)
      :not-series-object))

(defmethod %ref ((store structure-object) (index integer))
  "If STORE is a series, a series of its one element at INDEX, empty if there
is none, as SERIES-REF answers; otherwise :NOT-SERIES-ELEMENT."
  (if (series-p store)
      (series-ref store index)
      :not-series-element))

(defmethod %ref ((store structure-object) (indices sequence))
  "If STORE is a series, a series of its elements at INDICES, which should be
increasing, as SERIES-REF-ALL answers; otherwise :NOT-SERIES-ELEMENTS."
  (if (series-p store)
      (series-ref-all store indices)
      :not-series-elements))

(defmethod %ref ((store structure-object) (key function))
  "If STORE is a series, a series of its elements for which KEY is true, as
SERIES-REF-IF answers; otherwise :NOT-SERIES-CHOICE."
  (if (series-p store)
      (series-ref-if store key)
      :not-series-choice))

(defun ref (&rest references)
  "Follow REFERENCES, a container and then any number of keys, and answer what
the last key names.  Each key is looked up by %REF in the answer to the one
before it.  With a container alone, answers the container.

A key is:
- a symbol or string in a p-list, an a-list, any other proper list, a CLOS
  object, a symbol's own p-list or a package;
- any object in a hash table;
- an index in a vector, or a sequence of indices in any array;
- an index, a sequence or series of indices, or a predicate in a series.

A missing key answers NIL in a list or a symbol, and :NOT-FOUND in a hash
table or a package; an unbound slot answers :NOT-BOUND.  A series answers a
series of the elements found.  A name that isn't a slot, and a key that no
method of %REF takes, signal an error, as an index out of range normally does.

The SERIES library can't fuse a call to REF, because it can't tell that one
answers a series; it can fuse SERIES-REF, SERIES-REF-ALL and SERIES-REF-IF.

SETF of REF changes the place that the same references read."
  (reduce #'%ref references))

(defmacro $ (&rest references)
  "Shorthand for REF: expands to a call to REF with the same REFERENCES, and
can be used with SETF as REF can.  Pass #'REF where a function is needed."
  `(ref ,@references))

;;; SETF.  (SETF (REF place key...) value) changes the place that REF reads.
;;; The last key is set by %PUT, which answers the container afterwards:
;;; usually the same object, changed in place, but a new list when a key is
;;; added to a p-list or a-list, since the key goes at the front, as with
;;; (SETF GETF).  The new list is then stored back into the place it came
;;; from, so the first argument to REF has to be a place when keys are
;;; added to lists.  To make your own types SETF-able, specialize
;;; (SETF %REF).

(defgeneric (setf %ref) (value alice rabbit-hole)
  (:documentation "Set the place that %REF reads in ALICE under RABBIT-HOLE to VALUE, and
answer VALUE.  It changes ALICE itself, so it signals an error for a key that
a p-list or an a-list doesn't have, which SETF of REF can add.  Specialize it
to make REF SETF-able for your own types."))

(defun writer-applies-p (name value object)
  "True if (SETF NAME) is a generic function with a method for VALUE and
OBJECT, so it can be used as the slot's writer."
  (let ((writer (list 'setf name)))
    (when (fboundp writer)
      (let ((function (fdefinition writer)))
        (and (typep function 'generic-function)
             (compute-applicable-methods function (list value object))
             t)))))

(defun store-symbol (psym)
  "The symbol that has PSYM's name in the package PSYM names, which is the one
PSYM was made from.  Signals an error if there is no longer any, or if the
symbol had no home package to find it in."
  (unless (pseudosymbol-package-name psym)
    (error "~A has no home package, so it can't be set through REF."
           (pseudosymbol-name psym)))
  (multiple-value-bind (symbol status)
      (find-symbol (pseudosymbol-name psym) (pseudosymbol-package-name psym))
    (if status
        symbol
        (error "~A is no longer in package ~A." (pseudosymbol-name psym)
               (pseudosymbol-package-name psym)))))

(defmethod (setf %ref) (value (psym pseudosymbol) (sym symbol))
  "Set the part or property that %REF reads, both in PSYM and in the symbol it
stands for.  The name and the package can't be set, and signal an error, as
does any part of a symbol with no home package."
  (let ((symbol (store-symbol psym)))
    (case (find-keyword (symbol-name sym))
      (:value (setf (symbol-value symbol) value
                    (pseudosymbol-value psym) value))
      (:function (setf (fdefinition symbol) value
                       (pseudosymbol-function psym) value))
      ((:name :package :package-name)
       (error "The ~A of a symbol can't be set through REF." sym))
      (otherwise (setf (get symbol sym) value
                       (pseudosymbol-plist psym) (symbol-plist symbol))
                 value))))

(defmethod (setf %ref) (value (psym pseudosymbol) (sym-name string))
  "As for the keyword named SYM-NAME, made if missing."
  (setf (%ref psym (intern sym-name :keyword)) value))

(defmethod (setf %ref) (value (store standard-object) (slot-name symbol))
  "Set the slot SLOT-NAME of STORE, through the generic function
(SETF SLOT-NAME) if it has a method for VALUE and STORE, and with SETF of
SLOT-VALUE otherwise."
  (if (writer-applies-p slot-name value store)
      (funcall (fdefinition (list 'setf slot-name)) value store)
      (setf (slot-value store slot-name) value)))

(defmethod (setf %ref) (value (store standard-object) (slot-name string))
  "As for a symbol, with the slot named SLOT-NAME, found as %REF finds it."
  (let ((slots (mapcar #'slot-definition-name (class-slots (class-of store)))))
    (setf (%ref store
                (multiple-value-bind (symbol found) (find-name slot-name)
                  (cond ((and found (member symbol slots)) symbol)
                        ((find slot-name slots :key #'symbol-name :test #'string=))
                        ;; No such slot: SLOT-MISSING, as when reading.
                        (t (make-symbol slot-name)))))
          value)))

(defmethod (setf %ref) (value (store hash-table) (hash-key t))
  "Set the value of HASH-KEY in STORE, adding the key if it is missing."
  (setf (gethash hash-key store) value))

(defmethod (setf %ref) (value (store vector) (index integer))
  "Set the element of STORE at INDEX, as by SETF of AREF."
  (setf (aref store index) value))

(defmethod (setf %ref) (value (store array) (indices sequence))
  "Set the element of STORE at INDICES, as by SETF of AREF."
  (setf (apply #'aref store (coerce indices 'list)) value))

(defmethod (setf %ref) (value (store symbol) (prop symbol))
  "Set the property of STORE under the keyword of PROP's name, made if missing."
  (setf (get store (intern (symbol-name prop) :keyword)) value))

(defmethod (setf %ref) (value (store symbol) (prop string))
  "Set the property of STORE under the keyword named PROP, made if missing."
  (setf (get store (intern prop :keyword)) value))

(defmethod (setf %ref) (value (store structure-object) key)
  "Signal an error: neither a series nor another structure can be set, unless
a more specific method is written for it."
  (declare (ignore value key))
  (error "~:[A structure~;A series~] can't be set through REF." (series-p store)))

(defun plist-tail (plist &rest keys)
  "The tail of PLIST that starts at the first of KEYS present in it, tried in
order, or NIL if none is."
  (loop for key in keys
          thereis (loop for tail on plist by #'cddr
                        when (eq (car tail) key) return tail)))

(defun plist-key (plist key)
  "The tail of PLIST that starts at KEY, or NIL: at the keyword of KEY's name
if PLIST has it, or else at KEY itself if KEY is a symbol.  Reading and
setting both find a symbol key with it."
  (etypecase key
    (symbol (multiple-value-bind (keyword found) (find-keyword (symbol-name key))
              (if found (plist-tail plist keyword key) (plist-tail plist key))))
    (string (multiple-value-bind (keyword found) (find-keyword key)
              (and found (plist-tail plist keyword))))))

(defun alist-key (alist key)
  "The pair in ALIST whose key is KEY, or for a string the symbol of that name
in *PACKAGE*; NIL if there is none.  %REF finds the same pair."
  (etypecase key
    (symbol (assoc key alist))
    (string (multiple-value-bind (symbol found) (find-name key)
              (and found (assoc symbol alist))))))

(defun put-list (list key value &optional (add t))
  "Set KEY to VALUE in LIST, a p-list or a-list, and answer the list: LIST
itself when KEY was present, or a new list with KEY added at the front.  A
missing key given as a string becomes a keyword in a p-list and a symbol in
*PACKAGE* in an a-list.  Signals an error if KEY is missing and ADD is false,
and if LIST is neither a p-list nor an a-list."
  (cond ((property-list-p list)
         (let ((tail (plist-key list key)))
           (cond (tail (setf (cadr tail) value) list)
                 ((not add) (missing-key list key))
                 (t (list* (if (stringp key) (intern key :keyword) key) value list)))))
        ((proper-alist-p list)
         (let ((pair (alist-key list key)))
           (cond (pair (setf (cdr pair) value) list)
                 ((not add) (missing-key list key))
                 (t (acons (if (stringp key) (intern key) key) value list)))))
        (t (error "~S is neither a p-list nor an a-list, so ~S can't be set in it."
                  list key))))

(defgeneric %put (store key value)
  (:documentation "Set KEY in STORE to VALUE; answer STORE, or the new container
that replaces it, which SETF of REF then stores where STORE was.")
  (:method (store key value)
    "Change STORE in place with (SETF %REF), and answer it."
    (setf (%ref store key) value)
    store)
  (:method ((store symbol) key value)
    "Signal an error if STORE is one of the keywords that %REF answers when there
is nothing to read; otherwise go on to the next method."
    (declare (ignore value))
    (when (member store '(:not-found :not-bound :not-series-object :not-series-element
                              :not-series-elements :not-series-choice))
      (error "Nothing holds ~S: the reference before it answered ~S." key store))
    (call-next-method))
  (:method ((store list) (key symbol) value)
    "Set KEY with PUT-LIST, which adds it if it is missing."
    (put-list store key value))
  (:method ((store list) (key string) value)
    "Set KEY with PUT-LIST, which adds it if it is missing."
    (put-list store key value)))

(defun missing-key (list key)
  "Signal the error for setting KEY, which LIST doesn't have, where no new list
can be stored."
  (error "~S is not in ~S; only SETF of REF can add it, because adding makes a new list."
         key list))

(defmethod (setf %ref) (value (store null) (key symbol))
  "Signal an error, because adding KEY would make a new list."
  (declare (ignore value))
  (missing-key store key))

(defmethod (setf %ref) (value (store null) (key string))
  "Signal an error, because adding KEY would make a new list."
  (declare (ignore value))
  (missing-key store key))

(defmethod (setf %ref) (value (store list) (key symbol))
  "Set the value of KEY in STORE, a p-list or a-list, in place.  Signals an
error if KEY is missing, or if STORE is any other list."
  (put-list store key value nil)
  value)

(defmethod (setf %ref) (value (store list) (key string))
  "Set the value of KEY in STORE, a p-list or a-list, in place.  Signals an
error if KEY is missing, or if STORE is any other list."
  (put-list store key value nil)
  value)

(defparameter +standard-places+
  '(aref bit car cdr caar cadr cdar cddr caaar caadr cadar caddr cdaar cdadr
    cddar cdddr caaaar caaadr caadar caaddr cadaar cadadr caddar cadddr cdaaar
    cdaadr cdadar cdaddr cddaar cddadr cdddar cddddr char class-name
    compiler-macro-function documentation eighth elt fdefinition fifth
    fill-pointer find-class first fourth get getf gethash ldb mask-field
    logical-pathname-translations macro-function ninth nth readtable-case rest
    row-major-aref sbit schar second seventh sixth slot-value subseq svref
    symbol-function symbol-plist symbol-value tenth third the)
  "Operators of the COMMON-LISP package whose forms PLACE-FORM-P takes for
places.  APPLY and VALUES forms, which SETF also takes, aren't included.")

(defun place-form-p (form env)
  "True if FORM, macroexpanded in ENV, is taken for a place: a variable that
isn't a constant, or a call to one of +STANDARD-PLACES+ or to any operator
whose home package isn't COMMON-LISP."
  (let ((form (macroexpand form env)))
    (typecase form
      (symbol (and form (not (constantp form env))))
      (cons (and (symbolp (car form))
                 (or (not (eq (symbol-package (car form)) (find-package :cl)))
                     (member (car form) +standard-places+))))
      (t nil))))

(define-setf-expander ref (store &rest keys &environment env)
  "Set the place that REF reads in STORE under KEYS, and answer the new value.
A key missing from a p-list or a-list is added at the front, and a missing
list on the way down becomes a p-list; the longer list is stored back into
what held it.  If that is STORE itself, STORE has to be a place."
  (when (null keys)
    (error "SETF of REF needs a key after the place."))
  (let ((parent (if (cdr keys) `(ref ,store ,@(butlast keys)) store))
        (key (gensym "KEY")) (new (gensym "NEW")) (old (gensym "OLD")))
    (multiple-value-bind (vars vals stores setter getter)
        (if (or (cdr keys) (place-form-p store env))
            (get-setf-expansion parent env)
            (let ((tmp (gensym "STORE")) (changed (gensym "CHANGED")))
              (values (list tmp) (list store) (list changed)
                      `(error "~S is not a place, so ~S can't be added to it."
                              ',store ,key)
                      tmp)))
      (values (append vars (list key))
              (append vals (list (car (last keys))))
              (list new)
              `(let* ((,old ,getter)
                      (,(car stores) (%put ,old ,key ,new)))
                 (unless (eq ,(car stores) ,old) ,setter)
                 ,new)
              `(%ref ,getter ,key)))))
