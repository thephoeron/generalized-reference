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
           #:series-p))

(in-package :generalized-reference)

(defun series-p (obj)
  "True if OBJ is a SERIES object."
  (typecase obj
    (series t)
    (otherwise nil)))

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
  "True if OBJECT is a proper list: NIL, or conses ending in NIL."
  (loop (typecase object
          (null (return t))
          (cons (setf object (cdr object)))
          (t (return nil)))))

(defun property-list-p (object)
  "True if OBJECT is a proper list of alternating symbol keys and values."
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
  "True if OBJECT is a proper list whose every element is a cons."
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
  ((name :type string-designator :initarg :name :accessor pseudosymbol-name)
   (pkg-name :type (or string-designator nil) :initarg :package-name :accessor pseudosymbol-package-name)
   (value-slot :initarg :value :accessor pseudosymbol-value)
   (function-slot :initarg :function :accessor pseudosymbol-function)
   (plist :type property-list :initarg :plist :accessor pseudosymbol-plist)))

(defgeneric %ref (alice rabbit-hole)
  (:documentation "The generic function for reducing pairwise over arbitrary structures of data by place identifier."))

(defmethod %ref ((pkg package) (sym symbol))
  (multiple-value-bind (the-sym status) (find-symbol (symbol-name sym) pkg)
    (if (null status)
        :not-found
        (make-instance 'pseudosymbol
          :name (symbol-name the-sym)
          :package-name (package-name (symbol-package the-sym))
          :value (if (boundp the-sym) (symbol-value the-sym) :not-bound)
          :function (if (fboundp the-sym) (symbol-function the-sym) :not-bound)
          :plist (symbol-plist the-sym)))))

(defmethod %ref ((pkg package) (name string))
  "The pseudosymbol of the symbol named NAME in PKG, or :NOT-FOUND."
  ;; The method above uses only the symbol's name, and MAKE-SYMBOL interns nothing.
  (%ref pkg (make-symbol name)))

(defmethod %ref ((psym pseudosymbol) (sym symbol))
  (case (find-keyword (symbol-name sym))
    (:name (pseudosymbol-name psym))
    (:package (find-package (pseudosymbol-package-name psym)))
    (:package-name (pseudosymbol-package-name psym))
    (:value (pseudosymbol-value psym))
    (:function (pseudosymbol-function psym))
    (otherwise (getf (pseudosymbol-plist psym) sym))))

(defmethod %ref ((psym pseudosymbol) (sym-name string))
  (multiple-value-bind (keyword found) (find-keyword sym-name)
    (if found (%ref psym keyword) nil)))

;; Disable pathname and file reference, it still needs some work

;; (defmethod %ref ((store pathname) (fragment string))
;;   (let ((rabbit-hole (mapcar #'make-keyword (split-sequence "/" fragment))))
;;     (with-open-file (f store :direction :input)
;;       (reduce #'getf (%ref (read f) (car rabbit-hole)) (cdr rabbit-hole)))))

(defmethod %ref ((store standard-object) (slot-name symbol))
  (if (slot-boundp store slot-name)
      (or (and (reader-applies-p slot-name store)
               (funcall slot-name store))
          (slot-value store slot-name))
      :not-bound))

(defmethod %ref ((store standard-object) (slot-name string))
  (let ((slots (mapcar #'slot-definition-name (class-slots (class-of store)))))
    (%ref store
          (multiple-value-bind (symbol found) (find-name slot-name)
            (cond ((and found (member symbol slots)) symbol)
                  ((find slot-name slots :key #'symbol-name :test #'string=))
                  ;; No such slot: SLOT-BOUNDP signals SLOT-MISSING as in 1.0.3.
                  (t (make-symbol slot-name)))))))

(defmethod %ref ((store hash-table) (hash-key t))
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
  (cond ((property-list-p store)
         (or (multiple-value-bind (keyword found) (find-keyword (symbol-name key))
               (and found (getf store keyword)))
             (getf store key)))
        ((proper-alist-p store) (cdr (assoc key store)))
        (t (let ((position (position key store :test #'equalp)))
             (and position (nthcdr position store))))))

(defmethod %ref ((store list) (key string))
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
  (aref store index))

(defmethod %ref ((store array) (indices sequence))
  (apply #'aref store (coerce indices 'list)))

(defmethod %ref ((store symbol) (prop symbol))
  (multiple-value-bind (keyword found) (find-keyword (symbol-name prop))
    (and found (get store keyword))))

(defmethod %ref ((store symbol) (prop string))
  "The property of STORE under the keyword named PROP, or NIL."
  (multiple-value-bind (keyword found) (find-keyword prop)
    (and found (get store keyword))))

(defmethod %ref ((store structure-object) (selection structure-object))
  (if (series-p store)
      (choose (mask selection) store)
      :not-series-object))

(defmethod %ref ((store structure-object) (index integer))
  (if (series-p store)
      (choose (mask (scan (list index))) store)
      :not-series-element))

(defmethod %ref ((store structure-object) (indices sequence))
  (if (series-p store)
      (choose (mask (scan indices)) store)
      :not-series-elements))

(defmethod %ref ((store structure-object) (key function))
  (if (series-p store)
      (choose-if key store)
      :not-series-choice))

(defun ref (&rest references)
  "The main interface for generalized reference by pairwise reduction over a
   parameter list of place identifiers."
  (reduce #'%ref references))

(defmacro $ (&rest references)
  "Convenience macro for generalized reference."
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
  (:documentation "Set the place that %REF reads in ALICE under RABBIT-HOLE to VALUE.
Answers VALUE.  Specialize it to make REF SETF-able for your own types."))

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
  "The symbol that PSYM, a pseudosymbol, was made from."
  (multiple-value-bind (symbol status)
      (find-symbol (pseudosymbol-name psym) (pseudosymbol-package-name psym))
    (if status
        symbol
        (error "~A is no longer in package ~A." (pseudosymbol-name psym)
               (pseudosymbol-package-name psym)))))

(defmethod (setf %ref) (value (psym pseudosymbol) (sym symbol))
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
  (setf (%ref psym (intern sym-name :keyword)) value))

(defmethod (setf %ref) (value (store standard-object) (slot-name symbol))
  (if (writer-applies-p slot-name value store)
      (funcall (fdefinition (list 'setf slot-name)) value store)
      (setf (slot-value store slot-name) value)))

(defmethod (setf %ref) (value (store standard-object) (slot-name string))
  (let ((slots (mapcar #'slot-definition-name (class-slots (class-of store)))))
    (setf (%ref store
                (multiple-value-bind (symbol found) (find-name slot-name)
                  (cond ((and found (member symbol slots)) symbol)
                        ((find slot-name slots :key #'symbol-name :test #'string=))
                        ;; No such slot: SLOT-MISSING, as when reading.
                        (t (make-symbol slot-name)))))
          value)))

(defmethod (setf %ref) (value (store hash-table) (hash-key t))
  (setf (gethash hash-key store) value))

(defmethod (setf %ref) (value (store vector) (index integer))
  (setf (aref store index) value))

(defmethod (setf %ref) (value (store array) (indices sequence))
  (setf (apply #'aref store (coerce indices 'list)) value))

(defmethod (setf %ref) (value (store symbol) (prop symbol))
  (setf (get store (intern (symbol-name prop) :keyword)) value))

(defmethod (setf %ref) (value (store symbol) (prop string))
  "Set the property of STORE under the keyword named PROP, made if missing."
  (setf (get store (intern prop :keyword)) value))

(defmethod (setf %ref) (value (store structure-object) key)
  (declare (ignore value key))
  (error "~:[A structure~;A series~] can't be set through REF." (series-p store)))

(defun plist-tail (plist &rest keys)
  "The tail of PLIST that starts at the first of KEYS present in it, tried in order."
  (loop for key in keys
          thereis (loop for tail on plist by #'cddr
                        when (eq (car tail) key) return tail)))

(defun plist-key (plist key)
  "The tail of PLIST holding KEY, a symbol or string, found as reading finds it."
  (etypecase key
    (symbol (multiple-value-bind (keyword found) (find-keyword (symbol-name key))
              (if found (plist-tail plist keyword key) (plist-tail plist key))))
    (string (multiple-value-bind (keyword found) (find-keyword key)
              (and found (plist-tail plist keyword))))))

(defun alist-key (alist key)
  "The pair in ALIST holding KEY, a symbol or string, found as reading finds it."
  (etypecase key
    (symbol (assoc key alist))
    (string (multiple-value-bind (symbol found) (find-name key)
              (and found (assoc symbol alist))))))

(defun put-list (list key value &optional (add t))
  "Set KEY to VALUE in LIST, a p-list or a-list, and answer the list: LIST
itself when KEY was present, or a new list with KEY added at the front.  A
missing key given as a string becomes a keyword in a p-list and a symbol in
*PACKAGE* in an a-list."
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
that replaces it.")
  (:method (store key value)
    (setf (%ref store key) value)
    store)
  (:method ((store symbol) key value)
    (declare (ignore value))
    (when (member store '(:not-found :not-bound :not-series-object :not-series-element
                              :not-series-elements :not-series-choice))
      (error "Nothing holds ~S: the reference before it answered ~S." key store))
    (call-next-method))
  (:method ((store list) (key symbol) value) (put-list store key value))
  (:method ((store list) (key string) value) (put-list store key value)))

(defun missing-key (list key)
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
  (put-list store key value nil)
  value)

(defmethod (setf %ref) (value (store list) (key string))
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
  "Operators of the COMMON-LISP package that name places.")

(defun place-form-p (form env)
  "True if FORM can be stored into: a variable, or a call to a standard
accessor or to any operator outside the COMMON-LISP package."
  (let ((form (macroexpand form env)))
    (typecase form
      (symbol (and form (not (constantp form env))))
      (cons (and (symbolp (car form))
                 (or (not (eq (symbol-package (car form)) (find-package :cl)))
                     (member (car form) +standard-places+))))
      (t nil))))

(define-setf-expander ref (store &rest keys &environment env)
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
