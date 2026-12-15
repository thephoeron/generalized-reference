;; Copyright (c) 2022, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :cl-user)

(defpackage generalized-reference
  (:nicknames gen-ref genref gref)
  (:use c2cl series split-sequence)
  (:shadowing-import-from series
           #:series)
  (:import-from serapeum
           #:vref)
  (:import-from alexandria
           #:ensure-function
           #:ensure-symbol
           #:make-keyword
           #:string-designator)
  (:import-from trivial-types
           #:proper-list-p
           #:proper-list
           #:property-list-p
           #:property-list
           #:association-list-p
           #:association-list
           #:non-nil
           #:type-specifier-p
           #:type-expand)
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

(defun proper-alist-p (object)
  "True if OBJECT is a proper list whose every element is a cons.
TRIVIAL-TYPES:ASSOCIATION-LIST ignores its element type, so it accepts any
proper list."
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
  (vref store index))

(defmethod %ref ((store array) (indices sequence))
  (apply #'aref store (coerce indices 'list)))

(defmethod %ref ((store symbol) (prop symbol))
  (multiple-value-bind (keyword found) (find-keyword (symbol-name prop))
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
