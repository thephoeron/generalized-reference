;;;; t/suite.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :generalized-reference-test)

;;; The cl-falsify suites for GENERALIZED-REFERENCE.  Run them with
;;; (asdf:test-system :generalized-reference), or
;;; (cl-falsify:run 'generalized-reference-test:all).
;;;
;;; Property tests run 150 trials and ask for a failure rate below
;;; 1/50: (trials-needed 1/50) is 149 failure-free trials at
;;; the default 95% confidence, so a pass bounds the rate below 2%.  A pass
;;; corroborates a claim; it never proves it.

(defsuite all :documentation "Every test of GENERALIZED-REFERENCE.")
(defsuite lists :parent all :documentation "Property lists, association lists and plain lists.")
(defsuite containers :parent all :documentation "Hash tables, vectors, arrays and symbol property lists.")
(defsuite objects :parent all :documentation "CLOS instances by slot name, and packages through pseudosymbols.")
(defsuite series-objects :parent all :documentation "SERIES objects by selection, index, indices and predicate.")
(defsuite interface :parent all :documentation "REF, $, SERIES-P and reference chains over mixed data.")
(defsuite hardening :parent all :documentation "Hostile input, and lookups that must not intern symbols.")
(defsuite setf-places :parent all :documentation "SETF of REF and $: changing, adding and refusing places.")


;;; Generators.

(defparameter +keys+ '(:alpha :beta :gamma :delta :epsilon :zeta :eta :theta)
  "Keywords that property lists are drawn over.")

(defparameter +symbols+ '(alpha beta gamma delta epsilon zeta eta theta)
  "Symbols of this package with the same names as +KEYS+.")

(defun values-gen ()
  "Values stored in drawn data, NIL among them, so that a stored NIL is told
from a missing key."
  (make-generator (lambda (prng)
                    (case (prng-below prng 5)
                      (0 nil)
                      (1 (prng-below prng 1000))
                      (2 (format nil "v~D" (prng-below prng 1000)))
                      (3 (draw +keys+ prng))
                      (t (list (prng-below prng 10)))))
                  "values, NIL included"))

(defun distinct-keys (pool &key (min 0) (max (length pool)))
  "Lists of distinct elements of POOL, MIN to MAX long, in drawn order."
  (make-generator (lambda (prng)
                    (let ((pool (copy-list pool)) (n (+ min (prng-below prng (1+ (- max min))))))
                      (loop repeat n
                            for item = (nth (prng-below prng (length pool)) pool)
                            do (setf pool (remove item pool))
                            collect item)))
                  "distinct keys"))

(defun plists (pool &key (min 0) (max (length pool)))
  "Property lists over distinct keys from POOL, with drawn values."
  (let ((keys (distinct-keys pool :min min :max max)) (vals (values-gen)))
    (make-generator (lambda (prng)
                      (loop for k in (draw keys prng) append (list k (draw vals prng))))
                    "property lists")))

(defun alists (pool &key (min 0) (max (length pool)))
  "Association lists over distinct keys from POOL, with drawn values."
  (let ((keys (distinct-keys pool :min min :max max)) (vals (values-gen)))
    (make-generator (lambda (prng)
                      (loop for k in (draw keys prng) collect (cons k (draw vals prng))))
                    "association lists")))

(defun plist-keys (plist) (loop for k in plist by #'cddr collect k))

(defun junk ()
  "Elements of plain lists: integers, strings, characters, symbols, conses,
vectors and floats."
  (make-generator (lambda (prng)
                    (case (prng-below prng 7)
                      (0 (prng-below prng 100))
                      (1 (draw (string-of :alphabet "abcABC" :min-length 1 :max-length 3) prng))
                      (2 (draw '(#\a #\B #\z) prng))
                      (3 (draw (append +symbols+ +keys+ '(nil t)) prng))
                      (4 (cons (prng-below prng 5) (prng-below prng 5)))
                      (5 (vector (prng-below prng 5)))
                      (t (float (prng-below prng 10) 1d0))))
                  "junk elements"))

(defun hostile-names ()
  "Strings no symbol is named by: a prefix no code uses, then characters
that include lower case, punctuation and two outside ASCII."
  (make-generator (lambda (prng)
                    (concatenate 'string "%GR-HOSTILE-"
                                 (draw (string-of :alphabet (coerce (list #\a #\Z #\- #\Space #\:
                                                                          (code-char 955) (code-char 8364))
                                                                    'string)
                                                  :min-length 1 :max-length 12)
                                       prng)))
                  "hostile names"))

;;; Reference models, written without the library's code paths.

(defun model-plain-lookup (list key)
  "The tail of LIST from the first element matching KEY: EQUALP for a
symbol key; for a string key, the first symbol, string or character whose
name is STRING-EQUAL to it."
  (loop for tail on list
        for e = (car tail)
        when (if (stringp key)
                 (and (or (symbolp e) (stringp e) (characterp e)) (string-equal key (string e)))
                 (equalp key e))
          return tail))

;;; Fixtures for packages and objects.

(defvar generalized-reference-fixture:bound-only 42)
(defun generalized-reference-fixture:fbound-only (x) x)
(defvar generalized-reference-fixture:both :both-value)
(defun generalized-reference-fixture:both () :both-function)
(setf (get 'generalized-reference-fixture:both :colour) :red
      (get 'generalized-reference-fixture:both :size) 3)

(defgeneric pair (a b))
(defmethod pair (a b) (list a b))
(defun plain (x) (declare (ignore x)) :plain-function-called)

(defclass specimen ()
  ((shown :initarg :shown :reader shown)
   (hidden :initarg :hidden)
   (quiet :initarg :quiet :reader quiet)
   (plain :initarg :plain)
   (pair :initarg :pair)
   (boxed :initarg :boxed)
   (generalized-reference-fixture:secret :initarg :secret)
   (empty)))

(defmethod shown :around ((s specimen))
  (list :through-reader (call-next-method)))

(defmethod quiet :around ((s specimen))
  ;; A reader that answers NIL: REF then falls back to SLOT-VALUE, as in 1.0.3.
  (call-next-method)
  nil)

(defstruct (plain-struct) (x 0))

(defmacro boxed (x) x)
