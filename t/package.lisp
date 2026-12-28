;;;; t/package.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :cl-user)

;;; Symbols for the package and slot tests live in their own package, so
;;; that the tests can tell lookups in *PACKAGE* from lookups by name.
(defpackage generalized-reference-fixture
  (:use cl)
  (:export #:bound-only #:fbound-only #:both #:neither #:secret)
  (:documentation "Symbols with a value, a function, both or neither, and a slot name, in a
package apart from the tests."))

(defpackage generalized-reference-test
  (:use cl generalized-reference cl-falsify)
  (:export #:all)
  (:documentation "The cl-falsify test suite for GENERALIZED-REFERENCE; run ALL."))
