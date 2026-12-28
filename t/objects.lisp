;;;; t/objects.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :generalized-reference-test)

;;; CLOS instances by slot name.

(defun specimens ()
  "SPECIMEN objects with drawn values in every slot but EMPTY."
  (let ((vals (values-gen)))
    (make-generator (lambda (prng)
                      (make-instance 'specimen :shown (draw vals prng) :hidden (draw vals prng)
                                               :quiet (draw vals prng) :plain (draw vals prng)
                                               :pair (draw vals prng) :boxed (draw vals prng)
                                               :secret (draw vals prng)))
                    "specimens")))

(deftest object-slot-through-reader
    (:suite objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A slot with a reader answers through the reader (here wrapped by an :AROUND method), as in 1.0.3")
  (with-factors ((s (specimens)))
    (expect-equal (shown s) (ref s 'shown))
    (expect-equal (list :through-reader (slot-value s 'shown)) (ref s "SHOWN"))))

(deftest object-slot-without-reader
    (:suite objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A slot with no reader answers SLOT-VALUE; 1.0.3 signalled UNDEFINED-FUNCTION")
  (with-factors ((s (specimens)))
    (expect-equal (slot-value s 'hidden) (ref s 'hidden))
    (expect-equal (slot-value s 'hidden) (ref s "HIDDEN"))))

(deftest object-slot-named-like-other-functions
    (:suite objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A slot named like an ordinary function, a macro, or a generic function of two arguments answers SLOT-VALUE, never a call")
  (with-factors ((s (specimens)))
    (expect-equal (slot-value s 'plain) (ref s 'plain))
    (expect-equal (slot-value s (quote pair)) (ref s (quote pair)))
    (expect-equal (slot-value s (quote boxed)) (ref s (quote boxed)))))

(deftest object-reader-answering-nil
    (:suite objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "When the reader answers NIL, REF falls back to SLOT-VALUE, as in 1.0.3")
  (with-factors ((s (specimens)))
    (expect-equal (slot-value s 'quiet) (ref s 'quiet))))

(deftest object-slot-by-name-from-any-package
    (:suite objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A slot name string finds the slot whatever *PACKAGE* is, even a slot named in another package")
  (with-factors ((s (specimens)) (package (one-of '(:cl-user :keyword :generalized-reference-test))))
    (let ((*package* (find-package package)))
      (expect-equal (slot-value s 'generalized-reference-fixture:secret) (ref s "SECRET"))
      (expect-equal (slot-value s 'hidden) (ref s "HIDDEN")))))

(deftest object-unbound-and-missing-slots (:suite objects :claim "An unbound slot answers :NOT-BOUND; a missing one signals an ERROR")
  (let ((s (make-instance 'specimen)))
    (expect-equal :not-bound (ref s 'empty))
    (expect-equal :not-bound (ref s "SHOWN"))
    (expect-signals error (ref s 'no-such-slot))
    (expect-signals error (ref s "shown") :description "slot names are case-sensitive")
    (expect-equal nil (find-symbol "shown" :generalized-reference-test)
                  :description "the failed lookup interned nothing")))

;;; Packages, through pseudosymbols.

(defun cl-symbols ()
  "The external symbols of the COMMON-LISP package."
  (let ((all '()))
    (do-external-symbols (s :common-lisp) (push s all))
    (one-of (sort all #'string< :key #'symbol-name))))

(deftest package-symbol-cells
    (:suite objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "Any symbol of COMMON-LISP answers its name, home package, value cell and function cell, :NOT-BOUND for an empty cell")
  (with-factors ((symbol (cl-symbols)))
    (let ((psym (ref (find-package :common-lisp) symbol)))
      (expect-equal (symbol-name symbol) (ref psym :name))
      ;; An implementation may give an external COMMON-LISP symbol another home
      ;; package: on CLISP, CLASS lives in CLOS.
      (expect-equal (package-name (symbol-package symbol)) (ref psym :package-name))
      (expect (eq (symbol-package symbol) (ref psym :package)))
      (expect-equal (symbol-name symbol) (ref psym "NAME"))
      (if (boundp symbol)
          (expect (eql (symbol-value symbol) (ref psym :value)))
          (expect-equal :not-bound (ref psym :value)))
      (cond ((not (fboundp symbol)) (expect-equal :not-bound (ref psym :function)))
            ;; For a macro or special operator, CLHS SYMBOL-FUNCTION returns an object
            ;; of implementation-dependent identity: ECL makes a fresh one each time.
            ((or (special-operator-p symbol) (macro-function symbol))
             (expect (not (eq :not-bound (ref psym :function)))))
            (t (expect (eql (symbol-function symbol) (ref psym :function))))))))

(deftest package-symbol-by-string
    (:suite objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A package and a string answer the same parts as the package and the symbol of that name; before 1.3.0 this signalled an error or answered :NOT-SERIES-ELEMENTS")
  (with-factors ((symbol (cl-symbols)))
    (let* ((pkg (find-package :common-lisp))
           (by-symbol (ref pkg symbol))
           (by-string (ref pkg (symbol-name symbol))))
      (dolist (part '(:name :package-name :package :value))
        (expect (equal (ref by-symbol part) (ref by-string part)) "same part"))
      (expect-equal (eq :not-bound (ref by-symbol :function))
                    (eq :not-bound (ref by-string :function)))
      ;; A name such as "+" has no case to change.
      (when (some #'upper-case-p (symbol-name symbol))
        (expect-equal :not-found (ref pkg (string-downcase (symbol-name symbol)))
                      :description "the name is case-sensitive")))))

(deftest package-string-known-answers
    (:suite objects :claim "A string finds a package's external, internal and inherited symbols, and answers :NOT-FOUND for a name it doesn't have")
  (let* ((pkg (find-package :generalized-reference-fixture))
         (internal (intern "%GR-INTERNAL" pkg)))
    (unwind-protect
         (progn
           (setf (get internal :colour) :green)
           (expect-equal :both-value (ref pkg "BOTH" :value))
           (expect-equal 3 (ref pkg "BOTH" "SIZE"))
           (expect-equal :green (ref pkg "%GR-INTERNAL" :colour) :description "internal")
           (expect-equal "CAR" (ref pkg "CAR" :name) :description "inherited")
           (expect-equal :not-found (ref pkg "%GR-NO-SUCH-SYMBOL")))
      (setf (symbol-plist internal) nil)
      (unintern internal pkg))))

(deftest package-symbol-without-home
    (:suite objects :claim "A symbol accessible in a package but with no home package answers NIL for :PACKAGE and :PACKAGE-NAME and its other parts as usual, and setting a part signals an error and changes nothing; before 1.3.0 reading signalled an error")
  (let* ((pkg (find-package :generalized-reference-fixture))
         (home (make-package "%GR-HOME" :use '()))
         (symbol (intern "%GR-HOMELESS" home)))
    (unwind-protect
         (progn
           (setf (symbol-value symbol) 42
                 (get symbol :colour) :red)
           (import symbol pkg)
           (unintern symbol home)
           (expect-equal nil (symbol-package symbol) :description "the test's own premise")
           (dolist (key (list symbol "%GR-HOMELESS"))
             (expect-equal nil (ref pkg key :package))
             (expect-equal nil (ref pkg key :package-name))
             (expect-equal "%GR-HOMELESS" (ref pkg key :name))
             (expect-equal 42 (ref pkg key :value))
             (expect-equal :not-bound (ref pkg key :function))
             (expect-equal :red (ref pkg key :colour)))
           (expect (search "no home package"
                           (handler-case (progn (setf ($ pkg symbol :value) 1) "")
                             (error (e) (princ-to-string e))))
                   "the error says why")
           (expect-signals error (setf ($ pkg symbol :colour) :blue))
           (expect-equal 42 (symbol-value symbol))
           (expect-equal :red (get symbol :colour)))
      (unintern symbol pkg)
      (delete-package home))))

(deftest package-known-answers (:suite objects :claim "The fixture package's symbols give their cells and properties by hand")
  (let ((pkg (find-package :generalized-reference-fixture)))
    (expect-equal 42 (ref pkg 'generalized-reference-fixture:bound-only :value))
    (expect-equal :not-bound (ref pkg 'generalized-reference-fixture:bound-only :function))
    (expect-equal :not-bound (ref pkg 'generalized-reference-fixture:fbound-only :value))
    (expect (eq #'generalized-reference-fixture:fbound-only (ref pkg 'generalized-reference-fixture:fbound-only :function)))
    (expect-equal :both-value (ref pkg 'generalized-reference-fixture:both :value))
    (expect-equal :both-function (funcall (ref pkg 'generalized-reference-fixture:both :function)))
    (expect-equal :red (ref pkg 'generalized-reference-fixture:both :colour) :description "property list")
    (expect-equal 3 (ref pkg 'generalized-reference-fixture:both "SIZE") :description "property by name")
    (expect-equal nil (ref pkg 'generalized-reference-fixture:both "%GR-NO-SUCH-PROPERTY"))
    (expect-equal :not-bound (ref pkg 'generalized-reference-fixture:neither :value))
    (expect-equal :not-found (ref pkg (make-symbol "%GR-NO-SUCH-SYMBOL")) :description "1.0.3 signalled UNDEFINED-FUNCTION")))
