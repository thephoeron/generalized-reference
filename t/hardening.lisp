;;;; t/hardening.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :generalized-reference-test)

(deftest lookups-intern-nothing
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A lookup by a name no symbol has interns nothing in *PACKAGE* or KEYWORD; 1.0.3 interned it")
  (with-factors ((name (hostile-names)))
    (let ((*package* (find-package :generalized-reference-test))
          (pkg (find-package :generalized-reference-fixture)))
      (expect-equal nil (ref '(:alpha 1) name))
      (expect-equal nil (ref '((alpha . 1)) name))
      (expect-equal nil (ref '(:alpha 1) (make-symbol name)))
      (expect-equal nil (ref (ref pkg 'generalized-reference-fixture:both) name))
      (expect-equal nil (ref 'generalized-reference-fixture:both (make-symbol name)))
      (expect-equal nil (ref 'generalized-reference-fixture:both name))
      (expect-signals error (ref (make-instance 'specimen) name))
      (expect-equal nil (find-symbol name :keyword) :description "nothing new in KEYWORD")
      (expect-equal nil (find-symbol name) :description "nothing new in *PACKAGE*"))))

(deftest junk-lists-never-signal
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A proper list of any elements, looked up by any symbol or string, answers without signalling; 1.0.3 signalled TYPE-ERROR")
  (with-factors ((list (list-of (junk) :max-length 8))
                 (key (one-of (append +symbols+ +keys+ '(nil t "" "alpha" "ALPHA" "a")))))
    (expect-no-signal (ref list key))))

(deftest missing-symbol-in-package
    (:suite hardening :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A package and a symbol or string it doesn't have answer :NOT-FOUND, and intern nothing")
  (with-factors ((name (hostile-names)))
    (expect-equal :not-found (ref (find-package :generalized-reference-fixture) (make-symbol name)))
    (expect-equal :not-found (ref (find-package :generalized-reference-fixture) name))
    (expect-equal nil (find-symbol name :generalized-reference-fixture))))
