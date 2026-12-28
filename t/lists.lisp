;;;; t/lists.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :generalized-reference-test)

;;; Known answers: the README's examples.

(deftest readme-alist (:suite lists :claim "The README's association-list examples give its answers")
  (let ((alist '((a . 1) (b . 2) (c . 3))))
    (expect-equal 1 ($ alist 'a))
    (expect-equal 1 (let ((*package* (find-package :generalized-reference-test))) ($ alist "A")))
    (expect-equal nil (let ((*package* (find-package :cl-user))) ($ alist "A"))
                  :description "only where A is accessible: the example assumes the REPL package")
    (expect-equal nil ($ alist :a) :description "keywords don't match an alist's symbols")
    (expect-equal nil ($ alist "a") :description "the name-string is case-sensitive")))

(deftest readme-plist (:suite lists :claim "The README's property-list examples give its answers")
  (let ((plist '(:a 1 :b 2 :c 3)))
    (expect-equal 1 ($ plist :a))
    (expect-equal 1 ($ plist 'a))
    (expect-equal 1 ($ plist "A"))
    (expect-equal nil ($ plist "a"))))

;;; Property lists.

(deftest plist-by-keyword-symbol-and-name
    (:suite lists :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A keyword plist answers GETF's value for the key, named by keyword, by any symbol of that name, or by the name")
  (with-factors ((plist (plists +keys+ :min 1)) (key (one-of (plist-keys plist))))
    (let ((same-name (find (symbol-name key) +symbols+ :key #'symbol-name :test #'string=)))
      (expect-equal (getf plist key) (ref plist key))
      (expect-equal (getf plist key) (ref plist same-name))
      (expect-equal (getf plist key) (ref plist (symbol-name key))))))

(deftest plist-missing-key
    (:suite lists :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A key absent from a plist answers NIL, by symbol and by name")
  (with-factors ((plist (plists +keys+ :max 7)))
    (let ((absent (find-if-not (lambda (k) (member k (plist-keys plist))) +keys+)))
      (expect-equal nil (ref plist absent))
      (expect-equal nil (ref plist (symbol-name absent)))
      (expect-equal nil (ref plist (string-downcase (symbol-name (first +keys+))))
                    :description "a lower-case name matches no keyword"))))

(deftest plist-of-plain-symbols
    (:suite lists :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A plist keyed by this package's symbols answers GETF's value for the symbol")
  (with-factors ((plist (plists +symbols+ :min 1)) (key (one-of (plist-keys plist))))
    (expect-equal (getf plist key) (ref plist key))))

(deftest plist-with-keyword-and-symbol
    (:suite lists :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "In a plist holding a keyword and another symbol of the same name, the symbol reads the keyword's value, NIL included; before 1.4.0 a NIL there gave way to the symbol's own value")
  (with-factors ((plist (plists +keys+)) (value (values-gen)) (probe (one-of +symbols+)))
    (let ((keyword (find (symbol-name probe) +keys+ :key #'symbol-name :test #'string=)))
      (expect-equal (if (member keyword (plist-keys plist)) (getf plist keyword) value)
                    (ref (append plist (list probe value)) probe)))))

(deftest plist-keyword-holding-nil (:suite lists :claim "A keyword whose value is NIL answers NIL, by symbol as by keyword and by name")
  (let ((plist (list :a nil 'a 7)))
    (expect-equal nil (ref plist 'a))
    (expect-equal nil (ref plist :a))
    (expect-equal nil (ref plist "A"))
    (expect-equal 7 (ref (cddr plist) 'a) :description "with no keyword, the symbol itself")))

;;; Association lists.

(deftest alist-by-symbol-and-name
    (:suite lists :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "An alist answers ASSOC's value for a key, named by the symbol or, in its own package, by its name")
  (with-factors ((alist (alists +symbols+ :min 1)) (key (one-of (mapcar #'car alist))))
    (expect-equal (cdr (assoc key alist)) (ref alist key))
    (expect-equal (cdr (assoc key alist))
                  (let ((*package* (find-package :generalized-reference-test)))
                    (ref alist (symbol-name key))))))

(deftest alist-name-lookup-is-package-relative
    (:suite lists :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A name matches an alist key only when the key is accessible in *PACKAGE* (1.0.3 behaviour, kept)")
  (with-factors ((alist (alists +symbols+ :min 1)) (key (one-of (mapcar #'car alist))))
    (expect-equal nil (let ((*package* (find-package :cl-user)))
                        (ref alist (symbol-name key))))))

(deftest alist-missing-key
    (:suite lists :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A key absent from an alist answers NIL")
  (with-factors ((alist (alists +symbols+ :min 1 :max 7)))
    (let ((absent (find-if-not (lambda (k) (assoc k alist)) +symbols+)))
      (expect-equal nil (ref alist absent))
      (expect-equal nil (let ((*package* (find-package :generalized-reference-test)))
                          (ref alist (symbol-name absent)))))))

;;; Plain lists: neither a plist nor an alist.  A leading integer makes
;;; sure of that: it is neither a symbol key nor a cons.

(deftest plain-list-tail
    (:suite lists :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A plain list answers its tail from the first element matching the key, or NIL")
  (with-factors ((tail (list-of (junk) :max-length 8))
                 (key (one-of (append +symbols+ +keys+ '("alpha" "ABC" "a" "b" "zzz")))))
    (let ((list (cons 0 tail)))
      (expect-equal (model-plain-lookup list key) (ref list key)))))

(deftest plain-list-known-answers (:suite lists :claim "Plain lists give tails by hand; 1.0.3 signalled TYPE-ERROR")
  (expect-equal '(y z) (ref '(x y z) 'y))
  (expect-equal nil (ref '(x y z) 'q))
  (expect-equal '("y") (ref '("x" "y") "Y"))
  (expect-equal nil (ref '(1 2 3) "Y"))
  (expect-equal '(#\b 3) (ref '(1 #\b 3) "B")))

(deftest nil-is-the-empty-list
    (:suite lists :claim "NIL as a container answers NIL for any symbol or string, whatever NIL's own property list holds; before 1.4.0 a symbol read that property list")
  (unwind-protect
       (progn
         (setf (get nil :%gr-on-nil) :stray)
         (expect-equal nil (ref nil :%gr-on-nil))
         (expect-equal nil (ref nil '%gr-on-nil))
         (expect-equal nil (ref nil "%GR-ON-NIL"))
         (expect-equal nil (ref (list :alpha 1) :beta :%gr-on-nil)
                       :description "below a missing plist key"))
    (remprop nil :%gr-on-nil)))

(deftest improper-list-signals (:suite lists :claim "A dotted list, neither plist nor alist, signals an ERROR, as in 1.0.3")
  (expect-signals error (ref (list* 'x 'y 'z) 'q))
  (expect-signals error (ref (list* 1 2 3) "Q")))
