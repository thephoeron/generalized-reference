;;;; t/interface.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :generalized-reference-test)

;;; Reference chains: nested data of mixed kinds, with the path to a leaf.

(defun nest (prng depth leaf)
  "Data DEPTH levels deep around LEAF, and the path of keys that reaches it."
  (if (zerop depth)
      (values leaf '())
      (multiple-value-bind (inner path) (nest prng (1- depth) leaf)
        (let ((key (draw +keys+ prng)) (decoy (draw (values-gen) prng)))
          (ecase (prng-below prng 5)
            (0 (values (list key inner (if (eq key :alpha) :beta :alpha) decoy) (cons key path)))
            (1 (let ((sym (find (symbol-name key) +symbols+ :key #'symbol-name :test #'string=)))
                 (values (list (cons sym inner) (cons 'decoy decoy)) (cons sym path))))
            (2 (let ((table (make-hash-table :test 'equal)))
                 (setf (gethash (symbol-name key) table) inner (gethash "DECOY" table) decoy)
                 (values table (cons (symbol-name key) path))))
            (3 (let ((index (prng-below prng 4)) (vector (make-array 4 :initial-element decoy)))
                 (setf (aref vector index) inner)
                 (values vector (cons index path))))
            (4 (values (make-instance 'specimen :hidden inner :shown decoy) (cons 'hidden path))))))))

(defun nested-data ()
  (make-generator (lambda (prng)
                    (let ((leaf (list :leaf (prng-below prng 1000000))))
                      (multiple-value-bind (data path) (nest prng (1+ (prng-below prng 6)) leaf)
                        (list data path leaf))))
                  "nested data of 1 to 6 levels, with its path and leaf"))

(deftest chain-reaches-leaf
    (:suite interface :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "REF over a path through nested plists, alists, hash tables, vectors and objects answers the leaf")
  (with-factors ((case (nested-data)))
    (destructuring-bind (data path leaf) case
      (expect (eq leaf (apply #'ref data path))))))

(deftest dollar-is-ref
    (:suite interface :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "$ expands to REF and answers the same")
  (expect-equal '(ref a b c) (macroexpand-1 '($ a b c)))
  (with-factors ((plist (plists +keys+ :min 1)) (key (one-of (plist-keys plist))))
    (expect-equal (ref plist key) ($ plist key))))

(deftest ref-arity (:suite interface :claim "REF of one argument answers it; REF of none signals an ERROR")
  (let ((thing (list 1 2)))
    (expect (eq thing (ref thing))))
  (expect-signals error (ref)))

(deftest series-p-recognises-series
    (:suite interface :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "SERIES-P is true of series and false of everything else drawn")
  (with-factors ((items (list-of (junk) :max-length 5)))
    (expect (series-p (series:scan items)))
    (expect (not (series-p items)))
    (dolist (item items) (expect (not (series-p item))))
    (expect (not (series-p (make-plain-struct))))))

;;; One experiment across the kinds of keyed container and of key: each
;;; point gets its own verdict, and Fisher's exact test asks whether either
;;; factor changes the outcome.

(defun container-holding (kind key-symbol value)
  "A container of KIND holding VALUE under the key named like KEY-SYMBOL,
with a decoy beside it."
  (ecase kind
    (:plist (list (intern (symbol-name key-symbol) :keyword) value :decoy 0))
    (:alist (list (cons key-symbol value) (cons 'decoy 0)))
    (:object (make-instance 'specimen :hidden value :shown 0))
    (:symbol-plist (let ((s (make-symbol "HOLDER")))
                     (setf (get s (intern (symbol-name key-symbol) :keyword)) value (get s :decoy) 0)
                     s))))

(defexperiment present-key-found
    (:suite interface :trials 25
     :claim "A present key is found in every keyed container, named by symbol or by string"
     :factors ((container '(:plist :alist :object :symbol-plist))
               (key-form '(:symbol :string))))
  (with-factors ((value (values-gen)))
    (let* ((key-symbol (if (eq container :object) 'hidden 'gamma))
           (store (container-holding container key-symbol value))
           (key (if (eq key-form :symbol) key-symbol (symbol-name key-symbol))))
      (if (and (eq container :symbol-plist) (eq key-form :string))
          ;; No method takes a symbol and a string: the README promises none.
          (expect-signals error (ref store key))
          (let ((*package* (find-package :generalized-reference-test)))
            (expect-equal value (ref store key)))))))
