;;;; t/series.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :generalized-reference-test)

(defun increasing-indices (length prng)
  "A sorted list of distinct indices below LENGTH, drawn from PRNG."
  (loop for i below length when (zerop (prng-below prng 2)) collect i))

(deftest series-by-index
    (:suite series-objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A series and an index answer a series of the one element there; 1.0.3 signalled TYPE-ERROR")
  (with-factors ((items (list-of (integers 0 99) :min-length 1 :max-length 8)) (index (integers 0 7)))
    (let ((index (mod index (length items))))
      (expect-equal (list (nth index items)) (series:collect (ref (series:scan items) index))))))

(deftest series-by-indices-and-selection
    (:suite series-objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A series and increasing indices, as a list or as a series, answer the elements at those indices")
  (with-factors ((items (list-of (integers 0 99) :max-length 8))
                 (indices (make-generator (lambda (prng) (increasing-indices (length items) prng))
                                          "increasing indices")))
    (let ((expected (mapcar (lambda (i) (nth i items)) indices)))
      (expect-equal expected (series:collect (ref (series:scan items) indices)))
      (expect-equal expected (series:collect (ref (series:scan items) (series:scan indices)))))))

(deftest series-by-predicate
    (:suite series-objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A series and a function answer the elements the function accepts, in order")
  (with-factors ((items (list-of (integers 0 99) :max-length 8)) (predicate (one-of (list #'evenp #'oddp #'zerop))))
    (expect-equal (remove-if-not predicate items)
                  (series:collect (ref (series:scan items) predicate)))))

(deftest structure-not-series (:suite series-objects :claim "Other structures answer a marker for each kind of series reference")
  (let ((s (make-plain-struct)))
    (expect-equal :not-series-object (ref s (series:scan '(0))))
    (expect-equal :not-series-element (ref s 0))
    (expect-equal :not-series-elements (ref s '(0 1)))
    (expect-equal :not-series-choice (ref s #'evenp))))
