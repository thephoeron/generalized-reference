;;;; t/series.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :generalized-reference-test)

(defun increasing-indices (length prng)
  "A sorted list of distinct indices below LENGTH, drawn from PRNG."
  (loop for i below length when (zerop (prng-below prng 2)) collect i))

(defun any-indices (length)
  "Lists of indices for a series shorter than LENGTH: half the time increasing,
and otherwise in any order, repeated or negative."
  (let ((unordered (list-of (integers -1 length) :max-length 4)))
    (make-generator (lambda (prng)
                      (if (zerop (prng-below prng 2))
                          (increasing-indices length prng)
                          (draw unordered prng)))
                    "indices in any order")))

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

;;; The lookups that SERIES can fuse.

(defun usable-indices (indices)
  "Those of INDICES before the first one that is negative or isn't larger than
the one before it, which are all that a series lookup uses."
  (loop for last = -1 then index
        for index in indices
        while (> index last) collect index))

(defparameter +endless+
  '(series:scan-fn t (lambda () 0)
                   (lambda (n) (if (< n 50) (1+ n) (error "Read past the last element needed."))))
  "A form for the series 0, 1, 2 and so on that stands for an endless one: it
signals an error at 51, so a lookup that doesn't stop fails its test instead
of never returning.")

(defun compile-quietly (form)
  "A function that evaluates FORM, compiled without printing anything, and as a
second value what SERIES complained of in FORM, or NIL if it could fuse it.
SERIES's cache of expansions is off, because a form found there is expanded
without complaint."
  (let ((series:*series-expression-cache* nil)
        (series:*last-series-error* nil)
        (series:*suppress-series-warnings* nil)
        (*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (handler-bind ((warning #'muffle-warning))
      (let ((function (compile nil `(lambda () ,form))))
        (values function series:*last-series-error*)))))

(deftest series-ref-agrees
    (:suite series-objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "SERIES-REF answers a series of the one element at an index, or an empty one if there is none, and REF answers the same")
  (with-factors ((items (list-of (integers 0 99) :max-length 8)) (index (integers -2 9)))
    (let ((expected (when (< -1 index (length items)) (list (nth index items)))))
      (expect-equal expected (series:collect (series-ref (series:scan items) index)))
      (expect-equal expected (series:collect (funcall #'series-ref (series:scan items) index)))
      (expect-equal expected (series:collect (ref (series:scan items) index))))))

(deftest series-ref-all-agrees
    (:suite series-objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "SERIES-REF-ALL answers the elements at a list or vector of indices, up to the first index that isn't larger than the one before it, and REF answers the same")
  (with-factors ((items (list-of (integers 0 99) :max-length 8)) (indices (any-indices 9)))
    (let ((vector (coerce indices 'vector))
          (expected (loop for i in (usable-indices indices)
                          when (< i (length items)) collect (nth i items))))
      (expect-equal expected (series:collect (series-ref-all (series:scan items) indices)))
      (expect-equal expected (series:collect (series-ref-all (series:scan items) vector)))
      (expect-equal expected (series:collect (funcall #'series-ref-all (series:scan items) indices)))
      (expect-equal expected (series:collect (ref (series:scan items) indices)))
      (expect-equal expected (series:collect (ref (series:scan items) vector))))))

(deftest series-ref-if-agrees
    (:suite series-objects :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "SERIES-REF-IF answers the elements a function accepts, in order, and REF answers the same")
  (with-factors ((items (list-of (integers 0 99) :max-length 8)) (predicate (one-of (list #'evenp #'oddp #'zerop))))
    (let ((expected (remove-if-not predicate items)))
      (expect-equal expected (series:collect (series-ref-if (series:scan items) predicate)))
      (expect-equal expected (series:collect (funcall #'series-ref-if (series:scan items) predicate)))
      (expect-equal expected (series:collect (ref (series:scan items) predicate))))))

(deftest series-lookups-fuse
    (:suite series-objects
     :claim "SERIES fuses SERIES-REF, SERIES-REF-ALL and SERIES-REF-IF into the expression around them, except on ABCL, and never REF; all give the right answer")
  (loop for (expected form)
          in `(((2) (series:collect (series-ref (series:scan-range :from 0 :upto 9) 2)))
               ((0 3) (series:collect (series-ref-all (series:scan-range :from 0 :upto 9) '(0 3))))
               ((0 3) (series:collect (series-ref-all (series:scan-range :from 0 :upto 9) #(0 3))))
               (20 (series:collect-sum (series-ref-if (series:scan-range :from 0 :upto 9) #'evenp)))
               (6 (series:collect-sum (series-ref-if (series-ref-all (series:scan-range :from 0 :upto 9) '(1 2 4))
                                                     #'evenp)))
               ((2) (series::let ((s (series:scan-range :from 0 :upto 9))) (series:collect (series-ref s 2)))))
        do (multiple-value-bind (function complaint) (compile-quietly form)
             (expect-equal expected (funcall function))
             #-abcl (expect-equal nil complaint)
             #+abcl (expect complaint)))
  (multiple-value-bind (function complaint)
      (compile-quietly '(series:collect (ref (series:scan-range :from 0 :upto 9) 2)))
    (expect-equal '(2) (funcall function))
    (expect complaint)))

(deftest series-lookups-stop
    (:suite series-objects
     :claim "A lookup by an index or by a list or vector of indices ends on an endless series, by function and by REF; before 1.4.0 REF never returned")
  (loop for (expected form)
          in `(((2) (series:collect (series-ref ,+endless+ 2)))
               ((0 3) (series:collect (series-ref-all ,+endless+ '(0 3))))
               (() (series:collect (series-ref-all ,+endless+ '())))
               ((2) (series:collect (ref ,+endless+ 2)))
               (() (series:collect (ref ,+endless+ -1)))
               ((0 3) (series:collect (ref ,+endless+ '(0 3))))
               ((0 3) (series:collect (ref ,+endless+ #(0 3))))
               ((2) (series:collect (ref ,+endless+ '(2 0 3)))))
        do (expect-equal expected (funcall (compile-quietly form)))))
