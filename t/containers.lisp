;;;; t/containers.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :generalized-reference-test)

;;; Hash tables.

(defun hash-keys ()
  "Keys for hash tables, drawn from a small set so that some probes hit:
integers below 20, strings K0 to K19 and the keywords of +KEYS+."
  (make-generator (lambda (prng)
                    (case (prng-below prng 3)
                      (0 (prng-below prng 20))
                      (1 (format nil "K~D" (prng-below prng 20)))
                      (t (draw +keys+ prng))))
                  "integer, string and keyword hash keys"))

(deftest hash-table-lookup
    (:suite containers :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A hash table answers GETHASH's value for a present key, NIL included, and :NOT-FOUND for an absent one")
  (with-factors ((keys (list-of (hash-keys) :max-length 10))
                 (vals (list-of (values-gen) :min-length 10 :max-length 10))
                 (probe (hash-keys)))
    (let ((table (make-hash-table :test 'equal)))
      (loop for k in keys for v in vals do (setf (gethash k table) v))
      (multiple-value-bind (value present) (gethash probe table)
        (expect-equal (if present value :not-found) (ref table probe))))))

(deftest readme-hash-table (:suite containers :claim "The README's hash-table examples give its answers")
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash :a table) 1 (gethash :b table) 2 (gethash :c table) 3 (gethash "D" table) 4)
    (expect-equal 1 ($ table :a))
    (expect-equal 4 ($ table "D"))
    (expect-equal :not-found ($ table :d))))

;;; Vectors and arrays.

(defun vectors ()
  "Simple vectors, strings and bit vectors of 1 to 12 elements."
  (make-generator (lambda (prng)
                    (let ((n (1+ (prng-below prng 12))))
                      (case (prng-below prng 3)
                        (0 (coerce (loop repeat n collect (prng-below prng 100)) 'simple-vector))
                        (1 (draw (string-of :min-length n :max-length n) prng))
                        (t (coerce (loop repeat n collect (prng-below prng 2)) 'simple-bit-vector)))))
                  "vectors, strings and bit vectors"))

(deftest vector-by-index
    (:suite containers :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A vector, string or bit vector answers AREF's element at an index in range")
  (with-factors ((vector (vectors)) (index (integers 0 11)))
    (let ((index (mod index (length vector))))
      (expect-equal (aref vector index) (ref vector index)))))

(deftest vector-index-out-of-range
    (:suite containers :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "An index past the end of a vector signals an ERROR, as AREF does in safe code")
  (with-factors ((vector (vectors)) (beyond (integers 0 5)))
    (expect-signals error (ref vector (+ (length vector) beyond)))))

(defun arrays ()
  "Arrays of rank 1 to 3, each dimension 1 to 4, with their indices."
  (make-generator (lambda (prng)
                    (let* ((dims (loop repeat (1+ (prng-below prng 3)) collect (1+ (prng-below prng 4))))
                           (array (make-array dims)))
                      (dotimes (i (array-total-size array))
                        (setf (row-major-aref array i) (prng-below prng 1000)))
                      array))
                  "arrays of rank 1 to 3"))

(deftest array-by-indices
    (:suite containers :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "An array answers AREF's element at a list or vector of indices")
  (with-factors ((array (arrays)) (seed (integers 0 1000)))
    (let ((indices (loop for d in (array-dimensions array)
                         for s = seed then (floor s 4)
                         collect (mod s d))))
      (expect-equal (apply #'aref array indices) (ref array indices))
      (expect-equal (apply #'aref array indices) (ref array (coerce indices 'vector))))))

(deftest readme-arrays (:suite containers :claim "The README's vector and array examples give its answers")
  (expect-equal 1 ($ (vector 1 2 3 4) 0))
  (let ((array (make-array '(2 2) :initial-contents '((1 2) (3 4)))))
    (expect-equal 1 ($ array '(0 0)))
    (expect-equal 4 ($ array '(1 1)))))

;;; Symbol property lists.

(deftest symbol-property-by-name
    (:suite containers :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A symbol answers GET's value for the keyword with the given symbol's name")
  (with-factors ((props (plists +keys+)) (probe (one-of +symbols+)))
    (let ((symbol (make-symbol "SPECIMEN")))
      (setf (symbol-plist symbol) props)
      (expect-equal (getf props (find (symbol-name probe) +keys+ :key #'symbol-name :test #'string=))
                    (ref symbol probe)))))

(deftest symbol-property-by-string
    (:suite containers :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A symbol and a string answer GET's value for the keyword of that name, with its case; before 1.4.0 this signalled an error")
  (with-factors ((props (plists +keys+)) (key (one-of +keys+)))
    (let ((symbol (make-symbol "SPECIMEN")))
      (setf (symbol-plist symbol) props)
      (expect-equal (getf props key) (ref symbol (symbol-name key)))
      (expect-equal nil (ref symbol (string-downcase (symbol-name key)))
                    :description "a lower-case name matches no keyword"))))

(deftest symbol-property-known-answers (:suite containers :claim "Symbol properties by hand")
  (expect-equal :red (ref 'generalized-reference-fixture:both :colour))
  (expect-equal 3 (ref 'generalized-reference-fixture:both 'size))
  (expect-equal nil (ref 'generalized-reference-fixture:both (make-symbol "%GR-NO-SUCH-KEYWORD")))
  (expect-equal 3 (ref 'generalized-reference-fixture:both "SIZE"))
  (expect-equal nil (ref (make-hash-table) :missing "SIZE")
                :description "a string below a missing hash key answers as a symbol does"))

