;;;; t/tools/deliberate-breaks.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

;;;; Shows that each test can fail: redefine part of the library wrongly
;;;; (mostly as 1.0.3 had it, or as SETF of REF could go wrong), run the tests
;;;; aimed at it, then reload the real source.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load t/tools/deliberate-breaks.lisp

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "generalized-reference/test" :silent t)
(in-package :generalized-reference)
(defparameter *source* (asdf:system-relative-pathname "generalized-reference" "generalized-reference.lisp")
  "The library's source file, loaded again after each break.")
(defun restore ()
  "Load the library's source again, and take out the names a break interned."
  (handler-bind ((warning #'muffle-warning)) (load *source*))
  ;; A break that interns leaves hostile names behind in this image: take them out.
  (dolist (p (list :keyword :generalized-reference-test :generalized-reference))
    (do-symbols (s p) (when (and (eq (symbol-package s) (find-package p)) (eql 0 (search "%GR-HOSTILE-" (symbol-name s)))) (unintern s p)))))
(defparameter *breaks*
  '(("alist test ignores element type (1.0.3)"
     (defun proper-alist-p (object) (proper-list-p object))
     (plain-list-tail junk-lists-never-signal))
    ("plain-list miss not guarded (1.0.3)"
     (defmethod %ref ((store list) (key symbol))
       (cond ((property-list-p store) (getf store key))
             ((proper-alist-p store) (cdr (assoc key store)))
             (t (nthcdr (position key store :test #'equalp) store))))
     (plain-list-tail junk-lists-never-signal))
    ("package: no BOUNDP check (1.0.3)"
     (defmethod %ref ((pkg package) (sym symbol))
       (let ((the-sym (find-symbol (symbol-name sym) pkg)))
         (make-instance 'pseudosymbol :name (symbol-name the-sym) :package-name (package-name (symbol-package the-sym))
                        :value (symbol-value the-sym) :function (if (fboundp the-sym) (symbol-function the-sym) :not-bound)
                        :plist (symbol-plist the-sym))))
     (package-symbol-cells package-known-answers missing-symbol-in-package))
    ("pseudosymbol :NAME answers the package name"
     (defmethod %ref ((psym pseudosymbol) (sym symbol))
       (case (find-keyword (symbol-name sym))
         (:name (pseudosymbol-package-name psym)) (:package (find-package (pseudosymbol-package-name psym)))
         (:package-name (pseudosymbol-package-name psym)) (:value (pseudosymbol-value psym))
         (:function (pseudosymbol-function psym)) (otherwise (getf (pseudosymbol-plist psym) sym))))
     (package-symbol-cells))
    ("any function named like the slot is called (1.0.3)"
     (defun reader-applies-p (name object) (declare (ignore object)) (fboundp name))
     (object-slot-named-like-other-functions object-slot-without-reader))
    ("slot name string interned in *PACKAGE* (1.0.3)"
     (defmethod %ref ((store standard-object) (slot-name string)) (%ref store (intern slot-name)))
     (object-slot-by-name-from-any-package object-slot-through-reader))
    ("lookups intern into KEYWORD (1.0.3)"
     (defun find-keyword (name) (values (intern (string name) :keyword) t))
     (lookups-intern-nothing))
    ("series index scanned as an integer (1.0.3)"
     (defmethod %ref ((store structure-object) (index integer))
       (if (series-p store) (choose (mask (scan index)) store) :not-series-element))
     (series-by-index))
    ("hash miss answers NIL"
     (defmethod %ref ((store hash-table) (hash-key t)) (gethash hash-key store))
     (hash-table-lookup))
    ("SERIES-P true of everything"
     (defun series-p (obj) (declare (ignore obj)) t)
     (series-p-recognises-series))
    ("REF reduces from the end"
     (defun ref (&rest references) (reduce #'%ref references :from-end t))
     (chain-reaches-leaf ref-arity))
    ("vector index off by one"
     (defmethod %ref ((store vector) (index integer)) (aref store (min (1+ index) (1- (length store)))))
     (vector-by-index))
    ("array indices reversed"
     (defmethod %ref ((store array) (indices sequence)) (apply #'aref store (reverse (coerce indices 'list))))
     (array-by-indices))
    ("symbol property looked up by the symbol itself"
     (defmethod %ref ((store symbol) (prop symbol)) (get store prop))
     (symbol-property-by-name symbol-property-known-answers))
    ("plist ignores the keyword of a plain symbol"
     (defmethod %ref ((store list) (key symbol))
       (cond ((property-list-p store) (getf store key))
             ((proper-alist-p store) (cdr (assoc key store)))
             (t (let ((p (position key store :test #'equalp))) (and p (nthcdr p store))))))
     (plist-by-keyword-symbol-and-name readme-plist))
    ("missing symbol answers NIL"
     (defmethod %ref :around ((pkg package) (sym symbol))
       (let ((r (call-next-method))) (if (eq r :not-found) nil r)))
     (missing-symbol-in-package package-known-answers))
    ("p-list test accepts any key"
     (defun property-list-p (object) (and (listp object) (evenp (length object))))
     (plain-list-tail junk-lists-never-signal plist-by-keyword-symbol-and-name))
    ("$ expands to LIST"
     (defmacro $ (&rest references) `(list ,@references))
     (dollar-is-ref))
    ("SETF adds a missing key at the end"
     (defun put-list (list key value &optional (add t))
       (cond ((property-list-p list)
              (let ((tail (plist-key list key)))
                (cond (tail (setf (cadr tail) value) list)
                      ((not add) (missing-key list key))
                      (t (append list (list (if (stringp key) (intern key :keyword) key) value))))))
             ((proper-alist-p list)
              (let ((pair (alist-key list key)))
                (cond (pair (setf (cdr pair) value) list)
                      ((not add) (missing-key list key))
                      (t (append list (list (cons (if (stringp key) (intern key) key) value)))))))
             (t (error "Neither a p-list nor an a-list."))))
     (setf-missing-key-added-at-front setf-empty-list-grows))
    ("SETF makes a plist's string key a symbol in *PACKAGE*"
     (defun put-list (list key value &optional (add t))
       (cond ((property-list-p list)
              (let ((tail (plist-key list key)))
                (cond (tail (setf (cadr tail) value) list)
                      ((not add) (missing-key list key))
                      (t (list* (if (stringp key) (intern key) key) value list)))))
             ((proper-alist-p list)
              (let ((pair (alist-key list key)))
                (cond (pair (setf (cdr pair) value) list)
                      ((not add) (missing-key list key))
                      (t (acons (if (stringp key) (intern key) key) value list)))))
             (t (error "Neither a p-list nor an a-list."))))
     (setf-missing-string-key-creates-symbol))
    ("SETF doesn't store a grown list back"
     (progn (defmethod %put ((store list) (key symbol) value) (put-list store key value) store)
            (defmethod %put ((store list) (key string) value) (put-list store key value) store))
     (setf-empty-list-grows setf-stores-back-through-containers setf-missing-key-added-at-front))
    ("SETF of :VALUE through a pseudosymbol sets only the copy"
     (defmethod (setf %ref) (value (psym pseudosymbol) (sym symbol))
       (case (find-keyword (symbol-name sym))
         (:value (setf (pseudosymbol-value psym) value))
         (:function (setf (pseudosymbol-function psym) value))
         ((:name :package :package-name) (error "Can't set ~A." sym))
         (otherwise (setf (getf (pseudosymbol-plist psym) sym) value))))
     (setf-through-pseudosymbol))
    ("SETF of a slot ignores its writer"
     (defun writer-applies-p (name value object) (declare (ignore name value object)) nil)
     (setf-object-slots))
    ("SETF of a slot calls any function named (SETF slot)"
     (defun writer-applies-p (name value object) (declare (ignore value object)) (fboundp (list 'setf name)))
     (setf-object-slots))
    ("SETF below a missing level writes on the answer keyword"
     (defmethod %put ((store symbol) key value) (setf (%ref store key) value) store)
     (setf-refusals))
    ("%REF's own SETF adds missing list keys"
     (progn (defmethod (setf %ref) (value (store list) (key symbol)) (put-list store key value) value)
            (defmethod (setf %ref) (value (store list) (key string)) (put-list store key value) value))
     (setf-refusals setf-key-lookup-paths))
    ("SETF of a hash table key changes nothing"
     (defmethod (setf %ref) (value (store hash-table) (hash-key t)) value)
     (setf-containers setf-stores-back-through-containers))
    ("SETF of a vector index off by one"
     (defmethod (setf %ref) (value (store vector) (index integer))
       (setf (aref store (min (1+ index) (1- (length store)))) value))
     (setf-containers))
    ("SETF through a pseudosymbol whose symbol is gone interns it again"
     (defun store-symbol (psym) (intern (pseudosymbol-name psym) (pseudosymbol-package-name psym)))
     (setf-pseudosymbol-of-a-gone-symbol))
    ("NIL and a symbol read NIL's property list (1.2.0)"
     (defmethod %ref ((store null) (key symbol)) (get store key))
     (nil-is-the-empty-list))
    ("NIL and a string read NIL's property list"
     (defmethod %ref ((store null) (key string)) (get store (find-keyword key)))
     (nil-is-the-empty-list))
    ("SETF of NIL and a symbol writes NIL's property list (1.2.0)"
     (defmethod (setf %ref) (value (store null) (key symbol)) (setf (get store key) value))
     (setf-on-nil-itself))
    ("SETF of NIL and a string writes NIL's property list"
     (defmethod (setf %ref) (value (store null) (key string))
       (setf (get store (intern key :keyword)) value))
     (setf-on-nil-itself))
    ("symbol property by string ignores case"
     (defmethod %ref ((store symbol) (prop string)) (get store (find-keyword (string-upcase prop))))
     (symbol-property-by-string))
    ("SETF of a symbol property by string makes the symbol in *PACKAGE*"
     (defmethod (setf %ref) (value (store symbol) (prop string)) (setf (get store (intern prop)) value))
     (setf-symbol-property-by-string))
    ("package symbol by string ignores case"
     (defmethod %ref ((pkg package) (name string)) (%ref pkg (make-symbol (string-upcase name))))
     (package-symbol-by-string))
    ("plist keyword holding NIL gives way to the symbol (1.2.0)"
     (defmethod %ref ((store list) (key symbol))
       (cond ((property-list-p store)
              (or (multiple-value-bind (keyword found) (find-keyword (symbol-name key))
                    (and found (getf store keyword)))
                  (getf store key)))
             ((proper-alist-p store) (cdr (assoc key store)))
             (t (let ((p (position key store :test #'equalp))) (and p (nthcdr p store))))))
     (plist-with-keyword-and-symbol plist-keyword-holding-nil setf-plist-key-to-nil))
    ("a symbol with no home package signals an error (1.2.0)"
     (defun home-package-name (symbol) (package-name (symbol-package symbol)))
     (package-symbol-without-home))
    ("SERIES-REF answers the element after the index"
     (series::defun series-ref (series index)
       (declare (optimizable-series-function) (type (series t) series) (off-line-port series))
       (subseries series (1+ index) (+ index 2)))
     (series-ref-agrees series-lookups-fuse series-lookups-stop))
    ("SERIES-REF-ALL answers everything up to the largest index"
     (series::defun series-ref-all (series indices)
       (declare (optimizable-series-function) (type (series t) series) (off-line-port series))
       (subseries series 0 (1+ (reduce #'max indices :initial-value -1))))
     (series-ref-all-agrees series-lookups-fuse series-lookups-stop))
    ("SERIES-REF-ALL reads on after the largest index"
     (series::defun series-ref-all (series indices)
       (declare (optimizable-series-function) (type (series t) series) (off-line-port series 0))
       (choose (mask (scan 'list (coerce indices 'list))) series))
     (series-lookups-stop))
    ("SERIES-REF-IF answers what the function refuses"
     (series::defun series-ref-if (series predicate)
       (declare (optimizable-series-function) (type (series t) series) (off-line-port series))
       (choose-if (lambda (element) (not (cl:funcall predicate element))) series))
     (series-ref-if-agrees series-lookups-fuse))
    ("SERIES-REF defined without SERIES knowing it"
     (series::defun series-ref (series index) (subseries series index (1+ index)))
     (series-lookups-fuse))
    ("series index read past the element found (1.2.0)"
     (defmethod %ref ((store structure-object) (index integer))
       (if (series-p store) (choose (mask (scan (list index))) store) :not-series-element))
     (series-lookups-stop))
    ("series indices read past the last (1.2.0)"
     (defmethod %ref ((store structure-object) (indices sequence))
       (if (series-p store) (choose (mask (scan indices)) store) :not-series-elements))
     (series-lookups-stop)))
  "Each break: its name, the form that makes it, and the tests that should
catch it.")
(defun verdicts (tests &optional (seed 20261215))
  "Run TESTS, named by symbols of any package, from SEED: a list of each
test's name and verdict."
  (let ((report (cl-falsify:run (mapcar (lambda (n) (find-symbol (symbol-name n) :generalized-reference-test)) tests)
                                :seed seed :print nil)))
    (mapcar (lambda (r) (list (cl-falsify:result-name r) (cl-falsify:result-verdict r)))
            (cl-falsify:report-results report))))
(let ((*package* (find-package :generalized-reference)) (caught 0))
  (format t "~&IMPLEMENTATION: ~A ~A~%" (lisp-implementation-type) (lisp-implementation-version))
  (format t "Baseline (fixed source): ~S~%"
          (remove-duplicates (mapcar #'second (verdicts (loop for b in *breaks* append (third b))))))
  (dolist (b *breaks*)
    (destructuring-bind (name form tests) b
      (handler-bind ((warning #'muffle-warning)) (eval (let ((*package* (find-package :generalized-reference))) form)))
      (let* ((vs (verdicts tests))
             (hit (some (lambda (v) (member (second v) '(:falsified :flaky))) vs)))
        (when hit (incf caught))
        (format t "~&~:[MISSED~;caught~]  ~A~%~{    ~{~(~A~) ~S~}~%~}" hit name vs))
      (when (search ":around" (prin1-to-string form) :test (function char-equal))
        (remove-method #'%ref (find-method #'%ref '(:around) (list (find-class 'package) (find-class 'symbol)))))
      (restore)))
  (format t "~&~D of ~D breaks caught; after restoring: ~S~%" caught (length *breaks*)
          (remove-if (lambda (v) (eq (second v) :corroborated)) (verdicts (remove-duplicates (loop for b in *breaks* append (third b))) 777))))
(uiop:quit 0)
