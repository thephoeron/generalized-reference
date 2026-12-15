;;;; t/tools/deliberate-breaks.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

;;;; Shows that each test can fail: redefine part of the library wrongly
;;;; (mostly as 1.0.3 had it), run the tests aimed at it, then reload the
;;;; real source.  From the repository root:
;;;;   sbcl --non-interactive --no-userinit --load t/tools/deliberate-breaks.lisp

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "generalized-reference/test" :silent t)
(in-package :generalized-reference)
(defparameter *source* (asdf:system-relative-pathname "generalized-reference" "generalized-reference.lisp"))
(defun restore ()
  (handler-bind ((warning #'muffle-warning)) (load *source*))
  ;; A break that interns leaves hostile names behind in this image: take them out.
  (dolist (p (list :keyword :generalized-reference-test :generalized-reference))
    (do-symbols (s p) (when (and (eq (symbol-package s) (find-package p)) (eql 0 (search "%GR-HOSTILE-" (symbol-name s)))) (unintern s p)))))
(defparameter *breaks*
  '(("alist test ignores element type (1.0.3)"
     (defun proper-alist-p (object) (typep object 'trivial-types:association-list))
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
    ("$ expands to LIST"
     (defmacro $ (&rest references) `(list ,@references))
     (dollar-is-ref))))
(defun verdicts (tests &optional (seed 20261215))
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
