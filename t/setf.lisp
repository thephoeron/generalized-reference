;;;; t/setf.lisp

;;;; Copyright (c) 2022--2026, "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>
;;;; Released under the MIT License. See generalized-reference/LICENSE for more information.

(in-package :generalized-reference-test)

;;; SETF of REF and $ (1.1.0).  The rules under test:
;;; - an existing key or element is changed in place, and REF then answers
;;;   the new value;
;;; - a key missing from a p-list or a-list is added at the front, as by
;;;   (SETF GETF), and the new list is stored back into the place it came
;;;   from, so even an empty list grows;
;;; - a missing key given as a string becomes a keyword in a p-list and a
;;;   symbol in *PACKAGE* in an a-list;
;;; - setting through a pseudosymbol changes the real symbol.

;;; Fixtures.

(defclass writable ()
  ((kept :initarg :kept :accessor kept
         :documentation "A slot whose writer marks what passes through it.")
   (bare :initarg :bare
         :documentation "A slot with no writer.")
   (plain :initarg :plain
          :documentation "A slot named like an ordinary function.")
   (scribble :initarg :scribble
             :documentation "A slot whose name has a SETF function that isn't generic."))
  (:documentation "An object with one slot for each way that SETF of REF can set a slot."))

(defmethod (setf kept) :around (value (w writable))
  "Store VALUE in a list marked :THROUGH-WRITER."
  (call-next-method (list :through-writer value) w))

(defun (setf scribble) (value object)
  "A setf function named like a slot, but not a generic function: SETF of
REF must not call it."
  (declare (ignore value object))
  (error "(SETF SCRIBBLE) was called"))

(defun fresh-writable ()
  "A new WRITABLE with 0 in every slot."
  (make-instance 'writable :kept 0 :bare 0 :plain 0 :scribble 0))

(defun plist-place-keys (plist)
  "The keys of PLIST, in order."
  (loop for k in plist by #'cddr collect k))

;;; Existing keys: changed in place.

(deftest setf-existing-plist-key
    (:suite setf-places :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "Setting a key a plist has, by keyword, symbol or name, changes it in place: the list stays EQ, REF answers the value, other keys keep theirs")
  (with-factors ((plist (plists +keys+ :min 1))
                 (key (one-of (plist-keys plist)))
                 (form (one-of '(:keyword :symbol :name)))
                 (value (values-gen)))
    (let* ((place plist) (before (copy-list plist))
           (named (ecase form
                    (:keyword key)
                    (:symbol (find (symbol-name key) +symbols+ :key #'symbol-name :test #'string=))
                    (:name (symbol-name key)))))
      (expect-equal value (setf ($ place named) value) :description "SETF answers the value")
      (expect (eq place plist) "same list")
      (expect-equal value (getf place key))
      (dolist (other (remove key (plist-keys before)))
        (expect-equal (getf before other) (getf place other))))))

(deftest setf-plist-key-to-nil
    (:suite setf-places :claim "REF answers NIL after NIL is set, in a plist holding a keyword and another symbol of the same name; before 1.4.0 it answered the symbol's own value")
  (let ((place (list :a 5 'a 7)))
    (setf ($ place 'a) nil)
    (expect-equal (list :a nil 'a 7) place :description "the keyword's value is set")
    (expect-equal nil ($ place 'a))))

(deftest setf-existing-alist-key
    (:suite setf-places :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "Setting a key an alist has, by symbol or by name, changes its pair in place")
  (with-factors ((alist (alists +symbols+ :min 1))
                 (key (one-of (mapcar #'car alist)))
                 (by-name (booleans))
                 (value (values-gen)))
    (let ((place alist) (*package* (find-package :generalized-reference-test)))
      (setf ($ place (if by-name (symbol-name key) key)) value)
      (expect (eq place alist) "same list")
      (expect-equal value (cdr (assoc key place)))
      (expect-equal (length alist) (length place)))))

(deftest setf-containers
    (:suite setf-places :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "Hash tables, vectors, arrays and symbol p-lists are set as GETHASH, AREF and GET set them, and REF answers the value")
  (with-factors ((value (values-gen))
                 (i (integers 0 3))
                 (j (integers 0 2)))
    (let ((hash (make-hash-table :test 'equal))
          (vector (vector 0 1 2 3))
          (array (make-array '(4 3) :initial-element 0))
          (symbol (gensym "SETF-PLIST-")))
      (setf ($ hash "key") value ($ vector i) value ($ array (list i j)) value
            ($ symbol 'colour) value)
      (expect-equal value (gethash "key" hash))
      (expect-equal value (aref vector i))
      (expect-equal value (aref array i j))
      (expect-equal value (get symbol :colour) :description "under the keyword of the name")
      (expect-equal (list value value value value)
                    (list ($ hash "key") ($ vector i) ($ array (list i j)) ($ symbol 'colour))))))

(deftest setf-symbol-property-by-string
    (:suite setf-places :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A symbol's property is set by string under the keyword of that name, which is made if it doesn't exist, and nothing is made in *PACKAGE*")
  (with-factors ((name (hostile-names)) (value (values-gen)))
    (let ((symbol (make-symbol "SPECIMEN"))
          (*package* (find-package :generalized-reference-test)))
      (setf (symbol-plist symbol) (list :alpha 0))
      (unwind-protect
           (progn
             (expect-equal value (setf ($ symbol "ALPHA") value))
             (expect-equal (list :alpha value) (symbol-plist symbol) :description "changed in place")
             (setf ($ symbol name) value)
             (expect-equal value (get symbol (find-symbol name :keyword)))
             (expect-equal value ($ symbol name))
             (expect-equal nil (find-symbol name) :description "nothing new in *PACKAGE*"))
        (let ((keyword (find-symbol name :keyword)))
          (when keyword (unintern keyword :keyword)))))))

(deftest setf-object-slots
    (:suite setf-places :claim "A slot is set through its writer when a SETF generic function applies, else with SLOT-VALUE; a same-named function that isn't one is never called; a string names a slot from any package")
  (let ((w (fresh-writable)))
    (setf ($ w 'kept) 1 ($ w 'bare) 2 ($ w 'plain) 3 ($ w 'scribble) 4)
    (expect-equal '(:through-writer 1) (slot-value w 'kept))
    (expect-equal 2 (slot-value w 'bare))
    (expect-equal 3 (slot-value w 'plain))
    (expect-equal 4 (slot-value w 'scribble))
    (dolist (package '(:cl-user :keyword :generalized-reference-test))
      (let ((*package* (find-package package)))
        (setf ($ w "BARE") package)
        (expect-equal package (slot-value w 'bare))))
    (expect-signals error (setf ($ w "NO-SUCH-SLOT") 1))
    (expect-signals error (setf ($ w 'no-such-slot) 1))))

;;; Missing keys: added at the front and stored back.

(deftest setf-missing-key-added-at-front
    (:suite setf-places :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A key missing from a plist or alist goes at the front, the old list follows unchanged (EQ), and the variable holds the new list")
  (with-factors ((kind (one-of '(:plist :alist)))
                 (keys (distinct-keys +symbols+ :min 2))
                 (value (values-gen)))
    (let* ((new-key (first keys))
           (old (if (eq kind :plist)
                    (loop for k in (rest keys) append (list k 0))
                    (loop for k in (rest keys) collect (cons k 0))))
           (place old))
      (setf ($ place new-key) value)
      (expect (eq (if (eq kind :plist) (cddr place) (cdr place)) old)
              "old list follows the new key")
      (if (eq kind :plist)
          (expect-equal (list new-key value) (subseq place 0 2))
          (expect-equal (cons new-key value) (first place)))
      (expect-equal value ($ place new-key)))))

(deftest setf-empty-list-grows
    (:suite setf-places :claim "An empty list in a variable takes a key, by symbol or by name, and becomes a plist")
  (let ((place '()))
    (setf ($ place 'colour) :red)
    (expect-equal '(colour :red) place))
  (let ((place '()))
    (setf ($ place "COLOUR") :red)
    (expect-equal '(:colour :red) place)
    (expect-equal :red ($ place :colour))))

(deftest setf-missing-string-key-creates-symbol
    (:suite setf-places :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "A missing key given as a string becomes a keyword in a plist and a symbol in *PACKAGE* in an alist; reading the same name then finds it")
  (with-factors ((name (hostile-names)))
    (let ((plist (list :alpha 1))
          (alist (list (cons 'alpha 1)))
          (*package* (find-package :generalized-reference-test)))
      (unwind-protect
           (progn
             (setf ($ plist name) :p ($ alist name) :a)
             (expect (eq (first plist) (find-symbol name :keyword)) "keyword made")
             (expect (eq (car (first alist)) (find-symbol name)) "symbol made in *PACKAGE*")
             (expect-equal :p ($ plist name))
             (expect-equal :a ($ alist name)))
        (let ((k (find-symbol name :keyword)) (s (find-symbol name)))
          (when k (unintern k :keyword))
          (when s (unintern s)))))))

(deftest setf-stores-back-through-containers
    (:suite setf-places :claim "A grown list is stored back into the container that held it: a plist, an alist, a hash table, a slot")
  (let ((plist (list :inner (list :a 1)))
        (alist (list (cons 'inner (list :a 1))))
        (hash (make-hash-table))
        (w (fresh-writable)))
    (setf (gethash :inner hash) (list :a 1)
          (slot-value w 'bare) (list :a 1))
    (setf ($ plist :inner :b) 2 ($ alist 'inner :b) 2 ($ hash :inner :b) 2 ($ w 'bare :b) 2)
    (expect-equal '(:b 2 :a 1) (getf plist :inner))
    (expect-equal '(:b 2 :a 1) (cdr (assoc 'inner alist)))
    (expect-equal '(:b 2 :a 1) (gethash :inner hash))
    (expect-equal '(:b 2 :a 1) (slot-value w 'bare))
    (setf ($ plist :fresh :deep) 3)
    (expect-equal '(:deep 3) (getf plist :fresh) :description "a missing level becomes a plist")))

(deftest setf-evaluates-once-in-order
    (:suite setf-places :claim "SETF of $ evaluates the place's subforms and the value once each, left to right, and answers the value")
  (let ((trace '()) (cells (list (list :a 1))))
    (flet ((note (tag x) (push tag trace) x))
      (expect-equal :v (setf ($ (car (note :place cells)) (note :key :a)) (note :value :v)))
      (expect-equal '(:place :key :value) (reverse trace))
      (expect-equal '(:a :v) (car cells)))))

;;; Refusals.

(defun not-a-place-message (thunk)
  "The message of the error THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (error (e) (princ-to-string e))))

(deftest setf-not-a-place
    (:suite setf-places :claim "When the first argument isn't a place (a call, a literal or a constant), an existing key is still set, but adding a key signals an error that says so")
  (let ((list (list :a 1))
        (cell (list (list :a 1))))
    (expect-equal 2 (setf ($ (identity list) :a) 2))
    (expect-equal '(:a 2) list)
    (expect (search "is not a place" (not-a-place-message (lambda () (setf ($ (identity list) :b) 3))))
            "a CL function call is not a place")
    (expect-equal '(:a 2) list)
    (expect (search "is not a place" (not-a-place-message (lambda () (setf ($ ((lambda () list)) :b) 3))))
            "a lambda form is not a place")
    (expect (search "is not a place" (not-a-place-message (lambda () (setf ($ nil :b) 3))))
            "a constant is not a place")
    ;; A literal is not a place either; nothing can be set in 42, so the error comes first from %REF.
    (expect-signals error (setf ($ 42 :b) 3))
    ;; A constant symbol is not a place, but a symbol is a store: its p-list changes in place.
    (unwind-protect
         (progn (setf ($ :gr-setf-constant :colour) :red)
                (expect-equal :red (get :gr-setf-constant :colour)))
      (setf (symbol-plist :gr-setf-constant) nil))
    ;; CL accessors are places: the grown list goes back into the CAR.
    (setf ($ (car cell) :b) 2)
    (expect-equal '((:b 2 :a 1)) cell)
    ;; Operators of other packages are taken to be places, as SETF takes them.
    (flet ((same () list))
      (expect-signals undefined-function (setf ($ (same) :b) 3))
      (expect-equal '(:a 2) list))))

(deftest setf-key-lookup-paths
    (:suite setf-places :claim "Keys are found for writing as reading finds them: a symbol with no keyword of its name, a string naming a keyword or a symbol, and %REF's own SETF on lists")
  (let* ((odd (gensym "NO-KEYWORD-"))
         (plist (list odd 1 :a 2))
         (alist (list (cons 'alpha 1)))
         (*package* (find-package :generalized-reference-test)))
    (setf ($ plist odd) 10)
    (expect-equal (list odd 10 :a 2) plist)
    (setf ($ plist "A") 20)
    (expect-equal (list odd 10 :a 20) plist)
    (setf ($ alist "ALPHA") 30)
    (expect-equal '((alpha . 30)) alist)
    (expect-equal 40 (setf (%ref plist :a) 40))
    (expect-equal 50 (setf (%ref plist "A") 50))
    (expect-equal (list odd 10 :a 50) plist)
    (expect-signals error (setf (%ref plist "MISSING-KEY-FOR-SETF") 1))
    (expect-signals error (setf (%ref alist 'beta) 1))
    (expect-equal '((alpha . 30)) alist)))

(deftest setf-pseudosymbol-of-a-gone-symbol
    (:suite setf-places :claim "Setting through a pseudosymbol whose symbol has since been uninterned signals an error, and no symbol of that name comes back")
  (let* ((pkg (find-package :generalized-reference-fixture))
         (name (symbol-name (gensym "SETF-GONE-")))
         (symbol (intern name pkg))
         (psym ($ pkg symbol)))
    (unintern symbol pkg)
    (unwind-protect
         (progn
           (expect-signals error (setf (%ref psym :colour) :red))
           (expect-equal nil (symbol-plist symbol))
           (expect-equal nil (nth-value 1 (find-symbol name pkg)) :description "not interned again"))
      (let ((again (find-symbol name pkg)))
        (when again (unintern again pkg))))))

(deftest setf-refusals
    (:suite setf-places :claim "Series, structures, plain lists, a level that holds nothing, and %REF's own SETF on a missing list key all signal an error and change nothing")
  (let ((not-found-plist (copy-list (symbol-plist :not-found)))
        (series (series:scan '(1 2 3)))
        (struct (make-plain-struct))
        (plain (list 1 2 3))
        (hash (make-hash-table))
        (list (list :a 1)))
    (expect-signals error (setf ($ series 0) 9))
    (expect-signals error (setf ($ struct 'x) 9))
    (expect-signals error (setf ($ plain 'x) 9))
    (expect-equal '(1 2 3) plain)
    (expect-signals error (setf ($ hash :missing :key) 9))
    (expect-equal not-found-plist (symbol-plist :not-found) :description "the :NOT-FOUND keyword untouched")
    (expect-signals error (setf (%ref list :b) 2))
    (expect-equal '(:a 1) list)
    (expect-signals error (macroexpand '(setf (ref x) 1)) :description "a key is required")))

(deftest setf-on-nil-itself
    (:suite setf-places :claim "%REF's own SETF on NIL signals an error, as on any list without the key, and leaves NIL's property list alone; before 1.4.0 a symbol key was written there")
  (let ((before (copy-list (symbol-plist nil))))
    (unwind-protect
         (progn
           (expect-signals error (setf (%ref nil :%gr-on-nil) 1))
           (expect-signals error (setf (%ref nil "%GR-ON-NIL") 1))
           (expect-equal before (symbol-plist nil)))
      (remprop nil :%gr-on-nil))))

;;; Packages: through pseudosymbols to the real symbol.

(deftest setf-through-pseudosymbol
    (:suite setf-places :claim "Setting :VALUE, :FUNCTION or a property through a package's pseudosymbol changes the real symbol; :NAME and :PACKAGE can't be set")
  (let* ((pkg (find-package :generalized-reference-fixture))
         (symbol (intern "SETF-TARGET" pkg)))
    (unwind-protect
         (progn
           (setf ($ pkg symbol :value) 42)
           (expect-equal 42 (symbol-value symbol))
           (setf ($ pkg symbol :function) (lambda () :set))
           (expect-equal :set (funcall symbol))
           (setf ($ pkg symbol :colour) :blue)
           (expect-equal :blue (get symbol :colour))
           (expect-equal :blue ($ pkg symbol :colour))
           (setf ($ pkg symbol "VALUE") 43)
           (expect-equal 43 (symbol-value symbol))
           (setf ($ pkg "SETF-TARGET" :value) 44)
           (expect-equal 44 (symbol-value symbol) :description "the symbol named by a string")
           (setf ($ pkg "SETF-TARGET" "COLOUR") :green)
           (expect-equal :green (get symbol :colour))
           (expect-signals error (setf ($ pkg "SETF-TARGET") 1))
           (expect-signals error (setf ($ pkg "%GR-NO-SUCH-SYMBOL" :value) 1))
           (expect-equal nil (find-symbol "%GR-NO-SUCH-SYMBOL" pkg) :description "nothing interned")
           (expect-signals error (setf ($ pkg symbol :name) "OTHER"))
           (expect-signals error (setf ($ pkg symbol :package) pkg)))
      (makunbound symbol)
      (fmakunbound symbol)
      (setf (symbol-plist symbol) nil)
      (unintern symbol pkg))))

(deftest setf-dollar-is-setf-ref
    (:suite setf-places :claim "SETF of $ expands as SETF of REF does")
  (expect-equal (macroexpand-1 '($ a b c)) '(ref a b c)))
