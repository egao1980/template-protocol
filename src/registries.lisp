(in-package #:template-protocol)

;;; Registries shared by all front ends (brief: "API sketch"). Given,
;;; complete: they are storage only. Names are strings (compared with
;;; STRING=, case-sensitive); registering a name again replaces the entry.
;;;
;;; Calling conventions of the registered functions:
;;;   filter  (fn value arg... [keyword value]...)  → value
;;;   test    (fn value arg... [keyword value]...)  → generalized boolean
;;;   global  (fn arg... [keyword value]...)        → value
;;;   method  (fn object arg... [keyword value]...) → value
;;; A (:kw "name" EXPR) argument is passed after the positional arguments as
;;; the existing keyword symbol whose name is (STRING-UPCASE name), found
;;; with FIND-SYMBOL in KEYWORD, never interned. No such keyword, or the
;;; function does not accept it: TEMPLATE-RENDER-ERROR at render time.
;;;
;;; SAFE marks an entry the :untrusted profile allows (profiles.lisp).

(defvar *filters* (make-hash-table :test 'equal))
(defvar *tests* (make-hash-table :test 'equal))
(defvar *globals* (make-hash-table :test 'equal))
(defvar *methods* (make-hash-table :test 'equal)
  "name → list of (type function safe), most recent first.")

(defun %check-name (name)
  (check-type name string)
  name)

(defun register-template-filter (name function &key safe)
  "Register FUNCTION as the filter NAME. Returns NAME."
  (setf (gethash (%check-name name) *filters*) (cons function (and safe t)))
  name)

(defun find-template-filter (name)
  "(values function safe-p) of the filter NAME, or NIL."
  (let ((e (gethash name *filters*)))
    (if e (values (car e) (cdr e)) nil)))

(defun register-template-test (name function &key safe)
  "Register FUNCTION as the test NAME. Returns NAME."
  (setf (gethash (%check-name name) *tests*) (cons function (and safe t)))
  name)

(defun find-template-test (name)
  "(values function safe-p) of the test NAME, or NIL."
  (let ((e (gethash name *tests*)))
    (if e (values (car e) (cdr e)) nil)))

(defun register-template-global (name function &key safe)
  "Register FUNCTION as the global NAME. Returns NAME."
  (setf (gethash (%check-name name) *globals*) (cons function (and safe t)))
  name)

(defun find-template-global (name)
  "(values function safe-p) of the global NAME, or NIL."
  (let ((e (gethash name *globals*)))
    (if e (values (car e) (cdr e)) nil)))

(defun register-template-method (type name function &key safe)
  "Register FUNCTION as the method NAME on objects of the Lisp TYPE.
Returns NAME."
  (%check-name name)
  (let ((entries (remove type (gethash name *methods*) :key #'first :test #'equal)))
    (setf (gethash name *methods*) (cons (list type function (and safe t)) entries)))
  name)

(defun find-template-method (object name)
  "(values function safe-p) of the method NAME for OBJECT (the most recently
registered entry whose type OBJECT is of), or NIL. With OBJECT :ANY, the first
entry of NAME whatever its type (the validator's question: is NAME known?)."
  (let ((entry (if (eq object :any)
                   (first (gethash name *methods*))
                   (find-if (lambda (e) (typep object (first e)))
                            (gethash name *methods*)))))
    (if entry (values (second entry) (third entry)) nil)))

(defun %name-and-options (spec)
  (if (consp spec) (values (first spec) (rest spec)) (values spec nil)))

(defmacro define-template-filter (name-and-options lambda-list &body body)
  "(define-template-filter (NAME &key safe) LAMBDA-LIST . BODY), or NAME alone."
  (multiple-value-bind (name options) (%name-and-options name-and-options)
    `(register-template-filter ,name (lambda ,lambda-list ,@body)
                               :safe ,(getf options :safe))))

(defmacro define-template-test (name-and-options lambda-list &body body)
  "(define-template-test (NAME &key safe) LAMBDA-LIST . BODY), or NAME alone."
  (multiple-value-bind (name options) (%name-and-options name-and-options)
    `(register-template-test ,name (lambda ,lambda-list ,@body)
                             :safe ,(getf options :safe))))

(defmacro define-template-global (name-and-options lambda-list &body body)
  "(define-template-global (NAME &key safe) LAMBDA-LIST . BODY), or NAME alone."
  (multiple-value-bind (name options) (%name-and-options name-and-options)
    `(register-template-global ,name (lambda ,lambda-list ,@body)
                               :safe ,(getf options :safe))))

(defmacro define-template-method ((type name &key safe) lambda-list &body body)
  "(define-template-method (TYPE NAME &key safe) LAMBDA-LIST . BODY). The
first parameter of LAMBDA-LIST receives the object."
  `(register-template-method ',type ,name (lambda ,lambda-list ,@body) :safe ,safe))
