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
;;; 0.10.0: the entry option REST-KEYWORDS (NIL, T or a list of strings;
;;; anything else: TYPE-ERROR at registration, nothing registered). NIL: as
;;; above. Otherwise every (:kw "name" EXPR) pair whose name is not in the
;;; list (STRING=; T lists none) goes into one fresh EQUAL hash table per
;;; call, key the name as written (case kept), a later duplicate winning;
;;; the call is (fn positional... :rest-keywords TABLE [keyword value]...),
;;; the table always passed (empty when there are no such pairs). Listed
;;; names are passed as keywords, as above.
;;;
;;; SAFE marks an entry the :untrusted profile allows (profiles.lisp).

;;;
;;; 0.2.1: PER-ENVIRONMENT REGISTRIES. Each TEMPLATE-ENVIRONMENT has its own
;;; filter, test, global and method registry (environment.lisp). The
;;; REGISTER-* functions take :ENVIRONMENT (NIL, the default: the global
;;; registry); the FIND-* functions take an optional ENVIRONMENT (default
;;; *TEMPLATE-ENVIRONMENT*; 0.2.3: CURRENT-TEMPLATE-ENVIRONMENT, which is
;;; the render's environment during a render) and look there first, then
;;; in the global registry. An environment entry shadows a global one of the same name,
;;; with its own :safe flag. For methods the environment's entries are tried
;;; first (most recent first), then the global ones, by OBJECT's type.
;;; Everything that resolves a name uses this order: the validator's name
;;; check and the profile's :safe question (with the environment given to
;;; VALIDATE-IR / VALIDATE-TEMPLATE, which COMPILE-TEMPLATE passes), and at
;;; render time generated code and the interpreter, against the
;;; environment of the RENDER-CONTEXT (the one the template was compiled
;;; in). Generated code names no function object: it looks the entry up
;;; when it runs.

(defvar *render-environment* nil
  "The environment of the render (or EVALUATE-EXPRESSION) in progress, for
TEMPLATE-METHOD (data.lisp), which gets no RENDER-CONTEXT.")

(defvar *render-context* nil
  "0.2.4: the RENDER-CONTEXT of the render (or EVALUATE-EXPRESSION) in
progress, for the operators' limits and CHECK-TEMPLATE-LIMIT (codegen.lisp).")

(defun current-template-environment ()
  "0.2.3: the environment of the render (or EVALUATE-EXPRESSION) in
progress, else *TEMPLATE-ENVIRONMENT*. A filter that takes another filter or
test by name (Jinja's map('f'), select('t')) resolves it here; the FIND-*
functions default to it."
  (or *render-environment* *template-environment*))

(defvar *filters* (make-hash-table :test 'equal))
(defvar *tests* (make-hash-table :test 'equal))
(defvar *globals* (make-hash-table :test 'equal))
(defvar *methods* (make-hash-table :test 'equal)
  "name → list of (type function safe rest-keywords), most recent first.")

(defun %check-name (name)
  (check-type name string)
  name)

(defun %global-table (kind)
  (ecase kind
    (:filter *filters*) (:test *tests*) (:global *globals*) (:method *methods*)))

(defun %slot-of (kind)
  (ecase kind (:filter 'filters) (:test 'tests) (:global 'globals) (:method 'methods)))

(defun %environment-table (environment kind &optional create)
  "ENVIRONMENT's table for KIND (NIL: none yet; CREATE makes it)."
  (when environment
    (let ((slot (%slot-of kind)))
      (or (slot-value environment slot)
          (and create
               (setf (slot-value environment slot) (make-hash-table :test 'equal)))))))

(defun %registry-table (kind environment)
  "The table REGISTER-* writes: ENVIRONMENT's, or the global one when NIL."
  (if environment
      (%environment-table environment kind t)
      (%global-table kind)))

(defun %string-list-p (x)
  "True when X is a proper list of strings."
  (do ((tail x (cdr tail)))
      ((atom tail) (null tail))
    (unless (stringp (car tail)) (return nil))))

(deftype %rest-keywords-option ()
  '(or boolean (and cons (satisfies %string-list-p))))

(defun %check-rest-keywords (rest-keywords)
  "REST-KEYWORDS (NIL, T or a list of strings; a list is copied), or a
TYPE-ERROR (STORE-VALUE restart)."
  (check-type rest-keywords %rest-keywords-option "NIL, T or a list of strings")
  (if (consp rest-keywords) (copy-list rest-keywords) rest-keywords))

(defun %register (kind name function safe rest-keywords environment)
  (let ((name (%check-name name))
        (rest-keywords (%check-rest-keywords rest-keywords)))
    (setf (gethash name (%registry-table kind environment))
          (list function (and safe t) rest-keywords))
    name))

(defun %find (kind name environment)
  "(values function safe-p rest-keywords): ENVIRONMENT's entry, else the global one."
  (let ((e (or (let ((table (%environment-table environment kind)))
                 (and table (gethash name table)))
               (gethash name (%global-table kind)))))
    (if e (values (first e) (second e) (third e)) nil)))

(defun register-template-filter (name function &key safe rest-keywords environment)
  "Register FUNCTION as the filter NAME, in ENVIRONMENT's registry or (NIL)
the global one. REST-KEYWORDS: NIL, T or a list of strings (header). Returns NAME."
  (%register :filter name function safe rest-keywords environment))

(defun find-template-filter (name &optional (environment (current-template-environment)))
  "(values function safe-p rest-keywords) of the filter NAME (ENVIRONMENT's,
else the global one), or NIL."
  (%find :filter name environment))

(defun register-template-test (name function &key safe rest-keywords environment)
  "Register FUNCTION as the test NAME, in ENVIRONMENT's registry or (NIL)
the global one. REST-KEYWORDS: NIL, T or a list of strings (header). Returns NAME."
  (%register :test name function safe rest-keywords environment))

(defun find-template-test (name &optional (environment (current-template-environment)))
  "(values function safe-p rest-keywords) of the test NAME (ENVIRONMENT's,
else the global one), or NIL."
  (%find :test name environment))

(defun register-template-global (name function &key safe rest-keywords environment)
  "Register FUNCTION as the global NAME, in ENVIRONMENT's registry or (NIL)
the global one. REST-KEYWORDS: NIL, T or a list of strings (header). Returns NAME."
  (%register :global name function safe rest-keywords environment))

(defun find-template-global (name &optional (environment (current-template-environment)))
  "(values function safe-p rest-keywords) of the global NAME (ENVIRONMENT's,
else the global one), or NIL."
  (%find :global name environment))

(defun register-template-method (type name function &key safe rest-keywords environment)
  "Register FUNCTION as the method NAME on objects of the Lisp TYPE, in
ENVIRONMENT's registry or (NIL) the global one. REST-KEYWORDS: NIL, T or a
list of strings (header). Returns NAME."
  (%check-name name)
  (let* ((rest-keywords (%check-rest-keywords rest-keywords))
         (table (%registry-table :method environment))
         (entries (remove type (gethash name table) :key #'first :test #'equal)))
    (setf (gethash name table)
          (cons (list type function (and safe t) rest-keywords) entries)))
  name)

(defun find-template-method (object name &optional (environment (current-template-environment)))
  "(values function safe-p rest-keywords) of the method NAME for OBJECT (the
most recently registered entry whose type OBJECT is of, ENVIRONMENT's entries
before the global ones), or NIL. With OBJECT :ANY, the first entry of NAME
whatever its type (the validator's question: is NAME known?)."
  (let* ((table (%environment-table environment :method))
         (entries (append (and table (gethash name table))
                          (gethash name *methods*)))
         (entry (if (eq object :any)
                    (first entries)
                    (find-if (lambda (e) (typep object (first e))) entries))))
    (if entry (values (second entry) (third entry) (fourth entry)) nil)))

(defun %name-and-options (spec)
  (if (consp spec) (values (first spec) (rest spec)) (values spec nil)))

(defmacro define-template-filter (name-and-options lambda-list &body body)
  "(define-template-filter (NAME &key safe rest-keywords) LAMBDA-LIST . BODY),
or NAME alone. Option forms are evaluated."
  (multiple-value-bind (name options) (%name-and-options name-and-options)
    `(register-template-filter ,name (lambda ,lambda-list ,@body)
                               :safe ,(getf options :safe)
                               :rest-keywords ,(getf options :rest-keywords))))

(defmacro define-template-test (name-and-options lambda-list &body body)
  "(define-template-test (NAME &key safe rest-keywords) LAMBDA-LIST . BODY),
or NAME alone. Option forms are evaluated."
  (multiple-value-bind (name options) (%name-and-options name-and-options)
    `(register-template-test ,name (lambda ,lambda-list ,@body)
                             :safe ,(getf options :safe)
                             :rest-keywords ,(getf options :rest-keywords))))

(defmacro define-template-global (name-and-options lambda-list &body body)
  "(define-template-global (NAME &key safe rest-keywords) LAMBDA-LIST . BODY),
or NAME alone. Option forms are evaluated."
  (multiple-value-bind (name options) (%name-and-options name-and-options)
    `(register-template-global ,name (lambda ,lambda-list ,@body)
                               :safe ,(getf options :safe)
                               :rest-keywords ,(getf options :rest-keywords))))

(defmacro define-template-method ((type name &key safe rest-keywords) lambda-list &body body)
  "(define-template-method (TYPE NAME &key safe rest-keywords) LAMBDA-LIST .
BODY). The first parameter of LAMBDA-LIST receives the object. Option forms
are evaluated."
  `(register-template-method ',type ,name (lambda ,lambda-list ,@body)
                             :safe ,safe :rest-keywords ,rest-keywords))
