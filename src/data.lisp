(in-package #:template-protocol)

;;; The context data model (brief: "Context data model"): json-protocol's.
;;;
;;;   MAPPINGS   hash tables (string keys; a keyword key matches the string
;;;              of its downcased name: :people ↔ "people"), TEMPLATE-DICTs,
;;;              and objects with a TEMPLATE-GET method.
;;;   SEQUENCES  vectors (strings excepted) and lists.
;;;   NULL       :null (json-protocol:null-p). FALSE nil. TRUE t.
;;;   Plists and alists are sequences; they count as mappings only when
;;;   wrapped with TEMPLATE-DICT.
;;;
;;; UNDEFINED. A missing name or key yields a TEMPLATE-UNDEFINED (lenient and
;;; chainable modes), which renders as "" and is false. In :chainable mode
;;; TEMPLATE-GET on an undefined is again undefined; in :lenient mode too
;;; (T0; Jinja's own lenient rule is a T1 concern). In :strict mode a
;;; missing name signals TEMPLATE-UNDEFINED-ERROR (conditions.lisp).
;;;
;;; TRUTH (TEMPLATE-TRUTHY-P): false are NIL, :null, undefined, 0 (any
;;; number = 0), "", empty vectors, empty hash tables and empty
;;; TEMPLATE-DICTs; everything else is true.
;;;
;;; STRINGS (TEMPLATE-STRING), T0 rules: a string is itself; a character a
;;; one-character string; an integer its decimal digits; undefined and :null
;;; "". Other values: the implementation's choice until T1 (the Jinja runtime
;;; brings Python's rules).

(defclass template-dict ()
  ((entries :initarg :entries :reader template-dict-entries
            :documentation "The wrapped plist or alist, unchanged."))
  (:documentation "A plist or alist that counts as a mapping."))

(defun template-dict (plist-or-alist)
  "Wrap PLIST-OR-ALIST as a mapping. A list whose first element is a cons is
an alist; otherwise a plist. Keys match like hash-table keys."
  (make-instance 'template-dict :entries plist-or-alist))

(defun template-dict-p (x) (typep x 'template-dict))

(defclass template-undefined ()
  ((name :initarg :name :initform nil :reader template-undefined-name
         :documentation "The missing name or key, when known."))
  (:documentation "The value of a missing name or key."))

(defun template-undefined-p (x) (typep x 'template-undefined))

(defgeneric template-get (object key)
  (:documentation "x.k / x['k']: (values value found-p). Hash tables and
TEMPLATE-DICTs by key, vectors and lists by integer index (negative counts from
the end), strings by index (a one-character string). Anything else, and a
missing key: (values <undefined> nil). CLOS objects take part only through
their own methods on this GF; there is no slot or Lisp-level access, so
\"__class__\" and the like are plain missing keys.")
  (:method (object key)
    (declare (ignore object key))
    (%not-implemented 'template-get)))

(defun template-lookup (ctx name)
  "Look NAME (a string) up: loop, :let and macro-parameter bindings first,
then the context data (TEMPLATE-GET on it). CTX is a RENDER-CONTEXT (or a
mapping, read in :lenient mode). Missing: undefined, or in :strict mode
TEMPLATE-UNDEFINED-ERROR with USE-VALUE and CONTINUE. Globals are not
variables: they are reached only through (:global …)."
  (declare (ignore ctx name))
  (%not-implemented 'template-lookup))

(defun template-method (object name &rest args)
  "Call the registered method NAME for OBJECT (FIND-TEMPLATE-METHOD) with
ARGS. No such method: TEMPLATE-RENDER-ERROR."
  (declare (ignore object name args))
  (%not-implemented 'template-method))

(defun template-iterate (iterable function)
  "Call FUNCTION with (item loop) for each item of ITERABLE: elements of a
sequence, keys of a mapping, nothing for undefined / :null / NIL. LOOP is
an object TEMPLATE-GET reads: \"index\" (from 1) \"index0\" \"revindex\"
\"revindex0\" \"first\" \"last\" \"length\" \"previtem\" \"nextitem\"."
  (declare (ignore iterable function))
  (%not-implemented 'template-iterate))

(defun template-truthy-p (value)
  "Template truth of VALUE (file header)."
  (declare (ignore value))
  (%not-implemented 'template-truthy-p))

(defgeneric template-string (value)
  (:documentation "VALUE as a string for output (file header).")
  (:method (value)
    (declare (ignore value))
    (%not-implemented 'template-string)))

(defun template-write-string (value stream)
  "Write (TEMPLATE-STRING VALUE) to STREAM; return VALUE."
  (declare (ignore value stream))
  (%not-implemented 'template-write-string))
