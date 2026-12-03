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
;;;
;;; ---- 0.2.0 ----
;;;
;;; UNDEFINED MODES gain :shallow (Jinja's default Undefined): an undefined
;;; renders as "" and is false, as in :lenient, but (:get OBJ KEY) whose OBJ
;;; is undefined signals TEMPLATE-UNDEFINED-ERROR with VARIABLE the name the
;;; undefined stands for (TEMPLATE-UNDEFINED-NAME) and KEY the key; USE-VALUE
;;; gives the value of the access, CONTINUE makes it undefined (named KEY).
;;; A missing key of a defined object is still undefined (no error). The
;;; same access rule holds in :strict mode (where a missing name already
;;; signals). :lenient keeps T0's rule (access on undefined is undefined,
;;; silently); :chainable is the explicit chainable mode. The default
;;; environment mode stays :lenient.
;;;
;;; NAMESPACES. A TEMPLATE-NAMESPACE is a mutable mapping, the target of
;;; (:set-attr …). MAKE-TEMPLATE-NAMESPACE copies the entries of zero or
;;; more mappings (hash tables, TEMPLATE-DICTs, namespaces), later ones
;;; winning; keys are strings (a keyword key becomes its downcased name).
;;; TEMPLATE-GET reads an attribute (missing: undefined); a namespace is
;;; always true (even when empty) and is not iterable (TEMPLATE-RENDER-ERROR
;;; in a :for). The global "namespace" (registered :safe) is
;;; MAKE-TEMPLATE-NAMESPACE over its positional arguments; a keyword
;;; argument is TEMPLATE-RENDER-ERROR (front ends pass Jinja's
;;; namespace(a=1) as (:global "namespace" (:dict ("a" 1)))).
;;;
;;; THE LOOP OBJECT gains "depth" (1 for a top-level run, +1 per :recurse
;;; level) and "depth0" (depth - 1).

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

(defun %undefined-value (&optional name)
  (make-instance 'template-undefined :name name))

(defun %missing (key)
  (values (%undefined-value key) nil))

(defun %key-matches-p (entry-key key)
  "Does the mapping key ENTRY-KEY match the lookup KEY? Equal keys match; a
keyword matches the string of its downcased name."
  (or (equal entry-key key)
      (and (keywordp entry-key) (stringp key)
           (string= (string-downcase (symbol-name entry-key)) key))))

(defun %index (length key)
  "The index for KEY (an integer, negative from the end) in a sequence of
LENGTH, or NIL."
  (when (integerp key)
    (let ((i (if (minusp key) (+ length key) key)))
      (and (< -1 i length) i))))

(defgeneric template-get (object key)
  (:documentation "x.k / x['k']: (values value found-p). Hash tables and
TEMPLATE-DICTs by key, vectors and lists by integer index (negative counts from
the end), strings by index (a one-character string). Anything else, and a
missing key: (values <undefined> nil). CLOS objects take part only through
their own methods on this GF; there is no slot or Lisp-level access, so
\"__class__\" and the like are plain missing keys.")
  (:method (object key)
    (declare (ignore object))
    (%missing key)))

(defmethod template-get ((object hash-table) key)
  (multiple-value-bind (value found) (gethash key object)
    (cond (found (values value t))
          ((stringp key)
           ;; :people ↔ "people": FIND-SYMBOL never interns.
           (let ((keyword (find-symbol (string-upcase key) :keyword)))
             (if (and keyword (%key-matches-p keyword key))
                 (multiple-value-bind (value found) (gethash keyword object)
                   (if found (values value t) (%missing key)))
                 (%missing key))))
          (t (%missing key)))))

(defun %dict-alist-p (entries)
  (and (consp entries) (consp (first entries))))

(defmethod template-get ((object template-dict) key)
  (let ((entries (template-dict-entries object)))
    (if (%dict-alist-p entries)
        (let ((cell (find-if (lambda (cell) (and (consp cell) (%key-matches-p (car cell) key)))
                             entries)))
          (if cell (values (cdr cell) t) (%missing key)))
        (loop for (k v) on entries by #'cddr
              when (%key-matches-p k key) do (return (values v t))
              finally (return (%missing key))))))

(defun %dict-keys (dict)
  (let ((entries (template-dict-entries dict)))
    (if (%dict-alist-p entries)
        (mapcar #'car entries)
        (loop for (k nil) on entries by #'cddr collect k))))

(defmethod template-get ((object string) key)
  (let ((i (%index (length object) key)))
    (if i (values (string (char object i)) t) (%missing key))))

(defmethod template-get ((object vector) key)
  (let ((i (%index (length object) key)))
    (if i (values (aref object i) t) (%missing key))))

(defmethod template-get ((object list) key)
  (let ((i (and (integerp key) (%proper-list-p object) (%index (length object) key))))
    (if i (values (nth i object) t) (%missing key))))

;;; The loop object of a :for.

(defstruct (template-loop (:constructor %make-loop (items index)))
  (items #() :type simple-vector :read-only t)
  (index 0 :type fixnum :read-only t))

(defmethod template-get ((object template-loop) key)
  (let* ((items (template-loop-items object))
         (i (template-loop-index object))
         (n (length items)))
    (flet ((item (j) (if (< -1 j n) (svref items j) (%undefined-value key))))
      (cond ((not (stringp key)) (%missing key))
            ((string= key "index") (values (1+ i) t))
            ((string= key "index0") (values i t))
            ((string= key "revindex") (values (- n i) t))
            ((string= key "revindex0") (values (- n i 1) t))
            ((string= key "first") (values (= i 0) t))
            ((string= key "last") (values (= i (1- n)) t))
            ((string= key "length") (values n t))
            ((string= key "previtem") (values (item (1- i)) t))
            ((string= key "nextitem") (values (item (1+ i)) t))
            (t (%missing key))))))

(defun %iteration-vector (iterable)
  "ITERABLE's items as a fresh simple vector (file header of TEMPLATE-ITERATE).
Not iterable: TEMPLATE-RENDER-ERROR (USE-VALUE another iterable, CONTINUE
nothing)."
  (typecase iterable
    ((or null template-undefined) (vector))
    (string (map 'simple-vector #'string iterable))
    (vector (coerce iterable 'simple-vector))
    (cons (if (%proper-list-p iterable)
              (coerce iterable 'simple-vector)
              (%iteration-vector
               (%render-error (make-condition 'type-error :datum iterable
                                                          :expected-type 'list)))))
    (hash-table (coerce (loop for k being the hash-keys of iterable collect k)
                        'simple-vector))
    (template-dict (coerce (%dict-keys iterable) 'simple-vector))
    (t (if (json-protocol:null-p iterable)
           (vector)
           (%iteration-vector
            (%render-error (make-condition 'type-error :datum iterable
                                                       :expected-type 'sequence)))))))

(defun template-lookup (ctx name)
  "Look NAME (a string) up: loop, :let and macro-parameter bindings first,
then the context data (TEMPLATE-GET on it). CTX is a RENDER-CONTEXT (or a
mapping, read in :lenient mode). Missing: undefined, or in :strict mode
TEMPLATE-UNDEFINED-ERROR with USE-VALUE and CONTINUE. Globals are not
variables: they are reached only through (:global …)."
  (let ((ctx (if (typep ctx 'render-context)
                 ctx
                 (make-render-context ctx :env (make-template-environment)))))
    (let ((cell (assoc name (render-context-bindings ctx) :test #'equal)))
      (if cell
          (cdr cell)
          (multiple-value-bind (value found) (template-get (render-context-data ctx) name)
            (if found value (%undefined ctx name)))))))

(defun %undefined (ctx name)
  "The value of the missing NAME (or key) in CTX's undefined mode."
  (if (eq (render-context-undefined ctx) :strict)
      (restart-case (%signal 'template-undefined-error :variable name)
        (use-value (value)
          :report "Use a value for this name."
          :interactive (lambda ()
                         (format *query-io* "Value: ")
                         (force-output *query-io*)
                         (list (read *query-io*)))
          value)
        (continue ()
          :report "Treat it as undefined."
          (%undefined-value name)))
      (%undefined-value name)))

(defun %get (ctx object key)
  "(:get OBJECT KEY) in both modes: missing keys follow CTX's undefined mode.
0.2.0: an undefined OBJECT in :shallow or :strict mode signals (file header)."
  (when (and (template-undefined-p object)
             (member (render-context-undefined ctx) '(:shallow :strict)))
    (%not-implemented '(:get undefined-access)))
  (multiple-value-bind (value found) (template-get object key)
    (if found value (%undefined ctx key))))

(defun template-method (object name &rest args)
  "Call the registered method NAME for OBJECT (FIND-TEMPLATE-METHOD) with
ARGS. No such method: TEMPLATE-RENDER-ERROR."
  (%call-entry :method name (cons object args) '()))

(defun template-iterate (iterable function)
  "Call FUNCTION with (item loop) for each item of ITERABLE: elements of a
sequence, keys of a mapping, nothing for undefined / :null / NIL. LOOP is
an object TEMPLATE-GET reads: \"index\" (from 1) \"index0\" \"revindex\"
\"revindex0\" \"first\" \"last\" \"length\" \"previtem\" \"nextitem\"."
  (let ((items (%iteration-vector iterable)))
    (dotimes (i (length items))
      (funcall function (svref items i) (%make-loop items i)))
    nil))

(defun template-truthy-p (value)
  "Template truth of VALUE (file header)."
  (typecase value
    (null nil)
    (template-undefined nil)
    (number (not (zerop value)))
    (string (plusp (length value)))
    (vector (plusp (length value)))
    (hash-table (plusp (hash-table-count value)))
    (template-dict (and (template-dict-entries value) t))
    (t (not (json-protocol:null-p value)))))

(defgeneric template-string (value)
  (:documentation "VALUE as a string for output (file header).")
  (:method (value) (princ-to-string value))
  (:method ((value string)) value)
  (:method ((value character)) (string value))
  (:method ((value integer)) (format nil "~D" value))
  (:method ((value float)) (format nil "~F" value))
  (:method ((value template-undefined)) "")
  (:method ((value symbol))
    (cond ((null value) "False")
          ((eq value t) "True")
          ((json-protocol:null-p value) "")
          (t (princ-to-string value)))))

(defun template-write-string (value stream)
  "Write (TEMPLATE-STRING VALUE) to STREAM; return VALUE."
  (write-string (template-string value) stream)
  value)

;;; ---- 0.2.0: namespaces, attribute assignment, variables for (:lisp …) ----

(defclass template-namespace ()
  ((attributes :initform (make-hash-table :test 'equal)
               :reader %namespace-attributes
               :documentation "name (a string) → value."))
  (:documentation "A mutable mapping: the target of (:set-attr …) and the value
of the global \"namespace\" (file header, NAMESPACES)."))

(defun template-namespace-p (x) (typep x 'template-namespace))

(defun make-template-namespace (&rest mappings)
  "A fresh TEMPLATE-NAMESPACE holding the entries of MAPPINGS (hash tables,
TEMPLATE-DICTs or namespaces), later ones winning; keyword keys become their
downcased names. The namespace does not share structure with MAPPINGS."
  (declare (ignore mappings))
  (%not-implemented 'make-template-namespace))

(defmethod template-get ((object template-namespace) key)
  (declare (ignore key))
  (%not-implemented '(template-get template-namespace)))

(defgeneric template-set-attribute (object name value)
  (:documentation "(:set-attr TARGET NAME EXPR): store VALUE as the attribute
NAME (a string) of OBJECT and return VALUE. Only TEMPLATE-NAMESPACE has a
method; for any other object (context data included: templates never mutate
it) the default method signals TEMPLATE-RENDER-ERROR, whose CONTINUE restart
skips the assignment.")
  (:method (object name value)
    (declare (ignore object name value))
    (%not-implemented '(template-set-attribute t)))
  (:method ((object template-namespace) name value)
    (declare (ignore name value))
    (%not-implemented '(template-set-attribute template-namespace))))

(define-template-global ("namespace" :safe t) (&rest mappings)
  (apply #'make-template-namespace mappings))

(defun template-variable (name)
  "The value (:var NAME) has at this point of the render: the frames, then
the render data, in the render's undefined mode (ir.lisp header, SCOPES).
Meant for trusted (:lisp …) forms, the only way they see template
variables, in both compile modes. Outside a render (or EVALUATE-EXPRESSION):
TEMPLATE-RENDER-ERROR."
  (declare (ignore name))
  (%not-implemented 'template-variable))
