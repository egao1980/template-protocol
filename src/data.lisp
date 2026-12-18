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
;;;
;;; ---- 0.2.3: generic data access ----
;;;
;;; Every data-model question goes through an exported generic function
;;; whose default methods are the rules above, in both compile modes:
;;;   TEMPLATE-GET         x.k / x[k]                      (since T0)
;;;   TEMPLATE-STRING      output                          (since T0)
;;;   TEMPLATE-ITEMS       the items a :for walks (loop.length too)
;;;   TEMPLATE-LENGTH      the item count (for |length filters)
;;;   TEMPLATE-TRUTHY-P    truth (:if, :not, :and, :or, :cond, :for filters)
;;;   TEMPLATE-CONTAINS-P  "in"                            (expression.lisp)
;;;   TEMPLATE-EQUAL       "==" "!=", sequence "in"        (expression.lisp)
;;;   TEMPLATE-COMPARE     "<" "<=" ">" ">="               (expression.lisp)
;;; A backend value (a Jinja tuple, an HTML node) acts as a sequence or
;;; mapping with methods on its class. Reals skip the GF for == and the
;;; comparisons (no backend class is a real).
;;; Namespace attributes keep their insertion order on every Lisp
;;; (TEMPLATE-NAMESPACE-ATTRIBUTES); MAKE-TEMPLATE-NAMESPACE takes
;;; :ATTRIBUTES.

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

(defstruct (template-loop (:constructor %make-loop (items index &optional (depth 1))))
  (items #() :type simple-vector :read-only t)
  (index 0 :type fixnum :read-only t)
  (depth 1 :type fixnum :read-only t))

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
            ((string= key "depth") (values (template-loop-depth object) t))
            ((string= key "depth0") (values (1- (template-loop-depth object)) t))
            (t (%missing key))))))

(defun %item-key (key)
  "0.12.0 (#49): KEY as iteration yields it: a keyword (not :NULL) as the
string of its downcased name, the name TEMPLATE-GET finds it by."
  (if (and (keywordp key) (not (json-protocol:null-p key)))
      (string-downcase (symbol-name key))
      key))

(defgeneric template-items (object)
  (:documentation "0.2.3: OBJECT's items for iteration, a sequence (a vector
or a proper list): what (:for …), TEMPLATE-ITERATE, loop.length and the
default TEMPLATE-LENGTH see. Default methods: elements of a sequence
(characters of a string as one-character strings), keys of a hash table or
TEMPLATE-DICT (0.12.0, #49: a keyword key other than :NULL as the string of
its downcased name, the key TEMPLATE-GET matches it by), nothing for
undefined / :null / NIL. Anything else, an improper list or a namespace:
TEMPLATE-RENDER-ERROR (USE-VALUE another iterable, CONTINUE nothing). A
backend value acts as a sequence or mapping with its own method.")
  (:method (object)
    (if (json-protocol:null-p object)
        #()
        (template-items
         (%render-error (make-condition 'type-error :datum object
                                                    :expected-type 'sequence)))))
  (:method ((object null)) #())
  (:method ((object template-undefined)) #())
  (:method ((object string)) (map 'simple-vector #'string object))
  (:method ((object vector)) object)
  (:method ((object cons))
    (if (%proper-list-p object)
        object
        (template-items
         (%render-error (make-condition 'type-error :datum object
                                                    :expected-type 'list)))))
  (:method ((object hash-table))
    (loop for k being the hash-keys of object collect (%item-key k)))
  (:method ((object template-dict)) (mapcar #'%item-key (%dict-keys object))))

(defun %iteration-vector (iterable)
  "ITERABLE's items (TEMPLATE-ITERATE) as a simple vector. A simple vector is
taken as is; everything else goes through TEMPLATE-ITEMS."
  (let ((items (if (simple-vector-p iterable) iterable (template-items iterable))))
    (if (simple-vector-p items) items (coerce items 'simple-vector))))

(defgeneric template-length (object)
  (:documentation "0.2.3: the number of items of OBJECT (Jinja's |length):
the length of a string or sequence, the entry count of a mapping, 0 for
undefined / :null / NIL. Default method for other objects: the length of
TEMPLATE-ITEMS (so a backend sequence needs only that method).")
  (:method (object) (length (template-items object)))
  (:method ((object string)) (length object))
  (:method ((object vector)) (length object))
  (:method ((object hash-table)) (hash-table-count object))
  (:method ((object template-dict)) (length (%dict-keys object))))

;;; Frames of the interpreter (ir.lisp header, SCOPES). Generated code keeps
;;; its scopes in Lisp lexical variables, so its RENDER-CONTEXT has no frame
;;; and TEMPLATE-LOOKUP there is a pure render-data lookup.

(defstruct (%frame (:constructor %make-frame (parent &optional vars)))
  (parent nil)
  (vars '())                            ; alist name → value
  (for-names '()))                      ; 0.9.0: the names a :for binds here

(defun %frame-set (frame name value)
  "Bind NAME to VALUE in FRAME itself (replacing an earlier binding there)."
  (let ((cell (assoc name (%frame-vars frame) :test #'string=)))
    (if cell
        (setf (cdr cell) value)
        (push (cons name value) (%frame-vars frame)))
    value))

(defstruct (%hidden-to (:constructor %hidden-to (frame)))
  "0.8.0: the value of a hidden name under :hide-scope :inner: the search
goes on at FRAME (the template's top-level frame)."
  (frame nil))

(defstruct (%hidden-for (:constructor %hidden-for (frame top)))
  "0.9.0: the value of a hidden name under :hide-scope :loop: the search
goes on at FRAME, passing over the bindings a :for made up to TOP (the
template's top-level frame)."
  (frame nil)
  (top nil))

(defun %frame-find (frame name &optional skip)
  "(values value found-p) of NAME in FRAME's chain, innermost first. 0.7.0:
a binding to %HIDDEN (an :include's :hide) ends the search: not found.
0.8.0: a binding to a %HIDDEN-TO goes on at its frame. 0.9.0: SKIP (a
frame, or :ALL): up to and including that frame, a binding a :for made is
passed over; a %HIDDEN-FOR goes on that way at its frame."
  (loop for f = frame then (%frame-parent f)
        while f
        do (let ((cell (assoc name (%frame-vars f) :test #'string=)))
             (when (and cell
                        (not (and skip (member name (%frame-for-names f) :test #'string=))))
               (let ((v (cdr cell)))
                 (return (cond ((eq v '%hidden) (values nil nil))
                               ((%hidden-to-p v) (%frame-find (%hidden-to-frame v) name))
                               ((%hidden-for-p v)
                                (%frame-find (%hidden-for-frame v) name
                                             (or (%hidden-for-top v) :all)))
                               (t (values v t)))))))
           (when (eq f skip) (setf skip nil))
        finally (return (values nil nil))))

(defun %hide-names (frame names &optional (scope :all) top)
  "0.7.0: FRAME, or (NAMES given) a frame on it binding each of NAMES to
%HIDDEN: lookups through it do not see FRAME's bindings of NAMES and go on
to the render data. 0.8.0: SCOPE :inner: they go on at TOP (the template's
top-level frame), so only bindings inside it are hidden. 0.9.0: SCOPE
:loop: they go on at FRAME past the bindings a :for made inside TOP."
  (if names
      (let ((marker (case scope
                      (:inner (%hidden-to top))
                      (:loop (%hidden-for frame top))
                      (t '%hidden))))
        (%make-frame frame (mapcar (lambda (n) (cons n marker)) names)))
      frame))

(defun %hide-for-values (frame view pairs)
  "0.9.0: generated code, :hide-scope :loop: FRAME, or (PAIRS given) a frame
on it binding each NAME of PAIRS ((NAME . VALUE)…) to VALUE, its value
outside the :for loops that bind it. VALUE the unset marker: the lookup
goes on at VIEW (the template's view)."
  (if pairs
      (%make-frame frame (mapcar (lambda (p)
                                   (cons (car p)
                                         (if (eq (cdr p) '%unset) (%hidden-to view) (cdr p))))
                                 pairs))
      frame))

(defmacro %with-context-slots ((ctx &rest accessor-values) &body body)
  "Run BODY with each (ACCESSOR VALUE) slot of the RENDER-CONTEXT CTX set to
VALUE; afterwards (also on a non-local exit) the slots are what they were."
  (let* ((c (gensym "CTX"))
         (olds (mapcar (lambda (av) (declare (ignore av)) (gensym "OLD")) accessor-values))
         (news (mapcar (lambda (av) (declare (ignore av)) (gensym "NEW")) accessor-values)))
    `(let* ((,c ,ctx)
            ,@(loop for (nil value) in accessor-values
                    for new in news
                    collect `(,new ,value))
            ,@(loop for (accessor) in accessor-values
                    for old in olds
                    collect `(,old (,accessor ,c))))
       (unwind-protect
            (progn ,@(loop for (accessor) in accessor-values
                           for new in news
                           collect `(setf (,accessor ,c) ,new))
                   ,@body)
         ,@(loop for (accessor) in accessor-values
                 for old in olds
                 collect `(setf (,accessor ,c) ,old))))))

(defmacro %in-frame ((ctx frame) &body body)
  "Run BODY with FRAME as CTX's innermost frame (interpreter)."
  `(%with-context-slots (,ctx (render-context-frame ,frame)) ,@body))

(defun %lookup-found (ctx name)
  "(values VALUE FOUND-P) of NAME: the frames, then the context data. No
undefined handling: (:var NAME :default EXPR) uses this."
  (let ((ctx (if (typep ctx 'render-context)
                 ctx
                 (make-render-context ctx :env (make-template-environment)))))
    (multiple-value-bind (value found) (%frame-find (render-context-frame ctx) name)
      (if found
          (values value t)
          (template-get (render-context-data ctx) name)))))

(defun template-lookup (ctx name)
  "Look NAME (a string) up: the frames (interpreted IR) first, then the
context data (TEMPLATE-GET on it). CTX is a RENDER-CONTEXT (or a mapping,
read in :lenient mode). Missing: undefined, or in :strict mode
TEMPLATE-UNDEFINED-ERROR with USE-VALUE and CONTINUE. Globals are not
variables: they are reached only through (:global …)."
  (let ((ctx (if (typep ctx 'render-context)
                 ctx
                 (make-render-context ctx :env (make-template-environment)))))
    (multiple-value-bind (value found) (%lookup-found ctx name)
      (if found value (%undefined ctx name)))))

(defun %resolve (ctx value name)
  "VALUE of a generated variable; the unset marker %UNSET (a :set name not
set yet in its frame) reads NAME from the render data."
  (if (eq value '%unset) (template-lookup ctx name) value))

(defun %var-found (ctx name value)
  "0.7.0: (values VALUE FOUND-P) of a generated variable holding VALUE; the
unset marker looks NAME up as %LOOKUP-FOUND does."
  (if (eq value '%unset) (%lookup-found ctx name) (values value t)))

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
    (return-from %get
      (restart-case (%signal 'template-undefined-error
                             :variable (template-undefined-name object) :key key)
        (use-value (value)
          :report "Use a value for this access."
          :interactive (lambda ()
                         (format *query-io* "Value: ")
                         (force-output *query-io*)
                         (list (read *query-io*)))
          value)
        (continue ()
          :report "Treat the access as undefined."
          (%undefined-value key)))))
  (multiple-value-bind (value found) (template-get object key)
    (if found value (%undefined ctx key))))

(defun template-method (object name &rest args)
  "Call the registered method NAME for OBJECT (FIND-TEMPLATE-METHOD) with
ARGS, resolved in the environment of the render in progress (else
*TEMPLATE-ENVIRONMENT*), then globally. No such method: TEMPLATE-RENDER-ERROR."
  (%call-entry (or *render-environment* *template-environment*)
               :method name (cons object args) '()))

(defun template-iterate (iterable function)
  "Call FUNCTION with (item loop) for each item of ITERABLE: elements of a
sequence, keys of a mapping, nothing for undefined / :null / NIL. LOOP is
an object TEMPLATE-GET reads: \"index\" (from 1) \"index0\" \"revindex\"
\"revindex0\" \"first\" \"last\" \"length\" \"previtem\" \"nextitem\"."
  (let ((items (%iteration-vector iterable)))
    (dotimes (i (length items))
      (funcall function (svref items i) (%make-loop items i)))
    nil))

(defgeneric template-truthy-p (value)
  (:documentation "Template truth of VALUE (file header). 0.2.3: a generic
function; a backend value may define its own truth (an empty backend
sequence is false). Default for other objects: true unless :null.")
  (:method (value) (not (json-protocol:null-p value)))
  (:method ((value null)) nil)
  (:method ((value template-undefined)) nil)
  (:method ((value number)) (not (zerop value)))
  (:method ((value vector)) (plusp (length value)))
  (:method ((value hash-table)) (plusp (hash-table-count value)))
  (:method ((value template-dict)) (and (template-dict-entries value) t)))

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

(defvar *template-value-syntax* nil
  "0.4.0: the syntax object of the template whose output is being written
(its header :syntax through FIND-SYNTAX; NIL for IR without one). Bound by
each template's render, so an :include or :render-source has its own.")

(defun current-template-syntax ()
  "0.13.0 (#50): the syntax object of the template being rendered (its
header :syntax through FIND-SYNTAX), the first argument of every operator
generic (TEMPLATE-ADD …). NIL outside a render and for IR without a header
:syntax. In a macro: the syntax of the template that defined it. For
filters, tests and globals that apply an operator with the template's rules."
  *template-value-syntax*)

(defgeneric template-value-string (syntax value)
  (:documentation "0.4.0 (template-protocol#18): VALUE as a string for the
output of (:value …) in a template of SYNTAX (a TEMPLATE-SYNTAX instance, or
NIL for IR without a header :syntax). Front ends specialise SYNTAX on their
class; the default is TEMPLATE-STRING.")
  (:method (syntax value)
    (declare (ignore syntax))
    (template-string value)))

(defun template-write-string (value stream)
  "Write VALUE to STREAM as the output of a (:value …): 0.4.0 through
TEMPLATE-VALUE-STRING with the rendering template's syntax
(*TEMPLATE-VALUE-SYNTAX*). Return VALUE."
  (write-string (template-value-string *template-value-syntax* value) stream)
  value)

;;; ---- 0.2.0: namespaces, attribute assignment, variables for (:lisp …) ----

(defclass template-namespace ()
  ((attributes :initform (make-hash-table :test 'equal)
               :reader %namespace-attributes
               :documentation "name (a string) → value.")
   (order :initform (make-array 4 :adjustable t :fill-pointer 0)
          :reader %namespace-order
          :documentation "0.2.3: the names in insertion order."))
  (:documentation "A mutable mapping: the target of (:set-attr …) and the value
of the global \"namespace\" (file header, NAMESPACES). 0.2.3: the initarg
:ATTRIBUTES (an alist of (name . value), or a mapping) gives the first
attributes; TEMPLATE-NAMESPACE-ATTRIBUTES lists them in insertion order."))

(defun template-namespace-p (x) (typep x 'template-namespace))

(defun %namespace-put (ns key value)
  "Set the attribute KEY (a keyword becomes its downcased name) of NS. A new
name goes last in the order; setting an existing one keeps its place."
  (let ((name (if (keywordp key) (string-downcase (symbol-name key)) key))
        (attributes (%namespace-attributes ns)))
    (unless (nth-value 1 (gethash name attributes))
      (vector-push-extend name (%namespace-order ns)))
    (setf (gethash name attributes) value)))

(defun %namespace-add-mapping (ns m)
  "Copy the entries of M (a hash table, TEMPLATE-DICT, namespace or alist)
into NS, in M's order (a hash table's is the implementation's)."
  (flet ((put (k v) (%namespace-put ns k v)))
    (etypecase m
      (hash-table (maphash #'put m))
      (template-namespace
       (loop for (k . v) in (template-namespace-attributes m) do (put k v)))
      (template-dict
       (let ((entries (template-dict-entries m)))
         (if (%dict-alist-p entries)
             (loop for (k . v) in entries do (put k v))
             (loop for (k v) on entries by #'cddr do (put k v)))))
      (list (loop for (k . v) in m do (put k v))))))

(defmethod initialize-instance :after ((ns template-namespace) &key attributes)
  (when attributes
    (%namespace-add-mapping ns attributes)))

(defun template-namespace-attributes (namespace)
  "0.2.3: a fresh alist ((name . value) …) of NAMESPACE's attributes in the
order they were first set (on every Lisp; a later assignment keeps the
place)."
  (let ((attributes (%namespace-attributes namespace)))
    (loop for name across (%namespace-order namespace)
          collect (cons name (gethash name attributes)))))

(defun make-template-namespace (&rest mappings)
  "A fresh TEMPLATE-NAMESPACE holding the entries of MAPPINGS (hash tables,
TEMPLATE-DICTs or namespaces), later ones winning; keyword keys become their
downcased names. The namespace does not share structure with MAPPINGS.
0.2.3: MAPPINGS may end with the option :ATTRIBUTES ATTRS (an alist of
(name . value) or a mapping), applied last. Attributes keep the order in
which they were first set (TEMPLATE-NAMESPACE-ATTRIBUTES)."
  (let* ((tail (member :attributes mappings))
         (ns (make-instance 'template-namespace)))
    (when (and tail (null (cdr tail)))
      (error "make-template-namespace: :attributes needs a value"))
    (dolist (m (ldiff mappings tail))
      (%namespace-add-mapping ns m))
    (when tail
      (%namespace-add-mapping ns (second tail)))
    ns))

(defmethod template-get ((object template-namespace) key)
  (multiple-value-bind (value found) (gethash key (%namespace-attributes object))
    (if found (values value t) (%missing key))))

(defgeneric template-set-attribute (object name value)
  (:documentation "(:set-attr TARGET NAME EXPR): store VALUE as the attribute
NAME (a string) of OBJECT and return VALUE. Only TEMPLATE-NAMESPACE has a
method; for any other object (context data included: templates never mutate
it) the default method signals TEMPLATE-RENDER-ERROR, whose CONTINUE restart
skips the assignment.")
  (:method (object name value)
    (declare (ignore value))
    (restart-case
        (%signal 'template-render-error
                 :message (format nil "cannot set the attribute ~S of ~S: only a namespace ~
                                       takes attributes"
                                  name (type-of object)))
      (continue ()
        :report "Skip this assignment."
        nil)))
  (:method ((object template-namespace) name value)
    (%namespace-put object name value)))

(define-template-global ("namespace" :safe t) (&rest mappings)
  (when (some #'keywordp mappings)
    (error "namespace takes mappings, not keyword arguments: ~S" mappings))
  (apply #'make-template-namespace mappings))

(defvar *template-variable-reader* nil
  "While a (:lisp …) form runs: a function of a name that returns what
(:var name) has at that point. NIL outside.")

(defun template-variable (name)
  "The value (:var NAME) has at this point of the render: the frames, then
the render data, in the render's undefined mode (ir.lisp header, SCOPES).
Meant for trusted (:lisp …) forms, the only way they see template
variables, in both compile modes. Outside a render (or EVALUATE-EXPRESSION):
TEMPLATE-RENDER-ERROR."
  (check-type name string)
  (if *template-variable-reader*
      (funcall *template-variable-reader* name)
      (%render-error nil (format nil "TEMPLATE-VARIABLE ~S outside a render" name))))

;;; ---- 0.5.0: macro values and modules (ir.lisp header, 0.5.0 ADDITIONS) ----

(defclass template-macro ()
  ((name :initarg :name :reader template-macro-name)
   (function :initarg :function :reader %macro-function
             :documentation "(lambda (emitter positional keywords caller)).")
   (template-name :initarg :template-name :initform nil :reader %macro-template-name
                  :documentation "The name of the template that defines it.")
   (value-syntax :initarg :value-syntax :initform nil :reader %macro-value-syntax
                 :documentation "That template's syntax object (0.4.0)."))
  (:documentation "0.5.0: a macro as a value, (:macro NAME) or a module
export. Callable from templates; closes over its template's top-level frame."))

(defmethod print-object ((m template-macro) stream)
  (print-unreadable-object (m stream :type t)
    (prin1 (template-macro-name m) stream)))

(defclass template-module ()
  ((name :initarg :name :initform nil :reader template-module-name
         :documentation "0.6.0: exported (#28): the imported template's name.")
   (output :initarg :output :initform "" :reader %module-output
           :documentation "The captured output of the module's body.")
   (exports :initarg :exports :initform '() :reader %module-exports-alist
            :documentation "((name . value)…): top-level :set names, then macros."))
  (:documentation "0.5.0: the value of (:import …)."))

(defmethod print-object ((m template-module) stream)
  (print-unreadable-object (m stream :type t)
    (prin1 (template-module-name m) stream)))

(defun %private-name-p (key)
  (and (stringp key) (plusp (length key)) (char= (char key 0) #\_)))

(defmethod template-get ((object template-module) key)
  "0.5.0: an export of the module; names starting with _ are private."
  (let ((cell (and (stringp key) (not (%private-name-p key))
                   (assoc key (%module-exports-alist object) :test #'string=))))
    (if cell (values (cdr cell) t) (%missing key))))

(defmethod template-string ((value template-module))
  (template-string (%module-output value)))
