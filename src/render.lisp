(in-package #:template-protocol)

;;; Compile and render (brief: "API sketch", "One code generator").
;;;
;;; COMPILE-TEMPLATE source &key env syntax emitter name → TEMPLATE
;;;   SOURCE: anything a front end takes. Given SYNTAX, SOURCE is parsed
;;;   with it (FIND-SYNTAX: unknown is TEMPLATE-BACKEND-MISSING role :syntax,
;;;   with USE-VALUE). Without SYNTAX: a string is parsed with ENV's syntax
;;;   (NIL: TEMPLATE-BACKEND-MISSING, key NIL); a :template form is IR; a list
;;;   of ops goes through the :lisp front end. Then VALIDATE-TEMPLATE with ENV's
;;;   profile, the emitter capability check, GENERATE-CODE and COMPILE (or
;;;   the interpreter, *TEMPLATE-COMPILE-MODE*). Every refusal happens before
;;;   anything is compiled or run. EMITTER defaults to ENV's emitter.
;;;   Cached in ENV (environment.lisp): the same key gives the EQ template.
;;;   Conditions carry NAME.
;;; RENDER-TEMPLATE template context &key emitter stream env → result
;;;   TEMPLATE a TEMPLATE, a symbol naming a DEFTEMPLATE, or anything
;;;   COMPILE-TEMPLATE takes (compiled with ENV). CONTEXT a mapping or NIL.
;;;   EMITTER an emitter instance, or a designator (instantiated; for a
;;;   text emitter with :stream STREAM). Default: the template's emitter
;;;   class. Result: (EMITTER-RESULT emitter) — a string for a text emitter
;;;   without STREAM, NIL with STREAM. A fresh RENDER-CONTEXT per call holds
;;;   the context data, bindings, ENV's undefined mode and limit counters
;;;   (a DEFTEMPLATE's ENV defaults to one with the :trusted profile and no
;;;   limits).
;;; RENDER-STRING syntax source context &key emitter env → string
;;;   (render-template (compile-template source :syntax syntax :env env
;;;    :emitter emitter) context).

(defclass template ()
  ((name :initarg :name :initform nil :reader template-name)
   (ir :initarg :ir :reader template-ir :documentation "The validated IR.")
   (emitter-class :initarg :emitter-class :reader template-emitter-class
                  :documentation "The class the code was generated for (a class).")
   (function :initarg :function :reader template-function
             :documentation "(lambda (ctx emitter)), compiled or interpreting.")
   (environment :initarg :environment :initform nil :reader template-environment))
  (:documentation "A compiled template."))

(defclass render-context ()
  ((data :initarg :data :initform nil :reader render-context-data)
   (environment :initarg :environment :reader render-context-environment)
   (bindings :initform '() :accessor render-context-bindings)
   (counters :initform (make-hash-table :test 'eq) :reader render-context-counters))
  (:documentation "The CTX of a generated lambda: context data, scopes,
undefined mode, limit counters. One per render."))

(defun make-render-context (data &key (env *template-environment*))
  "A fresh RENDER-CONTEXT over DATA (a mapping or NIL) for ENV."
  (declare (ignore data env))
  (%not-implemented 'make-render-context))

(defun compile-template (source &key (env *template-environment*) syntax emitter name)
  "Compile SOURCE to a TEMPLATE (file header)."
  (declare (ignore source env syntax emitter name))
  (%not-implemented 'compile-template))

(defun render-template (template context &key emitter stream (env *template-environment*))
  "Render TEMPLATE over CONTEXT (file header)."
  (declare (ignore template context emitter stream env))
  (%not-implemented 'render-template))

(defun render-string (syntax source context &key emitter (env *template-environment*))
  "Compile SOURCE in SYNTAX and render it over CONTEXT (file header)."
  (declare (ignore syntax source context emitter env))
  (%not-implemented 'render-string))

(defvar *templates* (make-hash-table :test 'eq)
  "DEFTEMPLATE's registry: symbol → TEMPLATE.")

(defun find-template (name)
  "The TEMPLATE DEFTEMPLATE defined under the symbol NAME, or NIL."
  (values (gethash name *templates*)))

(defun (setf find-template) (template name)
  (setf (gethash name *templates*) template))
