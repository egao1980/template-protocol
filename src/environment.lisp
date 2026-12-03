(in-package #:template-protocol)

;;; Environments (brief: "API sketch"). Given: the class and its
;;; constructor (data only). T0 reads :syntax :profile :emitter :undefined
;;; :limits and :cache; :loader and the per-environment registries are kept
;;; for T1 (includes, inheritance, Jinja presets).
;;;
;;; PROFILE    a profile designator (profiles.lisp); default :untrusted
;;; UNDEFINED  :lenient (default), :chainable, :strict or (0.2.0) :shallow
;;;            (Jinja's default Undefined: data.lisp header)
;;; EMITTER    an emitter designator (FIND-EMITTER); default :text
;;; SYNTAX     a syntax keyword for string sources; default NIL
;;; LIMITS     a plist; keys :loop-iterations (total loop iterations in one
;;;            render), :recursion (depth of macro calls; 0.2.0: :call-expr
;;;            and :recurse levels count too), :include-depth,
;;;            :output-size (characters passed to EMIT-TEXT / EMIT-VALUE);
;;;            a missing key or NIL means no limit. The :untrusted defaults
;;;            are an open question of the brief; T0 has none.
;;; CACHE      true (default): COMPILE-TEMPLATE caches in this environment,
;;;            keyed by loader, name, syntax, profile, emitter class and the
;;;            source (EQUAL on IR, STRING= on text). NIL: no cache.

(defclass template-environment ()
  ((loader :initarg :loader :initform nil :reader environment-loader)
   (syntax :initarg :syntax :initform nil :reader environment-syntax)
   (profile :initarg :profile :initform :untrusted :reader environment-profile)
   (emitter :initarg :emitter :initform :text :reader environment-emitter)
   (undefined :initarg :undefined :initform :lenient :reader environment-undefined)
   (filters :initarg :filters :initform nil :reader environment-filters)
   (tests :initarg :tests :initform nil :reader environment-tests)
   (methods :initarg :methods :initform nil :reader environment-methods)
   (globals :initarg :globals :initform nil :reader environment-globals)
   (cache :initarg :cache :initform t :reader environment-cache-p)
   (cache-table :initform (make-hash-table :test 'equal) :reader environment-cache)
   (limits :initarg :limits :initform nil :reader environment-limits)))

(defun make-template-environment (&rest args &key loader syntax profile emitter
                                                  undefined filters tests methods
                                                  globals cache limits)
  "A TEMPLATE-ENVIRONMENT (see the file header)."
  (declare (ignore loader syntax profile emitter undefined filters tests methods
                   globals cache limits))
  (check-type (getf args :undefined :lenient) (member :lenient :chainable :strict :shallow))
  (apply #'make-instance 'template-environment args))

(defvar *template-environment* (make-template-environment)
  "The environment used when none is given.")
