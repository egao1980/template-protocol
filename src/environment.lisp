(in-package #:template-protocol)

;;; Environments (brief: "API sketch"). Given: the class and its
;;; constructor (data only). T0 reads :syntax :profile :emitter :undefined
;;; :limits and :cache; 0.3.0 reads :loader (loader.lisp: GET-TEMPLATE and
;;; (:include …) find templates by name there).
;;;
;;; LOADER     NIL (no templates by name) or a loader: anything with a
;;;            TEMPLATE-LOADER-SOURCE method (MAKE-STRING-LOADER,
;;;            MAKE-DIRECTORY-LOADER, MAKE-SYSTEM-LOADER, a function)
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
;;;            0.2.4: :value-size (characters of a string, elements of a
;;;            sequence that one operator builds: "*" repetition, "+" and
;;;            "~" concatenation; checked before the value is built),
;;;            :integer-digits (decimal digits of an integer that "*" or
;;;            "**" builds, estimated from the operands' bit lengths before
;;;            computing it: 10 ** 10 ** 10 stops at once);
;;;            a missing key or NIL means no limit. Other keys are kept for
;;;            front ends (CHECK-TEMPLATE-LIMIT, render.lisp). The core sets
;;;            one default: 0.6.0, with the :untrusted profile and no
;;;            :include-depth key, :include-depth 64 (MAKE-RENDER-CONTEXT).
;;;            The rest come from a front end's untrusted presets
;;;            (template-backend-jinja 0.2.0). RENDER-TEMPLATE :LIMITS
;;;            overrides them for one render.
;;; FILTERS, TESTS, GLOBALS, METHODS (0.2.1)
;;;            this environment's own registries (registries.lisp: looked
;;;            up before the global ones). Each is NIL or a list of entries,
;;;            (NAME FUNCTION &key safe rest-keywords) for filters, tests
;;;            and globals, (TYPE NAME FUNCTION &key safe rest-keywords)
;;;            for methods (0.10.0: :rest-keywords, registries.lisp header),
;;;            registered in order as by REGISTER-TEMPLATE-FILTER …
;;;            :ENVIRONMENT. Add more later with the REGISTER-* functions.
;;; CACHE      true (default): COMPILE-TEMPLATE caches in this environment,
;;;            keyed by loader, name, syntax, profile, emitter class and the
;;;            source (EQUAL on IR, STRING= on text); 0.6.0: so are modules
;;;            imported without context (ir.lisp, 0.6.0 MODULES). NIL: no
;;;            cache.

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
   (module-cache :initform (make-hash-table :test 'equal) :reader environment-module-cache
                 :documentation "0.6.0: modules imported without context, by
(TEMPLATE capture-emitter-class); used when CACHE is true.")
   (limits :initarg :limits :initform nil :reader environment-limits)))

;;; The registry slots hold NIL or an EQUAL hash table in the format of the
;;; global registries (registries.lisp); the initargs' entry lists are
;;; registered into fresh tables.
(defmethod initialize-instance :after ((env template-environment) &key)
  (flet ((take (slot register)
           (let ((entries (slot-value env slot)))
             (setf (slot-value env slot) nil)
             (dolist (entry entries)
               (apply register (append entry (list :environment env)))))))
    (take 'filters #'register-template-filter)
    (take 'tests #'register-template-test)
    (take 'globals #'register-template-global)
    (take 'methods #'register-template-method)))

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
