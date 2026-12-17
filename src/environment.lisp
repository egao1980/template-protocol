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
;;;            0.12.0 (#51): :total-value-size (the sum of every
;;;            :value-size count of one render: CHECK-TEMPLATE-LIMIT adds
;;;            each, so a front end's own checks count too);
;;;            a NIL value means no limit. Other keys are kept for front
;;;            ends (CHECK-TEMPLATE-LIMIT, render.lisp). A missing key: no
;;;            limit, except with the :untrusted profile, where 0.11.0
;;;            (#46) every key of *UNTRUSTED-TEMPLATE-LIMITS* the limits do
;;;            not name takes its value there (MAKE-RENDER-CONTEXT; 0.6.0
;;;            did this for :include-depth only). RENDER-TEMPLATE :LIMITS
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
;;;            cache. 0.11.0: a positive integer is the cache's entry bound
;;;            (T: +DEFAULT-TEMPLATE-CACHE-SIZE+); the least recently used
;;;            entry goes first (#47). Both caches are cache-protocol
;;;            in-memory stores, ENVIRONMENT-CACHE gives the template one
;;;            (NIL without a cache), and are safe to share between threads
;;;            (#44). Sources compiled by (:render-source …) are kept in the
;;;            render's own memo only.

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
   (cache :initarg :cache :initform t :reader environment-cache-option)
   (cache-table :initform nil :reader environment-cache
                :documentation "0.11.0: NIL or a cache-protocol LRU store of
compiled templates (thread-safe, bounded).")
   (module-cache :initform nil :reader environment-module-cache
                 :documentation "0.6.0: modules imported without context, by
(TEMPLATE capture-emitter-class); used when CACHE is true. 0.11.0: a
cache-protocol LRU store like CACHE-TABLE.")
   (limits :initarg :limits :initform nil :reader environment-limits)))

(defparameter +default-template-cache-size+ 1024
  "0.11.0: the entry bound of an environment's compile cache (and of its
module cache) for :CACHE T.")

(defun environment-cache-p (env)
  "Does ENV cache compiled templates and modules?"
  (and (environment-cache env) t))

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
    (take 'methods #'register-template-method))
  ;; 0.11.0 (#44, #47): bounded LRU stores, safe to share between threads.
  (let ((size (environment-cache-option env)))
    (when size
      (let ((bound (if (integerp size) size +default-template-cache-size+)))
        (setf (slot-value env 'cache-table)
              (stack-cache:make-in-memory-ttl-cache :max-entries bound)
              (slot-value env 'module-cache)
              (stack-cache:make-in-memory-ttl-cache :max-entries bound))))))

(defun make-template-environment (&rest args &key loader syntax profile emitter
                                                  undefined filters tests methods
                                                  globals cache limits)
  "A TEMPLATE-ENVIRONMENT (see the file header)."
  (declare (ignore loader syntax profile emitter undefined filters tests methods
                   globals cache limits))
  (check-type (getf args :undefined :lenient) (member :lenient :chainable :strict :shallow))
  (check-type (getf args :cache t) (or boolean (integer 1)))
  (apply #'make-instance 'template-environment args))

(defvar *template-environment* (make-template-environment)
  "The environment used when none is given.")
