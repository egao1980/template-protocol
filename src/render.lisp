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
;;; RENDER-TEMPLATE template context &key emitter stream env limits → result
;;;   TEMPLATE a TEMPLATE, a symbol naming a DEFTEMPLATE, or anything
;;;   COMPILE-TEMPLATE takes (compiled with ENV). CONTEXT the render data:
;;;   0.3.0 any value (a mapping's names are the variables; a string or a
;;;   number has none, and (:data) reads it whole).
;;;   EMITTER an emitter instance, or a designator (instantiated; for a
;;;   text emitter with :stream STREAM). Default: the template's emitter
;;;   class. Result: (EMITTER-RESULT emitter) — a string for a text emitter
;;;   without STREAM, NIL with STREAM. A fresh RENDER-CONTEXT per call holds
;;;   the context data, bindings, ENV's undefined mode and limit counters
;;;   (a DEFTEMPLATE's ENV defaults to one with the :trusted profile and no
;;;   limits). 0.2.4: LIMITS, a plist, replaces the template's
;;;   environment's limits key by key for this render (a NIL value: no
;;;   limit for that key); without it the environment's limits apply.
;;; GET-TEMPLATE name &key env emitter syntax → TEMPLATE (0.3.0)
;;;   NAME through ENV's loader (loader.lisp), compiled in ENV.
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
  ((data :initarg :data :initform nil :reader render-context-data
         :documentation "The render data: any value (0.3.0); (:data) reads it.")
   (environment :initarg :environment :reader render-context-environment)
   (frame :initform nil :accessor render-context-frame
          :documentation "Interpreter: the innermost %FRAME (ir.lisp header,
SCOPES). Generated code keeps its scopes lexically and leaves it NIL. 0.3.0:
in an :include, :render-source or block override, the frame of the
variables seen there (both modes).")
   (top-frame :initform nil :accessor render-context-top-frame
              :documentation "Interpreter: the template body's frame, the
parent of every macro frame.")
   (recurse :initform nil :accessor render-context-recurse
            :documentation "Interpreter: inside a :recursive :for, a function
(iterable emitter) that runs it one level deeper.")
   (counters :initarg :counters :initform (make-hash-table :test 'eq)
             :reader render-context-counters)
   (undefined :initarg :undefined :initform :lenient :reader render-context-undefined)
   (limits :initarg :limits :initform nil :reader render-context-limits)
   (lifted :initform '() :accessor render-context-lifted
           :documentation "Limits lifted by CONTINUE for the rest of this render.")
   (caller :initform nil :accessor render-context-caller
           :documentation "Interpreter, inside a macro: NIL or the caller, a
function (emitter positional keywords).")
   (blocks :initform '() :accessor render-context-blocks
           :documentation "0.3.0: the block override layers, outermost first;
each an alist (name . function of the emitter).")
   (templates :initarg :templates :initform (make-hash-table :test 'equal)
              :reader render-context-templates
              :documentation "0.3.0: templates loaded or compiled from sources
during this render, by (kind name-or-source syntax emitter-class).")
   (root :initarg :root :initform nil :accessor render-context-root
         :documentation "0.6.0: NIL in the render's own context. In a child
context (%CHILD-CONTEXT), the context whose limits, counters and lifted
limits count: the render's, or :RENDER for a module cached across renders
(the render in progress, *RENDER-CONTEXT*)."))
  (:documentation "The CTX of a generated lambda: context data, scopes,
undefined mode, limit counters. One per render."))

(defun %merge-limits (base overrides)
  "BASE (a limits plist) with every key of OVERRIDES replacing BASE's."
  (append (loop for (key value) on base by #'cddr
                append (list key (getf overrides key value)))
          (loop for (key value) on overrides by #'cddr
                unless (nth-value 2 (get-properties base (list key)))
                  append (list key value))))

(defparameter +untrusted-include-depth+ 64
  "0.6.0: the :include-depth of an :untrusted environment whose limits do
not name the key (template-protocol#21).")

(defvar *untrusted-template-limits*
  (list :loop-iterations 100000 :recursion 64 :output-size 16000000
        :value-size 16000000 :total-value-size 64000000 :integer-digits 4300
        :include-depth +untrusted-include-depth+)
  "0.11.0 (#46): the limits of an :untrusted environment for every key its
limits do not name (environment.lisp header; MAKE-RENDER-CONTEXT). The
values of template-backend-jinja's presets: 100000 loop iterations, macro /
call depth 64, 16 million characters of output and of one built value,
4300 integer digits (Python's int_max_str_digits), include depth 64.
0.12.0 (#51): 64 million characters / elements built in one render, all
values together (:total-value-size).")

(defun make-render-context (data &key (env *template-environment*) (limits nil limits-p))
  "A fresh RENDER-CONTEXT over DATA (0.3.0: any value; a mapping's names are
variables) for ENV. 0.2.4: LIMITS, a plist, replaces ENV's limits key by key
(a NIL value: no limit). With the :untrusted profile every key of
*UNTRUSTED-TEMPLATE-LIMITS* named in neither takes its value there (0.6.0:
:include-depth only; 0.11.0: all, #46)."
  (let ((limits (if limits-p
                    (%merge-limits (environment-limits env) limits)
                    (environment-limits env))))
    (when (eq (environment-profile env) :untrusted)
      (setf limits (append limits
                           (loop for (key value) on *untrusted-template-limits* by #'cddr
                                 unless (nth-value 2 (get-properties limits (list key)))
                                   append (list key value)))))
    (make-instance 'render-context :data data :environment env
                                   :undefined (environment-undefined env)
                                   :limits limits)))

(defun %root (ctx)
  "0.6.0: the context whose limits, counters and lifted limits CTX uses."
  (let ((root (render-context-root ctx)))
    (cond ((null root) ctx)
          ((eq root :render)
           (let ((render *render-context*))
             (if (and render (not (eq render ctx))) (%root render) ctx)))
          (t root))))

(defun %child-context (ctx data frame &key detached)
  "0.5.0: the RENDER-CONTEXT of a module imported in CTX's render (0.6.0: or
of an include without context): DATA and FRAME (its view, kept after the
import so its macros see it), no block overrides; CTX's environment,
undefined mode and template memo. 0.6.0: limits, counters and lifted
limits are its root's (%ROOT): CTX's render, or with DETACHED (a module
cached across renders) the render in progress, with a memo of its own."
  (let ((child (make-instance 'render-context
                              :data data
                              :environment (render-context-environment ctx)
                              :undefined (render-context-undefined ctx)
                              :limits (render-context-limits ctx)
                              :root (if detached :render (%root ctx))
                              :templates (if detached
                                             (make-hash-table :test 'equal)
                                             (render-context-templates ctx)))))
    (setf (render-context-frame child) frame)
    child))

(defun %resolve-mode ()
  (ecase *template-compile-mode*
    (:compile :compile)
    (:interpret :interpret)
    (:auto #+ecl :interpret #-ecl :compile)))

(defun %source-ir (source syntax env name)
  "SOURCE as IR (file header): parsed with SYNTAX, ENV's syntax for a string,
as is for a :template form, the :lisp front end for a list of ops."
  (cond (syntax (parse-template syntax source :name name))
        ((stringp source) (parse-template (environment-syntax env) source :name name))
        ((and (consp source) (eq (car source) :template)) source)
        (t (parse-template :lisp source :name name))))

(defun %function-for (ir class mode)
  (ecase mode
    (:compile (compile nil (generate-code ir class)))
    (:interpret (%interpreter ir))))

(defun %cache-add (cache key value)
  "Store VALUE under KEY in CACHE (a cache-protocol store) unless another
thread stored one first; the value stored."
  (handler-case (progn (stack-cache:cache-cas cache key nil value) value)
    (stack-cache:cache-cas-mismatch (c)
      (or (stack-cache:cache-cas-mismatch-actual c) value))))

(defun %compile-template (source env syntax emitter name use-cache)
  "COMPILE-TEMPLATE; USE-CACHE NIL skips ENV's cache (0.11.0: :render-source)."
  (let* ((*template-name* name)
         (*template-position* nil)
         (mode (%resolve-mode))
         (requested (%emitter-class (or emitter (environment-emitter env))))
         (cache (and use-cache (environment-cache env)))
         (key (list (environment-loader env) name syntax (environment-profile env)
                    requested mode source)))
    (or (and cache (values (stack-cache:cache-get cache key)))
        (let* ((ir (validate-template (%source-ir source syntax env name)
                                      :profile (environment-profile env)
                                      :environment env))
               (class (%check-emitter ir requested))
               (template (make-instance 'template
                                        :name name :ir ir :emitter-class class
                                        :function (%function-for ir class mode)
                                        :environment env)))
          ;; Compiled outside any lock; the first one stored wins (#44).
          (if (and cache (eq class requested))
              (%cache-add cache key template)
              template)))))

(defun compile-template (source &key (env *template-environment*) syntax emitter name)
  "Compile SOURCE to a TEMPLATE (file header)."
  (%compile-template source env syntax emitter name t))

(defun %find-named-template (name env)
  (or (find-template name)
      (restart-case (%signal 'template-not-found :name name)
        (use-value (source)
          :report "Use a template source instead."
          :interactive (lambda ()
                         (format *query-io* "Template source: ")
                         (force-output *query-io*)
                         (list (read *query-io*)))
          (compile-template source :env env :name name)))))

(defun %make-emitter (designator class stream)
  "An emitter instance for DESIGNATOR (or CLASS when NIL); text emitters get
STREAM."
  (let ((x (if designator (find-emitter designator) class)))
    (cond ((typep x 'emitter) x)
          ((and stream (subtypep x 'text-emitter)) (make-instance x :stream stream))
          (t (make-instance x)))))

(defun render-template (template context &key emitter stream (env *template-environment*)
                                             (limits nil limits-p))
  "Render TEMPLATE over CONTEXT (file header)."
  (let* ((template (cond ((typep template 'template) template)
                         ((and template (symbolp template))
                          (%find-named-template template env))
                         (t (compile-template template
                                              :env env
                                              :emitter (if (typep emitter 'emitter)
                                                           (class-of emitter)
                                                           emitter)))))
         (class (template-emitter-class template))
         (e (%make-emitter emitter class stream))
         (*template-name* (template-name template))
         (*template-position* nil)
         (ctx (apply #'make-render-context context
                     :env (or (template-environment template) env)
                     (and limits-p (list :limits limits))))
         (function (if (eq (class-of e) class)
                       (template-function template)
                       ;; Code made for another class may inline its events:
                       ;; check this emitter, then interpret (GF calls).
                       (progn (%check-emitter (template-ir template) (class-of e))
                              (%interpreter (template-ir template))))))
    (let ((*render-environment* (render-context-environment ctx))
          (*render-context* ctx)
          (*entry-exit* nil))
      (funcall function ctx e))
    (emitter-result e)))

(defun get-template (name &key (env *template-environment*) emitter syntax)
  "0.3.0: the TEMPLATE NAME from ENV's loader (TEMPLATE-LOADER-SOURCE),
compiled with COMPILE-TEMPLATE in ENV (cached there) for EMITTER, with
SYNTAX, else the loader's syntax, else ENV's. The loader has no NAME:
TEMPLATE-NOT-FOUND with USE-VALUE (a source, compiled in its place)."
  (multiple-value-bind (source loader-syntax)
      (template-loader-source (environment-loader env) name)
    (if source
        (compile-template source :env env :name name :emitter emitter
                                 :syntax (or syntax loader-syntax))
        (restart-case (let ((*template-position* nil))
                        (%signal 'template-not-found :name name))
          (use-value (source)
            :report "Use a template source instead."
            :interactive (lambda ()
                           (format *query-io* "Template source: ")
                           (force-output *query-io*)
                           (list (read *query-io*)))
            (compile-template source :env env :name name :emitter emitter
                                     :syntax syntax))))))

(defun render-string (syntax source context &key emitter (env *template-environment*))
  "Compile SOURCE in SYNTAX and render it over CONTEXT (file header)."
  (render-template (compile-template source :syntax syntax :env env :emitter emitter)
                   context :env env))

(defvar *templates* (make-hash-table :test 'eq)
  "DEFTEMPLATE's registry: symbol → TEMPLATE.")

(defun find-template (name)
  "The TEMPLATE DEFTEMPLATE defined under the symbol NAME, or NIL."
  (values (gethash name *templates*)))

(defun (setf find-template) (template name)
  (setf (gethash name *templates*) template))
