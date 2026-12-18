(in-package #:template-protocol)

;;; One code generator, two entry points (brief: "One code generator").
;;;
;;; (generate-code ir emitter-class) → (lambda (CTX EMITTER) …), a form
;;; whose two required parameters are the RENDER-CONTEXT and the emitter.
;;; IR is a validated :template form or list of ops (GENERATE-CODE does not
;;; ask the profile). EMITTER-CLASS is an emitter designator (FIND-EMITTER)
;;; or NIL.
;;;   Known class: first the capability check (emitter.lisp: :elements /
;;;     :text-only refusals, TEMPLATE-UNSUPPORTED-EMITTER with USE-VALUE),
;;;     then each event's code comes from EMITTER-INLINE-CODE on the class
;;;     prototype; where that is NIL, a call to the event's GF.
;;;   NIL: every event is a call to the event's GF (any emitter works).
;;; Template data enters the form only as quoted strings, numbers and IR
;;; fragments; names resolve through the registries when the form runs, in
;;; the registries of the RENDER-CONTEXT's environment (the one the
;;; template was compiled in) and then the global ones (registries.lisp).
;;; The limit counters (environment.lisp) live in the generated code and are
;;; read from the RENDER-CONTEXT. (:lisp FORM) is spliced in as code.
;;;
;;; 0.2.0: names resolve statically (ir.lisp header, COMPILE MODE RESOLVES
;;; NAMES STATICALLY): template-bound names are lexical variables of the
;;; generated code, interpreted IR uses a chain of frames with the same
;;; rules. (:lisp FORM) sees no generated variable in either mode; it reads
;;; template variables with TEMPLATE-VARIABLE.
;;;
;;; *TEMPLATE-COMPILE-MODE*: :compile (COMPILE the form), :interpret (walk
;;; the IR with the same runtime functions and limits), :auto (default:
;;; :interpret on ECL, else :compile). Both give the same output and the
;;; same conditions.

(defvar *template-compile-mode* :auto
  ":compile, :interpret or :auto. Read by COMPILE-TEMPLATE.")

;;; ---- Shared runtime: limits, loops, macros, captures (both modes) ----

(defun %limit (ctx key n)
  "Signal TEMPLATE-LIMIT-EXCEEDED when the count N is over CTX's limit KEY.
CONTINUE lifts that limit for the rest of this render (0.6.0: in CTX's
root, so a limit lifted in a module or include holds for the whole render)."
  (let* ((root (%root ctx))
         (limit (getf (render-context-limits root) key)))
    (when (and limit (> n limit) (not (member key (render-context-lifted root))))
      (restart-case (%signal 'template-limit-exceeded :limit key :value limit)
        (continue ()
          :report "Lift this limit for the rest of this render."
          (push key (render-context-lifted root))))))
  nil)

(defun check-template-limit (key count)
  "0.2.4: for operators and front-end registry entries that build values:
during a render (or EVALUATE-EXPRESSION), signal TEMPLATE-LIMIT-EXCEEDED
when COUNT is over the render's limit KEY (a limits plist key, see
environment.lisp). CONTINUE lifts that limit for the rest of the render, as
for the core's own limits. Returns NIL; does nothing outside a render or
when KEY is unlimited. Call it before building the value. 0.12.0 (#51):
COUNT for :VALUE-SIZE also adds to the render's :TOTAL-VALUE-SIZE, checked
the same way, so the sum of the values a render builds is bounded too."
  (let ((ctx *render-context*))
    (when ctx
      (%limit ctx key count)
      (when (eq key :value-size)
        (%count ctx :total-value-size count))))
  nil)

(defun %count (ctx key &optional (n 1))
  "Add N to the counter KEY of CTX's root and check its limit (only when
limited)."
  (let ((root (%root ctx)))
    (when (getf (render-context-limits root) key)
      (%limit root key (incf (gethash key (render-context-counters root) 0) n))))
  nil)

(defun %note-text (ctx length)
  (%count ctx :output-size length))

(defun %note-value (ctx value)
  (when (getf (render-context-limits (%root ctx)) :output-size)
    (%count ctx :output-size
            (length (template-value-string *template-value-syntax* value)))))

(defun %output-value (value)
  "0.6.0: what (:value …) writes for VALUE: a module's captured output (the
capture result: a safe value under an escaping emitter, so it is not
escaped again), else VALUE."
  (if (typep value 'template-module)
      (%module-output value)
      value))

(defun %syntax-object (syntax)
  "0.4.0: the syntax object of a template's header SYNTAX (a keyword or NIL):
FIND-SYNTAX's instance, or NIL when SYNTAX is NIL or not registered."
  (and syntax
       (handler-case (find-syntax syntax)
         (template-backend-missing () nil))))

(defun %run-for (ctx iterable depth filter body)
  "The :for loop of both modes, one level of it. FILTER: NIL or a function
of the item; BODY: a function (item loop). Scopes are the caller's work
(generated code binds lexically, the interpreter pushes frames). Returns
true when BODY ran at least once."
  (let ((items (%iteration-vector iterable))
        (ran nil))
    (when filter
      (setf items (remove-if-not (lambda (item) (template-truthy-p (funcall filter item)))
                                 items)))
    (dotimes (i (length items) ran)
      (%count ctx :loop-iterations)
      (setf ran t)
      (funcall body (svref items i) (%make-loop items i depth)))))

(defun %target-value (item index)
  "Target INDEX of a :for with a list of targets: ITEM unpacked."
  (values (template-get item index)))

(defun %with-recursion (ctx thunk)
  "Call THUNK one level deeper: :call, :call-expr and :recurse count
together against the :recursion limit."
  (let ((counters (render-context-counters (%root ctx))))
    (incf (gethash :recursion counters 0))
    (unwind-protect
         (progn (%limit ctx :recursion (gethash :recursion counters))
           (funcall thunk))
      (decf (gethash :recursion counters)))))

(defun %capture (emitter function)
  "Call FUNCTION with the capture emitter of EMITTER (NIL: of a fresh
TEXT-EMITTER); the capture result (emitter.lisp). Nothing reaches EMITTER.
0.2.2: a (:break) / (:continue) inside FUNCTION leaves it with a non-local
exit (RETURN-FROM in generated code, a closure in the interpreter): the
capture emitter is fresh and only reachable from here, so it is simply
dropped; EMITTER never saw any of its events."
  (let ((capture (emitter-capture-emitter (or emitter (make-instance 'text-emitter)))))
    (funcall function capture)
    (emitter-capture-result capture)))

(defun %recurse (ctx emitter function)
  "(:recurse …): FUNCTION (capture-emitter) runs the loop one level deeper."
  (%with-recursion ctx (lambda () (%capture emitter function))))

;;; ---- 0.3.0: other templates at render time (ir.lisp header, 0.3.0
;;; ADDITIONS), blocks, line prefixes ----

(defvar *block-super* nil
  "While a block definition renders: NIL, or a function (emitter) that
renders the next definition of that block ((:call-super)).")

(defvar *block-name* nil
  "0.6.0: the name of the block whose definition is rendering.")

(defvar *own-blocks* '()
  "0.6.0: the own block bodies of the template being rendered (one without
:extends), ((name . function of the emitter)…), for (:block-ref NAME).")

(defvar *interpreter-syntax* nil
  "The header :syntax of the template the interpreter is running.")

(defvar *interpreter-macros* '()
  "The macros of the template the interpreter is running: ((name params . body)…).")

(defun %snapshot-frame (ctx names values)
  "Generated code: a frame binding the visible template variables NAMES to
VALUES (the unset marker left out), its parent CTX's frame."
  (let ((frame (%make-frame (render-context-frame ctx))))
    (loop for name in names
          for value in values
          unless (eq value '%unset)
            do (%frame-set frame name value))
    frame))

(defun %snapshot-frame-on (parent names values)
  "0.6.0: generated code: a frame binding NAMES to VALUES (the unset marker
left out) whose parent is PARENT (the template's view: the top-level frame)."
  (let ((frame (%make-frame parent)))
    (loop for name in names
          for value in values
          unless (eq value '%unset)
            do (%frame-set frame name value))
    frame))

(defun %with-include-depth (ctx thunk)
  "Call THUNK one :include (or :render-source) level deeper (limit key
:include-depth)."
  (let ((counters (render-context-counters (%root ctx))))
    (incf (gethash :include-depth counters 0))
    (unwind-protect
         (progn (%limit ctx :include-depth (gethash :include-depth counters))
           (funcall thunk))
      (decf (gethash :include-depth counters)))))

(defun %run-included (ctx emitter template frame layer &optional (inherit t))
  "Render TEMPLATE into EMITTER inside the render CTX: FRAME is the frame it
sees, LAYER (NIL: none) block overrides ((name . function)...) added inside
the active ones (0.6.0: INHERIT NIL, inside none)."
  (%with-include-depth
   ctx
   (lambda ()
     (let ((*template-name* (template-name template))
           (*template-position* nil)
           (*block-super* nil)
           (function (if (eq (class-of emitter) (template-emitter-class template))
                         (template-function template)
                         (progn (%check-emitter (template-ir template) (class-of emitter))
                           (%interpreter (template-ir template)))))
           (base (if inherit (render-context-blocks ctx) '())))
       (%with-context-slots (ctx (render-context-frame frame)
                                 (render-context-blocks
                                  (if layer (append base (list layer)) base)))
         (funcall function ctx emitter)))))
  nil)

(defun %template-names (value)
  "The candidate names of an :include's NAME value."
  (flet ((none-p (x)
           (or (null x) (template-undefined-p x) (json-protocol:null-p x))))
    (cond ((none-p value) '())
          ((stringp value) (list value))
          ((typep value 'sequence)
           (map 'list #'template-string (remove-if #'none-p value)))
          (t (list (template-string value))))))

(defun %load-template (ctx name syntax class)
  "The TEMPLATE NAME from the loader of CTX's environment, compiled for the
emitter CLASS, or NIL when the loader has none. Memoized for the render."
  (let ((key (list :name name syntax class))
        (memo (render-context-templates ctx)))
    (or (gethash key memo)
        (let ((env (render-context-environment ctx)))
          (multiple-value-bind (source loader-syntax)
              (template-loader-source (environment-loader env) name)
            (when source
              (setf (gethash key memo)
                    (compile-template source
                                      :env env :name name :emitter class
                                      :syntax (or loader-syntax
                                                  (and (null (environment-syntax env))
                                                       syntax))))))))))

(defun %find-included (ctx name-value syntax class ignore-missing continue-report)
  "The TEMPLATE of an :include's (0.5.0: or :import's) NAME-VALUE, compiled
for the emitter CLASS, or NIL: missing with IGNORE-MISSING, or CONTINUE
(reported as CONTINUE-REPORT) from TEMPLATE-NOT-FOUND, whose USE-VALUE
compiles a source in its place."
  (let ((names (%template-names name-value)))
    (or (loop for name in names
              thereis (%load-template ctx name syntax class))
        (and (not ignore-missing)
             (restart-case (%signal 'template-not-found
                                    :name (or (first names) (template-string name-value)))
               (use-value (source)
                 :report "Use a template source instead."
                 :interactive (lambda ()
                                (format *query-io* "Template source: ")
                                (force-output *query-io*)
                                (list (read *query-io*)))
                 (compile-template source
                                   :env (render-context-environment ctx)
                                   :name (first names) :emitter class
                                   :syntax (and (stringp source)
                                                (null (environment-syntax
                                                       (render-context-environment ctx)))
                                                syntax)))
               (continue ()
                 :report (lambda (s) (write-string continue-report s))
                 nil))))))

(defun %include (ctx emitter name-value frame layer ignore-missing syntax
                 &optional (with-context t) (inherit-blocks t))
  "(:include …), both modes. SYNTAX: the including template's header syntax.
0.6.0: WITH-CONTEXT NIL renders in a child context (no variables, no data,
no override layers); INHERIT-BLOCKS NIL starts with no override layers but
LAYER."
  (let ((template (%find-included ctx name-value syntax (class-of emitter) ignore-missing
                                  "Render nothing for this include.")))
    (when template
      (if with-context
          (%run-included ctx emitter template frame layer inherit-blocks)
          (%run-included (%child-context ctx nil nil) emitter template nil layer nil)))
    nil))

;;; ---- 0.5.0: modules and macro values (ir.lisp header, 0.5.0 ADDITIONS) ----

(defvar *template-module-sink* nil
  "0.5.0: while %IMPORT starts a module, NIL or a function of the module's
exports. The first template lambda entered takes it (%TAKE-MODULE-SINK) and
calls it after its body, so nested includes and imports see NIL.")

(defun %take-module-sink ()
  (shiftf *template-module-sink* nil))

(defun %module-exports (variables macros)
  "A module's exports: VARIABLES ((name . value)…, the unset marker left
out), then MACROS ((name . template-macro)…)."
  (append (remove '%unset variables :key #'cdr) macros))

(defun %make-macro-value (name function)
  "A TEMPLATE-MACRO NAME of FUNCTION (emitter positional keywords caller),
defined by the template being rendered (its name and value syntax)."
  (make-instance 'template-macro :name name :function function
                                 :template-name *template-name*
                                 :value-syntax *template-value-syntax*))

(defun %ensure-macro (value)
  "VALUE when it is a TEMPLATE-MACRO. 0.6.0 (#27): an undefined VALUE is
TEMPLATE-UNDEFINED-ERROR naming it (Jinja: calling an undefined), any other
TEMPLATE-RENDER-ERROR with a message. USE-VALUE's value, or (CONTINUE)
undefined, in its place."
  (cond ((typep value 'template-macro) value)
        ((template-undefined-p value)
         (restart-case (%signal 'template-undefined-error
                                :variable (template-undefined-name value))
           (use-value (value)
             :report "Use a value for the callee."
             :interactive (lambda ()
                            (format *query-io* "Value: ")
                            (force-output *query-io*)
                            (list (read *query-io*)))
             value)
           (continue ()
             :report "Treat the call as undefined."
             value)))
        (t (let ((message (format nil "Not a macro: ~S" value)))
             (%render-error (make-condition 'simple-error :format-control "~A"
                                                          :format-arguments (list message))
                            message)))))

(defun %invoke-macro (macro emitter positional keywords caller)
  "Call the TEMPLATE-MACRO MACRO rendering to EMITTER. Errors inside it name
its template; CALLER (NIL: none) runs with the call site's dynamic state."
  (let ((site-name *template-name*)
        (site-value-syntax *template-value-syntax*)
        (site-macros *interpreter-macros*)
        (site-syntax *interpreter-syntax*)
        (site-position *template-position*))
    (let ((*template-name* (%macro-template-name macro))
          (*template-value-syntax* (%macro-value-syntax macro))
          (*template-position* nil))
      (funcall (%macro-function macro) emitter positional keywords
               (and caller
                    (lambda (e p k)
                      (let ((*template-name* site-name)
                            (*template-value-syntax* site-value-syntax)
                            (*interpreter-macros* site-macros)
                            (*interpreter-syntax* site-syntax)
                            (*template-position* site-position))
                        (funcall caller e p k)))))))
  nil)

(defun %call-macro-value (value emitter positional keywords caller)
  "(:call EXPR …), both modes: VALUE (EXPR's) called; not a macro: nothing."
  (let ((macro (%ensure-macro value)))
    (when (typep macro 'template-macro)
      (%invoke-macro macro emitter positional keywords caller)))
  nil)

(defun %macro-value-capture (value emitter function)
  "(:call-expr EXPR …), both modes: the capture of (FUNCTION macro
capture-emitter); VALUE not a macro: the restart's value (CONTINUE: undefined)."
  (let ((macro (%ensure-macro value)))
    (if (typep macro 'template-macro)
        (%capture emitter (lambda (ce) (funcall function macro ce)))
        macro)))

(defun %call-name (ctx emitter name value found positional keywords)
  "0.7.0: (:call-name NAME (ARG...)), both modes. FOUND (NAME is a bound
variable, VALUE): VALUE called as a callee of :call-expr (its captured
output; not a macro: %ENSURE-MACRO's errors). Unbound: the global NAME
called with POSITIONAL and KEYWORDS (a flat name/value list). Neither:
TEMPLATE-UNDEFINED-ERROR naming NAME in every :undefined mode (USE-VALUE a
value, CONTINUE undefined)."
  (let ((env (render-context-environment ctx)))
    (cond (found
           (%macro-value-capture
            value emitter
            (lambda (macro ce)
              (%invoke-macro macro ce positional
                             (loop for (k v) on keywords by #'cddr collect (cons k v))
                             nil))))
          ((find-template-global name env)
           ;; Bound after compiling: the profile was not asked (template-backend-jinja#28).
           (find-permitted-template-entry :global name :environment env)
           (%call-entry env :global name positional keywords))
          (t (%ensure-macro (%undefined-value name))))))

(defun %run-module (ctx capture template with-context frame detached)
  "Run TEMPLATE's body into CAPTURE as a module (%IMPORT); its TEMPLATE-MODULE."
  (let ((child (%child-context ctx (and with-context (render-context-data ctx))
                               (and with-context frame)
                               :detached detached))
        (exports '()))
    (let ((*template-module-sink* (lambda (e) (setf exports e))))
      (%run-included child capture template (render-context-frame child) nil))
    (make-instance 'template-module :name (template-name template)
                                    :output (emitter-capture-result capture)
                                    :exports exports)))

(defun %import (ctx emitter name-value with-context frame syntax)
  "(:import NAME :with-context WITH-CONTEXT), both modes: a TEMPLATE-MODULE.
The body renders into a capture emitter of EMITTER in a child context: with
context it sees FRAME and the render data, else neither. Not found:
TEMPLATE-NOT-FOUND, CONTINUE gives undefined. 0.6.0: without context, in a
caching environment, the module is cached there by (TEMPLATE capture class)
and its body runs once."
  (let* ((capture (emitter-capture-emitter (or emitter (make-instance 'text-emitter))))
         (template (%find-included ctx name-value syntax (class-of capture) nil
                                   "Treat the import as undefined.")))
    (if (null template)
        (%undefined-value (first (%template-names name-value)))
        (let* ((env (render-context-environment ctx))
               (cache (and (not with-context) (environment-cache-p env)
                           (environment-module-cache env)))
               (key (list template (class-of capture))))
          (or (and cache (values (stack-cache:cache-get cache key)))
              (let ((module (%run-module ctx capture template with-context frame (and cache t))))
                (if cache
                    (%cache-add cache key module)
                    module)))))))

(defun %render-source (ctx emitter source syntax frame)
  "(:render-source …), both modes: SOURCE compiled with SYNTAX (NIL: the
environment's) and rendered into EMITTER seeing FRAME. 0.11.0 (#47): kept in
the render's memo only, never in the environment's cache."
  (let* ((class (class-of emitter))
         (source (if (or (stringp source) (consp source)) source (template-string source)))
         (key (list :source source syntax class))
         (memo (render-context-templates ctx))
         (template (or (gethash key memo)
                       (setf (gethash key memo)
                             (%compile-template source (render-context-environment ctx) syntax class
                                                *template-name* nil)))))
    (%run-included ctx emitter template frame nil)))

(defun %block (ctx emitter name own frame)
  "(:block NAME …), both modes: the definitions of NAME in the override
layers, outermost first, then OWN (a function of the emitter: the block's
body; 0.6.0: or NIL, none). The first renders, seeing FRAME; (:call-super)
renders the next."
  (let ((chain (loop for layer in (render-context-blocks ctx)
                     for fn = (cdr (assoc name layer :test #'string=))
                     when fn collect fn)))
    (labels ((run-own (e)
               (let ((*block-super* nil))
                 (funcall own e)))
             (run (fns e)
               (let ((*block-super* (cond ((rest fns) (lambda (e2) (run (rest fns) e2)))
                                          (own #'run-own)
                                          (t nil))))
                 (%with-context-slots (ctx (render-context-frame frame))
                   (funcall (first fns) e)))))
      (let ((*block-name* name))
        (cond (chain (run chain emitter))
              (own (run-own emitter))))))
  nil)

(defun %call-super (emitter &optional ctx)
  "(:call-super): the next definition of the enclosing block. None: 0.7.0
(#32) TEMPLATE-UNDEFINED-ERROR naming the block, Jinja's message (0.6.0:
TEMPLATE-RENDER-ERROR). USE-VALUE writes a value as (:value …) would (CTX,
when given, counts it); CONTINUE renders nothing."
  (if *block-super*
      (funcall *block-super* emitter)
      (restart-case (%signal 'template-undefined-error
                             :variable *block-name*
                             :message (format nil "there is no parent block called '~A'."
                                              *block-name*))
        (use-value (value)
          :report "Render a value in place of the parent block."
          :interactive (lambda ()
                         (format *query-io* "Value: ")
                         (force-output *query-io*)
                         (list (read *query-io*)))
          (let ((v (%output-value value)))
            (when ctx (%note-value ctx v))
            (emit-value emitter v :text)))
        (continue ()
          :report "Render nothing for this (:call-super)."
          nil)))
  nil)

(defun %block-ref (ctx emitter name frame)
  "0.6.0: (:block-ref NAME), both modes: block NAME's active definition, as
a (:block NAME) whose own body is that of the template being rendered
(*OWN-BLOCKS*), seeing FRAME. No definition: TEMPLATE-RENDER-ERROR,
CONTINUE renders nothing."
  (let ((own (cdr (assoc name *own-blocks* :test #'string=))))
    (if (or own (loop for layer in (render-context-blocks ctx)
                        thereis (assoc name layer :test #'string=)))
        (%block ctx emitter name own frame)
        (restart-case (%signal 'template-render-error
                               :message (format nil "no block called ~S" name))
          (continue ()
            :report "Render nothing for this block reference."
            nil))))
  nil)

(defun %extends-ops (header ops)
  "OPS of a template with HEADER: with :extends, one :include of the parent
with every :block of OPS as an override (ir.lisp header, BLOCKS)."
  (let ((parent (getf header :extends)))
    (if parent
        (let ((blocks '()))
          (%map-ops (lambda (op)
                      (when (eq (car op) :block)
                        (multiple-value-bind (name scoped body) (%block-parts (rest op))
                          (declare (ignore scoped))
                          (push (cons name body) blocks))))
                    ops)
          (list (list :include parent :blocks (nreverse blocks))))
        ops)))

(defun %loop-control-p (x)
  "0.6.0: true when X holds a (:break), (:continue) or (:recurse …) anywhere."
  (and (consp x)
       (or (member (car x) '(:break :continue :recurse))
           (loop for tail on x
                 while (consp tail)
                 thereis (%loop-control-p (car tail))))))

(defun %template-blocks (ops macros)
  "0.6.0: every :block op (its core) in OPS and MACROS, in %MAP-OPS order."
  (let ((blocks '()))
    (%map-ops (lambda (op) (when (eq (car op) :block) (push op blocks)))
              (list* :template (list :macros macros) ops))
    (nreverse blocks)))

(defun %argument (positional index keywords name default)
  "Parameter INDEX, named NAME, of a macro or caller call: the positional
argument, else the keyword one (KEYWORDS ((name . value)…)), else (FUNCALL
DEFAULT), else undefined."
  (let ((keyword (assoc name keywords :test #'string=)))
    (cond ((< index (length positional)) (nth index positional))
          (keyword (cdr keyword))
          (default (funcall default))
          (t (%undefined-value name)))))

(defun %call-caller (caller emitter positional keywords)
  "(:call \"caller\" …) inside a macro: CALLER (NIL: none) renders to EMITTER."
  (when caller
    (funcall caller emitter positional keywords))
  nil)

(defun %variable-reader (ctx names values)
  "TEMPLATE-VARIABLE's reader inside generated code: NAMES are the visible
template variables, VALUES theirs (the unset marker reads the data)."
  (lambda (name)
    (let ((i (position name names :test #'string=)))
      (if i
          (%resolve ctx (nth i values) name)
          (template-lookup ctx name)))))

(defun %template-parts (ir)
  "(values OPS MACROS SYNTAX) of IR (a :template form or a list of ops).
0.3.0: a template with :extends has the :include of its parent as OPS."
  (if (and (consp ir) (eq (car ir) :template))
      (values (%extends-ops (second ir) (cddr ir))
              (remove-duplicates (getf (second ir) :macros)
                                 :key #'first :test #'string= :from-end t)
              (getf (second ir) :syntax))
      (values ir '() nil)))

;;; ---- Static scope analysis (ir.lisp header, SCOPES) ----

(defun %frame-set-names (ops)
  "The names a (:set …) writes in the frame whose ops are OPS: into :if
branches and :element bodies (not frames), never into nested frames or
expressions."
  (let ((names '()))
    (labels ((walk (ops)
               (dolist (op ops)
                 (let ((core (%strip-at op)))
                   (case (car core)
                     (:set (pushnew (second core) names :test #'string=))
                     (:if (walk (third core)) (walk (fourth core)))
                     (:element (walk (cdddr core)))
                     (:indent (walk (cddr core))))))))
      (walk ops))
    (nreverse names)))

(defun %bound-names (ir)
  "Every name IR binds somewhere (:set, :let, :for targets and \"loop\",
macro and caller parameters), an EQUAL hash set."
  (let ((names (make-hash-table :test 'equal)))
    (labels ((add (name) (when (stringp name) (setf (gethash name names) t)))
             (params (list)
               (when (%proper-list-p list)
                 (dolist (p list) (add (if (consp p) (first p) p)))))
             (walk (x)
               (when (and (consp x) (%proper-list-p x))
                 (let ((core (%strip-at x)))
                   (case (car core)
                     (:lisp (return-from walk))
                     (:set (add (second core)))
                     (:let (when (%proper-list-p (second core))
                             (dolist (b (second core)) (when (consp b) (add (first b))))))
                     (:for (let ((spec (second core)))
                             (when (consp spec)
                               (add "loop")
                               (if (stringp (first spec))
                                   (add (first spec))
                                   (params (first spec))))))
                     ((:call :call-expr)
                      (let ((options (cdddr core)))
                        (when (and (%proper-list-p options) (evenp (length options)))
                          (params (getf options :caller-params)))))))
                 (mapc #'walk x))))
      (multiple-value-bind (ops macros) (%template-parts ir)
        (dolist (m macros)
          (params (second m))
          (walk (cddr m)))
        (walk ops)))
    names))

;;; ---- The code generator ----
;;;
;;; Every name the template binds is one uninterned symbol (%SYM), one LET*
;;; per frame. A frame binds its own names (targets, "loop", :let
;;; bindings, parameters), then the names its ops :set, each starting from
;;; the visible outer variable or the unset marker %UNSET (read through
;;; %RESOLVE: the render data). CL's lexical scoping then gives shadowing,
;;; the macros' view of the top-level frame (their LABELS sit inside the
;;; top LET*), caller bodies closing over their call site, and recursive
;;; levels starting from the bindings at the :for (a LABELS at the :for).

(defstruct (gcx (:copier %copy-gcx))
  (proto nil)          ; the emitter class prototype, or NIL (GF calls)
  (macros '())         ; ((name . labels-function-name)…)
  (brk nil) (cont nil) ; block names of the innermost :for
  (ctx nil)            ; the variable of the RENDER-CONTEXT
  (emitter nil)        ; the variable of the active emitter
  (syms nil)           ; name → uninterned symbol, one per template
  (bound-names nil)    ; %BOUND-NAMES of the template
  (visible '())        ; names lexically bound here
  (definite '())       ; those of them that surely hold a value
  (caller nil)         ; the enclosing macro's caller variable, or NIL
  (rec nil)            ; (function . depth-variable) of the recursive :for
  (syntax nil)         ; 0.3.0: the template's header :syntax
  (hoisted '())        ; 0.6.0: ((block-core . labels-function-name)…), unscoped blocks
  (top-fn nil)         ; 0.6.0: the LABELS function giving the top-level frame
  (for-outer '()))     ; 0.9.0: ((name . form)…) of names a :for binds: the value outside it

(defun %gcx-copy (g &key (proto nil proto-p) (brk nil brk-p) (cont nil cont-p)
                         (emitter nil emitter-p) (caller nil caller-p) (rec nil rec-p))
  (let ((new (%copy-gcx g)))
    (when proto-p (setf (gcx-proto new) proto))
    (when brk-p (setf (gcx-brk new) brk))
    (when cont-p (setf (gcx-cont new) cont))
    (when emitter-p (setf (gcx-emitter new) emitter))
    (when caller-p (setf (gcx-caller new) caller))
    (when rec-p (setf (gcx-rec new) rec))
    new))

(defun %sym (g name)
  "The variable of the template name NAME (never interned)."
  (or (gethash name (gcx-syms g))
      (setf (gethash name (gcx-syms g)) (make-symbol name))))

(defun %gcx-bind (g name definite)
  "G with NAME visible; DEFINITE: it surely holds a value. 0.9.0: NAME's
binding is no :for's (FOR-OUTER loses it)."
  (let ((new (%copy-gcx g)))
    (setf (gcx-visible new) (adjoin name (gcx-visible g) :test #'string=)
          (gcx-definite new) (if definite
                                 (adjoin name (gcx-definite g) :test #'string=)
                                 (remove name (gcx-definite g) :test #'string=))
          (gcx-for-outer new) (remove name (gcx-for-outer g) :key #'car :test #'string=))
    new))

(defun %gen-scope (bindings set-names body g &key for-outer)
  "LET* of one frame. BINDINGS: ((name generator definite)…), GENERATOR a
function of the gcx (the earlier bindings visible) giving the init form;
then SET-NAMES not among them, from the outer variable or the unset marker.
BODY: a function of the extended gcx giving the body forms. 0.9.0:
FOR-OUTER ((name . form)…): BINDINGS are a :for's; each FORM gives the
name's value outside it (:hide-scope :loop)."
  (let ((clauses '()) (vars '()))
    (loop for (name generator definite) in bindings
          do (push `(,(%sym g name) ,(funcall generator g)) clauses)
             (push (%sym g name) vars)
             (setf g (%gcx-bind g name definite)))
    (dolist (name set-names)
      (unless (member name bindings :key #'first :test #'string=)
        (let ((outer (member name (gcx-visible g) :test #'string=)))
          (push `(,(%sym g name) ,(if outer (%sym g name) ''%unset)) clauses)
          (push (%sym g name) vars)
          (setf g (%gcx-bind g name (and outer
                                         (member name (gcx-definite g) :test #'string=)
                                         t))))))
    (when for-outer
      (setf g (%copy-gcx g)
            (gcx-for-outer g) (append for-outer (gcx-for-outer g))))
    `(let* ,(reverse clauses)
       (declare (ignorable ,@vars))
       ,@(funcall body g))))

(defun %gen-frame (bindings ops g &key for-outer)
  "A frame whose body is OPS (see %GEN-SCOPE); its value is NIL."
  (%gen-scope bindings (%frame-set-names ops)
              (lambda (g) (append (%gen-ops ops g) (list nil)))
              g :for-outer for-outer))

(defun %param-bindings (params positional keywords)
  "%GEN-SCOPE bindings of macro or caller PARAMS from the variables
POSITIONAL and KEYWORDS; a default sees the earlier parameters."
  (loop for p in params
        for i from 0
        collect (let ((name (if (stringp p) p (first p)))
                      (default (and (consp p) (second p)))
                      (index i))
                  (list name
                        (lambda (g)
                          `(%argument ,positional ,index ,keywords ',name
                                      ,(and default `(lambda () ,(%gen-expr default g)))))
                        t))))

(defun %for-bindings (targets item loop)
  "%GEN-SCOPE bindings of one :for iteration: the targets (a list unpacks
ITEM) and, when LOOP is a variable, \"loop\"."
  (append (if (stringp targets)
              (list (list targets (constantly item) t))
              (loop for target in targets
                    for i from 0
                    collect (list target
                                  (let ((index i))
                                    (lambda (g)
                                      (declare (ignore g))
                                      `(%target-value ,item ,index)))
                                  t)))
          (and loop (list (list "loop" (constantly loop) t)))))

(defun %event (g event args)
  "The code of one emitter event: the class's inline code, else a GF call."
  (let ((emitter (gcx-emitter g)))
    (or (and (gcx-proto g) (emitter-inline-code (gcx-proto g) event emitter args))
        `(,(ecase event
             (:text 'emit-text) (:value 'emit-value)
             (:begin-element 'begin-element) (:end-element 'end-element))
          ,emitter ,@args))))

(defun %at-position (pos code)
  (if pos `(let ((*template-position* ',pos)) ,code) code))

(defun %gen-ops (ops g)
  (mapcar (lambda (op) (%gen-op op g)) ops))

(defun %gen-op (op g)
  (multiple-value-bind (core pos) (%strip-at op)
    (%at-position pos (%gen-op-1 core g))))

(defun %gen-op-1 (core g)
  (let ((ctx (gcx-ctx g)))
    (destructuring-bind (head &rest a) core
      (ecase head
        (:text `(progn (%note-text ,ctx ,(length (first a)))
                       ,(%event g :text (list (first a)))))
        (:value (let ((v (gensym "V")))
                  `(let ((,v (%output-value ,(%gen-expr (first a) g))))
                     (%note-value ,ctx ,v)
                     ,(%event g :value (list v (getf (rest a) :as :text))))))
        (:element (destructuring-bind (tag attrs &rest body) a
                    (let ((attrs-var (gensym "ATTRS")))
                      `(let ((,attrs-var ,(%gen-attrs attrs tag g)))
                         ,(%event g :begin-element (list `',tag attrs-var))
                         ,@(%gen-ops body g)
                         ,(%event g :end-element (list `',tag))))))
        (:if `(if (template-truthy-p ,(%gen-expr (first a) g))
                  (progn ,@(%gen-ops (second a) g) nil)
                  (progn ,@(%gen-ops (third a) g) nil)))
        (:for (%gen-for a g))
        (:break `(return-from ,(gcx-brk g) nil))
        (:continue `(return-from ,(gcx-cont g) nil))
        (:let (%gen-frame (mapcar (lambda (b)
                                    (let ((e (second b)))
                                      (list (first b) (lambda (g) (%gen-expr e g)) t)))
                                  (first a))
                          (rest a) g))
        (:call (%gen-call a g (gcx-emitter g)))
        (:block (multiple-value-bind (name scoped body) (%block-parts a)
                  (if scoped
                      (let ((e (gensym "EMITTER")))
                        `(%block ,ctx ,(gcx-emitter g) ',name
                                 (lambda (,e)
                                   (declare (ignorable ,e))
                                   ,(%gen-frame '() body (%gcx-copy g :emitter e :proto nil)))
                                 ,(%gen-snapshot g)))
                      ;; 0.6.0: unscoped: hoisted next to the macros (top level only)
                      `(%block ,ctx ,(gcx-emitter g) ',name
                               #',(cdr (assoc core (gcx-hoisted g) :test #'equal))
                               (,(gcx-top-fn g))))))
        (:call-super `(%call-super ,(gcx-emitter g) ,ctx))
        (:block-ref `(%block-ref ,ctx ,(gcx-emitter g) ',(first a) (,(gcx-top-fn g))))
        (:raise `(%raise ,(%gen-expr (first a) g)))
        ;; 0.2.0 (ir.lisp header: NEW OPS, SCOPES, COMPILE MODE)
        (:set (unless (member (first a) (gcx-visible g) :test #'string=)
                (error "template-protocol: :set ~S outside its frame (generator bug)"
                       (first a)))
         `(setq ,(%sym g (first a)) ,(%gen-expr (second a) g)))
        (:set-attr `(template-set-attribute ,(%gen-expr (first a) g) ',(second a)
                                            ,(%gen-expr (third a) g)))
        (:include (destructuring-bind (name &key ignore-missing blocks (with-context t)
                                              (inherit-blocks t) hide (hide-scope :all))
                      a
                    `(%include ,ctx ,(gcx-emitter g) ,(%gen-expr name g)
                               ,(if with-context (%gen-hidden-view hide hide-scope g) nil)
                               ,(%gen-overrides blocks g) ,ignore-missing ',(gcx-syntax g)
                               ,with-context ,inherit-blocks)))
        (:indent (let ((e (gensym "EMITTER")))
                   `(let ((,e (%line-prefix-emitter ,ctx ,(gcx-emitter g) ,(%gen-expr (first a) g))))
                      (declare (ignorable ,e))
                      ,@(%gen-ops (rest a) (%gcx-copy g :emitter e :proto nil))
                      nil)))
        (:render-source (destructuring-bind (source &key syntax) a
                          `(%render-source ,ctx ,(gcx-emitter g) ,(%gen-expr source g)
                                           ,(%gen-syntax syntax g) ,(%gen-snapshot g))))))))

(defun %gen-snapshot (g)
  "0.3.0: the form of a frame holding the variables visible here (for an
:include, :render-source or a block's overrides)."
  (let ((ctx (gcx-ctx g)))
    (if (gcx-visible g)
        `(%snapshot-frame ,ctx ',(gcx-visible g)
                          (list ,@(mapcar (lambda (n) (%sym g n)) (gcx-visible g))))
        `(render-context-frame ,ctx))))

(defun %gen-hidden-view (hide scope g)
  "0.7.0: the view an :include / :import with context passes: the snapshot,
with HIDE hidden. 0.8.0: SCOPE :inner goes on at the top-level frame.
0.9.0: SCOPE :loop: a name a :for binds here takes its value outside the
loops (FOR-OUTER); other names are as in the snapshot."
  (cond ((null hide) (%gen-snapshot g))
        ((eq scope :inner)
         `(%hide-names ,(%gen-snapshot g) ',hide :inner (,(gcx-top-fn g))))
        ((eq scope :loop)
         (let ((pairs (loop for n in hide
                            for e = (assoc n (gcx-for-outer g) :test #'string=)
                            when e collect `(cons ',n ,(cdr e)))))
           (if pairs
               `(%hide-for-values ,(%gen-snapshot g) (render-context-frame ,(gcx-ctx g))
                                  (list ,@pairs))
               (%gen-snapshot g))))
        (t `(%hide-names ,(%gen-snapshot g) ',hide))))

(defun %gen-overrides (blocks g)
  "0.3.0: the override layer of an :include's BLOCKS, ((name . function)…).
An override body sees no variable of this template lexically: it reads the
frames of the block's site (%BLOCK). 0.4.0: it writes values with this
template's value syntax."
  (when blocks
    (let ((value-syntax (gensym "VALUE-SYNTAX")))
      `(let ((,value-syntax *template-value-syntax*))
         (list ,@(loop for (name . ops) in blocks
                       collect (let* ((e (gensym "EMITTER"))
                                      (body (%copy-gcx g)))
                                 (setf (gcx-emitter body) e (gcx-proto body) nil
                                       (gcx-brk body) nil (gcx-cont body) nil
                                       (gcx-rec body) nil
                                       (gcx-visible body) '() (gcx-definite body) '())
                                 `(cons ',name
                                        (lambda (,e)
                                          (declare (ignorable ,e))
                                          (let ((*template-value-syntax* ,value-syntax))
                                            ,(%gen-frame '() ops body)))))))))))

(defun %gen-syntax (syntax g)
  "0.3.0: the syntax form of a :render-source."
  (cond ((null syntax) `',(gcx-syntax g))
        ((keywordp syntax) `',syntax)
        (t `(or ,(%gen-expr syntax g) ',(gcx-syntax g)))))

(defun %gen-for (a g)
  (destructuring-bind ((targets iter &key filter recursive) body &key else) a
    (let* ((ctx (gcx-ctx g))
           (brk (gensym "BREAK"))
           (cont (gensym "CONTINUE"))
           (item (gensym "ITEM"))
           (lo (gensym "LOOP"))
           (fn (gensym "FOR"))
           (iterable (gensym "ITERABLE"))
           (depth (gensym "DEPTH"))
           (em (if recursive (gensym "EMITTER") (gcx-emitter g)))
           ;; 0.9.0: each bound name's value outside the loop (:hide-scope :loop)
           (saved '())
           (outer (loop for name in (append (if (stringp targets) (list targets) targets)
                                            (list "loop"))
                        unless (assoc name acc :test #'string=)
                          collect (cons name
                                        (let ((e (assoc name (gcx-for-outer g) :test #'string=)))
                                          (cond (e (cdr e))
                                                ((member name (gcx-visible g) :test #'string=)
                                                 (let ((v (gensym "OUTER")))
                                                   (push `(,v ,(%sym g name)) saved)
                                                   v))
                                                (t ''%unset))))
                          into acc
                        finally (return acc)))
           (target-outer (remove "loop" outer :key #'car :test #'string=))
           ;; A recursive level may run into a capture emitter: GF events.
           (level (if recursive
                      (%gcx-copy g :emitter em :proto nil :rec (cons fn depth))
                      g))
           (inner (%gcx-copy level :brk brk :cont cont))
           (run (lambda (iterable-form depth-form)
                  `(block ,brk
                     (unless (%run-for ,ctx ,iterable-form ,depth-form
                                       ,(and filter
                                             `(lambda (,item)
                                                ,(%gen-scope (%for-bindings targets item nil) '()
                                                             (lambda (g) (list (%gen-expr filter g)))
                                                             level :for-outer target-outer)))
                                       (lambda (,item ,lo)
                                         (block ,cont
                                           ,(%gen-frame (%for-bindings targets item lo) body inner
                                                        :for-outer outer))
                                         nil))
                       ,(%gen-frame '() else level))
                     nil)))
           (code (if recursive
                     `(labels ((,fn (,iterable ,depth ,em)
                                 (declare (ignorable ,depth))
                                 ,(funcall run iterable depth)))
                        (,fn ,(%gen-expr iter g) 1 ,(gcx-emitter g)))
                     (funcall run (%gen-expr iter g) 1))))
      (if saved
          `(let ,(reverse saved)
             (declare (ignorable ,@(mapcar #'first saved)))
             ,code)
          code))))

(defun %gen-call (a g emitter &optional macro)
  "A macro call (:call, or the call inside :call-expr) rendering to the
variable EMITTER. 0.5.0: NAME an expression: its value is called
(%CALL-MACRO-VALUE), or MACRO, a variable holding it already checked."
  (destructuring-bind (name args &key caller caller-params) a
    (let ((fn (and (stringp name) (cdr (assoc name (gcx-macros g) :test #'string=)))))
      (multiple-value-bind (positional keywords) (%split-call-args args)
        (let ((pos `(list ,@(mapcar (lambda (e) (%gen-expr e g)) positional)))
              (kws `(list ,@(loop for (n e) in keywords
                                  collect `(cons ',n ,(%gen-expr e g))))))
          (cond ((consp name)
                 (let ((caller-form (and caller (%gen-caller caller caller-params g))))
                   (if macro
                       `(%invoke-macro ,macro ,emitter ,pos ,kws ,caller-form)
                       `(%call-macro-value ,(%gen-expr name g) ,emitter ,pos ,kws
                                           ,caller-form))))
                (fn `(,fn ,emitter ,pos ,kws
                      ,(and caller (%gen-caller caller caller-params g))))
                ((string= name "caller") `(%call-caller ,(gcx-caller g) ,emitter ,pos ,kws))
                (t `(%no-macro ,name))))))))

(defun %gen-caller (ops params g)
  "The caller function (emitter positional keywords): a frame at the call
site (it closes over the site's variables)."
  (let ((e (gensym "EMITTER")) (pos (gensym "POSITIONAL")) (kws (gensym "KEYWORDS")))
    `(lambda (,e ,pos ,kws)
       (declare (ignorable ,e ,pos ,kws))
       ,(%gen-frame (%param-bindings params pos kws) ops (%gcx-copy g :emitter e :proto nil
                                                                   :brk nil :cont nil)))))

(defun %gen-macro (m g)
  "A LABELS clause (emitter positional keywords caller) for the macro M. G
sees the top-level frame only."
  (destructuring-bind (name params &rest body) m
    (let ((e (gensym "EMITTER")) (pos (gensym "POSITIONAL")) (kws (gensym "KEYWORDS"))
          (caller (gensym "CALLER")))
      `(,(cdr (assoc name (gcx-macros g) :test #'string=)) (,e ,pos ,kws ,caller)
        (declare (ignorable ,e ,pos ,kws ,caller))
        (%with-recursion ,(gcx-ctx g)
                         (lambda ()
                           ,(%gen-frame (%param-bindings params pos kws) body
                                        (%gcx-copy g :emitter e :caller caller :proto nil
                                                     :brk nil :cont nil :rec nil))))
        nil))))

(defun %gen-attrs (attrs tag g)
  (let ((acc (gensym "ACC")))
    (labels ((pushes (list)
               (mapcar #'one list))
             (one (attr)
               (multiple-value-bind (core pos) (%strip-at attr)
                 (%at-position
                  pos
                  (ecase (car core)
                    (:attr `(push (cons ',(second core)
                                        ,(%gen-attr-value (third core) tag (second core) g))
                                  ,acc))
                    (:if `(if (template-truthy-p ,(%gen-expr (second core) g))
                              (progn ,@(pushes (third core)) nil)
                              (progn ,@(pushes (fourth core)) nil))))))))
      `(let ((,acc '()))
         ,@(pushes attrs)
         (nreverse ,acc)))))

(defun %gen-attr-value (value tag name g)
  "0.8.0: a literal string as is; anything else through
EMITTER-ATTRIBUTE-VALUE with its parts."
  (if (stringp value)
      value
      `(emitter-attribute-value
        ,(gcx-emitter g) ',tag ',name
        ,(if (%attr-parts-p value)
             `(list ,@(mapcar (lambda (part)
                                (multiple-value-bind (core pos) (%strip-at part)
                                  (%at-position
                                   pos
                                   (ecase (car core)
                                     (:text `'(:text . ,(second core)))
                                     (:value `(cons :value ,(%gen-expr (second core) g)))))))
                              value))
             `(list (cons :expr ,(%gen-expr value g)))))))

(defun %gen-expr (x g)
  (cond ((or (stringp x) (realp x)) x)
        ((eq x :true) t)
        ((eq x :false) nil)
        ((eq x :none) :null)
        (t (multiple-value-bind (core pos) (%strip-at x)
             (%at-position pos (%gen-form core g))))))

(defun %gen-chain (forms deciding-if-truthy)
  "Python and / or over FORMS: the deciding operand."
  (cond ((null (rest forms)) (first forms))
        (t (let ((v (gensym "V")))
             `(let ((,v ,(first forms)))
                (if (template-truthy-p ,v)
                    ,(if deciding-if-truthy v (%gen-chain (rest forms) deciding-if-truthy))
                    ,(if deciding-if-truthy (%gen-chain (rest forms) deciding-if-truthy) v)))))))

(defun %gen-call-args (args g)
  "(values POSITIONAL-FORMS KEYWORD-FORMS), the latter a flat name/value list."
  (multiple-value-bind (positional keywords) (%split-call-args args)
    (values (mapcar (lambda (e) (%gen-expr e g)) positional)
            (loop for (n e) in keywords collect n collect (%gen-expr e g)))))

(defun %gen-var (name g &optional (default nil default-p))
  "(:var NAME [:default DEFAULT]): its variable; a name the template never
binds is a render-data lookup (the name of a bound one only under QUOTE).
DEFAULT (generated code) runs only when NAME is unbound."
  (let ((ctx (gcx-ctx g)))
    (flet ((lookup (name-form)
             (if default-p
                 (let ((v (gensym "V")) (found (gensym "FOUND")))
                   `(multiple-value-bind (,v ,found) (%lookup-found ,ctx ,name-form)
                      (if ,found ,v ,default)))
                 `(template-lookup ,ctx ,name-form))))
      (cond ((member name (gcx-visible g) :test #'string=)
             (cond ((member name (gcx-definite g) :test #'string=)
                    (%sym g name))
                   (default-p
                       (let ((v (gensym "V")))
                         `(let ((,v ,(%sym g name)))
                            (if (eq ,v '%unset) ,(lookup `',name) ,v))))
                   (t `(%resolve ,ctx ,(%sym g name) ',name))))
            ((gethash name (gcx-bound-names g)) (lookup `',name))
            (t (lookup name))))))

(defun %gen-form (core g)
  (let ((ctx (gcx-ctx g)))
    (flet ((ge (e) (%gen-expr e g)))
      (destructuring-bind (head &rest a) core
        (ecase head
          (:var (if (rest a)
                    (%gen-var (first a) g (%gen-expr (third a) g))
                    (%gen-var (first a) g)))
          (:get `(%get ,ctx ,(ge (first a)) ,(ge (second a))))
          (:slice `(%guarded-call #'%slice ,@(mapcar #'ge a)))
          (:op `(%guarded-call #',(%operator-function (first a)) *template-value-syntax*
                               ,(ge (second a)) ,(ge (third a))))
          (:neg `(%guarded-call #'template-negate *template-value-syntax* ,(ge (first a))))
          (:not `(not (template-truthy-p ,(ge (first a)))))
          (:and (if a (%gen-chain (mapcar #'ge a) nil) t))
          (:or (if a (%gen-chain (mapcar #'ge a) t) nil))
          (:cond `(if (template-truthy-p ,(ge (first a))) ,(ge (second a)) ,(ge (third a))))
          ((:filter :test)
           (let ((x (ge (second a))))
             (multiple-value-bind (positional keywords) (%gen-call-args (cddr a) g)
               `(%call-entry (render-context-environment ,ctx) ,head ,(first a) (list ,x ,@positional) (list ,@keywords)))))
          (:global
           (multiple-value-bind (positional keywords) (%gen-call-args (rest a) g)
             `(%call-entry (render-context-environment ,ctx) :global ,(first a) (list ,@positional) (list ,@keywords))))
          (:method
           (let ((object (ge (first a))))
             (multiple-value-bind (positional keywords) (%gen-call-args (cddr a) g)
               `(%call-entry (render-context-environment ,ctx) :method ,(second a) (list ,object ,@positional)
                             (list ,@keywords)))))
          (:list `(vector ,@(mapcar #'ge a)))
          (:dict `(%make-dict (list ,@(loop for (k v) in a collect (ge k) collect (ge v)))))
          ;; FORM sees only uninterned generated variables, so none of them;
          ;; TEMPLATE-VARIABLE reads the visible template variables.
          (:lisp `(let ((*template-variable-reader*
                          (%variable-reader ,ctx ',(gcx-visible g)
                                            (list ,@(mapcar (lambda (n) (%sym g n))
                                                            (gcx-visible g))))))
                    ,(first a)))
          ;; 0.2.0 (ir.lisp header: NEW EXPRESSION FORMS)
          (:capture (let ((ce (gensym "CAPTURE")))
                      `(%capture ,(gcx-emitter g)
                                 (lambda (,ce) (declare (ignorable ,ce))
                                   ,(%gen-frame '() a (%gcx-copy g :emitter ce :proto nil)))))) ; 0.2.2: keeps brk / cont
          (:call-expr (let ((name (first a)))
                        (cond ((consp name) ; 0.5.0: a callee expression
                               (let ((m (gensym "MACRO")) (ce (gensym "CAPTURE")))
                                 `(%macro-value-capture ,(ge name) ,(gcx-emitter g)
                                                        (lambda (,m ,ce)
                                                          ,(%gen-call a g ce m)))))
                              ((or (assoc name (gcx-macros g) :test #'string=)
                                   (string= name "caller"))
                               (let ((ce (gensym "CAPTURE")))
                                 `(%capture ,(gcx-emitter g)
                                            (lambda (,ce) ,(%gen-call a g ce)))))
                              (t `(%no-macro ,name)))))
          (:recurse (let ((v (gensym "ITERABLE")) (ce (gensym "CAPTURE"))
                          (rec (gcx-rec g)))
                      `(let ((,v ,(ge (first a))))
                         (%recurse ,ctx ,(gcx-emitter g)
                                   (lambda (,ce) (,(car rec) ,v (1+ ,(cdr rec)) ,ce))))))
          (:data `(render-context-data ,ctx))
          ;; 0.5.0 (ir.lisp header: 0.5.0 ADDITIONS)
          (:import (destructuring-bind (name &key with-context hide (hide-scope :all)) a
                     `(%import ,ctx ,(gcx-emitter g) ,(ge name) ,with-context
                               ,(and with-context (%gen-hidden-view hide hide-scope g))
                               ',(gcx-syntax g))))
          (:call-name (destructuring-bind (name args) a  ; 0.7.0
                        (multiple-value-bind (positional keywords) (%gen-call-args args g)
                          (let ((v (gensym "V")) (found (gensym "FOUND")))
                            `(multiple-value-bind (,v ,found)
                                 ,(if (member name (gcx-visible g) :test #'string=)
                                      `(%var-found ,ctx ',name ,(%sym g name))
                                      `(%lookup-found ,ctx ',name))
                               (%call-name ,ctx ,(gcx-emitter g) ',name ,v ,found
                                           (list ,@positional) (list ,@keywords)))))))
          (:macro (let ((fn (cdr (assoc (first a) (gcx-macros g) :test #'string=))))
                    (if fn
                        `(%make-macro-value ',(first a) #',fn)
                        `(%no-macro ',(first a))))))))))

(defun %own-block-entries (blocks hoisted)
  "0.6.0: the own block bodies of a template without :extends, the first
:block of each name: ((name core function-name new-p)…). An unscoped one
reuses its hoisted function (HOISTED); a scoped one gets a new one, unless
its body leaves it with loop control (then (:block-ref NAME) finds only
overrides)."
  (let ((seen '()) (out '()))
    (dolist (b blocks (nreverse out))
      (multiple-value-bind (name scoped body) (%block-parts (rest b))
        (unless (member name seen :test #'string=)
          (push name seen)
          (cond ((not scoped)
                 (push (list name b (cdr (assoc b hoisted :test #'equal)) nil) out))
                ((not (%loop-control-p body))
                 (push (list name b (gensym "OWN") t) out))))))))

(defun generate-code (ir emitter-class)
  "The form (lambda (ctx emitter) …) that renders IR (file header). Its
parameters, like every variable in it, are uninterned symbols. 0.5.0: run
as a module (%IMPORT), it hands its exports to the module sink. 0.6.0:
unscoped blocks, the top-level frame and (without :extends) the own block
bodies for (:block-ref …) are LABELS functions next to the macros."
  (let ((class (and emitter-class (%check-emitter ir emitter-class))))
    (multiple-value-bind (ops macros syntax) (%template-parts ir)
      (let* ((ctx (make-symbol "CTX"))
             (emitter (make-symbol "EMITTER"))
             (sink (make-symbol "SINK"))
             (view (make-symbol "VIEW"))
             (value-syntax (make-symbol "VALUE-SYNTAX"))
             (top-fn (gensym "TOP-FRAME"))
             (fns (mapcar (lambda (m) (cons (first m) (gensym "MACRO"))) macros))
             (blocks (%template-blocks ops macros))
             (hoisted (mapcar (lambda (b) (cons b (gensym "BLOCK")))
                              (remove-duplicates
                               (remove-if (lambda (b) (nth-value 1 (%block-parts (rest b)))) blocks)
                               :test #'equal :from-end t)))
             (own (and (not (and (consp ir) (eq (car ir) :template) (getf (second ir) :extends)))
                       (%own-block-entries blocks hoisted)))
             (g (make-gcx :proto (and class (%prototype class)) :macros fns
                          :ctx ctx :emitter emitter
                          :syms (make-hash-table :test 'equal)
                          :bound-names (%bound-names ir)
                          :syntax syntax :hoisted hoisted :top-fn top-fn))
             (top (%frame-set-names ops))
             (top-g (reduce (lambda (g name) (%gcx-bind g name nil)) top :initial-value g))
             (top-vars (mapcar (lambda (name) (%sym g name)) top)))
        (flet ((body-fn (fname body)
                 (let ((e (gensym "EMITTER")))
                   `(,fname (,e)
                     (declare (ignorable ,e))
                     (let ((*template-value-syntax* ,value-syntax))
                       ,(%gen-frame '() body
                                    (%gcx-copy top-g :emitter e :proto nil :brk nil
                                                     :cont nil :rec nil :caller nil)))))))
          `(lambda (,ctx ,emitter)
             (declare (ignorable ,ctx ,emitter))
             (let* ((*template-value-syntax* (%syntax-object ',syntax))
                    (,value-syntax *template-value-syntax*)
                    (,view (render-context-frame ,ctx))
                    (,sink (%take-module-sink)))
               (declare (ignorable ,value-syntax ,view))
               (let* ,(mapcar (lambda (var) `(,var '%unset)) top-vars)
                 (declare (ignorable ,@top-vars))
                 (labels (,@(mapcar (lambda (m) (%gen-macro m top-g)) macros)
                          (,top-fn () (%snapshot-frame-on ,view ',top (list ,@top-vars)))
                          ,@(loop for (b . fname) in hoisted
                              collect (body-fn fname (nth-value 2 (%block-parts (rest b)))))
                          ,@(loop for (nil b fname new) in own
                              when new
                              collect (body-fn fname (nth-value 2 (%block-parts (rest b))))))
                   (declare (ignorable ,@(mapcar (lambda (f) `(function ,(cdr f))) fns)
                                       (function ,top-fn)
                                       ,@(mapcar (lambda (h) `(function ,(cdr h))) hoisted)
                                       ,@(loop for (nil nil fname new) in own
                                               when new collect `(function ,fname))))
                   (let (,@(and own
                                `((*own-blocks*
                                   (list ,@(loop for (name nil fname) in own
                                                 collect `(cons ',name #',fname)))))))
                     ,@(%gen-ops ops top-g))
                   (when ,sink
                     (funcall ,sink
                              (%module-exports
                               (list ,@(loop for name in top
                                             for var in top-vars
                                             collect `(cons ',name ,var)))
                               (list ,@(loop for (name . fn) in fns
                                             collect `(cons ',name
                                                            (%make-macro-value ',name #',fn)))))))
                   nil)))))))))

;;; ---- The interpreter: walks the IR with the same runtime ----
;;;
;;; Frames (data.lisp) on the same contours as the generated LET*s: the
;;; template body's frame is the parent of every macro frame, a caller's
;;; frame has its call site's frame as parent, each level of a recursive
;;; :for starts from the frame at the :for.

(defun %interpreter (ir)
  "A (lambda (ctx emitter)) that interprets the validated IR. 0.3.0: the
template body's frame has CTX's frame as parent (an :include's view). 0.5.0:
run as a module (%IMPORT), it hands its exports to the module sink. 0.6.0:
without :extends, it binds its own block bodies for (:block-ref …)."
  (multiple-value-bind (ops macros syntax) (%template-parts ir)
    (let ((own (and (not (and (consp ir) (eq (car ir) :template) (getf (second ir) :extends)))
                    (mapcar (lambda (entry)
                              (cons (first entry)
                                    (nth-value 2 (%block-parts (rest (second entry))))))
                            (%own-block-entries (%template-blocks ops macros) '())))))
      (lambda (ctx emitter)
        (let* ((sink (%take-module-sink))
               (*interpreter-macros* macros)
               (*interpreter-syntax* syntax)
               (*template-value-syntax* (%syntax-object syntax))
               (top (%make-frame (render-context-frame ctx)))
               (*own-blocks* (if own
                                 (mapcar (lambda (entry)
                                           (cons (car entry)
                                                 (%interpreter-own (cdr entry) ctx top)))
                                         own)
                                 *own-blocks*)))
          (%with-context-slots (ctx (render-context-frame top)
                                    (render-context-top-frame top)
                                    (render-context-caller nil)
                                    (render-context-recurse nil))
            (%run-ops ops ctx emitter nil)
            (when sink
              (funcall sink
                       (%module-exports
                        (reverse (%frame-vars top))
                        (mapcar (lambda (m)
                                  (cons (first m) (%interpreter-macro-value (first m) ctx)))
                                macros))))))
        nil))))

(defun %interpreter-own (body ctx top)
  "0.6.0: a block body as a function of the emitter (interpreter): a frame
on TOP (the template's top-level frame), with the running template's
macros and syntax, no caller, no recursive loop."
  (let ((macros *interpreter-macros*)
        (syntax *interpreter-syntax*)
        (value-syntax *template-value-syntax*))
    (lambda (e)
      (let ((*interpreter-macros* macros)
            (*interpreter-syntax* syntax)
            (*template-value-syntax* value-syntax))
        (%with-context-slots (ctx (render-context-frame top)
                                  (render-context-top-frame top)
                                  (render-context-caller nil)
                                  (render-context-recurse nil))
          (%run-frame body ctx e nil))))))

(defun %run-ops (ops ctx emitter loop)
  (dolist (op ops) (%run-op op ctx emitter loop)))

(defun %run-op (op ctx emitter loop)
  (multiple-value-bind (core pos) (%strip-at op)
    (if pos
        (let ((*template-position* pos)) (%run-op-1 core ctx emitter loop))
        (%run-op-1 core ctx emitter loop))))

(defun %run-frame (ops ctx emitter loop)
  "OPS in a new frame inside the current one."
  (%in-frame (ctx (%make-frame (render-context-frame ctx)))
    (%run-ops ops ctx emitter loop)))

(defun %run-op-1 (core ctx emitter loop)
  "LOOP: NIL or (break-thunk . continue-thunk) of the innermost :for."
  (let ((*interpreter-loop* loop))
    (flet ((ev (e) (%eval-expr e ctx emitter)))
      (destructuring-bind (head &rest a) core
        (ecase head
          (:text (%note-text ctx (length (first a)))
           (emit-text emitter (first a)))
          (:value (let ((v (%output-value (ev (first a)))))
                    (%note-value ctx v)
                    (emit-value emitter v (getf (rest a) :as :text))))
          (:element (destructuring-bind (tag attrs &rest body) a
                      (begin-element emitter tag (%run-attrs attrs tag ctx emitter))
                      (%run-ops body ctx emitter loop)
                      (end-element emitter tag)))
          (:if (%run-ops (if (template-truthy-p (ev (first a))) (second a) (third a))
                         ctx emitter loop))
          (:for (%interpret-for a ctx emitter loop))
          (:break (funcall (car loop)))
          (:continue (funcall (cdr loop)))
          (:let (%in-frame (ctx (%make-frame (render-context-frame ctx)))
                  (loop for (name e) in (first a)
                        do (%frame-set (render-context-frame ctx) name (ev e)))
                  (%run-ops (rest a) ctx emitter loop)))
          (:call (%interpret-call a ctx emitter))
          (:block (multiple-value-bind (name scoped body) (%block-parts a)
                    (if scoped
                        (%block ctx emitter name
                                (lambda (e) (%run-frame body ctx e loop))
                                (render-context-frame ctx))
                        (let ((top (render-context-top-frame ctx)))
                          (%block ctx emitter name (%interpreter-own body ctx top) top)))))
          (:call-super (%call-super emitter ctx))
          (:block-ref (%block-ref ctx emitter (first a) (render-context-top-frame ctx)))
          (:raise (%raise (ev (first a))))
          ;; 0.2.0 (ir.lisp header)
          (:set (%frame-set (render-context-frame ctx) (first a) (ev (second a))))
          (:set-attr (template-set-attribute (ev (first a)) (second a) (ev (third a))))
          (:include (destructuring-bind (name &key ignore-missing blocks (with-context t)
                                                (inherit-blocks t) hide (hide-scope :all))
                        a
                      (%include ctx emitter (ev name)
                                (and with-context
                                     (%hide-names (render-context-frame ctx) hide hide-scope
                                                  (render-context-top-frame ctx)))
                                (%interpret-overrides blocks ctx) ignore-missing
                                *interpreter-syntax* with-context inherit-blocks)))
          (:indent (%run-ops (rest a) ctx (%line-prefix-emitter ctx emitter (ev (first a))) loop))
          (:render-source (destructuring-bind (source &key syntax) a
                            (%render-source ctx emitter (ev source)
                                            (cond ((null syntax) *interpreter-syntax*)
                                                  ((keywordp syntax) syntax)
                                                  (t (or (ev syntax) *interpreter-syntax*)))
                                            (render-context-frame ctx))))))))
  nil)

(defun %interpret-overrides (blocks ctx)
  "0.3.0: the override layer of an :include's BLOCKS (interpreter): each body
runs in a frame on the block site's frame, with this template's macros
(0.4.0: and its value syntax)."
  (when blocks
    (let ((macros *interpreter-macros*)
          (syntax *interpreter-syntax*)
          (value-syntax *template-value-syntax*)
          (top (render-context-top-frame ctx))
          (caller (render-context-caller ctx)))
      (mapcar (lambda (b)
                (let ((ops (cdr b)))
                  (cons (car b)
                        (lambda (e)
                          (let ((*interpreter-macros* macros)
                                (*interpreter-syntax* syntax)
                                (*template-value-syntax* value-syntax))
                            (%with-context-slots (ctx (render-context-top-frame top)
                                                      (render-context-caller caller)
                                                      (render-context-recurse nil))
                              (%run-frame ops ctx e nil)))))))
              blocks))))

(defun %interpret-for (a ctx emitter loop)
  (destructuring-bind ((targets iter &key filter recursive) body &key else) a
    (let ((site (render-context-frame ctx)))
      (labels ((frame (item lo)
                 (let ((f (%make-frame site)))
                   (if (stringp targets)
                       (%frame-set f targets item)
                       (loop for target in targets
                             for i from 0
                             do (%frame-set f target (%target-value item i))))
                   (when lo (%frame-set f "loop" lo))
                   ;; 0.9.0: :hide-scope :loop passes over these
                   (setf (%frame-for-names f)
                         (append (if (stringp targets) (list targets) targets) (and lo (list "loop"))))
                   f))
               (run (iterable depth em)
                 (%with-context-slots (ctx (render-context-recurse
                                            (if recursive
                                                (lambda (it ce) (run it (1+ depth) ce))
                                                (render-context-recurse ctx))))
                   (block brk
                     (unless (%run-for
                              ctx iterable depth
                              (and filter
                                   (lambda (item)
                                     (%in-frame (ctx (frame item nil))
                                       (%eval-expr filter ctx em))))
                              (lambda (item lo)
                                (block cont
                                  (%in-frame (ctx (frame item lo))
                                    (%run-ops body ctx em
                                              (cons (lambda () (return-from brk nil))
                                                    (lambda () (return-from cont nil))))))))
                       (%in-frame (ctx (%make-frame site))
                         (%run-ops else ctx em loop)))))))
        (run (%eval-expr iter ctx emitter) 1 emitter)))))

(defun %interpret-params (params positional keywords ctx emitter)
  "Bind macro or caller PARAMS in the current frame; a default sees the
earlier parameters."
  (loop for p in params
        for i from 0
        do (let ((name (if (stringp p) p (first p)))
                 (default (and (consp p) (second p))))
             (%frame-set (render-context-frame ctx) name
                         (%argument positional i keywords name
                                    (and default
                                         (lambda () (%eval-expr default ctx emitter))))))))

(defun %interpret-caller (ops params ctx)
  "The caller function (emitter positional keywords) of a call at the
current point: a frame on the call site's chain."
  (let ((site (render-context-frame ctx))
        (site-caller (render-context-caller ctx))
        (site-recurse (render-context-recurse ctx)))
    (lambda (emitter positional keywords)
      (%with-context-slots (ctx (render-context-frame (%make-frame site))
                                (render-context-caller site-caller)
                                (render-context-recurse site-recurse))
        (%interpret-params params positional keywords ctx emitter)
        ;; 0.2.2: a caller body is a loop boundary
        (%run-ops ops ctx emitter nil)))))

(defun %interpret-call (a ctx emitter &optional macro)
  "A macro call (:call, or the call inside :call-expr) rendering to EMITTER.
0.5.0: NAME an expression: its value is called (%CALL-MACRO-VALUE), or
MACRO, that value already checked."
  (destructuring-bind (name args &key caller caller-params) a
    (let ((def (and (stringp name) (assoc name *interpreter-macros* :test #'string=))))
      (if (or (consp name) def (string= name "caller"))
          (let ((callee (and (consp name) (null macro) (%eval-expr name ctx emitter))))
            (multiple-value-bind (positional keywords) (%split-call-args args)
              (let* ((positional (mapcar (lambda (e) (%eval-expr e ctx emitter)) positional))
                     (keywords (loop for (n e) in keywords
                                     collect (cons n (%eval-expr e ctx emitter))))
                     (caller-fn (and caller (or (consp name) def)
                                     (%interpret-caller caller caller-params ctx))))
                (cond (macro (%invoke-macro macro emitter positional keywords caller-fn))
                      ((consp name)
                       (%call-macro-value callee emitter positional keywords caller-fn))
                      (def (%interpret-macro def ctx (render-context-top-frame ctx)
                                             positional keywords caller-fn emitter))
                      (t (%call-caller (render-context-caller ctx) emitter
                                       positional keywords))))))
          (%no-macro name)))))

(defun %interpret-call-expr (a ctx emitter)
  "(:call-expr …) in the interpreter: the captured output of the call."
  (let ((name (first a)))
    (cond ((consp name)                 ; 0.5.0: a callee expression
           (%macro-value-capture (%eval-expr name ctx emitter) emitter
                                 (lambda (macro ce) (%interpret-call a ctx ce macro))))
          ((or (assoc name *interpreter-macros* :test #'string=)
               (string= name "caller"))
           (%capture emitter (lambda (ce) (%interpret-call a ctx ce))))
          (t (%no-macro name)))))

(defun %interpret-macro (def ctx top positional keywords caller emitter)
  "Run the macro DEF ((name params . body)) of the running template into
EMITTER: a frame on TOP (that template's top-level frame), CALLER (NIL or a
function (emitter positional keywords)), one :recursion level deeper."
  (%with-recursion
   ctx
   (lambda ()
     (%with-context-slots (ctx (render-context-frame (%make-frame top))
                               (render-context-top-frame top)
                               (render-context-caller caller)
                               (render-context-recurse nil))
       (%interpret-params (second def) positional keywords ctx emitter)
       (%run-ops (cddr def) ctx emitter nil))))
  nil)

(defun %interpreter-macro-value (name ctx)
  "0.5.0: (:macro NAME) in the interpreter: a TEMPLATE-MACRO closing over
CTX, the running template's top-level frame and macros."
  (let ((def (assoc name *interpreter-macros* :test #'string=)))
    (if def
        (let ((macros *interpreter-macros*)
              (syntax *interpreter-syntax*)
              (top (render-context-top-frame ctx)))
          (%make-macro-value name
                             (lambda (emitter positional keywords caller)
                               (let ((*interpreter-macros* macros)
                                     (*interpreter-syntax* syntax))
                                 (%interpret-macro def ctx top positional keywords
                                                   caller emitter)))))
        (%no-macro name))))

(defun %interpret-import (a ctx emitter)
  "0.5.0: (:import NAME :with-context WITH-CONTEXT) in the interpreter (0.7.0:
:hide; 0.8.0: :hide-scope)."
  (destructuring-bind (name &key with-context hide (hide-scope :all)) a
    (%import ctx emitter (%eval-expr name ctx emitter) with-context
             (%hide-names (render-context-frame ctx) hide hide-scope
                          (render-context-top-frame ctx))
             *interpreter-syntax*)))

(defun %run-attrs (attrs tag ctx emitter)
  "The attribute alist of an :element (interpreter)."
  (let ((acc '()))
    (labels ((walk (list) (dolist (attr list) (one attr)))
             (one (attr)
               (multiple-value-bind (core pos) (%strip-at attr)
                 (let ((*template-position* (or pos *template-position*)))
                   (ecase (car core)
                     (:attr (push (cons (second core)
                                        (%run-attr-value (third core) tag (second core)
                                                         ctx emitter))
                                  acc))
                     (:if (if (template-truthy-p (%eval-expr (second core) ctx emitter))
                              (walk (third core))
                              (walk (fourth core)))))))))
      (walk attrs))
    (nreverse acc)))

(defun %run-attr-value (value tag name ctx emitter)
  "0.8.0: a literal string as is; anything else through
EMITTER-ATTRIBUTE-VALUE with its parts."
  (if (stringp value)
      value
      (emitter-attribute-value
       emitter tag name
       (if (%attr-parts-p value)
           (mapcar (lambda (part)
                     (multiple-value-bind (core pos) (%strip-at part)
                       (let ((*template-position* (or pos *template-position*)))
                         (ecase (car core)
                           (:text (cons :text (second core)))
                           (:value (cons :value (%eval-expr (second core) ctx emitter)))))))
                   value)
           (list (cons :expr (%eval-expr value ctx emitter)))))))
