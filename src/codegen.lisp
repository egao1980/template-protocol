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
;;; fragments; names resolve through the registries when the form is made.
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

;;; ---- Shared runtime: scopes, limits, loops, macros (both modes) ----

(defmacro with-scope ((ctx) &body body)
  "Run BODY; afterwards the bindings of CTX are what they were before."
  (let ((c (gensym "CTX")) (old (gensym "OLD")))
    `(let* ((,c ,ctx) (,old (render-context-bindings ,c)))
       (unwind-protect (progn ,@body)
         (setf (render-context-bindings ,c) ,old)))))

(defun %bind (ctx name value)
  (push (cons name value) (render-context-bindings ctx))
  value)

(defun %limit (ctx key n)
  "Signal TEMPLATE-LIMIT-EXCEEDED when the count N is over CTX's limit KEY.
CONTINUE lifts that limit for the rest of this render."
  (let ((limit (getf (render-context-limits ctx) key)))
    (when (and limit (> n limit) (not (member key (render-context-lifted ctx))))
      (restart-case (%signal 'template-limit-exceeded :limit key :value limit)
        (continue ()
          :report "Lift this limit for the rest of this render."
          (push key (render-context-lifted ctx))))))
  nil)

(defun %count (ctx key &optional (n 1))
  "Add N to the counter KEY of CTX and check its limit (only when limited)."
  (when (getf (render-context-limits ctx) key)
    (%limit ctx key (incf (gethash key (render-context-counters ctx) 0) n)))
  nil)

(defun %note-text (ctx length)
  (%count ctx :output-size length))

(defun %note-value (ctx value)
  (when (getf (render-context-limits ctx) :output-size)
    (%count ctx :output-size (length (template-string value)))))

(defun %bind-targets (targets item bindings)
  "BINDINGS with the :for TARGETS bound to ITEM (a list of targets unpacks)."
  (if (stringp targets)
      (acons targets item bindings)
      (let ((b bindings))
        (loop for target in targets
              for i from 0
              do (setf b (acons target (values (template-get item i)) b)))
        b)))

(defun %run-for (ctx iterable targets filter body)
  "The :for loop of both modes. FILTER: NIL or a thunk evaluated with the
targets bound; BODY: a thunk. Returns true when BODY ran at least once.
Bindings never leak."
  (let ((outer (render-context-bindings ctx))
        (ran nil))
    (unwind-protect
         (let ((items (%iteration-vector iterable)))
           (when filter
             (setf items (remove-if-not
                          (lambda (item)
                            (setf (render-context-bindings ctx)
                                  (%bind-targets targets item outer))
                            (template-truthy-p (funcall filter)))
                          items)))
           (template-iterate items
                             (lambda (item loop)
                               (%count ctx :loop-iterations)
                               (setf ran t
                                     (render-context-bindings ctx)
                                     (acons "loop" loop (%bind-targets targets item outer)))
                               (funcall body))))
      (setf (render-context-bindings ctx) outer))
    ran))

(defun %invoke-macro (ctx params positional keywords caller body)
  "Call a macro. PARAMS: ((name . default-thunk-or-NIL)…); POSITIONAL: the
values; KEYWORDS: ((name . value)…); CALLER: NIL or a thunk; BODY: a thunk.
The macro sees only its parameters (and the context data); :recursion counts
the call depth."
  (let ((counters (render-context-counters ctx))
        (site (render-context-bindings ctx))
        (site-caller (render-context-caller ctx)))
    (incf (gethash :recursion counters 0))
    (unwind-protect
         (progn
           (%limit ctx :recursion (gethash :recursion counters))
           (setf (render-context-bindings ctx) '()
                 (render-context-caller ctx) (and caller (list caller site site-caller)))
           (loop for (name . default) in params
                 for i from 0
                 do (%bind ctx name
                           (let ((kw (assoc name keywords :test #'string=)))
                             (cond ((< i (length positional)) (nth i positional))
                                   (kw (cdr kw))
                                   (default (funcall default))
                                   (t (%undefined-value name))))))
           (funcall body))
      (decf (gethash :recursion counters))
      (setf (render-context-bindings ctx) site
            (render-context-caller ctx) site-caller))
    nil))

(defun %call-caller (ctx)
  "(:call \"caller\" ()) inside a macro: render the caller's ops in the
scope of the call site."
  (let ((entry (render-context-caller ctx)))
    (when entry
      (destructuring-bind (thunk site outer) entry
        (let ((here (render-context-bindings ctx)))
          (unwind-protect
               (progn (setf (render-context-bindings ctx) site
                            (render-context-caller ctx) outer)
                      (funcall thunk))
            (setf (render-context-bindings ctx) here
                  (render-context-caller ctx) entry)))))
    nil))

(defun %template-parts (ir)
  "(values OPS MACROS) of IR (a :template form or a list of ops)."
  (if (and (consp ir) (eq (car ir) :template))
      (values (cddr ir)
              (remove-duplicates (getf (second ir) :macros)
                                 :key #'first :test #'string= :from-end t))
      (values ir '())))

;;; ---- The code generator ----

(defstruct (gcx (:copier %copy-gcx))
  (proto nil)          ; the emitter class prototype, or NIL (GF calls)
  (macros '())         ; ((name . labels-function-name)…)
  (brk nil) (cont nil)) ; block names of the innermost :for

(defun %gcx-loop (g brk cont)
  (let ((new (%copy-gcx g)))
    (setf (gcx-brk new) brk (gcx-cont new) cont)
    new))

(defun %event (g event args)
  "The code of one emitter event: the class's inline code, else a GF call."
  (or (and (gcx-proto g) (emitter-inline-code (gcx-proto g) event 'emitter args))
      `(,(ecase event
           (:text 'emit-text) (:value 'emit-value)
           (:begin-element 'begin-element) (:end-element 'end-element))
        emitter ,@args)))

(defun %at-position (pos code)
  (if pos `(let ((*template-position* ',pos)) ,code) code))

(defun %gen-ops (ops g)
  (mapcar (lambda (op) (%gen-op op g)) ops))

(defun %gen-op (op g)
  (multiple-value-bind (core pos) (%strip-at op)
    (%at-position pos (%gen-op-1 core g))))

(defun %gen-op-1 (core g)
  (destructuring-bind (head &rest a) core
    (ecase head
      (:text `(progn (%note-text ctx ,(length (first a)))
                     ,(%event g :text (list (first a)))))
      (:value (let ((v (gensym "V")))
                `(let ((,v ,(%gen-expr (first a) g)))
                   (%note-value ctx ,v)
                   ,(%event g :value (list v (getf (rest a) :as :text))))))
      (:element (destructuring-bind (tag attrs &rest body) a
                  (let ((attrs-var (gensym "ATTRS")))
                    `(let ((,attrs-var ,(%gen-attrs attrs g)))
                       ,(%event g :begin-element (list `',tag attrs-var))
                       ,@(%gen-ops body g)
                       ,(%event g :end-element (list `',tag))))))
      (:if `(if (template-truthy-p ,(%gen-expr (first a) g))
                (progn ,@(%gen-ops (second a) g) nil)
                (progn ,@(%gen-ops (third a) g) nil)))
      (:for (%gen-for a g))
      (:break `(return-from ,(gcx-brk g) nil))
      (:continue `(return-from ,(gcx-cont g) nil))
      (:let `(with-scope (ctx)
               ,@(loop for (name e) in (first a)
                       collect `(%bind ctx ,name ,(%gen-expr e g)))
               ,@(%gen-ops (rest a) g)
               nil))
      (:call (%gen-call a g))
      (:block `(progn ,@(%gen-ops (rest a) g) nil))
      (:call-super nil)
      (:raise `(%raise ,(%gen-expr (first a) g)))
      ;; 0.2.0 (ir.lisp header: NEW OPS, SCOPES, COMPILE MODE)
      (:set (%not-implemented '(generate-code :set)))
      (:set-attr (%not-implemented '(generate-code :set-attr))))))

(defun %gen-for (a g)
  (destructuring-bind ((targets iter &key filter recursive) body &key else) a
    (declare (ignore recursive))
    (let* ((brk (gensym "BREAK"))
           (cont (gensym "CONTINUE"))
           (inner (%gcx-loop g brk cont)))
      `(block ,brk
         (unless (%run-for ctx ,(%gen-expr iter g) ',targets
                           ,(and filter `(lambda () ,(%gen-expr filter g)))
                           (lambda () (block ,cont ,@(%gen-ops body inner)) nil))
           ,@(%gen-ops else g))
         nil))))

(defun %gen-call (a g)
  (destructuring-bind (name args &key caller) a
    (let ((fn (cdr (assoc name (gcx-macros g) :test #'string=))))
      (cond (fn
             (multiple-value-bind (positional keywords) (%split-call-args args)
               `(,fn (list ,@(mapcar (lambda (e) (%gen-expr e g)) positional))
                     (list ,@(loop for (n e) in keywords
                                   collect `(cons ,n ,(%gen-expr e g))))
                     ,(and caller `(lambda () ,@(%gen-ops caller g) nil)))))
            ((string= name "caller") `(%call-caller ctx))
            (t `(%no-macro ,name))))))

(defun %gen-macro (m g)
  (destructuring-bind (name params &rest body) m
    (let ((args (gensym "ARGS")) (keywords (gensym "KEYWORDS")) (caller (gensym "CALLER"))
          (inner (%gcx-loop g nil nil)))
      `(,(cdr (assoc name (gcx-macros g) :test #'string=)) (,args ,keywords ,caller)
        (%invoke-macro ctx
                       (list ,@(mapcar (lambda (p)
                                         (if (stringp p)
                                             `(cons ,p nil)
                                             `(cons ,(first p)
                                                    (lambda () ,(%gen-expr (second p) inner)))))
                                       params))
                       ,args ,keywords ,caller
                       (lambda () ,@(%gen-ops body inner) nil))))))

(defun %gen-attrs (attrs g)
  (let ((acc (gensym "ACC")))
    (labels ((pushes (list)
               (mapcar #'one list))
             (one (attr)
               (multiple-value-bind (core pos) (%strip-at attr)
                 (%at-position
                  pos
                  (ecase (car core)
                    (:attr `(push (cons ',(second core) ,(%gen-attr-value (third core) g))
                                  ,acc))
                    (:if `(if (template-truthy-p ,(%gen-expr (second core) g))
                              (progn ,@(pushes (third core)) nil)
                              (progn ,@(pushes (fourth core)) nil))))))))
      `(let ((,acc '()))
         ,@(pushes attrs)
         (nreverse ,acc)))))

(defun %gen-attr-value (value g)
  (cond ((stringp value) value)
        ((%attr-parts-p value)
         (let ((s (gensym "S")))
           `(with-output-to-string (,s)
              ,@(mapcar (lambda (part)
                          (multiple-value-bind (core pos) (%strip-at part)
                            (%at-position
                             pos
                             (ecase (car core)
                               (:text `(write-string ,(second core) ,s))
                               (:value `(template-write-string ,(%gen-expr (second core) g)
                                                              ,s))))))
                        value))))
        (t `(template-string ,(%gen-expr value g)))))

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

(defun %gen-form (core g)
  (flet ((ge (e) (%gen-expr e g)))
    (destructuring-bind (head &rest a) core
      (ecase head
        (:var `(template-lookup ctx ,(first a)))
        (:get `(%get ctx ,(ge (first a)) ,(ge (second a))))
        (:slice `(%guarded-call #'%slice ,@(mapcar #'ge a)))
        (:op `(%guarded-call #',(%operator-function (first a))
                             ,(ge (second a)) ,(ge (third a))))
        (:neg `(%guarded-call #'%op-neg ,(ge (first a))))
        (:not `(not (template-truthy-p ,(ge (first a)))))
        (:and (if a (%gen-chain (mapcar #'ge a) nil) t))
        (:or (if a (%gen-chain (mapcar #'ge a) t) nil))
        (:cond `(if (template-truthy-p ,(ge (first a))) ,(ge (second a)) ,(ge (third a))))
        ((:filter :test)
         (let ((x (ge (second a))))
           (multiple-value-bind (positional keywords) (%gen-call-args (cddr a) g)
             `(%call-entry ,head ,(first a) (list ,x ,@positional) (list ,@keywords)))))
        (:global
         (multiple-value-bind (positional keywords) (%gen-call-args (rest a) g)
           `(%call-entry :global ,(first a) (list ,@positional) (list ,@keywords))))
        (:method
         (let ((object (ge (first a))))
           (multiple-value-bind (positional keywords) (%gen-call-args (cddr a) g)
             `(%call-entry :method ,(second a) (list ,object ,@positional)
                           (list ,@keywords)))))
        (:list `(vector ,@(mapcar #'ge a)))
        (:dict `(%make-dict (list ,@(loop for (k v) in a collect (ge k) collect (ge v)))))
        (:lisp (first a))
        ;; 0.2.0 (ir.lisp header: NEW EXPRESSION FORMS)
        (:capture (%not-implemented '(generate-code :capture)))
        (:call-expr (%not-implemented '(generate-code :call-expr)))
        (:recurse (%not-implemented '(generate-code :recurse)))))))

(defun generate-code (ir emitter-class)
  "The form (lambda (ctx emitter) …) that renders IR (file header)."
  (let ((class (and emitter-class (%check-emitter ir emitter-class))))
    (multiple-value-bind (ops macros) (%template-parts ir)
      (let* ((fns (mapcar (lambda (m) (cons (first m) (gensym "MACRO"))) macros))
             (g (make-gcx :proto (and class (%prototype class)) :macros fns)))
        `(lambda (ctx emitter)
           (declare (ignorable ctx emitter))
           (labels ,(mapcar (lambda (m) (%gen-macro m g)) macros)
             (declare (ignorable ,@(mapcar (lambda (f) `(function ,(cdr f))) fns)))
             ,@(%gen-ops ops g)
             nil))))))

;;; ---- The interpreter: walks the IR with the same runtime ----

(defvar *interpreter-macros* '()
  "The macros of the template the interpreter is running: ((name params . body)…).")

(defun %interpreter (ir)
  "A (lambda (ctx emitter)) that interprets the validated IR."
  (multiple-value-bind (ops macros) (%template-parts ir)
    (lambda (ctx emitter)
      (let ((*interpreter-macros* macros))
        (%run-ops ops ctx emitter nil))
      nil)))

(defun %run-ops (ops ctx emitter loop)
  (dolist (op ops) (%run-op op ctx emitter loop)))

(defun %run-op (op ctx emitter loop)
  (multiple-value-bind (core pos) (%strip-at op)
    (if pos
        (let ((*template-position* pos)) (%run-op-1 core ctx emitter loop))
        (%run-op-1 core ctx emitter loop))))

(defun %run-op-1 (core ctx emitter loop)
  "LOOP: NIL or (break-thunk . continue-thunk) of the innermost :for."
  (flet ((ev (e) (%eval-expr e ctx)))
    (destructuring-bind (head &rest a) core
      (ecase head
        (:text (%note-text ctx (length (first a)))
         (emit-text emitter (first a)))
        (:value (let ((v (ev (first a))))
                  (%note-value ctx v)
                  (emit-value emitter v (getf (rest a) :as :text))))
        (:element (destructuring-bind (tag attrs &rest body) a
                    (begin-element emitter tag (%run-attrs attrs ctx))
                    (%run-ops body ctx emitter loop)
                    (end-element emitter tag)))
        (:if (%run-ops (if (template-truthy-p (ev (first a))) (second a) (third a))
                       ctx emitter loop))
        (:for (destructuring-bind ((targets iter &key filter recursive) body &key else) a
                (declare (ignore recursive))
                (block brk
                  (unless (%run-for ctx (ev iter) targets
                                    (and filter (lambda () (ev filter)))
                                    (lambda ()
                                      (block cont
                                        (%run-ops body ctx emitter
                                                  (cons (lambda () (return-from brk nil))
                                                        (lambda () (return-from cont nil)))))))
                    (%run-ops else ctx emitter loop)))))
        (:break (funcall (car loop)))
        (:continue (funcall (cdr loop)))
        (:let (with-scope (ctx)
                (loop for (name e) in (first a) do (%bind ctx name (ev e)))
                (%run-ops (rest a) ctx emitter loop)))
        (:call (destructuring-bind (name args &key caller) a
                 (let ((def (assoc name *interpreter-macros* :test #'string=)))
                   (cond (def
                          (multiple-value-bind (positional keywords) (%split-call-args args)
                            (%invoke-macro
                             ctx
                             (mapcar (lambda (p)
                                       (if (stringp p)
                                           (cons p nil)
                                           (let ((e (second p)))
                                             (cons (first p) (lambda () (ev e))))))
                                     (second def))
                             (mapcar #'ev positional)
                             (loop for (n e) in keywords collect (cons n (ev e)))
                             (and caller (lambda () (%run-ops caller ctx emitter loop)))
                             (lambda () (%run-ops (cddr def) ctx emitter nil)))))
                         ((string= name "caller") (%call-caller ctx))
                         (t (%no-macro name))))))
        (:block (%run-ops (rest a) ctx emitter loop))
        (:call-super nil)
        (:raise (%raise (ev (first a))))
        ;; 0.2.0 (ir.lisp header)
        (:set (%not-implemented '(interpret :set)))
        (:set-attr (%not-implemented '(interpret :set-attr)))))
    nil))

(defun %run-attrs (attrs ctx)
  "The attribute alist of an :element (interpreter)."
  (let ((acc '()))
    (labels ((walk (list) (dolist (attr list) (one attr)))
             (one (attr)
               (multiple-value-bind (core pos) (%strip-at attr)
                 (let ((*template-position* (or pos *template-position*)))
                   (ecase (car core)
                     (:attr (push (cons (second core) (%run-attr-value (third core) ctx)) acc))
                     (:if (if (template-truthy-p (%eval-expr (second core) ctx))
                              (walk (third core))
                              (walk (fourth core)))))))))
      (walk attrs))
    (nreverse acc)))

(defun %run-attr-value (value ctx)
  (cond ((stringp value) value)
        ((%attr-parts-p value)
         (with-output-to-string (s)
           (dolist (part value)
             (let ((core (%strip-at part)))
               (ecase (car core)
                 (:text (write-string (second core) s))
                 (:value (template-write-string (%eval-expr (second core) ctx) s)))))))
        (t (template-string (%eval-expr value ctx)))))
