(in-package #:template-protocol)

;;; The IR (brief: "The IR"). Normative for T0.
;;;
;;; Plain lists with keyword heads, compared with EQUAL. Names from templates
;;; are strings and are never interned.
;;;
;;; TEMPLATE  (:template HEADER . BODY), HEADER a plist with the keys
;;;           :params (strings) :extends (string) :macros (MACRO...)
;;;           :syntax (keyword) :source (anything); unknown keys are a
;;;           syntax error. BODY is a list of ops.
;;; MACRO     (NAME (PARAM...) . BODY), NAME a string, PARAM a string or
;;;           (STRING DEFAULT-EXPR).
;;;
;;; POSITIONS. Any op or expression form may end with (:at LINE COLUMN),
;;; LINE and COLUMN positive integers. It is not an argument: validators
;;; and the generator read it and otherwise ignore it. A condition about a
;;; form carries the position of that form, or of the nearest enclosing
;;; form that has one.
;;;
;;; CONTENT OPS
;;;   (:text STRING)
;;;   (:value EXPR [:as POSITION])   POSITION :text (default) :attr :raw
;;;   (:element TAG (ATTR...) . BODY) TAG a keyword or a string; each ATTR is
;;;                                  an :attr op, or an :if op whose branches
;;;                                  hold only :attr ops
;;;   (:attr NAME VALUE)             NAME a keyword or string; VALUE a string,
;;;                                  an expression, or a list of :text /
;;;                                  :value ops (its parts). Only inside an
;;;                                  :element's attribute list.
;;; CONTROL OPS
;;;   (:if TEST THEN [ELSE])         THEN, ELSE lists of ops
;;;   (:for (TARGETS ITER &key filter recursive) BODY &key else)
;;;                                  TARGETS a string or a list of strings;
;;;                                  BODY and :else lists of ops
;;;   (:break) (:continue)           only inside a :for body (not inside a
;;;                                  macro defined elsewhere)
;;;   (:let ((NAME EXPR)...) . BODY)
;;;   (:call NAME (ARG...) &key caller) NAME a string; ARG an expression or
;;;                                  (:kw "name" EXPR); :caller a list of ops.
;;;                                  Inside a macro body (:call "caller" ())
;;;                                  renders the caller.
;;;   (:block NAME . BODY)           NAME a string
;;;   (:call-super)                  only inside a :block
;;;   (:raise EXPR)
;;;
;;; EXPRESSIONS
;;;   a string, a real number, :true, :false, :none
;;;   (:var NAME) (:get OBJ KEY) (:slice OBJ START END STEP)
;;;   (:op OPERATOR A B)  OPERATOR one of the strings
;;;        "+" "-" "*" "/" "//" "%" "**" "~" "==" "!=" "<" "<=" ">" ">=" "in"
;;;   (:neg X) (:not X) (:and X...) (:or X...) (:cond TEST A B)
;;;   (:filter NAME X . ARGS) (:test NAME X . ARGS) (:method OBJ NAME . ARGS)
;;;   (:global NAME . ARGS)   ARGS expressions or (:kw "name" EXPR)
;;;   (:list X...) (:dict (K V)...)
;;;   (:lisp FORM)            any Lisp form; only the :trusted profile allows it
;;;   NAME is always a string. START END STEP are expressions (:none = absent).
;;;
;;; VALIDATION (two steps, both before any code is generated):
;;;   VALIDATE-IR: shape. A list headed by a keyword that is not an op (in op
;;;     position) or not an expression form (in expression position), a
;;;     filter / test / global name not registered, or a method name not
;;;     registered for any type: TEMPLATE-FORBIDDEN-ERROR (kind :op for ops and
;;;     expression forms; :filter, :test, :global, :method for names). A known op or form
;;;     with the wrong shape (missing or extra arguments, a symbol where a
;;;     name string goes, a bad :as position, an unknown operator string, a
;;;     keyword literal other than :true :false :none, :break outside :for,
;;;     a non-list body): TEMPLATE-SYNTAX-ERROR.
;;;   VALIDATE-TEMPLATE: VALIDATE-IR, then the profile
;;;     (TEMPLATE-PROFILE-PERMITS-P) is asked once per op and expression form
;;;     (kind :op, name the op's keyword name downcased, e.g. "for", "lisp",
;;;     "var") and once per filter, test, method and global (with SAFE the
;;;     registry entry's :safe flag). A refusal: TEMPLATE-FORBIDDEN-ERROR with
;;;     the profile designator as given, the refused form (for a registry
;;;     name, the whole (:filter …) / (:test …) / (:method …) / (:global …)
;;;     form) and its kind.
;;;   Both establish USE-VALUE around each signal: the refused form is
;;;   replaced by the restart's value, which is validated in its place, and
;;;   the function returns the IR with the replacement (a fresh list; the
;;;   input is never modified). Without a replacement they return IR itself.


;;; ---- Dynamic state shared by the validator, generated code and the
;;; interpreter: the template name and the nearest enclosing position. ----

(defvar *template-name* nil
  "The name of the template being compiled or rendered (for conditions).")

(defvar *template-position* nil
  "(LINE COLUMN) of the nearest enclosing (:at …), or NIL.")

(defun %signal (type &rest initargs)
  "ERROR of TYPE with INITARGS; :name, :line and :column come from
*TEMPLATE-NAME* and *TEMPLATE-POSITION* unless INITARGS give them."
  (apply #'error type
         (append initargs
                 (list :name *template-name*
                       :line (first *template-position*)
                       :column (second *template-position*)))))

(defun %proper-list-p (x)
  (handler-case (list-length x) (type-error () nil)))

(defparameter +ops+
  '(:text :value :element :attr :if :for :break :continue :let :call :block
    :call-super :raise)
  "Op heads. :attr is an op only inside an :element's attribute list.")

(defparameter +expression-forms+
  '(:var :get :slice :op :neg :not :and :or :cond :filter :test :method :global
    :list :dict :lisp)
  "Expression form heads.")

(defparameter +operators+
  '("+" "-" "*" "/" "//" "%" "**" "~" "==" "!=" "<" "<=" ">" ">=" "in"))

(defun %position-form-p (x)
  (and (consp x) (eq (car x) :at)))

(defun %strip-at (form)
  "(values CORE POSITION) without checking the position."
  (let ((last (car (last form))))
    (if (and (consp form) (cdr form) (%position-form-p last))
        (values (butlast form) (rest last))
        (values form nil))))

;;; ---- Validator ----

(defstruct (vcx (:copier %copy-vcx))
  (in-for nil) (in-block nil)
  (check nil)          ; ask the profile?
  (profile nil)        ; the resolved profile (NIL: unknown designator, refuse)
  (designator nil))    ; the designator as given, for conditions

(defun %vcx-with (cx &rest changes &key (in-for nil in-for-p) (in-block nil in-block-p))
  (declare (ignore changes))
  (let ((new (%copy-vcx cx)))
    (when in-for-p (setf (vcx-in-for new) in-for))
    (when in-block-p (setf (vcx-in-block new) in-block))
    new))

(defun %refuse (type &rest initargs)
  "Signal TYPE; its USE-VALUE replaces the form under the innermost
%VALIDATING with the restart's value, validated again in its place."
  (restart-case (apply #'%signal type initargs)
    (use-value (new)
      :report "Use another form in its place."
      :interactive (lambda ()
                     (format *query-io* "Replacement IR: ")
                     (force-output *query-io*)
                     (list (read *query-io*)))
      (throw '%replace (list new)))))

(defun %syntax (control &rest args)
  (%refuse 'template-syntax-error :message (apply #'format nil control args)))

(defmacro %validating ((var form) &body body)
  "Run BODY with VAR bound to FORM; a USE-VALUE replacement re-runs BODY with
VAR bound to the replacement."
  (let ((r (gensym "R")))
    `(let ((,var ,form))
       (loop (let ((,r (catch '%replace (return (progn ,@body)))))
               (setf ,var (first ,r)))))))

(defun %split-at (form)
  "(values CORE POSITION). A trailing (:at LINE COLUMN) needs positive integers."
  (multiple-value-bind (core pos) (%strip-at form)
    (when pos
      (unless (and (%proper-list-p pos) (= (length pos) 2)
                   (typep (first pos) '(integer 1)) (typep (second pos) '(integer 1)))
        (%syntax "a position is (:at LINE COLUMN), positive integers: ~S"
                 (car (last form)))))
    (values core pos)))

(defun %rebuild (head args pos)
  (append (list head) args (and pos (list (list* :at pos)))))

(defun %arity (args min max what)
  (let ((n (length args)))
    (unless (and (>= n min) (or (null max) (<= n max)))
      (%syntax "~A: wrong number of arguments (~D): ~S" what n args))))

(defun %need-string (x what)
  (unless (stringp x)
    (%syntax "~A must be a string, got ~S" what x))
  x)

(defun %plist-check (plist keys what)
  (unless (and (%proper-list-p plist) (evenp (length plist)))
    (%syntax "~A: options must be a plist, got ~S" what plist))
  (loop for (k nil) on plist by #'cddr
        unless (member k keys)
          do (%syntax "~A: unknown option ~S" what k)))

(defun %ask (cx kind name form errkind &optional safe)
  "Ask the profile (validate-template's pass only)."
  (when (vcx-check cx)
    (let ((profile (vcx-profile cx)))
      (unless (and profile (template-profile-permits-p profile kind name :safe safe))
        (%refuse 'template-forbidden-error :kind errkind :form form
                                           :profile (vcx-designator cx))))))

(defun %head-name (head)
  (string-downcase (symbol-name head)))

(defun %v-ops (ops cx)
  (%validating (ops ops)
    (unless (%proper-list-p ops)
      (%syntax "a body must be a list of ops, got ~S" ops))
    (mapcar (lambda (op) (%v-op op cx)) ops)))

(defun %v-op (op cx)
  (%validating (op op)
    (unless (and (consp op) (%proper-list-p op) (keywordp (car op)))
      (%syntax "an op must be a list headed by a keyword, got ~S" op))
    (multiple-value-bind (core pos) (%split-at op)
      (let ((*template-position* (or pos *template-position*))
            (head (car core))
            (args (cdr core)))
        (unless (member head +ops+)
          (%refuse 'template-forbidden-error :kind :op :form op
                                             :profile (vcx-designator cx)))
        (%ask cx "op" (%head-name head) op :op)
        (%rebuild head (%v-op-args head args cx) pos)))))

(defun %v-op-args (head args cx)
  (ecase head
    (:text (%arity args 1 1 ":text")
     (%need-string (first args) "the text of :text")
     args)
    (:value (%arity args 1 nil ":value")
     (%plist-check (rest args) '(:as) ":value")
     (let ((as (getf (rest args) :as :text)))
       (unless (member as '(:text :attr :raw))
         (%syntax ":value :as must be :text, :attr or :raw, got ~S" as)))
     (cons (%v-expr (first args) cx) (rest args)))
    (:element (%arity args 2 nil ":element")
     (destructuring-bind (tag attrs &rest body) args
       (unless (or (keywordp tag) (stringp tag))
         (%syntax ":element tag must be a keyword or a string, got ~S" tag))
       (list* tag (%v-attrs attrs cx) (%v-ops body cx))))
    (:attr (%syntax ":attr is allowed only in an :element's attribute list"))
    (:if (%arity args 2 3 ":if")
     (list* (%v-expr (first args) cx)
            (mapcar (lambda (branch) (%v-ops branch cx)) (rest args))))
    (:for (%arity args 2 nil ":for")
     (destructuring-bind (spec body &rest options) args
       (%plist-check options '(:else) ":for")
       (unless (and (%proper-list-p spec) (>= (length spec) 2))
         (%syntax ":for needs (TARGETS ITER &key filter recursive), got ~S" spec))
       (destructuring-bind (targets iter &rest spec-options) spec
         (%plist-check spec-options '(:filter :recursive) ":for")
         (unless (or (stringp targets)
                     (and (consp targets) (%proper-list-p targets)
                          (every #'stringp targets)))
           (%syntax ":for targets must be a string or a list of strings, got ~S" targets))
         (let ((new-spec (list* targets (%v-expr iter cx)
                                (loop for (k v) on spec-options by #'cddr
                                      collect k
                                      collect (if (eq k :filter) (%v-expr v cx) v))))
               (new-body (%v-ops body (%vcx-with cx :in-for t))))
           (list* new-spec new-body
                  (loop for (k v) on options by #'cddr
                        collect k collect (%v-ops v cx)))))))
    ((:break :continue) (%arity args 0 0 (%head-name head))
     (unless (vcx-in-for cx)
       (%syntax "(~S) is allowed only inside a :for body" head))
     args)
    (:let (%arity args 1 nil ":let")
     (destructuring-bind (bindings &rest body) args
       (unless (%proper-list-p bindings)
         (%syntax ":let bindings must be a list, got ~S" bindings))
       (cons (mapcar (lambda (b)
                       (unless (and (consp b) (%proper-list-p b) (= (length b) 2)
                                    (stringp (first b)))
                         (%syntax "a :let binding is (NAME EXPR), NAME a string, got ~S" b))
                       (list (first b) (%v-expr (second b) cx)))
                     bindings)
             (%v-ops body cx))))
    (:call (%arity args 2 nil ":call")
     (destructuring-bind (name call-args &rest options) args
       (%need-string name "a :call name")
       (%plist-check options '(:caller) ":call")
       (unless (%proper-list-p call-args)
         (%syntax ":call arguments must be a list, got ~S" call-args))
       (list* name (%v-call-args call-args cx)
              (loop for (k v) on options by #'cddr
                    collect k collect (%v-ops v cx)))))
    (:block (%arity args 1 nil ":block")
     (%need-string (first args) "a :block name")
     (cons (first args) (%v-ops (rest args) (%vcx-with cx :in-block t))))
    (:call-super (%arity args 0 0 ":call-super")
     (unless (vcx-in-block cx)
       (%syntax "(:call-super) is allowed only inside a :block"))
     args)
    (:raise (%arity args 1 1 ":raise")
     (list (%v-expr (first args) cx)))))

(defun %v-attrs (attrs cx)
  (%validating (attrs attrs)
    (unless (%proper-list-p attrs)
      (%syntax "an :element attribute list must be a list, got ~S" attrs))
    (mapcar (lambda (a) (%v-attr a cx)) attrs)))

(defun %v-attr (attr cx)
  (%validating (attr attr)
    (unless (and (consp attr) (%proper-list-p attr) (keywordp (car attr)))
      (%syntax "an attribute is an :attr or :if op, got ~S" attr))
    (multiple-value-bind (core pos) (%split-at attr)
      (let ((*template-position* (or pos *template-position*))
            (head (car core))
            (args (cdr core)))
        (unless (member head '(:attr :if))
          (%refuse 'template-forbidden-error :kind :op :form attr
                                             :profile (vcx-designator cx)))
        (%ask cx "op" (%head-name head) attr :op)
        (%rebuild head
                  (ecase head
                    (:attr (%arity args 2 2 ":attr")
                     (destructuring-bind (name value) args
                       (unless (or (keywordp name) (stringp name))
                         (%syntax ":attr name must be a keyword or a string, got ~S" name))
                       (list name (%v-attr-value value cx))))
                    (:if (%arity args 2 3 ":if (attributes)")
                     (list* (%v-expr (first args) cx)
                            (mapcar (lambda (branch) (%v-attrs branch cx)) (rest args)))))
                  pos)))))

(defun %attr-parts-p (value)
  "Is VALUE (an :attr value) a list of :text / :value parts?"
  (or (null value) (and (consp value) (consp (first value)))))

(defun %v-attr-value (value cx)
  (if (%attr-parts-p value)
      (%validating (value value)
        (unless (%proper-list-p value)
          (%syntax "attribute parts must be a list, got ~S" value))
        (mapcar (lambda (part)
                  (unless (and (consp part) (member (car part) '(:text :value)))
                    (%syntax "an attribute part is a :text or :value op, got ~S" part))
                  (%v-op part cx))
                value))
      (%v-expr value cx)))

(defun %v-call-args (args cx)
  (mapcar (lambda (a)
            (if (and (consp a) (eq (car a) :kw))
                (%validating (a a)
                  (unless (and (%proper-list-p a) (= (length a) 3) (stringp (second a)))
                    (%syntax "a keyword argument is (:kw NAME EXPR), NAME a string, got ~S" a))
                  (list :kw (second a) (%v-expr (third a) cx)))
                (%v-expr a cx)))
          args))

(defun %v-expr (x cx)
  (%validating (x x)
    (cond ((or (stringp x) (realp x) (member x '(:true :false :none)))
           x)
          ((not (and (consp x) (%proper-list-p x) (keywordp (car x))))
           (%syntax "not an expression: ~S" x))
          (t
           (multiple-value-bind (core pos) (%split-at x)
             (let ((*template-position* (or pos *template-position*))
                   (head (car core))
                   (args (cdr core)))
               (cond ((eq head :kw)
                      (%syntax "(:kw …) is allowed only as a call argument: ~S" x))
                     ((not (member head +expression-forms+))
                      (%refuse 'template-forbidden-error :kind :op :form x
                                                         :profile (vcx-designator cx))))
               (%ask cx "op" (%head-name head) x :op)
               (%rebuild head (%v-expr-args head args x cx) pos)))))))

(defun %v-entry (cx kind errkind name form)
  "Check that the registry NAME exists, then ask the profile."
  (multiple-value-bind (fn safe)
      (ecase errkind
        (:filter (find-template-filter name))
        (:test (find-template-test name))
        (:global (find-template-global name))
        (:method (find-template-method :any name)))
    (unless fn
      (%refuse 'template-forbidden-error :kind errkind :form form
                                         :profile (vcx-designator cx)))
    (%ask cx kind name form errkind safe)))

(defun %v-expr-args (head args form cx)
  (flet ((exprs (list) (mapcar (lambda (e) (%v-expr e cx)) list)))
    (ecase head
      (:var (%arity args 1 1 ":var")
       (%need-string (first args) "a :var name")
       args)
      (:get (%arity args 2 2 ":get") (exprs args))
      (:slice (%arity args 4 4 ":slice") (exprs args))
      (:op (%arity args 3 3 ":op")
       (unless (and (stringp (first args))
                    (member (first args) +operators+ :test #'string=))
         (%syntax "unknown operator ~S" (first args)))
       (cons (first args) (exprs (rest args))))
      ((:neg :not) (%arity args 1 1 (%head-name head)) (exprs args))
      ((:and :or :list) (exprs args))
      (:cond (%arity args 3 3 ":cond") (exprs args))
      (:dict (mapcar (lambda (pair)
                       (unless (and (consp pair) (%proper-list-p pair) (= (length pair) 2))
                         (%syntax "a :dict entry is (KEY VALUE), got ~S" pair))
                       (exprs pair))
                     args))
      ((:filter :test)
       (%arity args 2 nil (%head-name head))
       (%need-string (first args) (format nil "a ~(~A~) name" head))
       (%v-entry cx (%head-name head) head (first args) form)
       (list* (first args) (%v-expr (second args) cx) (%v-call-args (cddr args) cx)))
      (:global
       (%arity args 1 nil ":global")
       (%need-string (first args) "a :global name")
       (%v-entry cx "global" :global (first args) form)
       (cons (first args) (%v-call-args (rest args) cx)))
      (:method
       (%arity args 2 nil ":method")
       (%need-string (second args) "a :method name")
       (%v-entry cx "method" :method (second args) form)
       (list* (%v-expr (first args) cx) (second args) (%v-call-args (cddr args) cx)))
      (:lisp (%arity args 1 1 ":lisp") args))))

(defun %v-params (params what cx)
  (unless (%proper-list-p params)
    (%syntax "~A must be a list, got ~S" what params))
  (mapcar (lambda (p)
            (cond ((stringp p) p)
                  ((and (consp p) (%proper-list-p p) (= (length p) 2) (stringp (first p)))
                   (list (first p) (%v-expr (second p) cx)))
                  (t (%syntax "a parameter is NAME or (NAME DEFAULT), NAME a string, got ~S" p))))
          params))

(defun %v-macro (m cx)
  (%validating (m m)
    (unless (and (consp m) (%proper-list-p m) (>= (length m) 2))
      (%syntax "a macro is (NAME (PARAM...) . BODY), got ~S" m))
    (destructuring-bind (name params &rest body) m
      (%need-string name "a macro name")
      (let ((mcx (%vcx-with cx :in-for nil :in-block nil)))
        (list* name (%v-params params "macro parameters" mcx) (%v-ops body mcx))))))

(defun %v-template (ir cx)
  (unless (>= (length ir) 2)
    (%syntax "a template is (:template HEADER . BODY), got ~S" ir))
  (destructuring-bind (header &rest body) (rest ir)
    (%plist-check header '(:params :extends :macros :syntax :source) ":template header")
    (let ((new-header
            (loop for (k v) on header by #'cddr
                  collect k
                  collect (ecase k
                            (:params (%v-params v ":params" cx))
                            (:extends (%need-string v ":extends"))
                            (:macros
                             (unless (%proper-list-p v)
                               (%syntax ":macros must be a list, got ~S" v))
                             (mapcar (lambda (m) (%v-macro m cx)) v))
                            (:syntax (unless (keywordp v)
                                       (%syntax ":syntax must be a keyword, got ~S" v))
                             v)
                            (:source v)))))
      (list* :template new-header (%v-ops body cx)))))

(defun %validate (ir cx)
  (let ((*template-position* nil))
    (%validating (ir ir)
      (cond ((and (consp ir) (eq (car ir) :template) (%proper-list-p ir))
             (%v-template ir cx))
            (t (%v-ops ir cx))))))

(defun validate-ir (ir)
  "Check the shape of IR (a :template form or a list of ops), see the file
header. Return the IR (with USE-VALUE replacements). Signals
TEMPLATE-SYNTAX-ERROR or TEMPLATE-FORBIDDEN-ERROR."
  (let ((new (%validate ir (make-vcx))))
    (if (equal new ir) ir new)))

(defun validate-template (ir &key (profile :untrusted))
  "VALIDATE-IR, then check every op, expression form, filter, test, method
and global of IR against PROFILE (a profile designator, see profiles.lisp).
Return the IR. Signals TEMPLATE-FORBIDDEN-ERROR with the source position."
  (let* ((shaped (validate-ir ir))
         (new (%validate shaped (make-vcx :check t
                                          :profile (find-template-profile profile)
                                          :designator profile))))
    (if (equal new ir) ir new)))

(defun %expression-validate (expression profile)
  "Shape and PROFILE check of one expression; the expression (maybe replaced)."
  (let* ((*template-position* nil)
         (shaped (%v-expr expression (make-vcx))))
    (%v-expr shaped (make-vcx :check t :profile (find-template-profile profile)
                              :designator profile))))

;;; ---- Walking the op tree (no checks; IR already validated or lenient) ----

(defun %map-ops (fn ir)
  "Call FN on every op of IR (a :template form or a list of ops): body,
macros, :if / :for branches, :let / :block / :element bodies, :caller."
  (labels ((ops (list)
             (when (%proper-list-p list)
               (dolist (op list) (one op))))
           (one (op)
             (when (and (consp op) (keywordp (car op)) (%proper-list-p op))
               (let ((core (%strip-at op)))
                 (funcall fn core)
                 (case (car core)
                   (:element (ops (cdddr core)))
                   (:if (ops (third core)) (ops (fourth core)))
                   (:for (ops (third core))
                    (when (%proper-list-p (cdddr core))
                      (ops (getf (cdddr core) :else))))
                   ((:let :block) (ops (cddr core)))
                   (:call (when (%proper-list-p (cdddr core))
                            (ops (getf (cdddr core) :caller)))))))))
    (cond ((and (consp ir) (eq (car ir) :template) (%proper-list-p ir))
           (let ((header (second ir)))
             (when (and (%proper-list-p header) (evenp (length header)))
               (dolist (m (getf header :macros))
                 (when (consp m) (ops (cddr m))))))
           (ops (cddr ir)))
          (t (ops ir)))))

(defun template-text-only-p (ir)
  "True when IR (a :template form or a list of ops) has no :element op
anywhere (body, macros, blocks, :if / :for branches) and at least one :text or
:value op: the output of a plain-text front end. Builder emitters refuse it."
  (let ((element nil) (text nil))
    (%map-ops (lambda (op)
                (case (car op)
                  (:element (setf element t))
                  ((:text :value) (setf text t))))
              ir)
    (and text (not element))))

(defun %has-element-p (ir)
  (%map-ops (lambda (op) (when (eq (car op) :element) (return-from %has-element-p t)))
            ir)
  nil)
