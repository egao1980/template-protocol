(in-package #:template-protocol)

;;; Conditions (brief: "Conditions and restarts"). Given, complete.
;;;
;;; Every protocol condition is a TEMPLATE-ERROR. NAME is the template's name
;;; (a string, a symbol for DEFTEMPLATE, or NIL), LINE and COLUMN the source
;;; position of the offending node (from its (:at line column), or NIL).
;;;
;;; Restarts (CLHS names, established by the signaller):
;;;   TEMPLATE-FORBIDDEN-ERROR      USE-VALUE ir      the refused op or
;;;                                 expression is replaced by IR, which is
;;;                                 validated again
;;;   TEMPLATE-UNSUPPORTED-EMITTER  USE-VALUE emitter another emitter
;;;                                 designator (keyword, class name, class)
;;;   TEMPLATE-BACKEND-MISSING      USE-VALUE x       the parser / emitter to use
;;;   TEMPLATE-UNDEFINED-ERROR      USE-VALUE value   the value of the name (or
;;;                                 of the access, 0.2.0)
;;;                                 CONTINUE          treat it as undefined
;;;   TEMPLATE-RENDER-ERROR         USE-VALUE value   the value of the failing
;;;                                 expression; CONTINUE skips the failing op
;;;                                 (0.2.0: also a :set-attr on a value that
;;;                                 is not a namespace)
;;;   TEMPLATE-LIMIT-EXCEEDED       CONTINUE          lift that limit for the
;;;                                 rest of this render
;;;   TEMPLATE-NOT-FOUND            USE-VALUE source  the template source

(define-condition template-error (error)
  ((name :initarg :name :initform nil :reader template-error-name)
   (line :initarg :line :initform nil :reader template-error-line)
   (column :initarg :column :initform nil :reader template-error-column))
  (:documentation "Base of every template-protocol error.")
  (:report (lambda (c s)
             (format s "Template error~@[ in ~A~]~@[ at line ~D~]~@[, column ~D~]"
                     (template-error-name c) (template-error-line c)
                     (template-error-column c)))))

(defun %where (c)
  (format nil "~@[ in ~A~]~@[ at line ~D~]~@[, column ~D~]"
          (template-error-name c) (template-error-line c) (template-error-column c)))

(define-condition template-syntax-error (template-error)
  ((message :initarg :message :initform nil :reader template-error-message))
  (:documentation "A front end cannot parse the source, or the IR is malformed
(a known op or expression form with the wrong shape).")
  (:report (lambda (c s)
             (format s "Template syntax error~A~@[: ~A~]" (%where c)
                     (template-error-message c)))))

(define-condition template-forbidden-error (template-error)
  ((kind :initarg :kind :reader template-error-kind
         :documentation ":op (ops and expression forms), :filter, :test, :method or :global")
   (form :initarg :form :reader template-error-form
         :documentation "The refused op or expression form.")
   (profile :initarg :profile :initform nil :reader template-error-profile))
  (:documentation "The trust profile refuses an op, expression, filter, test,
method or global, or the name is unknown.")
  (:report (lambda (c s)
             (format s "Template~A: ~(~A~) ~S is not allowed~@[ by profile ~S~]"
                     (%where c) (template-error-kind c) (template-error-form c)
                     (template-error-profile c)))))

(define-condition template-unsupported-emitter (template-error)
  ((emitter :initarg :emitter :reader template-error-emitter)
   (reason :initarg :reason :reader template-error-reason
           :documentation ":text-only (text-only IR to a builder) or :elements
(element IR to an emitter without element events)"))
  (:documentation "The emitter cannot take this IR.")
  (:report (lambda (c s)
             (format s "Template~A: emitter ~S cannot render this template (~(~A~))~
                        ~:[~; — text-only IR needs element events: parse it with the ~
                        HTML-aware mode :jinja-html~]"
                     (%where c) (template-error-emitter c) (template-error-reason c)
                     (eq (template-error-reason c) :text-only)))))

(define-condition template-backend-missing (template-error)
  ((role :initarg :role :reader template-error-role :documentation ":syntax or :emitter")
   (key :initarg :key :reader template-error-key))
  (:documentation "No parser or emitter is registered under that key.")
  (:report (lambda (c s)
             (format s "No template ~(~A~) registered as ~S"
                     (template-error-role c) (template-error-key c)))))

(define-condition template-profile-unavailable (template-error)
  ((profile :initarg :profile :reader template-error-profile))
  (:documentation "A policy profile was asked a question but no logic
backend is available: LOGIC-PROTOCOL:*LOGIC-BACKEND* and
*TEMPLATE-POLICY-BACKEND* are both NIL.")
  (:report (lambda (c s)
             (format s "Template profile ~S needs a logic backend: load ~
template-protocol/policy or bind logic-protocol:*logic-backend*"
                     (template-error-profile c)))))

(define-condition template-undefined-error (template-error)
  ((variable :initarg :variable :reader template-error-variable
             :documentation "The missing name; for an access into an undefined
value (0.2.0), the name that undefined value stands for.")
   (key :initarg :key :initform nil :reader template-error-key
        :documentation "0.2.0: the key of a (:get OBJ KEY) whose OBJ is undefined
(:shallow and :strict modes); NIL otherwise.")
   (message :initarg :message :initform nil :reader template-error-message
            :documentation "0.7.0: NIL, or a message in place of the default
one (a (:call-super) with no parent block: \"there is no parent block
called 'b'.\")."))
  (:documentation "A name is missing (:strict mode), or (:get …) reaches into an
undefined value (:shallow and :strict modes, data.lisp).")
  (:report (lambda (c s)
             (if (template-error-message c)
                 (format s "Template~A: ~A" (%where c) (template-error-message c))
                 (format s "Template~A: ~S is undefined~@[ (getting ~S)~]" (%where c)
                         (template-error-variable c) (template-error-key c))))))

(define-condition template-render-error (template-error)
  ((message :initarg :message :initform nil :reader template-error-message)
   (cause :initarg :cause :initform nil :reader template-error-cause))
  (:documentation "Run-time failure: a type error, a bad filter argument, or (:raise …).")
  (:report (lambda (c s)
             (format s "Template render error~A~@[: ~A~]" (%where c)
                     (or (template-error-message c) (template-error-cause c))))))

(define-condition template-limit-exceeded (template-error)
  ((limit :initarg :limit :reader template-error-limit
          :documentation ":loop-iterations, :recursion, :include-depth, :output-size, :value-size, :total-value-size (0.12.0), :integer-digits or a front end's own key")
   (value :initarg :value :reader template-error-limit-value
          :documentation "The limit that was crossed."))
  (:documentation "A sandbox limit was crossed.")
  (:report (lambda (c s)
             (format s "Template~A: ~(~A~) limit ~D exceeded" (%where c)
                     (template-error-limit c) (template-error-limit-value c)))))

(define-condition template-not-found (template-error)
  ()
  (:documentation "The loader has no template of that name.")
  (:report (lambda (c s)
             (format s "Template ~S not found" (template-error-name c)))))
