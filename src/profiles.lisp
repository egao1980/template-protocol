(in-package #:template-protocol)

;;; Trust profiles (brief: "Safety").
;;;
;;; A PROFILE DESIGNATOR is a keyword registered with REGISTER-TEMPLATE-PROFILE
;;; (:untrusted and :trusted are built in), a BUILTIN-TEMPLATE-PROFILE, a
;;; policy-protocol POLICY or LAYERED-POLICY, or a symbol naming a DEFPOLICY.
;;;
;;; The core needs no logic engine. The built-in profiles are
;;; BUILTIN-TEMPLATE-PROFILE instances and answer TEMPLATE-PROFILE-PERMITS-P
;;; directly:
;;;   :untrusted  every op and expression form except (:lisp …); filters,
;;;               tests, methods and globals only when marked :safe.
;;;   :trusted    everything.
;;;
;;; Policy profiles are asked through policy-protocol's EVALUATE-POLICY with
;;; the request
;;;   (:action KIND :resource NAME :context CONTEXT)
;;; KIND one of "op" (ops and expression forms alike), "filter", "test",
;;; "method", "global"; NAME the op's keyword name downcased ("for", "lisp",
;;; "var") or the registry name; CONTEXT ((entry "safe")) when the registry
;;; entry is marked :safe, else NIL. Only :PERMIT permits; :ASK, :FORBID and
;;; :NO-DECISION refuse (fail closed). The question runs on
;;; LOGIC-PROTOCOL:*LOGIC-BACKEND*, or when that is NIL on
;;; *TEMPLATE-POLICY-BACKEND*. When both are NIL a policy profile signals
;;; TEMPLATE-PROFILE-UNAVAILABLE. Loading the optional system
;;; template-protocol/policy sets *TEMPLATE-POLICY-BACKEND* to a
;;; logic-backend-datalog backend.

(defclass builtin-template-profile ()
  ((name :initarg :name :reader template-profile-name)
   (allow-lisp :initarg :allow-lisp :initform nil
               :reader template-profile-allow-lisp-p
               :documentation "Permit the (:lisp …) op and expression form.")
   (safe-entries-only :initarg :safe-entries-only :initform t
                      :reader template-profile-safe-entries-only-p
                      :documentation "Permit filters, tests, methods and
globals only when the registry entry is marked :safe."))
  (:documentation "A trust profile that answers TEMPLATE-PROFILE-PERMITS-P
without a logic engine. Every op other than :lisp is always permitted."))

(defvar *template-policy-backend* nil
  "The logic backend policy profiles are evaluated on when
LOGIC-PROTOCOL:*LOGIC-BACKEND* is NIL. Set by template-protocol/policy.")

(defvar *profiles*
  (list (cons :untrusted (make-instance 'builtin-template-profile
                                        :name :untrusted))
        (cons :trusted (make-instance 'builtin-template-profile
                                      :name :trusted :allow-lisp t
                                      :safe-entries-only nil)))
  "keyword → profile.")

(defun register-template-profile (keyword profile)
  "Register PROFILE (a BUILTIN-TEMPLATE-PROFILE, a policy-protocol policy,
layered policy or DEFPOLICY name) as the profile KEYWORD. Returns KEYWORD."
  (check-type keyword keyword)
  (setf *profiles* (acons keyword profile (remove keyword *profiles* :key #'car)))
  keyword)

(defun find-template-profile (designator)
  "The profile for DESIGNATOR (see the file header), or NIL for an unknown
keyword."
  (typecase designator
    (keyword (let ((p (cdr (assoc designator *profiles*))))
               (if (and p (symbolp p)) (stack-policy:find-policy p) p)))
    (symbol (stack-policy:find-policy designator))
    (t designator)))

(defgeneric template-profile-permits-p (profile kind name &key safe)
  (:documentation "Does PROFILE (a profile designator) permit the KIND
(\"op\", \"filter\", \"test\", \"method\", \"global\") named NAME? SAFE: the
registry entry is marked :safe. BUILTIN-TEMPLATE-PROFILE answers directly;
policies go through EVALUATE-POLICY as in the file header. This is the hook
the validator calls; a method on another profile class may answer it
directly.")
  (:method (profile kind name &key safe)
    (declare (ignore profile kind name safe))
    (%not-implemented 'template-profile-permits-p)))
