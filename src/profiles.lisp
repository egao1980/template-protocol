(in-package #:template-protocol)

;;; Trust profiles (brief: "Safety"). Profiles are policy-protocol policies.
;;;
;;; A PROFILE DESIGNATOR is a keyword registered with REGISTER-TEMPLATE-PROFILE
;;; (:untrusted and :trusted are built in), a policy-protocol POLICY or
;;; LAYERED-POLICY, or a symbol naming a DEFPOLICY.
;;;
;;; The question asked per op, expression form and registry entry is a
;;; policy-protocol request:
;;;   (:action KIND :resource NAME :context CONTEXT)
;;; KIND one of "op" (ops and expression forms alike), "filter", "test",
;;; "method", "global"; NAME the op's keyword name downcased ("for", "lisp",
;;; "var") or the registry name; CONTEXT ((entry "safe")) when the registry
;;; entry is marked :safe, else NIL.
;;; Only an effect of :PERMIT permits. :ASK, :FORBID and :NO-DECISION refuse
;;; (fail closed). When LOGIC-PROTOCOL:*LOGIC-BACKEND* is NIL the question is
;;; evaluated on a logic-backend-datalog backend.
;;;
;;; The built-in profiles below are given (data). Under :untrusted every op
;;; and expression form is allowed except (:lisp …); filters, tests, methods
;;; and globals only when marked :safe. :trusted allows everything.

(stack-policy:defpolicy untrusted-template-profile (:default :forbid)
  (permit :id "ops" :action "op")
  (forbid :id "lisp" :action "op" :resource "lisp"
          :feedback "(:lisp …) needs the :trusted profile")
  (permit :id "safe-filters" :action "filter" :when (entry "safe"))
  (permit :id "safe-tests" :action "test" :when (entry "safe"))
  (permit :id "safe-methods" :action "method" :when (entry "safe"))
  (permit :id "safe-globals" :action "global" :when (entry "safe")))

(stack-policy:defpolicy trusted-template-profile (:default :permit))

(defvar *profiles*
  (list (cons :untrusted 'untrusted-template-profile)
        (cons :trusted 'trusted-template-profile))
  "keyword → policy designator.")

(defun register-template-profile (keyword policy)
  "Register POLICY (a policy-protocol policy, layered policy or DEFPOLICY
name) as the profile KEYWORD. Returns KEYWORD."
  (check-type keyword keyword)
  (setf *profiles* (acons keyword policy (remove keyword *profiles* :key #'car)))
  keyword)

(defun find-template-profile (designator)
  "The policy for the profile DESIGNATOR (see the file header), or NIL for an
unknown keyword."
  (typecase designator
    (keyword (let ((p (cdr (assoc designator *profiles*))))
               (if (symbolp p) (stack-policy:find-policy p) p)))
    (symbol (stack-policy:find-policy designator))
    (t designator)))

(defgeneric template-profile-permits-p (profile kind name &key safe)
  (:documentation "Does PROFILE (a profile designator) permit the KIND
(\"op\", \"filter\", \"test\", \"method\", \"global\") named NAME? SAFE: the
registry entry is marked :safe. Asks policy-protocol's EVALUATE-POLICY with the
request in the file header; true only for :PERMIT. This is the hook the
validator calls; a method on another profile class may answer it directly.")
  (:method (profile kind name &key safe)
    (declare (ignore profile kind name safe))
    (%not-implemented 'template-profile-permits-p)))
