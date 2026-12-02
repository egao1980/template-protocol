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

(defun validate-ir (ir)
  "Check the shape of IR (a :template form or a list of ops), see the file
header. Return the IR (with USE-VALUE replacements). Signals
TEMPLATE-SYNTAX-ERROR or TEMPLATE-FORBIDDEN-ERROR."
  (declare (ignore ir))
  (%not-implemented 'validate-ir))

(defun validate-template (ir &key (profile :untrusted))
  "VALIDATE-IR, then check every op, expression form, filter, test, method
and global of IR against PROFILE (a profile designator, see profiles.lisp).
Return the IR. Signals TEMPLATE-FORBIDDEN-ERROR with the source position."
  (declare (ignore ir profile))
  (%not-implemented 'validate-template))

(defun template-text-only-p (ir)
  "True when IR (a :template form or a list of ops) has no :element op
anywhere (body, macros, blocks, :if / :for branches) and at least one :text or
:value op: the output of a plain-text front end. Builder emitters refuse it."
  (declare (ignore ir))
  (%not-implemented 'template-text-only-p))
