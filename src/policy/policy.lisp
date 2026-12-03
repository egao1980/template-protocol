(in-package #:template-protocol)

;;; Optional: evaluate policy-protocol trust profiles on a
;;; logic-backend-datalog backend when LOGIC-PROTOCOL:*LOGIC-BACKEND* is NIL.

(unless *template-policy-backend*
  (setf *template-policy-backend* (logic-backend-datalog:make-datalog-backend)))
