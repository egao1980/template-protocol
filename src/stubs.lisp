(in-package #:template-protocol)

;;; T0 contract stubs. Every stubbed function and method body is
;;; (%not-implemented 'name). TEMPLATE-NOT-IMPLEMENTED is internal and is
;;; neither a TEMPLATE-ERROR nor a TYPE-ERROR, so no test passes by accident.
;;; The implementation removes this file's uses; the condition may go.

(define-condition template-not-implemented (error)
  ((operation :initarg :operation :reader template-not-implemented-operation))
  (:report (lambda (c s)
             (format s "template-protocol: ~S is not implemented (T0 contract stub)"
                     (template-not-implemented-operation c)))))

(defun %not-implemented (operation)
  (error 'template-not-implemented :operation operation))
