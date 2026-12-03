(in-package #:template-protocol)

;;; 0.2.0 contract stubs (the T0 stubs are all implemented). Every stubbed
;;; function, method or dispatch clause is (%not-implemented 'what).
;;; TEMPLATE-NOT-IMPLEMENTED is internal and is neither a TEMPLATE-ERROR nor
;;; a TYPE-ERROR, so no test passes by accident. The implementation removes
;;; every use; the condition may go.

(define-condition template-not-implemented (error)
  ((operation :initarg :operation :reader template-not-implemented-operation))
  (:report (lambda (c s)
             (format s "template-protocol: ~S is not implemented (0.2.0 contract stub)"
                     (template-not-implemented-operation c)))))

(defun %not-implemented (operation)
  (error 'template-not-implemented :operation operation))
