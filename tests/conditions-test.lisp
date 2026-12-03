(in-package #:template-protocol/tests)

;;; Brief: "Conditions and restarts". The taxonomy, slots and reports are
;;; given by the contract; these pass against the stubs.

(deftest condition-taxonomy
  (dolist (type '(template-syntax-error template-forbidden-error
                  template-unsupported-emitter template-backend-missing
                  template-undefined-error template-render-error
                  template-limit-exceeded template-not-found))
    (ok (subtypep type 'template-error) (format nil "~S is a template-error" type)))
  (ok (subtypep 'template-error 'error)))

(deftest condition-slots-and-reports
  (let ((c (make-condition 'template-forbidden-error :kind :op :form '(:lisp 1)
                                                     :profile :untrusted
                                                     :name "page" :line 3 :column 7)))
    (ok (equal (template-error-form c) '(:lisp 1)))
    (ok (eq (template-error-kind c) :op))
    (ok (equal (list (template-error-name c) (template-error-line c) (template-error-column c))
               '("page" 3 7)))
    (ok (search "line 3" (princ-to-string c))))
  (let ((c (make-condition 'template-unsupported-emitter :emitter 'list-builder
                                                         :reason :text-only)))
    (ok (search ":jinja-html" (princ-to-string c))
        "the text-only refusal points at the HTML-aware mode"))
  (let ((c (make-condition 'template-limit-exceeded :limit :loop-iterations :value 10)))
    (ok (equal (list (template-error-limit c) (template-error-limit-value c))
               '(:loop-iterations 10))))
  (let ((c (make-condition 'template-undefined-error :variable "who")))
    (ok (equal (template-error-variable c) "who"))
    (ok (search "who" (princ-to-string c)))))
