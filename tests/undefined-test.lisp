(in-package #:template-protocol/tests)

;;; Brief: "Undefined" (:lenient, :chainable, :strict) and the
;;; TEMPLATE-UNDEFINED-ERROR row of "Conditions and restarts".

(deftest undefined-lenient
  (dolist (mode +modes+)
    (let ((env (env :undefined :lenient)))
      (ok (equal (render '((:text "[") (:value (:var "missing")) (:text "]"))
                         :env env :mode mode)
                 "[]")
          (format nil "~(~A~): renders as empty" mode))
      (ok (equal (render '((:if (:var "missing") ((:text "y")) ((:text "n")))) :env env :mode mode)
                 "n")
          (format nil "~(~A~): is false" mode))
      (ok (equal (render '((:value (:get (:var "user") "nope"))) :data (ctx "user" (ctx))
                         :env env :mode mode)
                 "")
          (format nil "~(~A~): a missing key" mode)))))

(deftest undefined-chainable
  (dolist (mode +modes+)
    (ok (equal (render '((:value (:get (:get (:var "missing") "a") "b")))
                       :env (env :undefined :chainable) :mode mode)
               "")
        (format nil "~(~A~): access on undefined stays undefined" mode))))

(deftest undefined-strict
  (dolist (mode +modes+)
    (let ((env (env :undefined :strict)))
      (let ((c (condition-of (lambda () (render '((:value (:var "missing") (:at 4 2)))
                                                :env env :mode mode :name "t1"))
                             'template-undefined-error)))
        (ok c (format nil "~(~A~): signals" mode))
        (ok (and c (equal (template-error-variable c) "missing"))
            (format nil "~(~A~): names the variable" mode))
        (ok (and c (equal (list (template-error-name c) (template-error-line c)
                                (template-error-column c))
                          '("t1" 4 2)))
            (format nil "~(~A~): template name and position" mode)))
      (ok (equal (handler-bind ((template-undefined-error
                                  (lambda (c) (declare (ignore c)) (use-value "V"))))
                   (render '((:text "[") (:value (:var "missing")) (:text "]")) :env env :mode mode))
                 "[V]")
          (format nil "~(~A~): USE-VALUE supplies the value" mode))
      (ok (equal (handler-bind ((template-undefined-error
                                  (lambda (c) (declare (ignore c)) (continue))))
                   (render '((:text "[") (:value (:var "missing")) (:text "]")) :env env :mode mode))
                 "[]")
          (format nil "~(~A~): CONTINUE treats it as undefined" mode))
      (let ((c (condition-of (lambda () (render '((:value (:get (:var "user") "nope")))
                                                :data (ctx "user" (ctx)) :env env :mode mode))
                             'template-undefined-error)))
        (ok (and c (equal (template-error-variable c) "nope"))
            (format nil "~(~A~): a missing key" mode)))
      (ok (equal (render '((:if (:and :false (:var "missing")) ((:text "y")) ((:text "n"))))
                         :env env :mode mode)
                 "n")
          (format nil "~(~A~): :and short-circuits" mode))
      (ok (equal (render '((:value (:cond :true "a" (:var "missing")))) :env env :mode mode)
                 "a")
          (format nil "~(~A~): :cond evaluates one branch" mode))
      (ok (equal (render '((:value (:var "here"))) :data (ctx "here" "h") :env env :mode mode)
                 "h")
          (format nil "~(~A~): defined names render" mode)))))

(deftest undefined-strict-expression
  (ok (signals (evaluate-expression '(:var "missing") nil :env (env :undefined :strict))
               'template-undefined-error)))
