(in-package #:template-protocol/tests)

;;; Brief: "(b) Run time", "Roles and registration", cache key in "API
;;; sketch". Rules: src/render.lisp and src/lisp-syntax.lisp headers.

(defclass list-builder-2 (list-builder) ())

(deftest lisp-front-end
  (ok (equal (parse-template :lisp '((:text "a") (:value (:var "x"))))
             '(:template (:syntax :lisp) (:text "a") (:value (:var "x")))))
  (ok (equal (parse-template :lisp '(:template (:params ("x")) (:text "a")))
             '(:template (:params ("x")) (:text "a")))
      "a whole :template form is returned as is")
  (ok (equal (parse-template (find-syntax :lisp) '((:text "a")))
             '(:template (:syntax :lisp) (:text "a")))
      "a syntax instance")
  (ok (signals (parse-template :lisp "(:text \"a\")") 'template-syntax-error)
      "no reader: text is refused")
  (ok (signals (parse-template :no-such-syntax "x") 'template-backend-missing)))

(deftest compile-template-object
  (let ((tpl (ignore-errors (compile-template '((:text "a")) :name "page"))))
    (ok (typep tpl 'template))
    (ok (and tpl (equal (template-ir tpl) '(:template (:syntax :lisp) (:text "a")))))
    (ok (and tpl (eq (template-emitter-class tpl) (find-class 'text-emitter)))
        "the environment's emitter")
    (ok (and tpl (equal (template-name tpl) "page")))))

(deftest compile-template-cache
  (let ((env (env)))
    (ok (eq (compile-template '((:text "a")) :env env)
            (compile-template (list (list :text "a")) :env env))
        "the same (EQUAL) source in one environment: the same template")
    (ok (not (eq (compile-template '((:text "a")) :env env)
                 (compile-template '((:text "b")) :env env)))
        "another source")
    (ok (not (eq (compile-template '((:text "a")) :env env)
                 (compile-template '((:text "a")) :env (env))))
        "another environment")
    (ok (not (eq (compile-template '((:element :p ())) :env env :emitter 'list-builder)
                 (compile-template '((:element :p ())) :env env :emitter 'list-builder-2)))
        "another emitter class")
    (ok (not (eq (compile-template '((:text "a")) :env env :name "x")
                 (compile-template '((:text "a")) :env env :name "y")))
        "another name"))
  (let ((env (env :cache nil)))
    (ok (not (eq (compile-template '((:text "a")) :env env)
                 (compile-template '((:text "a")) :env env)))
        ":cache nil")))


(deftest render-accepts-sources
  (ok (equal (render-template '((:value (:var "a"))) (ctx "a" "x")) "x") "IR")
  (ok (equal (render-template '(:template () (:value (:var "a"))) (ctx "a" "x")) "x")
      "a :template form")
  (ok (equal (render-string :lisp '((:value (:var "a"))) (ctx "a" "x")) "x") "RENDER-STRING")
  (ok (signals (render-string :no-such-syntax "x" nil) 'template-backend-missing))
  (ok (equal (handler-bind ((template-backend-missing
                              (lambda (c) (declare (ignore c)) (use-value :lisp))))
               (render-string :no-such-syntax '((:text "ok")) nil))
             "ok")
      "USE-VALUE: another syntax")
  (ok (signals (compile-template "some text") 'template-backend-missing)
      "a string with no syntax"))

(deftest conditions-carry-the-template-name
  (let ((c (condition-of (lambda () (compile-template '((:frobnicate)) :name "page"))
                         'template-forbidden-error)))
    (ok (and c (equal (template-error-name c) "page")))))

(deftest raise-op
  (let ((c (condition-of (lambda () (render '((:raise (:op "~" "bad " (:var "x"))))
                                            :data (ctx "x" 1)))
                         'template-render-error)))
    (ok c "(:raise …) signals template-render-error")
    (ok (and c (equal (template-error-message c) "bad 1")) "with the message"))
  (dolist (mode +modes+)
    (ok (equal (handler-bind ((template-render-error
                                (lambda (c) (declare (ignore c)) (continue))))
                 (render '((:text "a") (:raise "boom") (:text "b")) :mode mode))
               "ab")
        (format nil "~(~A~): CONTINUE skips the op" mode))))

(deftest compile-modes-agree-on-conditions
  (dolist (mode +modes+)
    (ok (signals (render '((:value (:filter "t-boom" 1))) :mode mode) 'template-render-error)
        (format nil "~(~A~): render error" mode))))
