(in-package #:template-protocol/tests)

;;; 0.4.0: (TEMPLATE-VALUE-STRING syntax value) (template-protocol#18). The
;;; output of (:value …) goes through it with the rendering template's syntax
;;; object; includes and :render-source use their own. Uses the t-mini front
;;; end of include-test.lisp.

(defclass t-bool-syntax (t-mini-syntax) ()
  (:documentation "t-mini with JavaScript-style true / false."))

(defmethod parse-template ((syntax t-bool-syntax) source &key name)
  ;; IR from a loader goes to the Lisp front end.
  (if (stringp source)
      (let ((ir (call-next-method)))
        (list* :template (list :syntax :t-bool) (cddr ir)))
      (parse-template :lisp source :name name)))

(defmethod template-value-string ((syntax t-bool-syntax) value)
  (cond ((eq value t) "true")
        ((null value) "false")
        (t (call-next-method))))

(register-syntax :t-bool 't-bool-syntax :extensions '("tbool"))

(deftest value-string-default
  (ok (equal (template-value-string nil t) "True"))
  (ok (equal (template-value-string nil nil) "False"))
  (ok (equal (template-value-string (find-syntax :lisp) 2) "2"))
  (ok (equal (template-value-string (find-syntax :t-bool) t) "true")))

(deftest value-string-rows
  (check-include-rows
   `(("raw IR: the default"
      ((:value :true) (:value :false))
      "TrueFalse")
     ("the Lisp syntax: the default"
      (:template (:syntax :lisp) (:value :true))
      "True")
     ("a syntax that specialises it"
      (:template (:syntax :t-bool) (:value :true) (:text " ") (:value :false)
       (:text " ") (:value 2) (:text " ") (:value "s"))
      "true false 2 s")
     ("from the render data"
      (:template (:syntax :t-bool) (:value (:var "x")))
      "true" ,(ctx "x" t))
     ("inside a capture and a macro"
      (:template (:syntax :t-bool :macros (("m" () (:value :true))))
                 (:value (:capture (:value :false)))
                 (:call "m" ()))
      "falsetrue")
     ("a caller body"
      (:template (:syntax :t-bool :macros (("m" () (:call "caller" ()))))
                 (:call "m" () :caller ((:value :false))))
      "false")
     ("raw IR includes a t-bool template"
      ((:value :true) (:text "|") (:include "b.tbool") (:text "|") (:value :true))
      "True|true|True" ,(ctx "x" t))
     ("a t-bool template includes a t-mini one"
      (:template (:syntax :t-bool)
       (:value :true) (:text "|") (:include "a.mini") (:text "|") (:value :true))
      "true|True|true" ,(ctx "x" t))
     ("a t-bool source string includes a t-mini one"
      ((:render-source "{x}|{>a.mini}|{x}" :syntax :t-bool))
      "true|True|true" ,(ctx "x" t))
     ("render-source in another syntax"
      (:template (:syntax :t-bool)
       (:value :true) (:render-source "{x}" :syntax :t-mini))
      "trueTrue" ,(ctx "x" t))
     ("block overrides keep their template's syntax"
      (:template (:syntax :t-bool)
       (:include "p" :blocks (("b" (:value :true)))))
      "[true|True]"))
   :loader (loader "b.tbool" "{x}" "a.mini" "{x}"
                   "p" '((:text "[") (:block "b") (:text "|") (:value :true) (:text "]")))))

(deftest value-string-output-limit
  (dolist (mode +modes+)
    (ok (equal (render '(:template (:syntax :t-bool) (:value :false))
                       :env (env :limits '(:output-size 5)) :mode mode)
               "false")
        (format nil "~(~A~): the limit counts the written string" mode))))
