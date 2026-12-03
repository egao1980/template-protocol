(in-package #:template-protocol/tests)

;;; Brief: "(a) deftemplate". Rules: src/deftemplate.lisp header.
;;; DEFTEMPLATE forms are expanded and evaluated at run time here, so this
;;; file compiles against the stubs.

(defparameter +people-form+
  '(deftemplate tpl-people (:emitter :text :params ("people"))
    (:text "<ul>")
    (:for ("p" (:var "people"))
     ((:text "<li data-id=\"") (:value (:get (:var "p") "id") :as :attr) (:text "\">")
      (:value (:get (:var "p") "name"))
      (:text "</li>")))
    (:text "</ul>")))

(defun people ()
  (ctx "people" (vector (ctx "id" 1 "name" "Ann") (ctx "id" 2 "name" "Bo"))))

(defun forbidden-symbols-in (form)
  (remove-if-not (lambda (s) (tree-contains-p s form))
                 '(compile-template generate-code validate-template validate-ir
                   parse-template compile eval)))

(deftest deftemplate-expands-at-compile-time
  (let ((expansion (ignore-errors (macroexpand-1 +people-form+))))
    (ok (find-two-arg-lambda expansion) "the expansion holds the generated lambda")
    (ok (and expansion (null (forbidden-symbols-in expansion)))
        "no compile / generate / validate / parse at load or run time")))

(deftest deftemplate-defines-and-renders
  (ok (eq (eval +people-form+) 'tpl-people) "returns the name")
  (ok (typep (find-template 'tpl-people) 'template))
  (ok (eq (template-name (find-template 'tpl-people)) 'tpl-people))
  (ok (equal (render-template 'tpl-people (people))
             "<ul><li data-id=\"1\">Ann</li><li data-id=\"2\">Bo</li></ul>"))
  (ok (equal (render-template (find-template 'tpl-people) (people))
             "<ul><li data-id=\"1\">Ann</li><li data-id=\"2\">Bo</li></ul>"))
  (ok (equal (funcall (compile nil `(lambda () ,+people-form+))) 'tpl-people)
      "compiles with COMPILE (the file-compiler path)"))

(deftest deftemplate-is-trusted
  (ok (equal (progn (eval '(deftemplate tpl-lisp ()
                            (:value (:lisp (string-upcase "abc")))))
                    (render-template 'tpl-lisp nil))
             "ABC")
      "(:lisp …) is allowed")
  (ok (equal (progn (eval '(deftemplate tpl-unsafe ()
                            (:value (:filter "t-shell" "s"))))
                    (render-template 'tpl-unsafe nil))
             "s")
      "entries not marked :safe are allowed"))

(deftest deftemplate-refuses-at-macroexpansion
  (ok (signals (macroexpand-1 '(deftemplate tpl-bad () (:frobnicate)))
               'template-forbidden-error))
  (ok (signals (macroexpand-1 '(deftemplate tpl-bad () (:text 1)))
               'template-syntax-error))
  (ok (signals (macroexpand-1 '(deftemplate tpl-bad (:emitter list-builder) (:text "a")))
               'template-unsupported-emitter)
      "text-only body for a builder")
  (ok (signals (macroexpand-1 '(deftemplate tpl-bad (:emitter :no-such-emitter) (:text "a")))
               'template-backend-missing)))

(deftest deftemplate-builder
  (ok (equal (progn (eval '(deftemplate tpl-tree (:emitter list-builder)
                            (:element :ul ()
                             (:for ("x" (:var "xs"))
                              ((:element :li () (:value (:var "x"))))))))
                    (render-template 'tpl-tree (ctx "xs" (vector 1))))
             '((:ul () (:li () (:value 1 :text)))))))
