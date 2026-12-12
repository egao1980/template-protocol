(in-package #:template-protocol/tests)

;;; 0.2.0 (:lisp …) visibility, the same in both modes (template-protocol#3,
;;; second point). Rules: src/ir.lisp ("(:lisp FORM), both modes"),
;;; TEMPLATE-VARIABLE in src/data.lisp.

(deftest lisp-reads-template-variables
  (check-rows
   `(("a :let binding"
      ((:let (("a" 5)) (:value (:lisp (template-variable "a")))))
      "5")
     ("a loop target, per iteration"
      ((:for ("i" (:list 1 2)) ((:value (:lisp (template-variable "i"))))))
      "12")
     ("a :set name, after the :set"
      ((:set "s" "S") (:value (:lisp (template-variable "s"))))
      "S")
     ("a :set inside a loop: the loop's value inside, the outer one after"
      ((:set "s" "out")
       (:for ("i" (:list 1)) ((:set "s" "in") (:value (:lisp (template-variable "s")))))
       (:value (:lisp (template-variable "s"))))
      "inout")
     ("render data"
      ((:value (:lisp (template-variable "d"))))
      "D" ,(ctx "d" "D"))
     ("a macro parameter and a top-level name inside a macro"
      (:template (:macros (("m" ("p") (:value (:lisp (list (template-variable "p")
                                                            (template-variable "g")))))))
       (:set "g" "G")
       (:value (:lisp (format nil "~{~A~}" (list (template-variable "g")))))
       (:call "m" ("P")))
      "G(P G)")
     ("a missing name is undefined (the render's undefined mode)"
      ((:value (:lisp (template-undefined-p (template-variable "nope")))))
      "True"))
   :env (env :profile :trusted)))

(deftest lisp-sees-no-generated-variables
  ;; Compile mode: the undefined-variable warning is summarized at the end of
  ;; the outermost compilation unit (ASDF's test-op), so keep it in our own.
  (dolist (mode +modes+)
    (dolist (form '(template-protocol::ctx template-protocol::emitter))
      (ok (condition-of (lambda ()
                          (let ((*error-output* (make-broadcast-stream)))
                            (handler-bind ((warning #'muffle-warning))
                              (with-compilation-unit (:override t)
                                (render `((:value (:lisp ,form)))
                                        :env (env :profile :trusted) :mode mode)))))
                        'error)
          (format nil "~(~A~): ~S is not a variable a (:lisp …) form can see" mode form)))))

(deftest lisp-variable-in-evaluate-expression
  (ok (equal (handler-case (evaluate-expression '(:lisp (template-variable "a")) (ctx "a" 1)
                                                :env (env :profile :trusted))
               (error (c) c))
             1)))

(deftest lisp-variable-strict-mode
  (dolist (mode +modes+)
    (ok (condition-of (lambda ()
                        (render '((:value (:lisp (template-variable "nope"))))
                                :env (env :profile :trusted :undefined :strict) :mode mode))
                      'template-undefined-error)
        (format nil "~(~A~): a missing name follows :strict" mode))))
