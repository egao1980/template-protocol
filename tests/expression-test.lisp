(in-package #:template-protocol/tests)

;;; Brief: "Expressions". Values: src/expression.lisp header.

(defun expression-data ()
  (let ((kw (make-hash-table :test 'equal)))
    (setf (gethash :people kw) "p")
    (ctx "n" 7 "s" "hello" "xs" (vector 1 2 3 4) "lst" (list 10 20)
         "h" (ctx "a" 1 "b" 2) "kw" kw "e" "" "z" 0 "t" t "f" nil)))

(defparameter +expression-cases+
  `(;; literals
    ("abc" "abc") (42 42) (1.5 1.5) (:true t) (:false nil) (:none :null)
    ;; lookup and access
    ((:var "n") 7)
    ((:get (:var "h") "a") 1)
    ((:get (:var "kw") "people") "p")
    ((:get (:var "xs") 0) 1)
    ((:get (:var "xs") -1) 4)
    ((:get (:var "lst") 1) 20)
    ((:get (:var "s") 1) "e")
    ;; slices
    ((:slice (:var "s") 1 :none :none) "ello")
    ((:slice (:var "s") -3 :none :none) "llo")
    ((:slice (:var "s") :none :none -1) "olleh")
    ((:slice (:var "s") :none 2 :none) "he")
    ((:slice (:var "xs") 1 3 :none) ,(vector 2 3))
    ((:slice (:var "xs") :none :none -2) ,(vector 4 2))
    ((:slice (:var "xs") 3 0 -1) ,(vector 4 3 2))
    ;; arithmetic
    ((:op "+" 1 2) 3)
    ((:op "+" "a" "b") "ab")
    ((:op "-" 5 7) -2)
    ((:op "*" 3 4) 12)
    ((:op "//" 7 2) 3)
    ((:op "//" -7 2) -4)
    ((:op "%" -7 2) 1)
    ((:op "**" 2 10) 1024)
    ((:neg 3) -3)
    ((:op "~" "a" 1) "a1")
    ((:op "~" (:var "s") "!") "hello!")
    ;; comparison and membership
    ((:op "==" 1 1) t)
    ((:op "==" "a" "a") t)
    ((:op "==" "a" "A") nil)
    ((:op "==" 1 "1") nil)
    ((:op "!=" 1 2) t)
    ((:op "<" 1 2) t)
    ((:op "<=" 2 2) t)
    ((:op ">" "b" "a") t)
    ((:op ">=" 1 2) nil)
    ((:op "in" "ell" (:var "s")) t)
    ((:op "in" 3 (:var "xs")) t)
    ((:op "in" 9 (:var "xs")) nil)
    ((:op "in" "a" (:var "h")) t)
    ((:not (:op "in" "c" (:var "h"))) t)
    ;; logic: Python's and / or return the deciding operand
    ((:not "") t)
    ((:not (:var "s")) nil)
    ((:and 1 "x") "x")
    ((:and 0 "x") 0)
    ((:or "" "b") "b")
    ((:or "a" (:var "missing")) "a")
    ((:or :false 0) 0)
    ((:cond (:var "t") "yes" "no") "yes")
    ((:cond (:var "e") "yes" "no") "no")
    ;; literals of containers
    ((:list 1 "a") ,(vector 1 "a"))
    ((:dict ("a" 1) ("b" (:var "n"))) ,(ctx "a" 1 "b" 7))
    ;; registries
    ((:filter "t-upper" "abc") "ABC")
    ((:filter "t-pad" "a" 3 (:kw "char" "*")) "a**")
    ((:filter "t-upper" (:filter "t-pad" "a" 2 (:kw "char" "b"))) "AB")
    ((:test "t-even" 4) t)
    ((:test "t-even" 3) nil)
    ((:method "  x " "t-strip") "x")
    ((:global "t-range" 3) ,(vector 0 1 2))
    ;; trusted only
    ((:lisp (+ 1 2)) 3))
  "(EXPRESSION EXPECTED), compared with SAME.")

(deftest expression-table
  (let ((env (env :profile :trusted)))
    (dolist (row +expression-cases+)
      (destructuring-bind (expr expected) row
        (ok (same (evaluate-expression expr (expression-data) :env env) expected)
            (format nil "~S → ~S" expr expected))))))

(deftest expression-missing-is-undefined
  (ok (template-undefined-p (evaluate-expression '(:var "missing") (expression-data))))
  (ok (template-undefined-p (evaluate-expression '(:get (:var "h") "zz") (expression-data))))
  (ok (template-undefined-p (evaluate-expression '(:get (:var "xs") 99) (expression-data)))))

(deftest expression-render-errors
  (let ((c (condition-of (lambda () (evaluate-expression '(:filter "t-boom" 1) nil))
                         'template-render-error)))
    (ok c "an error in a filter is a template-render-error")
    (ok (and c (typep (template-error-cause c) 'simple-error)) "with the original as cause"))
  (ok (signals (evaluate-expression '(:op "-" "a" 1) nil) 'template-render-error)
      "an operand of the wrong type")
  (ok (equal (handler-bind ((template-render-error
                              (lambda (c) (declare (ignore c)) (use-value "fallback"))))
               (evaluate-expression '(:filter "t-boom" 1) nil))
             "fallback")
      "USE-VALUE gives the expression's value"))

(deftest expression-validated-with-profile
  (ok (signals (evaluate-expression '(:lisp 1) nil :env (env :profile :untrusted))
               'template-forbidden-error)))
