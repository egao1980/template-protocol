(in-package #:template-protocol/tests)

;;; 0.13.0 (#50): every operator generic takes the syntax of the template
;;; being rendered first (src/expression.lisp, "operators dispatch on the
;;; syntax"). A front end owns its value rules on plain data with methods on
;;; its syntax class; every other syntax keeps the default rules. Every
;;; rendering case runs in both modes.

;;; ---- A Jinja-like test syntax: bools as ints, str % x ----

(defclass t-py-syntax (t-mini-syntax) ()
  (:documentation "t-mini with Python's bools as ints and '%d' % x."))

(defmethod parse-template ((syntax t-py-syntax) source &key name)
  ;; IR from a loader goes to the Lisp front end.
  (if (stringp source)
      (let ((ir (call-next-method)))
        (list* :template (list :syntax :t-py) (cddr ir)))
      (parse-template :lisp source :name name)))

(register-syntax :t-py 't-py-syntax :extensions '("tpy"))

(defun py-bool-p (x) (or (eq x t) (null x)))

(defun py-int (x) (cond ((eq x t) 1) ((null x) 0) (t x)))

(defmethod template-add ((syntax t-py-syntax) a b)
  (if (or (py-bool-p a) (py-bool-p b))
      (template-add syntax (py-int a) (py-int b))
      (call-next-method)))

(defmethod template-multiply ((syntax t-py-syntax) a b)
  (if (or (py-bool-p a) (py-bool-p b))
      (template-multiply syntax (py-int a) (py-int b))
      (call-next-method)))

(defmethod template-equal ((syntax t-py-syntax) a b)
  (if (or (py-bool-p a) (py-bool-p b))
      (template-equal syntax (py-int a) (py-int b))
      (call-next-method)))

(defmethod template-modulo ((syntax t-py-syntax) (a string) b)
  (let ((i (search "%d" a)))
    (if i
        (concatenate 'string (subseq a 0 i) (princ-to-string (py-int b)) (subseq a (+ i 2)))
        (call-next-method))))

(define-template-filter ("t-syntax-name" :safe t) (x)
  (declare (ignore x))
  (let ((syntax (current-template-syntax)))
    (if syntax (string-downcase (class-name (class-of syntax))) "none")))

(define-template-filter ("t-plus" :safe t) (a b)
  (template-add (current-template-syntax) a b))

(defun py-template (&rest ops)
  (list* :template '(:syntax :t-py) ops))

(deftest operator-syntax-acceptance
  (dolist (mode +modes+)
    (loop for (expression expected) in
          '(((:op "+" :true 1) "2")
            ((:op "==" 1 :true) "True")
            ((:op "*" :true 3) "3")
            ((:op "%" "%d" 3) "3")
            ((:op "%" "%d items" :true) "1 items")
            ((:op "in" :true (:list 1)) "True")
            ((:op "!=" :false 0) "False"))
          do (ok (equal (render (py-template (list :value expression)) :mode mode) expected)
                 (format nil "~(~A~) t-py: ~S => ~S" mode expression expected)))))

(deftest operator-syntax-others-unchanged
  (dolist (mode +modes+)
    (dolist (header '(nil :lisp :t-bool))
      (flet ((ir (expression)
               (if header
                   (list :template (list :syntax header) (list :value expression))
                   (list (list :value expression)))))
        (ok (condition-of (lambda () (render (ir '(:op "+" :true 1)) :mode mode))
                          'template-render-error)
            (format nil "~(~A~) ~S: true + 1 is a render error" mode header))
        (ok (condition-of (lambda () (render (ir '(:op "%" "%d" 3)) :mode mode))
                          'template-render-error)
            (format nil "~(~A~) ~S: '%d' % 3 is a render error" mode header))
        (ok (member (render (ir '(:op "==" 1 :true)) :mode mode) '("False" "false")
                    :test #'equal)
            (format nil "~(~A~) ~S: 1 == true is false" mode header))
        (ok (member (render (ir '(:op "in" :true (:list 1))) :mode mode) '("False" "false")
                    :test #'equal)
            (format nil "~(~A~) ~S: true in [1] is false" mode header))))))

(deftest operator-syntax-per-template
  (check-include-rows
   `(("t-py includes raw IR: each template its own rules"
      (:template (:syntax :t-py)
       (:value (:op "+" :true 1)) (:text "|") (:include "p"))
      "2|False")
     ("a t-py macro keeps its rules when called from raw IR"
      ((:set "m" (:import "m")) (:call (:get (:var "m") "plus") ()))
      "2")
     ("inside a capture"
      ,(py-template '(:value (:capture (:value (:op "*" :true 3)))))
      "3")
     ("the current syntax, for registry entries"
      ,(py-template '(:value (:filter "t-syntax-name" 0)) '(:text "|")
                    '(:value (:filter "t-plus" :true 1)))
      "t-py-syntax|2")
     ("a list of ops is Lisp syntax IR"
      ((:value (:filter "t-syntax-name" 0)))
      "lisp-syntax"))
   :loader (loader "p" '((:value (:op "==" 1 :true)))
                   "m" '(:template (:syntax :t-py :macros (("plus" () (:value (:op "+" :true 1)))))))))

(deftest operator-syntax-evaluate-expression
  (ok (eql (evaluate-expression '(:op "+" :true 1) nil :syntax :t-py) 2))
  (ok (eql (evaluate-expression '(:op "*" :true 3) nil :syntax (find-syntax :t-py)) 3))
  (ok (condition-of (lambda () (evaluate-expression '(:op "+" :true 1) nil))
                    'template-render-error)
      "no syntax: the default rules"))

;;; ---- Every operator passes the syntax ----

(defclass t-spy-syntax (t-mini-syntax) ())

(defmethod parse-template ((syntax t-spy-syntax) source &key name)
  (declare (ignore source))
  (parse-template :lisp '() :name name))

(register-syntax :t-spy 't-spy-syntax)

(defvar *spy* '())

(macrolet ((spy (gf name &rest args)
             `(defmethod ,gf ((syntax t-spy-syntax) ,@args)
                (declare (ignorable ,@args))
                (push (cons ,name (type-of syntax)) *spy*)
                (call-next-method))))
  (spy template-add "+" a b)
  (spy template-subtract "-" a b)
  (spy template-multiply "*" a b)
  (spy template-divide "/" a b)
  (spy template-floor-divide "//" a b)
  (spy template-modulo "%" a b)
  (spy template-power "**" a b)
  (spy template-concat "~" a b)
  (spy template-negate "neg" x)
  (spy template-equal "==" a b)
  (spy template-compare "<" a b)
  (spy template-contains-p "in" container item))

(deftest operator-syntax-every-operator
  (dolist (mode +modes+)
    (let ((*spy* '()))
      (ok (equal (render '(:template (:syntax :t-spy)
                           (:value (:op "+" 1 2)) (:value (:op "-" 5 1))
                           (:value (:op "*" 2 3)) (:value (:op "/" 1 2))
                           (:value (:op "//" 7 2)) (:value (:op "%" 7 4))
                           (:value (:op "**" 2 3)) (:value (:op "~" 1 2))
                           (:value (:neg 9))
                           (:value (:op "==" "a" "a")) (:value (:op "!=" "a" "b"))
                           (:value (:op "<" "a" "b")) (:value (:op "<=" "a" "b"))
                           (:value (:op ">" "a" "b")) (:value (:op ">=" "a" "b"))
                           (:value (:op "in" "a" "abc")))
                         :mode mode)
                 "3460.533812-9TrueTrueTrueTrueFalseFalseTrue")
          (format nil "~(~A~): default rules under a spying syntax" mode))
      (ok (equal (mapcar #'car (reverse *spy*))
                 '("+" "-" "*" "/" "//" "%" "**" "~" "neg" "==" "==" "<" "<" "<" "<" "in"))
          (format nil "~(~A~): each operator calls its generic, got ~S"
                  mode (mapcar #'car (reverse *spy*))))
      (ok (every (lambda (entry) (eq (cdr entry) 't-spy-syntax)) *spy*)
          (format nil "~(~A~): with the template's syntax object" mode)))))

(deftest operator-syntax-defaults
  (ok (eql (template-add nil 1 2) 3))
  (ok (eql (template-subtract nil 3 1) 2))
  (ok (eql (template-multiply nil 2 3) 6))
  (ok (eql (template-divide nil 1 2) 0.5d0))
  (ok (eql (template-floor-divide nil 7 2) 3))
  (ok (eql (template-modulo nil 7 3) 1))
  (ok (eql (template-power nil 2 10) 1024))
  (ok (eql (template-negate nil 3) -3))
  (ok (equal (template-concat nil 1 "a") "1a"))
  (ok (template-equal (find-syntax :lisp) 1 1.0))
  (ok (eql (template-compare nil "a" "b") -1))
  (ok (template-contains-p (find-syntax :t-py) (vector 1) t)
      "in uses == of the syntax")
  (ok (not (template-contains-p nil (vector 1) t)))
  (ok (signals (template-negate nil "a") 'type-error))
  (ok (signals (template-subtract (find-syntax :t-py) :true 1) 'type-error)
      "t-py owns no -: the default"))
