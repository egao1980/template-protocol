(in-package #:template-protocol/tests)

;;; 0.4.0: (:var NAME :default EXPR) (src/ir.lisp, 0.4.0 ADDITIONS;
;;; template-protocol#17). Unbound NAME (no frame, not in the render data):
;;; EXPR's value, in every undefined mode, without any undefined handling.

(defparameter +undefined-modes+ '(:lenient :chainable :shallow :strict))

(defparameter +var-default-rows+
  '(("unbound: the default"
     ((:value (:var "m" :default "d")))
     "d")
    ("in the render data: its value"
     ((:value (:var "x" :default "d")))
     "v" ("x" "v"))
    ("null in the render data is bound"
     ((:text "[") (:value (:var "x" :default "d")) (:text "]"))
     "[]" ("x" :null))
    ("set in the frame"
     ((:set "x" "s") (:value (:var "x" :default "d")))
     "s")
    ("read before its :set: the default"
     ((:value (:var "x" :default "d")) (:set "x" "s") (:value (:var "x" :default "d")))
     "ds")
    ("set in a false :if branch: the default"
     ((:if :false ((:set "x" "s"))) (:value (:var "x" :default "d")))
     "d")
    ("set in a true :if branch: its value"
     ((:if :true ((:set "x" "s"))) (:value (:var "x" :default "d")))
     "s")
    ("loop target shadows"
     ((:for ("x" (:list 1 2)) ((:value (:var "x" :default "d")))))
     "12")
    (":let binding"
     ((:let (("x" "l")) (:value (:var "x" :default "d"))))
     "l")
    ("default :none renders nothing and is false"
     ((:text "[") (:value (:var "m" :default :none))
      (:if (:var "m" :default :none) ((:text "y")) ((:text "n"))) (:text "]"))
     "[n]")
    ("default is an expression"
     ((:value (:var "m" :default (:op "+" (:var "a") 1))))
     "3" ("a" 2))
    ("default from another default"
     ((:value (:var "m" :default (:var "n" :default "nn"))))
     "nn")
    ("default is not evaluated when bound"
     ((:value (:var "x" :default (:var "missing"))))
     "v" ("x" "v"))
    ("default holding a capture"
     ((:value (:var "m" :default (:capture (:text "c")))))
     "c")
    ("inside a macro: unbound"
     (:template (:macros (("f" () (:value (:var "m" :default "d")))))
      (:call "f" ()))
     "d")
    ("inside a macro: its parameter"
     (:template (:macros (("f" ("m") (:value (:var "m" :default "d")))))
      (:call "f" ("p")))
     "p")
    ("inside a macro: a top-level :set"
     (:template (:macros (("f" () (:value (:var "m" :default "d")))))
      (:set "m" "t") (:call "f" ()))
     "t")))

(defun %rows-data (rows)
  (mapcar (lambda (row)
            (destructuring-bind (description ir expected &optional data) row
              (list description ir expected (and data (apply #'ctx data)))))
          rows))

(deftest var-default-every-undefined-mode
  (dolist (undefined +undefined-modes+)
    (check-rows (%rows-data +var-default-rows+) :env (env :undefined undefined))))

(deftest var-default-strict-default-still-strict
  (dolist (mode +modes+)
    (ok (condition-of (lambda ()
                        (render '((:value (:var "m" :default (:var "missing"))))
                                :env (env :undefined :strict) :mode mode))
                      'template-undefined-error)
        (format nil "~(~A~): an unbound name in the default signals" mode))
    (ok (equal (render '((:value (:get (:var "m" :default (:dict ("k" "v"))) "k")))
                       :env (env :undefined :strict) :mode mode)
               "v")
        (format nil "~(~A~): :get on the default" mode))))

(deftest var-default-evaluate-expression
  (ok (eql (evaluate-expression '(:var "m" :default 5) nil :env (env :undefined :strict)) 5))
  (ok (equal (evaluate-expression '(:var "m" :default 5) (ctx "m" "x")
                                  :env (env :undefined :strict))
             "x")))

(deftest var-default-compiled-names
  (let ((code (generate-code '(:template ()
                               (:set "x" 1)
                               (:value (:var "x" :default "d")))
                             'text-emitter)))
    (ok (null (calls-with-argument "x" code))
        "a bound name reaches no runtime call")))

(defparameter +var-default-accept+
  '(((:value (:var "x" :default 1)))
    ((:value (:var "x" :default :none)))
    ((:value (:var "x" :default (:var "y" :default "z") (:at 1 2))))
    ((:value (:var "x" :default (:capture (:text "c")))))))

(defparameter +var-default-syntax-errors+
  '(((:value (:var "x" :default)))
    ((:value (:var "x" 1)))
    ((:value (:var "x" :dflt 1)))
    ((:value (:var "x" :default 1 :default 2)))
    ((:value (:var "x" :default :bogus)))))

(deftest var-default-validate
  (dolist (ir +var-default-accept+)
    (ok (equal (handler-case (validate-ir ir) (error (c) c)) ir)
        (format nil "accepts ~S" ir))
    (ok (equal (handler-case (validate-template ir :profile :untrusted) (error (c) c)) ir)
        (format nil ":untrusted allows ~S" ir)))
  (dolist (ir +var-default-syntax-errors+)
    (ok (condition-of (lambda () (validate-ir ir)) 'template-syntax-error)
        (format nil "syntax error: ~S" ir)))
  (ok (condition-of (lambda () (validate-ir '((:value (:var "x" :default (:bogus))))))
                    'template-forbidden-error)
      "an unknown form in the default")
  (ok (condition-of (lambda () (validate-template '((:value (:var "x" :default (:lisp 1))))
                                                  :profile :untrusted))
                    'template-forbidden-error)
      ":untrusted refuses (:lisp …) in the default")
  (ok (equal (handler-bind ((template-forbidden-error
                              (lambda (c) (declare (ignore c)) (use-value "r"))))
               (validate-ir '((:value (:var "x" :default (:bogus))))))
             '((:value (:var "x" :default "r"))))
      "USE-VALUE replaces the default"))
