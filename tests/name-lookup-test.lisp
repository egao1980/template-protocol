(in-package #:template-protocol/tests)

;;; 0.7.0: names a front end hides from an include (#30), a called name
;;; that is a variable else a global (#31), (:call-super) with no next
;;; definition as an undefined error naming the block (#32). Jinja 3.1.6
;;; reference outputs (uv run --with jinja2). Rules: the "0.7.0 ADDITIONS"
;;; section of src/ir.lisp. Every rendering case runs in both modes.

(define-template-global ("t-join2" :safe t) (a b &key (sep "-"))
  (format nil "~A~A~A" a sep b))

(define-template-global ("t-unsafe") ()
  "unsafe")

(defun lookup-loader (&rest more)
  (apply #'loader
         "x-loop" '((:text "[") (:value (:var "x")) (:text "|")
                    (:value (:var "loop" :default "none")) (:text "]"))
         "loop" '((:value (:var "loop")))
         "loop-index" '((:value (:get (:var "loop") "index")))
         "y" '((:text "[") (:value (:var "y" :default "none")) (:text "]"))
         "call-m" '((:value (:call-name "m" ())))
         "call-m-args" '((:value (:call-name "m" (1 (:kw "b" 2)))))
         "v-loop" '((:set "v" (:var "loop" :default "none")))
         "p-super" '((:text "[") (:block "b" (:text "P") (:call-super)) (:text "]"))
         more))

;;; ---- #30: (:include NAME :hide (NAME...)) ----

(deftest include-hide
  (check-include-rows
   `(("{% for x in [1] %}{% include 'x-loop' %}{% endfor %}: loop is not passed"
      ((:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop"))))) "[1|none]")
     ("without :hide the loop is visible (0.6.0)"
      ((:for ("x" (:list 1)) ((:include "loop-index")))) "1")
     ("a hidden name reads the render data"
      ((:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop"))))) "[1|D]"
      ,(ctx "loop" "D"))
     ("nested loops: both hidden"
      ((:for ("y" (:list 1)) ((:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop")))))))
      "[1|none]")
     ("any frame binding: a :let"
      ((:let (("y" 2)) (:include "y" :hide ("y")))) "[none]")
     ("a :set at the top level too"
      ((:set "y" 2) (:include "y" :hide ("y"))) "[none]")
     ("other names stay visible"
      ((:let (("y" 2)) (:include "y" :hide ("loop")))) "[2]")
     ("inside a macro"
      (:template (:macros (("m" () (:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop")))))))
                 (:call "m" ()))
      "[1|none]")
     ("in a block override"
      (:template (:extends "p-loop-block")
                 (:block "b" (:include "x-loop" :hide ("loop"))))
      "[1|none]")
     (":import with context hides it too"
      ((:for ("x" (:list 1))
        ((:value (:get (:import "v-loop" :with-context t :hide ("loop")) "v")))))
      "none"))
   :loader (lookup-loader "p-loop-block" '((:for ("x" (:list 1)) ((:block "b" (:text "B")))))))
  (dolist (mode +modes+)
    (let ((c (condition-of
              (lambda ()
                (render '((:for ("x" (:list 1)) ((:include "loop" :hide ("loop")))))
                        :env (env :cache nil :undefined :strict :loader (lookup-loader))
                        :mode mode))
              'template-undefined-error)))
      (ok (and c (equal (template-error-variable c) "loop"))
          (format nil "~(~A~): a hidden name is undefined under :strict" mode)))))

;;; ---- #35: :hide-scope :inner (0.8.0) ----
;;; Jinja 3.1.6: a top-level {% set loop %} still reaches an include inside a
;;; for; the for's own loop does not.

(deftest include-hide-scope-inner
  (check-include-rows
   `(("{% set loop = 'S' %}{% for x in [1] %}{% include 'x-loop' %}{% endfor %}"
      ((:set "loop" "S") (:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop") :hide-scope :inner))))
      "[1|S]" ,(ctx "loop" "D"))
     ("the default :all still reads the render data (0.7.0)"
      ((:set "loop" "S") (:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop") :hide-scope :all))))
      "[1|D]" ,(ctx "loop" "D"))
     ("no top-level binding: the render data"
      ((:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop") :hide-scope :inner))))
      "[1|D]" ,(ctx "loop" "D"))
     ("at the top level the :set is visible"
      ((:set "loop" "S") (:include "loop" :hide ("loop") :hide-scope :inner))
      "S")
     ("an include in an include: the outer template's top-level :set"
      ((:set "loop" "S") (:for ("y" (:list 1)) ((:include "mid" :hide ("loop") :hide-scope :inner))))
      "[2|S]")
     ("inside a macro: the top-level frame at the call"
      (:template (:macros (("m" () (:for ("x" (:list 1))
                                         ((:include "x-loop" :hide ("loop") :hide-scope :inner))))))
                 (:set "loop" "S") (:call "m" ()))
      "[1|S]")
     (":import with context"
      ((:set "loop" "S")
       (:for ("x" (:list 1))
             ((:value (:get (:import "v-loop" :with-context t :hide ("loop") :hide-scope :inner) "v")))))
      "S"))
   :loader (lookup-loader "mid" '((:for ("x" (:list 2))
                                        ((:include "x-loop" :hide ("loop") :hide-scope :inner)))))))

;;; ---- #39: :hide-scope :loop (0.9.0) ----
;;; Jinja 3.1.6: only a for's own loop is kept from an include / import with
;;; context; a {% with loop %} around the for is passed.

(deftest include-hide-scope-loop
  (check-include-rows
   `(("{% with loop = 'W' %}{% for x in [1] %}{% include 'x-loop' %}..."
      ((:let (("loop" "W")) (:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop") :hide-scope :loop)))))
      "[1|W]" ,(ctx "loop" "D"))
     (":inner skips the :let (0.8.0)"
      ((:let (("loop" "W")) (:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop") :hide-scope :inner)))))
      "[1|D]" ,(ctx "loop" "D"))
     ("a top-level :set"
      ((:set "loop" "S") (:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop") :hide-scope :loop))))
      "[1|S]" ,(ctx "loop" "D"))
     ("a :let inside the for"
      ((:for ("x" (:list 1)) ((:let (("loop" "W")) (:include "x-loop" :hide ("loop") :hide-scope :loop)))))
      "[1|W]" ,(ctx "loop" "D"))
     ("nested loops, no binding: the render data"
      ((:for ("y" (:list 1)) ((:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop") :hide-scope :loop))))))
      "[1|D]" ,(ctx "loop" "D"))
     ("nested loops under a :let"
      ((:let (("loop" "W"))
             (:for ("y" (:list 1)) ((:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop") :hide-scope :loop)))))))
      "[1|W]" ,(ctx "loop" "D"))
     ("a :let between two loops"
      ((:for ("y" (:list 1))
             ((:let (("loop" "W"))
                    (:for ("x" (:list 1)) ((:include "x-loop" :hide ("loop") :hide-scope :loop)))))))
      "[1|W]" ,(ctx "loop" "D"))
     ("an include in an include"
      ((:let (("loop" "W")) (:for ("x" (:list 1)) ((:include "mid-loop" :hide ("loop") :hide-scope :loop)))))
      "[2|W]" ,(ctx "loop" "D"))
     ("inside a macro"
      (:template (:macros (("m" () (:let (("loop" "W"))
                                         (:for ("x" (:list 1))
                                               ((:include "x-loop" :hide ("loop") :hide-scope :loop)))))))
                 (:call "m" ()))
      "[1|W]" ,(ctx "loop" "D"))
     ("a hidden for target"
      ((:let (("x" "W")) (:for ("x" (:list 1)) ((:include "y-x" :hide ("x") :hide-scope :loop)))))
      "[W]")
     ("other names stay visible"
      ((:let (("y" 2)) (:for ("x" (:list 1)) ((:include "y" :hide ("loop") :hide-scope :loop)))))
      "[2]")
     (":import with context"
      ((:let (("loop" "W"))
             (:for ("x" (:list 1))
                   ((:value (:get (:import "v-loop" :with-context t :hide ("loop") :hide-scope :loop) "v"))))))
      "W" ,(ctx "loop" "D")))
   :loader (lookup-loader "mid-loop" '((:for ("x" (:list 2))
                                             ((:include "x-loop" :hide ("loop") :hide-scope :loop))))
                          "y-x" '((:text "[") (:value (:var "x" :default "none")) (:text "]")))))

;;; ---- #31: (:call-name NAME (ARG...)) ----

(defparameter +m-macros+
  '(("m" ("a" ("b" 0)) (:text "M") (:value (:var "a" :default "")) (:value (:var "b")))))

(deftest call-name
  (check-include-rows
   `(("a macro value bound to the name"
      (:template (:macros ,+m-macros+)
                 (:let (("m" (:macro "m"))) (:value (:call-name "m" (1 (:kw "b" 2))))))
      "M12")
     ("{% macro m() %}M{% endmacro %}{% include 'call-m' %}"
      (:template (:macros ,+m-macros+)
                 (:let (("m" (:macro "m"))) (:include "call-m")))
      "M0")
     ("arguments reach the macro through an include"
      (:template (:macros ,+m-macros+)
                 (:let (("m" (:macro "m"))) (:include "call-m-args")))
      "M12")
     ("unbound: the global"
      ((:value (:call-name "t-hello" ()))) "hello")
     ("global arguments, keywords included"
      ((:value (:call-name "t-join2" (1 2 (:kw "sep" "+"))))) "1+2")
     ("a variable shadows the global"
      (:template (:macros ,+m-macros+)
                 (:let (("t-hello" (:macro "m"))) (:value (:call-name "t-hello" ()))))
      "M0")
     ("a macro value in the render data"
      ((:value (:call-name "m" ()))) "M0"
      ,(ctx "m" (render-macro-value)))
     ("in an expression, short-circuited"
      ((:value (:or "a" (:call-name "zz" ())))) "a"))
   :loader (lookup-loader))
  (dolist (mode +modes+)
    (let ((m (string-downcase mode)))
      (dolist (undefined '(:lenient :strict))
        (let ((c (condition-of (lambda ()
                                 (render '((:value (:call-name "zz" ())))
                                         :env (env :cache nil :undefined undefined) :mode mode))
                               'template-undefined-error)))
          (ok (and c (equal (template-error-variable c) "zz"))
              (format nil "~A, ~(~A~): neither bound nor a global" m undefined))))
      (ok (equal (handler-bind ((template-undefined-error
                                  (lambda (c) (declare (ignore c)) (use-value "U"))))
                   (render '((:text "a") (:value (:call-name "zz" ())) (:text "b"))
                           :env (env :cache nil) :mode mode))
                 "aUb")
          (format nil "~A: USE-VALUE" m))
      (ok (equal (handler-bind ((template-undefined-error #'continue))
                   (render '((:text "a") (:value (:call-name "zz" ())) (:text "b"))
                           :env (env :cache nil) :mode mode))
                 "ab")
          (format nil "~A: CONTINUE, undefined" m))
      (let ((c (condition-of (lambda ()
                               (render '((:value (:call-name "m" ())))
                                       :data (ctx "m" 1) :env (env :cache nil) :mode mode))
                             'template-render-error)))
        (ok (and c (search "Not a macro" (princ-to-string c)))
            (format nil "~A: a bound value that is not a macro" m))))))

(defun render-macro-value ()
  "A TEMPLATE-MACRO taken out of a render, for render data."
  (let ((box nil))
    (render `(:template (:macros ,+m-macros+) (:value (:global "t-keep" (:macro "m"))))
            :env (env :cache nil
                      :globals (list (list "t-keep" (lambda (v) (setf box v) "") :safe t))))
    box))

;;; ---- #32: (:call-super) with no next definition ----

(deftest call-super-undefined
  (dolist (mode +modes+)
    (let ((m (string-downcase mode)))
      (flet ((run (ir) (render ir :env (env :cache nil :loader (lookup-loader)) :mode mode)))
        (dolist (row `(("a root template" ((:block "b" (:text "[") (:call-super) (:text "]"))))
                       ("inside a capture" ((:block "b" (:value (:capture (:call-super))))))
                       ("the parent's own body, from a child"
                        (:template (:extends "p-super") (:block "c" (:text "C"))))
                       ("a child's super reaching the parent's super"
                        (:template (:extends "p-super") (:block "b" (:text "C") (:call-super))))))
          (destructuring-bind (description ir) row
            (let ((c (condition-of (lambda () (run ir)) 'template-undefined-error)))
              (ok (and c (equal (template-error-variable c) "b")
                       (equal (template-error-message c) "there is no parent block called 'b'.")
                       (search "there is no parent block called 'b'." (princ-to-string c)))
                  (format nil "~A: ~A" m description)))))
        (ok (equal (handler-bind ((template-undefined-error #'continue))
                     (run '((:block "b" (:text "a") (:call-super) (:text "b")))))
                   "ab")
            (format nil "~A: CONTINUE renders nothing" m))
        (ok (equal (handler-bind ((template-undefined-error
                                    (lambda (c) (declare (ignore c)) (use-value "S"))))
                     (run '((:block "b" (:text "a") (:call-super) (:text "b")))))
                   "aSb")
            (format nil "~A: USE-VALUE renders the value" m))
        (ok (equal (run '(:template (:extends "p-super") (:block "b" (:text "C"))))
                   "[C]")
            (format nil "~A: no super, no error" m))))))

;;; ---- validation ----

(deftest name-lookup-validation
  (dolist (ir '(((:include "i" :hide "loop"))
                ((:include "i" :hide (1)))
                ((:include "i" :hide ("a") :hide ("b")))
                ((:include "i" :with-context nil :hide ("loop")))
                ((:value (:import "i" :hide ("loop"))))
                ((:value (:import "i" :with-context t :hide (:var "x"))))
                ;; 0.8.0 :hide-scope (#35)
                ((:include "i" :hide ("loop") :hide-scope :outer))
                ((:value (:import "i" :with-context nil :hide ("loop") :hide-scope :loop)))
                ((:include "i" :hide-scope :loop))
                ((:include "i" :hide-scope :inner))
                ((:include "i" :hide ("loop") :hide-scope :inner :hide-scope :all))
                ((:value (:import "i" :with-context t :hide-scope :inner)))
                ((:value (:import "i" :with-context t :hide ("loop") :hide-scope t)))
                ((:value (:call-name "m")))
                ((:value (:call-name 1 ())))
                ((:value (:call-name "m" () ())))
                ((:value (:call-name "m" 1)))))
    (ok (condition-of (lambda () (validate-ir ir)) 'template-syntax-error) (prin1-to-string ir)))
  (dolist (ir '(((:include "i" :hide ("loop")))
                ((:include "i" :hide ()))
                ((:include "i" :hide ("loop") :hide-scope :inner))
                ((:value (:import "i" :with-context t :hide ("loop") :hide-scope :loop)))
                ((:include "i" :hide ("loop") :hide-scope :loop))
                ((:value (:import "i" :with-context t :hide ("loop"))))
                ((:value (:import "i" :with-context t :hide ("loop") :hide-scope :all)))
                ((:value (:call-name "m" ())))
                ((:value (:call-name "t-hello" (1 (:kw "a" 2)))))))
    (ok (equal (handler-case (validate-template ir :profile :untrusted) (error (c) c)) ir)
        (format nil ":untrusted allows ~S" ir)))
  (let ((c (condition-of (lambda ()
                           (validate-template '((:value (:call-name "t-unsafe" ())))
                                              :profile :untrusted))
                         'template-forbidden-error)))
    (ok (and c (eq (template-error-kind c) :global))
        ":untrusted refuses a call-name that may reach an unsafe global"))
  (ok (condition-of (lambda ()
                      (validate-template '((:value (:call-name "m" ((:lisp 1)))))
                                         :profile :untrusted))
                    'template-forbidden-error)
      "arguments are validated")
  (let* ((policy (stack-policy:parse-policy
                  '(defpolicy no-call-name (:default :permit)
                    (forbid :action "op" :resource "call-name"))))
         (c (condition-of (lambda () (validate-template '((:value (:call-name "m" ())))
                                                        :profile policy))
                          'template-forbidden-error)))
    (ok (and c (eq (template-error-kind c) :op)) "a policy can forbid call-name")))
