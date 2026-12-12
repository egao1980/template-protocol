(in-package #:template-protocol/tests)

;;; 0.5.0: macros as values, imported templates (modules), callees that
;;; are expressions, an :extends that is an expression
;;; (template-protocol#20). Brief: cl-stack docs/capabilities/template.md,
;;; "Imports and macro values (0.5.0)". Every rendering case runs in both
;;; modes. Helpers: support.lisp, support-ir2.lisp, include-test.lisp.

(define-template-filter ("t-kind" :safe t) (x)
  (cond ((typep x 'template-macro) "macro")
        ((typep x 'template-module) "module")
        (t "other")))

(define-template-filter ("t-macro-name" :safe t) (x)
  (template-macro-name x))

(defparameter +lib+
  '(:template
    (:macros (("hi" ("n") (:text "hi ") (:value (:var "n")))
              ("twice" ("n") (:call "hi" ((:var "n"))) (:call "hi" ((:var "n"))))
              ("box" () (:text "<") (:call "caller" ()) (:text ">"))
              ("each" ("xs") (:for ("x" (:var "xs")) ((:call "caller" ((:var "x"))))))
              ("see" () (:text "[") (:value (:var "x")) (:text "]"))
              ("title" () (:value (:var "t")))
              ("boom" () (:raise "boom"))
              ("_private" () (:text "P"))
              ("self" ("n") (:value (:var "n"))
               (:if (:op ">" (:var "n") 0)
                    ((:call (:macro "self") ((:op "-" (:var "n") 1))))))
              ("forever" () (:call (:macro "forever") ()))))
    (:set "t" "T")
    (:set "_hidden" "H")
    (:text "body"))
  "A library template: macros, top-level names, body output.")

(defparameter +lib2+
  '(:template
    (:macros (("wrap" ("n") (:text "(") (:call (:get (:var "inner") "hi") ((:var "n")))
               (:text ")"))))
    (:set "inner" (:import "lib")))
  "A library that imports another one and uses it from a macro.")

(defun import-loader (&rest more)
  (apply #'loader "lib" +lib+ "lib2" +lib2+
         "parent" '((:text "<") (:block "b" (:text "D")) (:text "|")
                    (:block "e" (:text "e")) (:text ">"))
         "child" '(:template (:extends "parent") (:block "b" (:text "C")))
         "evil" '((:value (:lisp (+ 1 2))))
         "selfimport" '((:set "m" (:import "selfimport")))
         more))

(defun import-env (&rest args)
  (apply #'env :cache nil :loader (import-loader) args))

(defparameter +f+ '(:set "f" (:import "lib")))

;;; ---- imports, macro values, callee expressions ----

(deftest import-table
  (check-include-rows
   `(("{% import 'lib' as f %}{{ f.hi('Al') }}"
      (,+f+ (:call (:get (:var "f") "hi") ("Al"))) "hi Al")
     ("a keyword argument" (,+f+ (:call (:get (:var "f") "hi") ((:kw "n" "K")))) "hi K")
     (":call-expr: the output as a value"
      (,+f+ (:value (:filter "t-upper" (:call-expr (:get (:var "f") "hi") ("bo"))))) "HI BO")
     ("the import's body output does not reach the importer"
      ((:text "a") ,+f+ (:text "b")) "ab")
     ("an imported macro calls its own template's macros by name"
      (,+f+ (:call (:get (:var "f") "twice") ("a"))) "hi ahi a")
     ("a caller body sees its call site"
      (,+f+ (:let (("y" "Y"))
              (:call (:get (:var "f") "box") () :caller ((:text "in ") (:value (:var "y"))))))
      "<in Y>")
     ("caller parameters"
      (,+f+ (:call (:get (:var "f") "each") ((:list 1 2))
                   :caller ((:value (:var "v")) (:text ";")) :caller-params ("v")))
      "1;2;")
     ("without context the module sees no render data"
      (,+f+ (:call (:get (:var "f") "see") ())) "[]" ,(ctx "x" "D"))
     ("with context: the render data"
      ((:set "f" (:import "lib" :with-context t)) (:call (:get (:var "f") "see") ()))
      "[D]" ,(ctx "x" "D"))
     ("with context: the variables visible at the import"
      ((:let (("x" "L"))
         (:set "f" (:import "lib" :with-context t))
         (:call (:get (:var "f") "see") ())))
      "[L]" ,(ctx "x" "D"))
     ("an imported macro sees its module's top-level names"
      (,+f+ (:call (:get (:var "f") "title") ())) "T" ,(ctx "t" "data"))
     ("the module exports top-level :set names" (,+f+ (:value (:get (:var "f") "t"))) "T")
     ("names starting with _ are private"
      (,+f+ (:value (:get (:var "f") "_hidden")) (:value (:get (:var "f") "_private"))) "")
     ("a module renders as its body's output" (,+f+ (:value (:var "f"))) "body")
     ("a dynamic name; a sequence: the first found"
      ((:set "f" (:import (:list "nope" (:var "n")))) (:call (:get (:var "f") "hi") ("x")))
      "hi x" ,(ctx "n" "lib"))
     ("{% from 'lib' import hi as h %}"
      ((:set " m" (:import "lib")) (:set "h" (:get (:var " m") "hi")) (:call (:var "h") ("x")))
      "hi x")
     ("macro values in a loop"
      (,+f+ (:for ("n" (:list "a" "b")) ((:call (:get (:var "f") "hi") ((:var "n"))))))
      "hi ahi b")
     ("an imported macro calls itself through (:macro …)"
      (,+f+ (:call (:get (:var "f") "self") (2))) "210")
     ("an imported template imports another one"
      ((:set "g" (:import "lib2")) (:call (:get (:var "g") "wrap") ("q"))) "(hi q)")
     ("value kinds"
      (,+f+ (:value (:filter "t-kind" (:var "f"))) (:text " ")
            (:value (:filter "t-kind" (:get (:var "f") "hi"))) (:text " ")
            (:value (:filter "t-macro-name" (:get (:var "f") "hi"))))
      "module macro hi"))
   :profile :untrusted
   :loader (import-loader)))

(deftest macro-value-table
  (check-include-rows
   `(("(:macro NAME) passed to another macro"
      (:template (:macros (("m" ("a") (:text "m") (:value (:var "a")))
                           ("apply" ("fn") (:call (:var "fn") ("z")))))
                 (:call "apply" ((:macro "m"))))
      "mz")
     ("{% set g = m %}{{ g() }}"
      (:template (:macros (("m" () (:text "M"))))
                 (:set "g" (:macro "m")) (:value (:call-expr (:var "g") ())))
      "M")
     ("a macro value closes over the top-level frame, not the caller's locals"
      (:template (:macros (("m" () (:value (:var "t")))))
                 (:set "t" "top")
                 (:for ("i" (:list 1)) ((:set "t" "loop") (:call (:macro "m") ()))))
      "top")
     ("a macro value with a caller"
      (:template (:macros (("m" () (:text "[") (:call "caller" ()) (:text "]"))))
                 (:call (:macro "m") () :caller ((:text "c"))))
      "[c]")
     ("short-circuit: a callee expression is not evaluated"
      (:template (:macros (("m" () (:value (:global "t-tick")) (:text "M"))))
                 (:value (:or "a" (:call-expr (:macro "m") ()))))
      "a"))
   :profile :untrusted))

(deftest import-errors
  (dolist (mode +modes+)
    (let ((m (string-downcase mode)))
      (flet ((run (ir &rest args)
               (render ir :env (apply #'import-env args) :mode mode
                          :data (ctx "s" "str"))))
        (ok (condition-of (lambda () (run '((:call (:var "s") ())))) 'template-render-error)
            (format nil "~A: a callee that is not a macro" m))
        (ok (equal (handler-bind ((template-render-error #'continue))
                     (run '((:text "a") (:call (:var "s") ()) (:text "b"))))
                   "ab")
            (format nil "~A: CONTINUE renders nothing" m))
        (ok (condition-of (lambda () (run `(,+f+ (:call (:get (:var "f") "nope") ()))))
                          'template-undefined-error)
            (format nil "~A: an undefined callee" m))
        (ok (condition-of (lambda () (run `(,+f+ (:call (:get (:var "f") "_private") ()))))
                          'template-undefined-error)
            (format nil "~A: a private macro is not exported" m))
        (ok (condition-of (lambda () (run '((:value (:macro "zz"))))) 'template-render-error)
            (format nil "~A: (:macro NAME) of an unknown macro" m))
        (let ((c (condition-of (lambda () (run `(,+f+ (:call (:get (:var "f") "boom") ()))))
                               'template-render-error)))
          (ok (and c (equal (template-error-name c) "lib"))
              (format nil "~A: an error inside an imported macro names its template" m)))
        (let ((c (condition-of (lambda () (run '((:set "f" (:import "nope")))))
                               'template-not-found)))
          (ok (and c (equal (template-error-name c) "nope"))
              (format nil "~A: an import the loader lacks" m)))
        (ok (equal (handler-bind ((template-not-found
                                    (lambda (c) (declare (ignore c))
                                      (use-value '(:template (:macros (("hi" () (:text "U")))))))))
                     (run '((:set "f" (:import "nope")) (:call (:get (:var "f") "hi") ()))))
                   "U")
            (format nil "~A: USE-VALUE gives a source" m))
        (ok (equal (handler-bind ((template-not-found #'continue))
                     (run '((:set "f" (:import "nope")) (:text "ok") (:value (:var "f")))))
                   "ok")
            (format nil "~A: CONTINUE: the import is undefined" m))
        (let ((c (condition-of (lambda () (run `(,+f+ (:call (:get (:var "f") "forever") ()))
                                                :limits '(:recursion 10)))
                               'template-limit-exceeded)))
          (ok (and c (eq (template-error-limit c) :recursion))
              (format nil "~A: macro values count against :recursion" m)))
        (let ((c (condition-of (lambda () (run '((:set "m" (:import "selfimport")))
                                                :limits '(:include-depth 3)))
                               'template-limit-exceeded)))
          (ok (and c (eq (template-error-limit c) :include-depth))
              (format nil "~A: imports count against :include-depth" m)))
        (ok (condition-of (lambda () (run '((:set "m" (:import "evil"))) :profile :untrusted))
                          'template-forbidden-error)
            (format nil "~A: what is imported is validated with the profile" m))))))

;;; ---- an :extends expression ----

(deftest dynamic-extends
  (check-include-rows
   `(("{% extends layout %}"
      (:template (:extends (:var "layout")) (:text "ignored") (:block "b" (:text "X")))
      "<X|e>" ,(ctx "layout" "parent"))
     ("a list: the first found"
      (:template (:extends (:list "nope" "parent")) (:block "b" (:text "X") (:call-super)))
      "<XD|e>")
     ("multi-level through an expression"
      (:template (:extends (:var "layout")) (:block "e" (:text "E")))
      "<C|E>" ,(ctx "layout" "child"))
     ("a string still works"
      (:template (:extends "parent") (:block "e" (:text "E"))) "<D|E>"))
   :profile :untrusted
   :loader (import-loader))
  (dolist (mode +modes+)
    (let ((c (condition-of (lambda ()
                             (render '(:template (:extends (:var "layout")))
                                     :env (import-env) :mode mode :data (ctx "layout" "nope")))
                           'template-not-found)))
      (ok (and c (equal (template-error-name c) "nope"))
          (format nil "~(~A~): a parent the loader lacks" mode)))))

;;; ---- validation ----

(deftest import-validation
  (dolist (ir '(((:value (:import)))
                ((:value (:import "f" :bogus 1)))
                ((:value (:import "f" :with-context 3)))
                ((:value (:macro)))
                ((:value (:macro 1)))
                ((:value (:macro "a" "b")))
                ((:call 3 ()))
                ((:call :m ()))
                ((:value (:call-expr 3 ())))
                (:template (:extends :foo))
                (:template (:extends 3))))
    (ok (condition-of (lambda () (validate-ir ir)) 'template-syntax-error) (prin1-to-string ir)))
  (dolist (ir '(((:call (:bogus) ()))
                (:template (:extends (:bogus)))))
    (let ((c (condition-of (lambda () (validate-ir ir)) 'template-forbidden-error)))
      (ok (and c (eq (template-error-kind c) :op)) (prin1-to-string ir))))
  (dolist (ir '(((:value (:import "f")))
                ((:value (:import "f" :with-context t)))
                ((:value (:import (:var "n") :with-context nil)))
                ((:value (:macro "m")))
                ((:call (:get (:var "f") "m") ("a" (:kw "k" 1))
                  :caller ((:text "c")) :caller-params ("x")))
                ((:value (:call-expr (:var "g") ())))
                (:template (:extends (:var "layout")) (:block "b" (:text "x")))
                (:template (:extends (:list "a" "b")))))
    (ok (equal (handler-case (validate-template ir :profile :untrusted) (error (c) c)) ir)
        (format nil ":untrusted allows ~S" ir)))
  (dolist (ir '(((:call (:lisp 1) ()))
                ((:value (:call-expr (:lisp 1) ())))
                ((:value (:import (:lisp "x"))))
                (:template (:extends (:lisp "p")))))
    (ok (condition-of (lambda () (validate-template ir :profile :untrusted))
                      'template-forbidden-error)
        (format nil ":untrusted refuses ~S" ir)))
  (loop for (name ir) in '(("import" ((:value (:import "f"))))
                           ("macro" ((:value (:macro "m"))))
                           ("var" (:template (:extends (:var "layout")))))
        do (let* ((policy (stack-policy:parse-policy
                           `(defpolicy no-new-op (:default :permit)
                              (forbid :action "op" :resource ,name))))
                  (c (condition-of (lambda () (validate-template ir :profile policy))
                                   'template-forbidden-error)))
             (ok (and c (eq (template-error-kind c) :op))
                 (format nil "a policy forbidding ~S refuses ~S" name ir))))
  (ok (template-text-only-p '((:call (:var "f") ()) (:value (:import "f"))))
      "calls of macro values and imports are text"))
