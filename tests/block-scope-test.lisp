(in-package #:template-protocol/tests)

;;; 0.6.0: block and include options a front end selects (Jinja 3.1
;;; reference outputs, recorded with jinja2 3.1): includes that start with
;;; no override layers (#21), unscoped blocks (#22), (:block-ref NAME) and
;;; (:call-super) with no next definition (#23), includes without context
;;; and macros passed to an include (#24). Rules: the "0.6.0 ADDITIONS"
;;; section of src/ir.lisp. Every rendering case runs in both modes.

(define-template-global ("t-hello" :safe t) ()
  "hello")

(defparameter +base-tu+
  '((:text "A") (:block "t" (:text "T")) (:text "B") (:block "u" (:text "U")) (:text "C"))
  "Jinja: A{% block t %}T{% endblock %}B{% block u %}U{% endblock %}C")

(defun scope-loader (&rest more)
  (apply #'loader
         "base" '((:text "A") (:block "t" :scoped nil (:text "T")) (:text "B"))
         "base-tu" +base-tu+
         "bracket" '((:text "[") (:block "t" :scoped nil (:text "T")) (:text "]"))
         "i" '((:block "t" :scoped nil (:text "I")))
         "i-extends" '(:template (:extends "bracket") (:block "t" :scoped nil (:text "I")))
         "xy" '((:text "[") (:value (:var "x")) (:text "|") (:value (:var "y")) (:text "]"))
         "hello" '((:text "[") (:value (:global "t-hello")) (:text "]"))
         "call-m" '((:value (:call-expr (:var "m") ())))
         "self" '((:text "x") (:include "self"))
         "self-fresh" '((:text "x") (:include "self-fresh" :with-context nil))
         "loop-unscoped" '((:for ("i" (:list 1 2))
                                 ((:block "b" :scoped nil (:text "<") (:value (:var "i")) (:text ">")))))
         "loop-scoped" '((:for ("i" (:list 1 2))
                               ((:block "b" :scoped t (:text "<") (:value (:var "i")) (:text ">")))))
         "slot-u" '((:text "[") (:block "u" :scoped nil) (:text "]"))
         "t-bar-u" '((:block "t" :scoped nil (:text "T")) (:text "|") (:block "u" :scoped nil))
         "wrap" '((:include "i-v"))
         "wrap-fresh" '((:include "i-v" :inherit-blocks nil))
         "i-v" '((:block "v" (:text "I")))
         "x-block" '((:block "b" :scoped nil (:value (:var "x"))))
         more))

;;; ---- #21: an include that starts with no override layers ----

(deftest include-own-blocks
  (check-include-rows
   `(("{% block t %}{% include 'i' %}{% endblock %} in a child of base"
      (:template (:extends "base")
                 (:block "t" :scoped nil (:include "i" :inherit-blocks nil)))
      "AIB")
     ("an included template that extends another one keeps its own layers"
      (:template (:extends "bracket")
                 (:block "t" :scoped nil (:text "<") (:include "i-extends" :inherit-blocks nil)
                         (:text ">")))
      "[<[I]>]")
     (":inherit-blocks nil with :blocks: only those"
      (:template (:extends "base")
                 (:block "t" (:include "bracket" :inherit-blocks nil :blocks (("t" (:text "O"))))))
      "A[O]B")
     ("the default passes the layers through a plain include (Mustache)"
      ((:include "wrap" :blocks (("v" (:text "O"))))) "O")
     (":inherit-blocks nil stops them"
      ((:include "wrap-fresh" :blocks (("v" (:text "O"))))) "I"))
   :loader (scope-loader))
  (dolist (mode +modes+)
    (let ((m (string-downcase mode)))
      (flet ((limit-of (ir &rest env-args)
               (let ((c (condition-of
                         (lambda ()
                           (render ir :env (apply #'env :cache nil :loader (scope-loader) env-args)
                                      :mode mode))
                         'template-limit-exceeded)))
                 (and c (template-error-limit c)))))
        (ok (eq (limit-of '(:template (:extends "base") (:block "t" (:include "i"))))
                :include-depth)
            (format nil "~A: an include inheriting its own override stops at :include-depth" m))
        (ok (eq (limit-of '((:include "self"))) :include-depth)
            (format nil "~A: :untrusted bounds :include-depth by default" m))
        (ok (eq (limit-of '((:include "self")) :profile :trusted :limits '(:include-depth 5))
                :include-depth)
            (format nil "~A: a given :include-depth applies" m))))))

;;; ---- #22: unscoped blocks ----

(deftest unscoped-blocks
  (check-include-rows
   `(("{% for i in [1,2] %}{% block b %}[{{ i }}]{% endblock %}{% endfor %}"
      ((:for ("i" (:list 1 2)) ((:block "b" :scoped nil (:text "[") (:value (:var "i")) (:text "]")))))
      "[][]")
     ("{% block b scoped %}"
      ((:for ("i" (:list 1 2)) ((:block "b" :scoped t (:text "[") (:value (:var "i")) (:text "]")))))
      "[1][2]")
     ("top-level names and the data, not a loop's sets"
      ((:set "x" 1)
       (:for ("i" (:list 1))
             ((:set "y" 2)
              (:block "b" :scoped nil (:text "[") (:value (:var "x")) (:value (:var "y"))
                      (:value (:var "d")) (:text "]")))))
      "[13]" ,(ctx "d" 3))
     ("top-level values when the block renders"
      ((:set "x" 1) (:block "b" :scoped nil (:value (:var "x")))
       (:set "x" 2) (:block "c" :scoped nil (:value (:var "x"))))
      "12")
     ("a top-level name set again inside a loop"
      ((:set "x" 1)
       (:for ("i" (:list 1)) ((:set "x" 2) (:block "b" :scoped nil (:value (:var "x"))))))
      "1")
     ("{% with %}" ((:let (("w" 5)) (:block "b" :scoped nil (:text "[") (:value (:var "w")) (:text "]"))))
      "[]")
     ("a set inside does not leak"
      ((:block "b" :scoped nil (:set "x" 1)) (:text "[") (:value (:var "x")) (:text "]"))
      "[]")
     ("inside a macro: the top level, not the parameters"
      (:template (:macros (("m" ("p") (:block "b" :scoped nil (:value (:var "p")) (:value (:var "t"))))))
                 (:set "t" "T") (:call "m" ("P")))
      "T")
     ("an override at an unscoped site sees the site's top level"
      (:template (:extends "loop-unscoped")
                 (:block "b" :scoped nil (:text "(") (:value (:var "i")) (:text ")")))
      "()()")
     ("an override at a scoped site sees the site's locals"
      (:template (:extends "loop-scoped")
                 (:block "b" :scoped nil (:text "(") (:value (:var "i")) (:text ")")))
      "(1)(2)")
     ("an included template's unscoped block sees the include's view"
      ((:for ("i" (:list 1)) ((:let (("x" "X")) (:include "x-block"))))) "X"))
   :loader (scope-loader)))

;;; ---- #23: (:block-ref NAME), (:call-super) with no next definition ----

(deftest block-ref
  (check-include-rows
   `(("{{ self.t() }} of a block only the parent defines"
      (:template (:extends "base-tu") (:block "u" :scoped nil (:block-ref "t")))
      "ATBTC")
     ("the child's definition, its super the parent's"
      (:template (:extends "base-tu")
                 (:block "t" :scoped nil (:text "t") (:call-super))
                 (:block "u" :scoped nil (:block-ref "t")))
      "AtTBtTC")
     ("in the same template" ((:block "t" :scoped nil (:text "T")) (:block-ref "t")) "TT")
     ("a block only the child defines"
      (:template (:extends "slot-u")
                 (:block "n" :scoped nil (:text "N"))
                 (:block "u" :scoped nil (:block-ref "n")))
      "[N]")
     ("super through a reference"
      (:template (:extends "t-bar-u")
                 (:block "u" :scoped nil (:block-ref "t"))
                 (:block "t" :scoped nil (:text "c") (:call-super)))
      "cT|cT")
     ("the top level, not a loop's locals"
      ((:block "t" :scoped nil (:text "[") (:value (:var "i")) (:text "]"))
       (:for ("i" (:list 1)) ((:block-ref "t"))))
      "[][]")
     ("a scoped block's own body, referenced from a loop, sees the top level"
      ((:set "x" "X") (:block "t" (:value (:var "x"))) (:for ("x" (:list 1)) ((:block-ref "t"))))
      "XX")
     ("inside a macro"
      (:template (:macros (("m" () (:block-ref "t"))))
                 (:block "t" :scoped nil (:text "T")) (:call "m" ()))
      "TT"))
   :loader (scope-loader))
  (dolist (mode +modes+)
    (let ((m (string-downcase mode)))
      (flet ((run (ir) (render ir :env (env :cache nil :loader (scope-loader)) :mode mode)))
        (ok (condition-of (lambda () (run '((:block-ref "zz")))) 'template-render-error)
            (format nil "~A: an unknown block" m))
        (ok (equal (handler-bind ((template-render-error #'continue))
                     (run '((:text "a") (:block-ref "zz") (:text "b"))))
                   "ab")
            (format nil "~A: CONTINUE renders nothing" m))
        (ok (condition-of (lambda () (run '((:block "b" (:call-super))))) 'template-undefined-error)
            (format nil "~A: (:call-super) with no next definition (0.7.0: undefined, #32)" m))
        (ok (equal (handler-bind ((template-undefined-error #'continue))
                     (run '((:block "b" (:text "a") (:call-super) (:text "b")))))
                   "ab")
            (format nil "~A: CONTINUE: super renders nothing" m))))))

;;; ---- #24: include without context; macros passed to an include ----

(deftest include-context
  (check-include-rows
   `(("{% set y = 2 %}{% include 'xy' without context %}"
      ((:set "y" 2) (:include "xy" :with-context nil)) "[|]" ,(ctx "x" 1))
     ("globals stay" ((:include "hello" :with-context nil)) "[hello]")
     ("its blocks are its own"
      (:template (:extends "base") (:block "t" :scoped nil (:include "i" :with-context nil)))
      "AIB")
     ("with context (default): variables and data"
      ((:set "y" 2) (:include "xy")) "[1|2]" ,(ctx "x" 1))
     ("{% macro m() %}M{% endmacro %}{% include 'call-m' %}: the front end binds the macro"
      (:template (:macros (("m" () (:text "M"))))
                 (:let (("m" (:macro "m"))) (:include "call-m")))
      "M"))
   :loader (scope-loader))
  (dolist (mode +modes+)
    (let ((c (condition-of (lambda ()
                             (render '((:include "self-fresh" :with-context nil))
                                     :env (env :cache nil :loader (scope-loader)) :mode mode))
                           'template-limit-exceeded)))
      (ok (and c (eq (template-error-limit c) :include-depth))
          (format nil "~(~A~): includes without context count against :include-depth" mode)))))

;;; ---- validation ----

(deftest block-scope-validation
  (dolist (ir '(((:block "b" :scoped 3))
                ((:block "b" :bogus t))
                ((:block "b" :scoped))
                ((:block "b" :scoped nil :scoped t))
                ((:for ("x" (:var "xs")) ((:block "b" :scoped nil (:break)))))
                ((:for ("x" (:var "xs") :recursive t)
                  ((:block "b" :scoped nil (:value (:recurse (:var "x")))))))
                ((:block-ref))
                ((:block-ref 1))
                ((:block-ref "a" "b"))
                ((:include "i" :inherit-blocks 3))
                ((:include "i" :with-context 3))
                ((:include "i" :with-context nil :blocks (("b" (:text "x")))))))
    (ok (condition-of (lambda () (validate-ir ir)) 'template-syntax-error) (prin1-to-string ir)))
  (dolist (ir '(((:block "b" :scoped nil (:text "x")))
                ((:block "b" :scoped t (:call-super)))
                ((:for ("x" (:var "xs")) ((:block "b" :scoped t (:break)))))
                ((:block "b" :scoped nil (:call-super) (:at 1 2)))
                ((:block-ref "b"))
                ((:include "i" :inherit-blocks nil :with-context nil :ignore-missing t))
                ((:include "i" :inherit-blocks nil :blocks (("b" (:text "x")))))))
    (ok (equal (handler-case (validate-template ir :profile :untrusted) (error (c) c)) ir)
        (format nil ":untrusted allows ~S" ir)))
  (let* ((policy (stack-policy:parse-policy
                  '(defpolicy no-block-ref (:default :permit)
                    (forbid :action "op" :resource "block-ref"))))
         (c (condition-of (lambda () (validate-template '((:block-ref "b")) :profile policy))
                          'template-forbidden-error)))
    (ok (and c (eq (template-error-kind c) :op)) "a policy can forbid block-ref")))
