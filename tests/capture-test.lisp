(in-package #:template-protocol/tests)

;;; 0.2.0 (:capture …), (:call-expr …), :caller-params. Rules: src/ir.lisp
;;; (NEW EXPRESSION FORMS, LIMITS), src/emitter.lisp (captures).

(defparameter +m-angle+
  '("m" ("a") (:text "<") (:value (:var "a")) (:text ">"))
  "{% macro m(a) %}<{{ a }}>{% endmacro %}")

(defparameter +m-tick+
  '("t" () (:value (:global "t-tick")) (:text "x"))
  "{% macro t() %}{{ t_tick() }}x{% endmacro %}: counts its calls in *TICKS*.")

(defparameter +capture-cases+
  `(("(:capture …) as a value"
     ((:value (:capture (:text "a") (:value 1))))
     "a1")
    ("{% set x %}hidden{% endset %}v  (a capture writes nothing itself)"
     ((:set "x" (:capture (:text "hidden"))) (:text "v"))
     "v")
    ("{% set x %}ab{% endset %}{{ x }}{{ x }}"
     ((:set "x" (:capture (:text "ab"))) (:value (:var "x")) (:value (:var "x")))
     "abab")
    ("{% set x | t_upper %}ab{{ y }}{% endset %}{{ x }}  (block set with a filter)"
     ((:set "x" (:filter "t-upper" (:capture (:text "ab") (:value (:var "y")))))
      (:value (:var "x")))
     "ABC" ,(ctx "y" "c"))
    ("{% set x %}{% for i in [1, 2] %}{{ i }}{% endfor %}{% endset %}[{{ x }}]"
     ((:set "x" (:capture (:for ("i" (:list 1 2)) ((:value (:var "i"))))))
      (:text "[") (:value (:var "x")) (:text "]"))
     "[12]")
    ("{{ m(1) }}"
     (:template (:macros (,+m-angle+)) (:value (:call-expr "m" (1))))
     "<1>")
    ("{{ m(1) | t_upper }}{{ m('b') ~ '!' }}"
     (:template (:macros (("m" ("a") (:text "m") (:value (:var "a")))))
      (:value (:filter "t-upper" (:call-expr "m" (1))))
      (:value (:op "~" (:call-expr "m" ("b")) "!")))
     "M1mb!")
    ("{% set s = m(1) %}[]{{ s }}{{ s }}  (the macro runs once, where the set is)"
     (:template (:macros (,+m-angle+))
      (:set "s" (:call-expr "m" (1))) (:text "[]") (:value (:var "s")) (:value (:var "s")))
     "[]<1><1>")
    ("{% macro wrap() %}[{{ caller() | t_upper }}]{% endmacro %}{% call wrap() %}ab{% endcall %}"
     (:template (:macros (("wrap" () (:text "[")
                           (:value (:filter "t-upper" (:call-expr "caller" ())))
                           (:text "]"))))
      (:call "wrap" () :caller ((:text "ab"))))
     "[AB]")
    ("(:call-expr …) with a :caller (for front ends that allow it)"
     (:template (:macros (("wrap" () (:text "[") (:call "caller" ()) (:text "]"))))
      (:value (:filter "t-upper" (:call-expr "wrap" () :caller ((:text "c"))))))
     "[C]")
    ("{% macro list(xs) %}{% for x in xs %}{{ caller(x) }}{% endfor %}{% endmacro %}{% call(v) list([1, 2]) %}<{{ v }}>{% endcall %}"
     (:template (:macros (("list" ("xs")
                           (:for ("x" (:var "xs")) ((:value (:call-expr "caller" ((:var "x")))))))))
      (:call "list" ((:list 1 2)) :caller ((:text "<") (:value (:var "v")) (:text ">"))
                                  :caller-params ("v")))
     "<1><2>")
    ("{% call(v, w='d') m() %}{{ v }}{{ w }}{% endcall %} with caller(1) and caller(2, 'e')"
     (:template (:macros (("m" () (:call "caller" (1)) (:text "|")
                           (:call "caller" (2 (:kw "w" "e"))))))
      (:call "m" () :caller ((:value (:var "v")) (:value (:var "w")))
                    :caller-params ("v" ("w" "d"))))
     "1d|2e")
    ("caller parameters shadow the call site only inside the caller body"
     (:template (:macros (("m" () (:call "caller" ("in")))))
      (:set "v" "out")
      (:call "m" () :caller ((:value (:var "v"))) :caller-params ("v"))
      (:value (:var "v")))
     "inout"))
  "(DESCRIPTION IR EXPECTED [DATA]).")

(deftest capture-table
  (check-rows +capture-cases+))

(deftest call-expr-short-circuits
  (dolist (mode +modes+)
    (setf *ticks* 0)
    (ok (equal (handler-case
                   (render `(:template (:macros (,+m-tick+))
                             (:value (:and :false (:call-expr "t" ())))
                             (:value (:or :true (:call-expr "t" ())))
                             (:value (:cond :false (:call-expr "t" ()) "no")))
                           :mode mode)
                 (error (c) c))
               "FalseTrueno")
        (format nil "~(~A~): and / or / cond decide without the call" mode))
    (ok (= *ticks* 0) (format nil "~(~A~): the macro never ran" mode))
    (setf *ticks* 0)
    (ok (equal (handler-case
                   (render `(:template (:macros (,+m-tick+))
                             (:value (:and :true (:call-expr "t" ())))
                             (:if (:and (:var "missing") (:call-expr "t" ())) ((:text "!"))))
                           :mode mode)
                 (error (c) c))
               "x")
        (format nil "~(~A~): it runs when it decides" mode))
    (ok (= *ticks* 1) (format nil "~(~A~): exactly once" mode))
    (ok (equal (handler-case (render '((:value (:and :false (:call-expr "no-such-macro" ()))))
                                     :mode mode)
                 (error (c) c))
               "False")
        (format nil "~(~A~): an unknown macro that is never reached is no error" mode))
    (ok (condition-of (lambda () (render '((:value (:call-expr "no-such-macro" ()))) :mode mode))
                      'template-render-error)
        (format nil "~(~A~): reached, it is a render error" mode))))

(deftest capture-emitter-protocol
  (let ((e (make-instance 'text-emitter)))
    (let ((c (handler-case (emitter-capture-emitter e) (error () nil))))
      (ok (typep c 'text-emitter) "a text emitter captures into a text emitter")
      (ok (not (eq c e)) "a fresh one")
      (when (typep c 'text-emitter)
        (emit-text c "a")
        (emit-value c 1 :text)
        (ok (equal (handler-case (emitter-capture-result c) (error () nil)) "a1")
            "its result is the captured string"))))
  (let ((c (handler-case (emitter-capture-emitter (make-instance 'upcase-capture-emitter))
             (error () nil))))
    (ok (typep c 'upcase-capture-emitter) "the same class for a text-emitter subclass"))
  (let ((c (handler-case (emitter-capture-emitter (make-instance 'list-builder))
             (error () nil))))
    (ok (and (typep c 'text-emitter) (not (typep c 'list-builder)))
        "any other emitter: a plain text emitter"))
  (dolist (mode +modes+)
    (ok (equal (handler-case
                   (render '((:text "a") (:value (:capture (:text "b") (:value "c"))))
                           :emitter 'upcase-capture-emitter :mode mode)
                 (error (c) c))
               "aBC")
        (format nil "~(~A~): captures go through the active emitter's methods" mode))
    (ok (equal (handler-case
                   (render '((:element :p () (:value (:capture (:text "x")))))
                           :emitter 'list-builder :mode mode)
                 (error (c) c))
               '((:p () (:value "x" :text))))
        (format nil "~(~A~): a builder gets the captured string as a value" mode)))
  (ok (equal (handler-case (evaluate-expression '(:capture (:text "a") (:value (:var "x")))
                                                (ctx "x" 1))
               (error (c) c))
             "a1")
      "EVALUATE-EXPRESSION captures with a text emitter"))

(deftest capture-limits
  (dolist (mode +modes+)
    (let ((c (condition-of (lambda ()
                             (render '((:set "x" (:capture (:text "abcdef"))))
                                     :env (env :limits '(:output-size 5)) :mode mode))
                           'template-limit-exceeded)))
      (ok (and c (eq (template-error-limit c) :output-size))
          (format nil "~(~A~): captured output counts though nothing is emitted" mode)))
    (ok (condition-of (lambda ()
                        (render '((:value (:capture (:text "abc"))))
                                :env (env :limits '(:output-size 5)) :mode mode))
                      'template-limit-exceeded)
        (format nil "~(~A~): and again when the captured value is written (3 + 3)" mode))
    (ok (equal (handler-case
                   (render '((:value (:capture (:text "ab"))))
                           :env (env :limits '(:output-size 4)) :mode mode)
                 (error (c) c))
               "ab")
        (format nil "~(~A~): 2 + 2 is within 4" mode))))

(defparameter +down-expr+
  '(:template (:macros (("down" ("n")
                         (:if (:op ">" (:var "n") 0)
                          ((:text "x") (:value (:call-expr "down" ((:op "-" (:var "n") 1)))))))))
    (:value (:call-expr "down" ((:var "n")))))
  "{% macro down(n) %}{% if n > 0 %}x{{ down(n - 1) }}{% endif %}{% endmacro %}{{ down(n) }}")

(defparameter +forever-expr+
  '(:template (:macros (("f" () (:value (:call-expr "f" ())))))
    (:value (:call-expr "f" ()))))

(deftest call-expr-recursion-limit
  (dolist (mode +modes+)
    (ok (equal (handler-case (render +down-expr+ :data (ctx "n" 5)
                                                 :env (env :limits '(:recursion 10)) :mode mode)
                 (error (c) c))
               "xxxxx")
        (format nil "~(~A~): under the limit" mode))
    (let ((c (limit-condition +down-expr+ '(:recursion 10) :mode mode :data (ctx "n" 20))))
      (ok (and c (eq (template-error-limit c) :recursion))
          (format nil "~(~A~): deep recursion through expressions" mode)))
    (let ((c (limit-condition +forever-expr+ '(:recursion 50) :mode mode)))
      (ok (and c (eq (template-error-limit c) :recursion))
          (format nil "~(~A~): endless recursion stops at the limit" mode)))
    (let ((c (limit-condition
              '(:template (:macros (("a" ("n") (:if (:op ">" (:var "n") 0)
                                                ((:call "b" ((:var "n"))))))
                                    ("b" ("n") (:value (:call-expr "a" ((:op "-" (:var "n") 1)))))))
                (:call "a" (10)))
              '(:recursion 10) :mode mode)))
      (ok (and c (eq (template-error-limit c) :recursion))
          (format nil "~(~A~): :call and :call-expr count together" mode)))))
