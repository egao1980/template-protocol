(in-package #:template-protocol/tests)

;;; 0.2.2: (:break) / (:continue) leaving a (:capture …) inside a :for.
;;; Rules: src/ir.lisp (CONTROL OPS, NEW EXPRESSION FORMS: :capture).
;;;
;;; Every expected string below is the output of Jinja 3.1.6 (pip
;;; jinja2==3.1.6, extensions=["jinja2.ext.loopcontrols"], both Environment
;;; and SandboxedEnvironment) for the template in the row's description,
;;; rendered with xs=[1, 2, 3]. Jinja's `upper` filter is t-upper here.

(defun %bc-xs () (ctx "xs" (vector 1 2 3)))

(defun %bc-body (op)
  "a{{ i }}{% if i == 2 %}OP{% endif %}b, OP (:break) or (:continue)."
  `((:text "a") (:value (:var "i")) (:if (:op "==" (:var "i") 2) ((,op))) (:text "b")))

(defun %bc-bracket (name)
  `((:text "[") (:value (:var ,name)) (:text "]")))

(defparameter +break-capture-cases+
  `(("{% for i in xs %}{% set x %}a{{ i }}{% if i == 2 %}{% break %}{% endif %}b{% endset %}[{{ x }}]{% endfor %}"
     ((:for ("i" (:var "xs"))
            ((:set "x" (:capture ,@(%bc-body :break))) ,@(%bc-bracket "x"))))
     "[a1b]" ,(%bc-xs))
    ("{% for i in xs %}{% set x %}a{{ i }}{% if i == 2 %}{% continue %}{% endif %}b{% endset %}[{{ x }}]{% endfor %}"
     ((:for ("i" (:var "xs"))
            ((:set "x" (:capture ,@(%bc-body :continue))) ,@(%bc-bracket "x"))))
     "[a1b][a3b]" ,(%bc-xs))
    ("{% set x = 'init' %}{% for i in xs %}{% set x %}a{{ i }}{% if i == 2 %}{% break %}{% endif %}b{% endset %}[{{ x }}]{% endfor %}<{{ x }}>"
     ((:set "x" "init")
      (:for ("i" (:var "xs"))
            ((:set "x" (:capture ,@(%bc-body :break))) ,@(%bc-bracket "x")))
      (:text "<") (:value (:var "x")) (:text ">"))
     "[a1b]<init>" ,(%bc-xs))
    ("{% set ns = namespace(v='init') %}{% for i in xs %}{% set ns.v %}a{{ i }}{% if i == 2 %}{% break %}{% endif %}b{% endset %}[{{ ns.v }}]{% endfor %}<{{ ns.v }}>  (no assignment at i == 2)"
     ((:set "ns" (:global "namespace" (:dict ("v" "init"))))
      (:for ("i" (:var "xs"))
            ((:set-attr (:var "ns") "v" (:capture ,@(%bc-body :break)))
             (:text "[") (:value (:get (:var "ns") "v")) (:text "]")))
      (:text "<") (:value (:get (:var "ns") "v")) (:text ">"))
     "[a1b]<a1b>" ,(%bc-xs))
    ("{% set ns = namespace(v='init') %}{% for i in xs %}{% set ns.v %}a{{ i }}{% if i == 2 %}{% continue %}{% endif %}b{% endset %}[{{ ns.v }}]{% endfor %}<{{ ns.v }}>"
     ((:set "ns" (:global "namespace" (:dict ("v" "init"))))
      (:for ("i" (:var "xs"))
            ((:set-attr (:var "ns") "v" (:capture ,@(%bc-body :continue)))
             (:text "[") (:value (:get (:var "ns") "v")) (:text "]")))
      (:text "<") (:value (:get (:var "ns") "v")) (:text ">"))
     "[a1b][a3b]<a3b>" ,(%bc-xs))
    ("{% for i in xs %}{% set y %}o{{ i }}{% set x %}a{{ i }}{% if i == 2 %}{% break %}{% endif %}b{% endset %}({{ x }}){% endset %}[{{ y }}]{% endfor %}  (capture inside capture)"
     ((:for ("i" (:var "xs"))
            ((:set "y" (:capture (:text "o") (:value (:var "i"))
                                 (:set "x" (:capture ,@(%bc-body :break)))
                                 (:text "(") (:value (:var "x")) (:text ")")))
             ,@(%bc-bracket "y"))))
     "[o1(a1b)]" ,(%bc-xs))
    ("{% for i in xs %}{% set y %}o{{ i }}{% set x %}a{{ i }}{% if i == 2 %}{% continue %}{% endif %}b{% endset %}({{ x }}){% endset %}[{{ y }}]{% endfor %}"
     ((:for ("i" (:var "xs"))
            ((:set "y" (:capture (:text "o") (:value (:var "i"))
                                 (:set "x" (:capture ,@(%bc-body :continue)))
                                 (:text "(") (:value (:var "x")) (:text ")")))
             ,@(%bc-bracket "y"))))
     "[o1(a1b)][o3(a3b)]" ,(%bc-xs))
    ("{% for i in xs %}<{{ i }}{% set x %}a{% if i == 2 %}{% break %}{% endif %}{% endset %}{{ x }}>{% endfor %}|  (output before the capture stays)"
     ((:for ("i" (:var "xs"))
            ((:text "<") (:value (:var "i"))
             (:set "x" (:capture (:text "a") (:if (:op "==" (:var "i") 2) ((:break)))))
             (:value (:var "x")) (:text ">")))
      (:text "|"))
     "<1a><2|" ,(%bc-xs))
    ("{% for i in xs %}<{{ i }}{% set x %}a{% if i == 2 %}{% continue %}{% endif %}{% endset %}{{ x }}>{% endfor %}|"
     ((:for ("i" (:var "xs"))
            ((:text "<") (:value (:var "i"))
             (:set "x" (:capture (:text "a") (:if (:op "==" (:var "i") 2) ((:continue)))))
             (:value (:var "x")) (:text ">")))
      (:text "|"))
     "<1a><2<3a>|" ,(%bc-xs))
    ("{% for i in xs %}{% filter upper %}a{{ i }}{% if i == 2 %}{% break %}{% endif %}{% endfilter %}{% endfor %}  (filter block)"
     ((:for ("i" (:var "xs"))
            ((:value (:filter "t-upper"
                              (:capture (:text "a") (:value (:var "i"))
                                        (:if (:op "==" (:var "i") 2) ((:break)))))))))
     "A1" ,(%bc-xs))
    ("{% for i in xs %}{% set x %}{% for j in xs %}{{ j }}{% if j == i %}{% break %}{% endif %}{% endfor %}{% endset %}[{{ x }}]{% endfor %}  (a loop inside the capture)"
     ((:for ("i" (:var "xs"))
            ((:set "x" (:capture (:for ("j" (:var "xs"))
                                       ((:value (:var "j"))
                                        (:if (:op "==" (:var "j") (:var "i")) ((:break)))))))
             ,@(%bc-bracket "x"))))
     "[1][12][123]" ,(%bc-xs))
    ("{% for i in xs %}{% for j in xs %}{% set x %}{{ j }}{% if j == 2 %}{% break %}{% endif %}{% endset %}{{ i }}{{ x }} {% endfor %}{% endfor %}  (the innermost loop breaks)"
     ((:for ("i" (:var "xs"))
            ((:for ("j" (:var "xs"))
                   ((:set "x" (:capture (:value (:var "j"))
                                        (:if (:op "==" (:var "j") 2) ((:break)))))
                    (:value (:var "i")) (:value (:var "x")) (:text " "))))))
     "11 21 31 " ,(%bc-xs)))
  "Rows (JINJA-SOURCE IR EXPECTED DATA).")

(deftest break-continue-leave-captures
  (check-rows +break-capture-cases+))

(deftest break-capture-builder-untouched
  ;; The active emitter gets none of the abandoned capture's events.
  (dolist (mode +modes+)
    (ok (equal (handler-case
                   (render '((:for ("i" (:var "xs"))
                              ((:element :p () (:value (:var "i")))
                               (:value (:capture (:text "a")
                                                 (:if (:op "==" (:var "i") 2) ((:break))))))))
                           :data (%bc-xs) :emitter 'list-builder :mode mode)
                 (error (c) c))
               '((:p () (:value 1 :text)) (:value "a" :text) (:p () (:value 2 :text))))
        (format nil "~(~A~): a builder gets nothing of the abandoned capture" mode))))

(defparameter +break-capture-refused+
  '(;; {% set x %}a{% break %}{% endset %} outside a loop
    ;; Jinja: TemplateSyntaxError 'break' outside loop
    ((:set "x" (:capture (:text "a") (:break))))
    ;; {% for i in xs %}{% macro m() %}{% set x %}a{% break %}{% endset %}{% endmacro %}{{ m() }}{% endfor %}
    ;; Jinja: TemplateSyntaxError 'break' outside loop
    (:template (:macros (("m" () (:set "x" (:capture (:text "a") (:break))))))
     (:for ("i" (:var "xs")) ((:call "m" ()))))
    ;; {% macro m() %}{{ caller() }}{% endmacro %}{% for i in xs %}{% call m() %}{% break %}{% endcall %}{% endfor %}
    ;; Jinja: TemplateSyntaxError 'break' outside loop
    (:template (:macros (("m" () (:call "caller" ()))))
     (:for ("i" (:var "xs")) ((:call "m" () :caller ((:break))))))
    (:template (:macros (("m" () (:call "caller" ()))))
     (:for ("i" (:var "xs")) ((:value (:call-expr "m" () :caller ((:continue)))))))
    (:template (:macros (("m" () (:call "caller" ()))))
     (:for ("i" (:var "xs")) ((:call "m" () :caller ((:set "x" (:capture (:break)))))))))
  "Macro and :caller bodies stay loop boundaries: TEMPLATE-SYNTAX-ERROR.")

(deftest break-capture-boundaries
  (dolist (ir +break-capture-refused+)
    (ok (condition-of (lambda () (validate-ir ir)) 'template-syntax-error)
        (format nil "syntax error: ~S" ir))))
