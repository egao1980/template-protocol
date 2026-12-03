(in-package #:template-protocol/tests)

;;; 0.2.0 scoping: (:set …), frames, macros closing over the top-level frame.
;;; Rules: src/ir.lisp, "0.2.0 ADDITIONS" (SCOPES, COMPILE MODE RESOLVES
;;; NAMES STATICALLY). Expected strings are Jinja 3.1's output for the
;;; source in each description.

(defparameter +m-top+
  '("m" () (:text "[") (:value (:var "g")) (:text "]"))
  "{% macro m() %}[{{ g }}]{% endmacro %}")

(defparameter +scope-cases+
  `(("{% set x = 1 %}{{ x }}"
     ((:set "x" 1) (:value (:var "x")))
     "1")
    ("{% set x = 1 %}{% set x = x + 1 %}{{ x }}"
     ((:set "x" 1) (:set "x" (:op "+" (:var "x") 1)) (:value (:var "x")))
     "2")
    ("{{ x }}{% set x = 'S' %}{{ x }}  (x = 'c' in the data)"
     ((:value (:var "x")) (:set "x" "S") (:value (:var "x")))
     "cS" ,(ctx "x" "c"))
    ("{% if true %}{% set x = 'in' %}{% endif %}{{ x }}  (if is not a scope)"
     ((:if :true ((:set "x" "in"))) (:value (:var "x")))
     "in")
    ("{% set x = 'a' %}{% if false %}{% set x = 'b' %}{% else %}{% set x = 'c' %}{% endif %}{{ x }}"
     ((:set "x" "a") (:if :false ((:set "x" "b")) ((:set "x" "c"))) (:value (:var "x")))
     "c")
    ("{% set x = 'a' %}{% if false %}{% set x = 'b' %}{% endif %}{{ x }}"
     ((:set "x" "a") (:if :false ((:set "x" "b"))) (:value (:var "x")))
     "a")
    ("{% if true %}{% if true %}{% set x = 'deep' %}{% endif %}{% endif %}{{ x }}"
     ((:if :true ((:if :true ((:set "x" "deep"))))) (:value (:var "x")))
     "deep")
    ("{% set x = 'out' %}{% for i in [1, 2] %}{% set x = i %}{{ x }}{% endfor %}{{ x }}  (no leak from a loop)"
     ((:set "x" "out")
      (:for ("i" (:list 1 2)) ((:set "x" (:var "i")) (:value (:var "x"))))
      (:value (:var "x")))
     "12out")
    ("{% set c = 0 %}{% for i in [1, 2, 3] %}{% set c = c + 1 %}{{ c }}{% endfor %}{{ c }}  (each iteration starts from the outer value)"
     ((:set "c" 0)
      (:for ("i" (:list 1 2 3)) ((:set "c" (:op "+" (:var "c") 1)) (:value (:var "c"))))
      (:value (:var "c")))
     "1110")
    ("{% for i in [1, 2] %}{{ y }}{% set y = i %}{{ y }}|{% endfor %}  (read before set: the outer value)"
     ((:for ("i" (:list 1 2)) ((:value (:var "y")) (:set "y" (:var "i")) (:value (:var "y")) (:text "|"))))
     "o1|o2|" ,(ctx "y" "o"))
    ("{% for i in [1, 2] %}{% if i == 2 %}{% set y = 'two' %}{% endif %}{{ y }}|{% endfor %}"
     ((:for ("i" (:list 1 2))
       ((:if (:op "==" (:var "i") 2) ((:set "y" "two"))) (:value (:var "y")) (:text "|"))))
     "|two|")
    ("{% for i in [] %}{% else %}{% set x = 'e' %}{{ x }}{% endfor %}[{{ x }}]  (for-else is a scope)"
     ((:for ("i" (:list)) () :else ((:set "x" "e") (:value (:var "x"))))
      (:text "[") (:value (:var "x")) (:text "]"))
     "e[]")
    ("{% for i in [1] %}{% set i = 'shadow' %}{{ i }}{% endfor %}{{ i }}  (set may shadow a loop target)"
     ((:for ("i" (:list 1)) ((:set "i" "shadow") (:value (:var "i")))) (:value (:var "i")))
     "shadowI" ,(ctx "i" "I"))
    ("{% for a in [1] %}{% for b in [2] %}{% set a = 'in' %}{% endfor %}{{ a }}{% endfor %}  (inner loop's set stays inner)"
     ((:for ("a" (:list 1)) ((:for ("b" (:list 2)) ((:set "a" "in"))) (:value (:var "a")))))
     "1")
    ("(:let) body is a frame: a :set in it ends with it"
     ((:let (("a" 1)) (:set "b" 2) (:set "a" 5) (:value (:var "a")) (:value (:var "b")))
      (:text "|") (:value (:var "a")) (:value (:var "b")))
     "52|")
    ("(:block) body is a frame"
     ((:block "b" (:set "x" "in") (:value (:var "x"))) (:text "|") (:value (:var "x")))
     "in|")
    ("{% set x %}{% set inner = 'i' %}body{% endset %}{{ x }}[{{ inner }}]  (a capture is a frame)"
     ((:set "x" (:capture (:set "inner" "i") (:text "body")))
      (:value (:var "x")) (:text "[") (:value (:var "inner")) (:text "]"))
     "body[]")
    ("{% set a = 'A' %}{% set x %}[{{ a }}]{% endset %}{{ x }}  (a capture sees its frames)"
     ((:set "a" "A") (:set "x" (:capture (:text "[") (:value (:var "a")) (:text "]")))
      (:value (:var "x")))
     "[A]")
    ("{% macro m() %}{% set x = 'm' %}{{ x }}{% endmacro %}{% set x = 'top' %}{{ m() }}{{ x }}  (macro body is a frame)"
     (:template (:macros (("m" () (:set "x" "m") (:value (:var "x")))))
      (:set "x" "top") (:value (:call-expr "m" ())) (:value (:var "x")))
     "mtop")
    ("{% set g = 'G' %}{{ m() }}  (a macro sees the top-level frame)"
     (:template (:macros (,+m-top+))
      (:set "g" "G") (:value (:call-expr "m" ())))
     "[G]")
    ("{% if true %}{% set g = 'G' %}{% endif %}{{ m() }}  (top-level set inside an if)"
     (:template (:macros (,+m-top+))
      (:if :true ((:set "g" "G"))) (:value (:call-expr "m" ())))
     "[G]")
    ("{% set g = 'top' %}{% for i in [1] %}{% set g = 'loop' %}{{ m() }}{% endfor %}  (never the caller's locals)"
     (:template (:macros (,+m-top+))
      (:set "g" "top")
      (:for ("i" (:list 1)) ((:set "g" "loop") (:value (:call-expr "m" ())))))
     "[top]")
    ("{% for g in ['loop'] %}{{ m() }}{% endfor %}  (no loop targets; g from the data)"
     (:template (:macros (,+m-top+))
      (:for ("g" (:list "loop")) ((:value (:call-expr "m" ())))))
     "[data]" ,(ctx "g" "data"))
    ("(:let) at the call site is not visible in a macro"
     (:template (:macros (,+m-top+))
      (:let (("g" "let")) (:call "m" ())))
     "[]")
    ("{% for i in [7] %}{% call m() %}{{ i }}{% endcall %}{% endfor %}  (a caller body sees its call site)"
     (:template (:macros (("m" () (:text "<") (:call "caller" ()) (:text ">"))))
      (:for ("i" (:list 7)) ((:call "m" () :caller ((:value (:var "i")))))))
     "<7>")
    ("{% call m() %}{% set z = 1 %}{% endcall %}[{{ z }}]  (a caller body is a frame)"
     (:template (:macros (("m" () (:call "caller" ()))))
      (:call "m" () :caller ((:set "z" 1))) (:text "[") (:value (:var "z")) (:text "]"))
     "[]")
    ("{% set ns = namespace(n=0) %}{% for i in [1, 2, 3] %}{% set ns.n = ns.n + i %}{% endfor %}{{ ns.n }}  (namespace mutation outlives the loop)"
     ((:set "ns" (:global "namespace" (:dict ("n" 0))))
      (:for ("i" (:list 1 2 3))
       ((:set-attr (:var "ns") "n" (:op "+" (:get (:var "ns") "n") (:var "i")))))
      (:value (:get (:var "ns") "n")))
     "6"))
  "(DESCRIPTION IR EXPECTED [DATA]): the scoping table.")

(deftest scoping-table
  (check-rows +scope-cases+))

(deftest set-writes-the-innermost-frame-only
  (check-rows
   '(("{% set x = 1 %}{% for i in [1] %}{% if true %}{% set x = 2 %}{% endif %}{{ x }}{% endfor %}{{ x }}"
      ((:set "x" 1)
       (:for ("i" (:list 1)) ((:if :true ((:set "x" 2))) (:value (:var "x"))))
       (:value (:var "x")))
      "21"))))

;;; Compile mode resolves bound names statically (ir.lisp header).

(defparameter +lexical-ir+
  '((:set "x" 1)
    (:if (:var "c") ((:set "x" 2)))
    (:for ("i" (:var "xs")) ((:set "x" (:var "i")) (:value (:var "x"))))
    (:let (("y" (:var "x"))) (:value (:var "y")))
    (:value (:var "x"))))

(deftest compile-mode-uses-lexical-variables
  (let ((form (handler-case (generate-code +lexical-ir+ nil) (error () :error))))
    (ok (consp form) "GENERATE-CODE makes a form")
    (when (consp form)
      (dolist (name '("x" "i" "y"))
        (ok (null (calls-with-argument name form))
            (format nil "no runtime call receives the bound name ~S" name)))
      (ok (calls-with-argument "c" form)
          "an unbound name (\"c\") is looked up in the render data at run time")
      (ok (calls-with-argument "xs" form)
          "so is \"xs\""))))

(deftest compile-mode-lexical-output
  (check-rows `(("the lexical template" ,+lexical-ir+ "3422" ,(ctx "c" t "xs" (vector 3 4)))
                ("the lexical template, c false" ,+lexical-ir+ "111"
                 ,(ctx "c" nil "xs" (vector 1))))))

(deftest macro-top-level-names-are-lexical
  (let ((form (handler-case
                  (generate-code `(:template (:macros (,+m-top+))
                                   (:set "g" "G") (:call "m" ()))
                                 nil)
                (error () :error))))
    (ok (and (consp form) (null (calls-with-argument "g" form)))
        "a macro reads a top-level :set name without a runtime lookup")))
