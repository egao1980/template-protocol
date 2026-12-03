(in-package #:template-protocol/tests)

;;; 0.2.0 recursive loops (template-protocol#3, first point). Rules:
;;; src/ir.lisp (:recurse, :recursive, LIMITS), src/data.lisp (THE LOOP
;;; OBJECT). Tree data: support-ir2.lisp (a{b{c}}, d).

(defparameter +tree-ir+
  '((:for ("it" (:var "tree") :recursive t)
     ((:text "<") (:value (:get (:var "it") "name"))
      (:value (:recurse (:get (:var "it") "children")))
      (:text ">"))))
  "{% for it in tree recursive %}<{{ it.name }}{{ loop(it.children) }}>{% endfor %}")

(defparameter +recursive-cases+
  `(("{% for it in tree recursive %}<{{ it.name }}{{ loop(it.children) }}>{% endfor %}"
     ,+tree-ir+
     "<a<b<c>>><d>" ,(tree-data))
    ("{% for it in tree recursive %}{{ loop.depth }}{{ it.name }}{{ loop(it.children) }}{% endfor %}"
     ((:for ("it" (:var "tree") :recursive t)
       ((:value (:get (:var "loop") "depth")) (:value (:get (:var "it") "name"))
        (:value (:recurse (:get (:var "it") "children"))))))
     "1a2b3c1d" ,(tree-data))
    ("loop.depth0 and loop.index restart per level"
     ((:for ("it" (:var "tree") :recursive t)
       ((:value (:get (:var "loop") "depth0")) (:text ".")
        (:value (:get (:var "loop") "index")) (:text " ")
        (:value (:recurse (:get (:var "it") "children"))))))
     "0.1 1.1 2.1 0.2 " ,(tree-data))
    ("{% for x in xs %}{{ loop.depth }}{% endfor %}  (every loop has depth 1)"
     ((:for ("x" (:list 1 2)) ((:value (:get (:var "loop") "depth")))))
     "11")
    ("{% for it in tree recursive %}{{ it.name }}({{ loop(it.children) }}){% else %}-{% endfor %}  (the else runs at every level)"
     ((:for ("it" (:var "tree") :recursive t)
       ((:value (:get (:var "it") "name")) (:text "(")
        (:value (:recurse (:get (:var "it") "children"))) (:text ")"))
       :else ((:text "-"))))
     "a(b(c(-)))d(-)" ,(tree-data))
    ("{% for it in tree if it.name != 'b' recursive %}…  (the filter applies at every level)"
     ((:for ("it" (:var "tree") :filter (:op "!=" (:get (:var "it") "name") "b") :recursive t)
       ((:value (:get (:var "it") "name"))
        (:value (:recurse (:get (:var "it") "children"))))))
     "ad" ,(tree-data))
    ("{% set p = 'P' %}{% for it in tree recursive %}{% set p = it.name %}{{ p }}{{ loop(it.children) }}{% endfor %}{{ p }}  (each level starts from the loop's own bindings)"
     ((:set "p" "P")
      (:for ("it" (:var "tree") :recursive t)
       ((:set "p" (:get (:var "it") "name")) (:value (:var "p"))
        (:value (:recurse (:get (:var "it") "children")))))
      (:value (:var "p")))
     "abcdP" ,(tree-data))
    ("{% for it in tree recursive %}{% set s %}{{ loop(it.children) }}{% endset %}[{{ it.name }}{{ s }}]{% endfor %}  (loop() inside a block set)"
     ((:for ("it" (:var "tree") :recursive t)
       ((:set "s" (:capture (:value (:recurse (:get (:var "it") "children")))))
        (:text "[") (:value (:get (:var "it") "name")) (:value (:var "s")) (:text "]"))))
     "[a[b[c]]][d]" ,(tree-data)))
  "(DESCRIPTION IR EXPECTED [DATA]).")

(deftest recursive-loop-table
  (check-rows +recursive-cases+))

(deftest recursive-loop-limits
  (dolist (mode +modes+)
    (ok (equal (handler-case (render +tree-ir+ :data (chain-data 5)
                                               :env (env :limits '(:recursion 10)) :mode mode)
                 (error (c) c))
               "<n<n<n<n<leaf>>>>>")
        (format nil "~(~A~): under the recursion limit" mode))
    (let ((c (limit-condition +tree-ir+ '(:recursion 10) :mode mode :data (chain-data 20))))
      (ok (and c (eq (template-error-limit c) :recursion))
          (format nil "~(~A~): :recurse levels count as recursion" mode)))
    (let ((c (limit-condition +tree-ir+ '(:loop-iterations 3) :mode mode :data (tree-data))))
      (ok (and c (eq (template-error-limit c) :loop-iterations))
          (format nil "~(~A~): iterations at every level count" mode)))))
