(in-package #:template-protocol/tests)

;;; 0.2.0 namespaces and (:set-attr …). Rules: src/data.lisp (NAMESPACES),
;;; src/ir.lisp (NEW OPS).

(deftest namespace-values
  (let ((ns (handler-case (make-template-namespace) (error () nil))))
    (ok (and ns (template-namespace-p ns)) "MAKE-TEMPLATE-NAMESPACE makes one")
    (ok (and ns (template-truthy-p ns)) "an empty namespace is true")
    (ok (and ns (template-undefined-p (handler-case (template-get ns "a") (error () nil))))
        "a missing attribute is undefined")
    (ok (and ns (equal (handler-case (template-set-attribute ns "a" 1) (error () nil)) 1))
        "TEMPLATE-SET-ATTRIBUTE returns the value")
    (ok (and ns (equal (multiple-value-list (handler-case (template-get ns "a")
                                              (error () nil)))
                       '(1 t)))
        "and TEMPLATE-GET reads it"))
  (let* ((source (ctx "a" 1 "b" 2))
         (ns (handler-case (make-template-namespace source (template-dict '(:b 3 :c 4)))
               (error () nil))))
    (ok (and ns (equal (mapcar (lambda (k) (handler-case (template-get ns k) (error () nil)))
                               '("a" "b" "c"))
                       '(1 3 4)))
        "entries of several mappings, later ones winning, keyword keys as names")
    (when ns
      (ignore-errors (template-set-attribute ns "a" 10)))
    (ok (equal (gethash "a" source) 1) "the namespace copies: the source is untouched"))
  (ok (not (template-namespace-p (ctx))) "a hash table is not a namespace"))

(deftest set-attribute-refuses-other-objects
  (dolist (object (list (ctx "a" 1) (template-dict '(:a 1)) "s" (vector 1)))
    (ok (condition-of (lambda () (template-set-attribute object "a" 2)) 'template-render-error)
        (format nil "~S takes no attributes" (type-of object)))))

(deftest namespace-global
  (multiple-value-bind (fn safe) (find-template-global "namespace")
    (ok fn "\"namespace\" is a built-in global")
    (ok safe "marked :safe"))
  (ok (equal (handler-case (validate-template '((:set "ns" (:global "namespace")))
                                              :profile :untrusted)
               (error (c) c))
             '((:set "ns" (:global "namespace"))))
      ":untrusted allows it")
  (dolist (mode +modes+)
    (ok (condition-of (lambda () (render '((:set "ns" (:global "namespace" (:kw "a" 1)))) :mode mode))
                      'template-render-error)
        (format nil "~(~A~): keyword arguments are refused" mode))))

(defparameter +namespace-cases+
  `(("{% set ns = namespace(found=false) %}{% for x in [1, 2, 3] %}{% if x == 2 %}{% set ns.found = true %}{% endif %}{% endfor %}{{ ns.found }}"
     ((:set "ns" (:global "namespace" (:dict ("found" :false))))
      (:for ("x" (:list 1 2 3))
       ((:if (:op "==" (:var "x") 2) ((:set-attr (:var "ns") "found" :true)))))
      (:value (:get (:var "ns") "found")))
     "True")
    ("{% set ns = namespace(c=0) %}{% for i in [1, 2, 3] %}{% set ns.c = ns.c + 1 %}{{ ns.c }}{% endfor %}{{ ns.c }}  (namespace vs plain set: compare the scoping table's 1110)"
     ((:set "ns" (:global "namespace" (:dict ("c" 0))))
      (:for ("i" (:list 1 2 3))
       ((:set-attr (:var "ns") "c" (:op "+" (:get (:var "ns") "c") 1))
        (:value (:get (:var "ns") "c"))))
      (:value (:get (:var "ns") "c")))
     "1233")
    ("{% set ns = namespace() %}{% set ns.a = 'x' %}{{ ns.a }}[{{ ns.b }}]"
     ((:set "ns" (:global "namespace"))
      (:set-attr (:var "ns") "a" "x")
      (:value (:get (:var "ns") "a")) (:text "[") (:value (:get (:var "ns") "b")) (:text "]"))
     "x[]")
    ("{% set ns = namespace(d) %}{{ ns.k }}  (initial entries from a mapping)"
     ((:set "ns" (:global "namespace" (:var "d"))) (:value (:get (:var "ns") "k")))
     "v" ,(ctx "d" (ctx "k" "v")))
    ("{% macro inc(n) %}{% set n.v = n.v + 1 %}{% endmacro %}{% set ns = namespace(v=0) %}{{ inc(ns) }}{{ inc(ns) }}{{ ns.v }}  (mutation inside a macro)"
     (:template (:macros (("inc" ("n")
                           (:set-attr (:var "n") "v" (:op "+" (:get (:var "n") "v") 1)))))
      (:set "ns" (:global "namespace" (:dict ("v" 0))))
      (:value (:call-expr "inc" ((:var "ns"))))
      (:value (:call-expr "inc" ((:var "ns"))))
      (:value (:get (:var "ns") "v")))
     "2")
    ("{% set ns = namespace(s='') %}{% for m in msgs %}{% if m.role == 'system' %}{% set ns.s = m.content %}{% endif %}{% endfor %}{{ ns.s }}  (the chat-template idiom)"
     ((:set "ns" (:global "namespace" (:dict ("s" ""))))
      (:for ("m" (:var "msgs"))
       ((:if (:op "==" (:get (:var "m") "role") "system")
         ((:set-attr (:var "ns") "s" (:get (:var "m") "content"))))))
      (:value (:get (:var "ns") "s")))
     "be brief"
     ,(ctx "msgs" (vector (ctx "role" "system" "content" "be brief")
                          (ctx "role" "user" "content" "hi")))))
  "(DESCRIPTION IR EXPECTED [DATA]).")

(deftest namespace-table
  (check-rows +namespace-cases+))

(deftest set-attr-on-a-non-namespace
  (dolist (mode +modes+)
    (let ((c (condition-of (lambda () (render '((:set-attr (:var "d") "a" 1 (:at 3 4)))
                                              :data (ctx "d" (ctx "a" 0)) :mode mode))
                           'template-render-error)))
      (ok c (format nil "~(~A~): a context hash table is not assignable" mode))
      (ok (and c (equal (list (template-error-line c) (template-error-column c)) '(3 4)))
          (format nil "~(~A~): with the op's position" mode)))
    (ok (condition-of (lambda () (render '((:set-attr (:var "missing") "a" 1)) :mode mode))
                      'template-render-error)
        (format nil "~(~A~): nor is an undefined" mode))
    (ok (equal (handler-bind ((template-render-error
                                (lambda (c) (declare (ignore c)) (continue))))
                 (render '((:text "a") (:set-attr (:var "d") "a" 1) (:text "b")
                           (:value (:get (:var "d") "a")))
                         :data (ctx "d" (ctx "a" 0)) :mode mode))
               "ab0")
        (format nil "~(~A~): CONTINUE skips the assignment" mode))))
