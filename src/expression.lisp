(in-package #:template-protocol)

;;; Expressions (brief: "Expressions"; shapes in ir.lisp). Values:
;;;   string / number      itself
;;;   :true :false :none   T, NIL, :null
;;;   (:list x…)           a fresh simple vector
;;;   (:dict (k v)…)       a fresh EQUAL hash table, keys the values of K
;;;   (:var n)             TEMPLATE-LOOKUP
;;;   (:get o k)           TEMPLATE-GET (undefined when missing; strict mode
;;;                        signals TEMPLATE-UNDEFINED-ERROR)
;;;   (:slice o s e st)    Python slicing of strings and vectors (negative
;;;                        indices and steps); result of the same kind
;;;   (:op …)  "+" "-" "*" "**" "%" on numbers as Python (% and "//" floor);
;;;            "+" on two strings concatenates; "/" true division; "~" the
;;;            TEMPLATE-STRINGs concatenated; "==" "!=" EQUAL on strings,
;;;            = on numbers, EQUALP otherwise; "<" … on numbers and strings;
;;;            "in": substring, element (by "=="), or key of a mapping.
;;;            Comparisons and "in" give T or NIL.
;;;   (:neg x) (:not x)    -x; T / NIL by TEMPLATE-TRUTHY-P
;;;   (:and …) (:or …)     Python: short-circuit, the value is the deciding
;;;                        operand (the last one when none decides);
;;;                        (:and) is T, (:or) NIL
;;;   (:cond t a b)        a if t (truthy) else b; only one branch evaluated
;;;   (:filter …) (:test …) (:method …) (:global …) through the registries;
;;;                        :test gives T or NIL
;;;   (:lisp form)         the value of FORM (trusted only)
;;; An error inside a registered function, or an operand of the wrong type:
;;; TEMPLATE-RENDER-ERROR (cause: the original condition) with USE-VALUE
;;; (the expression's value) and CONTINUE (undefined).

(defun evaluate-expression (expression context &key (env *template-environment*))
  "The value of EXPRESSION (validated with ENV's profile) for CONTEXT (a
mapping, NIL, or a RENDER-CONTEXT), in ENV's undefined mode. This is the
interpreter's expression evaluator; generated code computes the same values."
  (declare (ignore expression context env))
  (%not-implemented 'evaluate-expression))
