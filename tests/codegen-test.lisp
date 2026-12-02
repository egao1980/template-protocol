(in-package #:template-protocol/tests)

;;; Brief: "One code generator, two entry points"; "Safety" items 1 and 3.
;;; Rules: src/codegen.lisp header.

(deftest generated-code-shape
  (ok (two-arg-lambda-p (generate-code +ul-text-ir+ nil)) "unknown emitter: (lambda (ctx emitter) …)")
  (ok (two-arg-lambda-p (generate-code +ul-text-ir+ 'text-emitter)) "known emitter")
  (ok (two-arg-lambda-p (generate-code (list* :template '(:syntax :lisp) +ul-text-ir+) :text))
      "a :template form and a keyword designator"))

(deftest generic-code-calls-the-gfs
  (let ((form (ignore-errors (generate-code +ul-text-ir+ nil))))
    (ok (tree-contains-p 'emit-text form) "EMIT-TEXT")
    (ok (tree-contains-p 'emit-value form) "EMIT-VALUE"))
  (let ((form (ignore-errors (generate-code +ul-structural-ir+ nil))))
    (ok (tree-contains-p 'begin-element form) "BEGIN-ELEMENT")
    (ok (tree-contains-p 'end-element form) "END-ELEMENT")))

(deftest known-emitter-code-is-inline
  (let ((form (ignore-errors (generate-code +ul-text-ir+ 'text-emitter))))
    (ok (and form (not (tree-contains-p 'emit-text form)))
        "no EMIT-TEXT call for the text emitter")
    (ok (and form (not (tree-contains-p 'emit-value form)))
        "no EMIT-VALUE call for the text emitter")))

(deftest known-emitter-is-asked-for-event-code
  (let ((form (ignore-errors (generate-code +ul-text-ir+ 'inline-emitter))))
    (ok (tree-contains-p 'note-inline-text form) "the class's EMITTER-INLINE-CODE is used")
    (ok (tree-contains-p 'emit-value form) "NIL from EMITTER-INLINE-CODE: a GF call"))
  (let ((*inline-calls* 0) (*gf-text-calls* 0))
    (ok (equal (render-template (compile-template +ul-text-ir+ :emitter 'inline-emitter)
                                (ctx "xs" (vector 1 2)))
               "<ul><li>1</li><li>2</li></ul>"))
    (ok (= *inline-calls* 6) "every :text event ran the inline code")
    (ok (= *gf-text-calls* 0) "and never the EMIT-TEXT GF")))

(deftest generated-code-runs
  (ok (equal (let ((e (make-instance 'text-emitter)))
               (funcall (compile nil (generate-code +ul-text-ir+ 'text-emitter))
                        (make-render-context (ctx "xs" (vector 1 2))) e)
               (emitter-result e))
             "<ul><li>1</li><li>2</li></ul>")
      "compiled for the text emitter")
  (ok (equal (let ((e (make-instance 'text-emitter)))
               (funcall (compile nil (generate-code +ul-text-ir+ nil))
                        (make-render-context (ctx "xs" (vector 1 2))) e)
               (emitter-result e))
             "<ul><li>1</li><li>2</li></ul>")
      "generic code with a text emitter")
  (ok (equal (let ((e (make-instance 'list-builder)))
               (funcall (compile nil (generate-code +ul-structural-ir+ nil))
                        (make-render-context (ctx "xs" (vector 1))) e)
               (emitter-result e))
             '((:ul () (:li () (:value 1 :text)))))
      "generic code with a builder"))

(deftest generated-code-interns-nothing
  (let ((names '("ZZ-NEVER-INTERNED-1" "zz-never-interned-2" "ZZ-NEVER-INTERNED-3")))
    (ok (generate-code '((:value (:var "ZZ-NEVER-INTERNED-1"))
                         (:value (:get (:var "x") "zz-never-interned-2"))
                         (:text "ZZ-NEVER-INTERNED-3"))
                       nil))
    (dolist (name names)
      (ok (notany (lambda (p) (find-symbol name p))
                  (list-all-packages))
          (format nil "~S not interned" name)))))

(deftest generated-code-keeps-template-text-as-data
  (let ((form (ignore-errors
               (generate-code '((:text "(error \"x\")") (:value "#.(error 1)")) 'text-emitter))))
    (ok (tree-contains-equal-p "(error \"x\")" form) "text is a string literal")
    (ok (and form (not (tree-contains-equal-p '(error "x") form))) "never code")
    (ok (equal (render '((:text "(error \"x\")") (:value "#.(error 1)")))
               "(error \"x\")#.(error 1)"))))

(deftest lisp-forms-are-spliced
  (ok (tree-contains-equal-p '(string-upcase "abc")
                             (generate-code '((:value (:lisp (string-upcase "abc")))) nil))))
