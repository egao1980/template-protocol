(in-package #:template-protocol/tests)

;;; 0.2.0 IR: shapes of the new ops and forms, profile questions, text-only
;;; analysis. Rules: src/ir.lisp, "0.2.0 ADDITIONS" (NEW OPS, NEW EXPRESSION
;;; FORMS, VALIDATION).

(defparameter +ir2-accept+
  '(((:set "x" 1))
    ((:set "x" (:var "y") (:at 2 3)))
    ((:set "x" (:capture (:text "a") (:value (:var "y")))))
    ((:set "x" (:filter "t-upper" (:capture (:text "a")))))
    ((:value (:capture)))
    ((:set-attr (:var "ns") "a" 1))
    ((:set-attr (:get (:var "o") "ns") "a" (:op "+" (:get (:var "ns") "a") 1)))
    ((:value (:global "namespace")))
    ((:value (:global "namespace" (:dict ("a" 1)))))
    ((:value (:call-expr "m" (1 (:kw "b" 2)))))
    ((:value (:call-expr "m" () :caller ((:text "c")))))
    ((:value (:and :false (:call-expr "m" ()))))
    ((:call "m" () :caller ((:value (:var "x"))) :caller-params ("x" ("y" 1))))
    ((:value (:call-expr "m" () :caller ((:value (:var "x"))) :caller-params ("x"))))
    ((:for ("x" (:var "xs")) ((:set "y" (:var "x")) (:if :true ((:set "z" 1))))))
    ((:for ("x" (:var "xs") :recursive t)
      ((:value (:recurse (:get (:var "x") "children"))))))
    ((:for ("x" (:var "xs") :recursive nil) ((:value (:var "x")))))
    ((:for ("x" (:var "xs") :recursive t)
      ((:if :true ((:value (:recurse (:var "x"))))))
      :else ((:value (:recurse (:var "x"))))))
    ((:for ("x" (:var "xs") :recursive t)
      ((:set "s" (:capture (:value (:recurse (:var "x"))))))))
    ((:block "b" (:set "x" (:capture (:call-super)))))
    ;; 0.2.2: (:break) / (:continue) may leave a capture (break-capture-test.lisp)
    ((:for ("x" (:var "xs")) ((:value (:capture (:break))))))
    ((:for ("x" (:var "xs")) ((:set "c" (:capture (:if :true ((:continue))))))))
    (:template (:macros (("m" ("a")
                          (:set "x" (:var "a"))
                          (:value (:call-expr "caller" ((:var "x"))))
                          (:call "caller" ((:var "x"))))))
     (:set "r" (:call-expr "m" (1) :caller ((:value (:var "v"))) :caller-params ("v")))
     (:value (:var "r"))))
  "New ops and forms with good shapes: VALIDATE-IR returns them unchanged.")

(defparameter +ir2-syntax-errors+
  '(((:set x 1))
    ((:set "x"))
    ((:set "x" 1 (:filter "t-upper" "y")))      ; no third argument: filter the capture
    ((:set "x" some-symbol))
    ((:set-attr (:var "ns") a 1))
    ((:set-attr (:var "ns") "a"))
    ((:set-attr (:var "ns") "a" 1 2))
    ((:value (:capture (:text 1))))
    ((:value (:capture "not an op")))
    ((:value (:call-expr m ())))
    ((:value (:call-expr "m")))
    ((:value (:call-expr "m" "args")))
    ((:value (:call-expr "m" () :bogus ())))
    ((:value (:call-expr "m" () :caller (:text "x"))))
    ((:call "m" () :caller-params ("x")))           ; :caller-params without :caller
    ((:call "m" () :caller () :caller-params (x)))
    ((:value (:call-expr "m" () :caller () :caller-params "x")))
    ((:value (:recurse (:var "x"))))
    ((:for ("x" (:var "xs")) ((:value (:recurse (:var "x"))))))
    ((:for ("x" (:var "xs") :recursive t)
      ((:for ("y" (:var "x")) ((:value (:recurse (:var "y"))))))))
    ((:for ("x" (:var "xs") :recursive t) ((:value (:recurse)))))
    ((:for ("x" (:var "xs") :recursive t) ((:value (:recurse (:var "x") (:var "y"))))))
    ((:for ("x" (:var "xs") :recursive "yes") ()))
    (:template (:macros (("m" () (:value (:recurse (:var "x"))))))
     (:for ("x" (:var "xs") :recursive t) ((:call "m" ())))))
  "New ops and forms with the wrong shape: TEMPLATE-SYNTAX-ERROR.")

(defparameter +ir2-forbidden+
  '(((:value (:set "x" 1)))                       ; an op in expression position
    ((:capture (:text "a")))                      ; a form in op position
    ((:call-expr "m" ()))
    ((:recurse (:var "x")))
    ((:element :p ((:set "x" 1))))                ; not an attribute op
    ((:value (:capture (:frobnicate)))))
  "TEMPLATE-FORBIDDEN-ERROR: ops and forms out of place, unknown ops inside.")

(deftest ir2-validate-accepts
  (dolist (ir +ir2-accept+)
    (ok (equal (handler-case (validate-ir ir) (error (c) c)) ir)
        (format nil "accepts ~S" ir))))

(deftest ir2-validate-syntax-errors
  (dolist (ir +ir2-syntax-errors+)
    (ok (condition-of (lambda () (validate-ir ir)) 'template-syntax-error)
        (format nil "syntax error: ~S" ir))))

(deftest ir2-validate-forbidden
  (dolist (ir +ir2-forbidden+)
    (ok (condition-of (lambda () (validate-ir ir)) 'template-forbidden-error)
        (format nil "forbidden: ~S" ir))))

(deftest ir2-untrusted-permits-new-ops
  (dolist (ir +ir2-accept+)
    (ok (equal (handler-case (validate-template ir :profile :untrusted) (error (c) c)) ir)
        (format nil ":untrusted allows ~S" ir))))

(deftest ir2-untrusted-refuses-lisp-inside-new-ops
  (dolist (ir '(((:set "x" (:lisp 1)))
                ((:set-attr (:var "ns") "a" (:lisp 1)))
                ((:value (:capture (:value (:lisp 1)))))
                ((:value (:call-expr "m" ((:lisp 1)))))
                ((:value (:call-expr "m" () :caller ((:value (:lisp 1))))))
                ((:for ("x" (:var "xs") :recursive t) ((:value (:recurse (:lisp 1))))))))
    (ok (condition-of (lambda () (validate-template ir :profile :untrusted))
                      'template-forbidden-error)
        (format nil "refused: ~S" ir))
    (ok (equal (handler-case (validate-template ir :profile :trusted) (error (c) c)) ir)
        (format nil ":trusted allows ~S" ir))))

(deftest ir2-profile-is-asked-per-new-op
  (loop for (name ir) in '(("set" ((:set "x" 1)))
                           ("set-attr" ((:set-attr (:var "ns") "a" 1)))
                           ("capture" ((:value (:capture (:text "a")))))
                           ("call-expr" ((:value (:call-expr "m" ()))))
                           ("recurse" ((:for ("x" (:var "xs") :recursive t)
                                        ((:value (:recurse (:var "x"))))))))
        do (let* ((policy (stack-policy:parse-policy
                           `(defpolicy no-new-op (:default :permit)
                              (forbid :action "op" :resource ,name))))
                  (c (condition-of (lambda () (validate-template ir :profile policy))
                                   'template-forbidden-error)))
             (ok (and c (eq (template-error-kind c) :op))
                 (format nil "a policy forbidding ~S refuses ~S" name ir)))))

(deftest ir2-text-only-and-capability-look-into-captures
  (ok (null (handler-case
                (template-text-only-p '((:text "a") (:set "x" (:capture (:element :b ())))))
              (error () :error)))
      "an :element inside a :capture is an element")
  (ok (eq t (handler-case
                (and (template-text-only-p '((:set "x" (:capture (:text "a")))
                                             (:value (:var "x"))))
                     t)
              (error () :error)))
      "text inside a capture is text")
  (let ((c (condition-of (lambda ()
                           (compile-template '((:value (:capture (:element :b ()))))
                                             :emitter :text))
                         'template-unsupported-emitter)))
    (ok (and c (eq (template-error-reason c) :elements))
        "element IR in a capture is refused for the text emitter before compiling")))
