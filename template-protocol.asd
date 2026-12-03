(defsystem "template-protocol"
  :version "0.1.0"
  :description "Templates for cl-stack: a structural sexp IR, a validator with policy-protocol trust profiles, one code generator, emitters (T0)"
  :author "egao1980"
  :license "MIT"
  ;; json-protocol: the context data model (null / true / false).
  ;; policy-protocol: policy trust profiles. The built-in profiles need no
  ;; logic engine; template-protocol/policy adds a default one.
  :depends-on ((:version "json-protocol" "0.2.1")
               (:version "policy-protocol" "0.1.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "stubs")
               (:file "ir")
               (:file "registries")
               (:file "profiles")
               (:file "data")
               (:file "emitter")
               (:file "environment")
               (:file "expression")
               (:file "codegen")
               (:file "render")
               (:file "lisp-syntax")
               (:file "deftemplate"))
  :in-order-to ((test-op (test-op "template-protocol/tests"))))

(defsystem "template-protocol/policy"
  :description "Default logic backend (logic-backend-datalog) for policy-protocol trust profiles"
  :depends-on ("template-protocol" (:version "logic-backend-datalog" "0.2.0"))
  :pathname "src/policy"
  :components ((:file "policy")))

(defsystem "template-protocol/tests"
  :description "Sealed T0 contract: IR validation, expressions, text emitter, code generator, deftemplate, cache, undefined modes, sandbox"
  :depends-on ("template-protocol" "template-protocol/policy"
               (:version "rove" "0.11.1"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "conditions-test")
               (:file "ir-test")
               (:file "expression-test")
               (:file "data-test")
               (:file "emitter-test")
               (:file "codegen-test")
               (:file "deftemplate-test")
               (:file "compile-test")
               (:file "undefined-test")
               (:file "sandbox-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
