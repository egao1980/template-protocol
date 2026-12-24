(defsystem "template-protocol"
  :version "0.13.0"
  :description "Templates for cl-stack: a structural sexp IR, a validator with policy-protocol trust profiles, one code generator, emitters (T0; 0.2.0 IR: scoped :set, namespaces, captures, macro calls as expressions, recursive loops; 0.2.3: generic data access; 0.2.4: value-size and integer-digits limits, per-render limits; 0.3.0: loaders, :include by name at render time with block overrides, :indent, :render-source, :extends, any render data; 0.4.0: (:var NAME :default EXPR), per-syntax value output through template-value-string; 0.5.0: macros as values, imports, dynamic :extends; 0.6.0: unscoped blocks, :block-ref, include :with-context / :inherit-blocks, module cache; 0.7.0: include / import :hide, :call-name, super() without parent as an undefined error; 0.8.0: :hide-scope :inner, template-add / template-concat operator hooks, emitter-attribute-value; 0.9.0: :hide-scope :loop, Jinja-style operand type errors; 0.10.0: entry option :rest-keywords, arbitrary keyword arguments as one string-keyed table; 0.11.0: thread-safe bounded caches, nesting limit, core untrusted limits, find-permitted-template-entry, template-multiply / template-modulo; 0.12.0: keyword keys iterated as names, per-render :total-value-size)"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; json-protocol: the context data model (null / true / false).
  ;; policy-protocol: policy trust profiles. The built-in profiles need no
  ;; logic engine; template-protocol/policy adds a default one.
  :depends-on ((:version "json-protocol" "0.2.1")
               (:version "policy-protocol" "0.1.0")
               ;; 0.11.0: bounded, thread-safe compile and module caches (#44, #47).
               (:version "cache-protocol" "0.3.1"))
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
               (:file "loader")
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
  :description "Sealed T0 contract (IR validation, expressions, text emitter, code generator, deftemplate, cache, undefined modes, sandbox), the 0.2.0 IR contract, and 0.3.0 loaders, includes, blocks, :indent, :render-source"
  :depends-on ("template-protocol" "template-protocol/policy"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               (:version "concurrency-protocol" "0.1.0"))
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
               (:file "sandbox-test")
               ;; 0.2.0 IR contract
               (:file "support-ir2")
               (:file "ir2-test")
               (:file "scope-test")
               (:file "namespace-test")
               (:file "capture-test")
               (:file "recursive-test")
               (:file "undefined-access-test")
               (:file "lisp-variable-test")
               ;; 0.2.1: per-environment registries
               (:file "env-registry-test")
               ;; 0.2.2: break / continue out of captures
               (:file "break-capture-test")
               ;; 0.2.3: generic data access, #10, #11, #12
               (:file "data-gf-test")
               (:file "include-test")
               ;; 0.4.0: (:var NAME :default EXPR), #17
               (:file "var-default-test")
               ;; 0.4.0: template-value-string, #18
               (:file "value-string-test")
               ;; 0.5.0: macros as values, imports, dynamic :extends, #20
               (:file "import-test")
               ;; 0.6.0: block and include options (#21-#24), modules (#26)
               (:file "block-scope-test")
               (:file "module-test")
               ;; 0.7.0: :include / :import :hide, :call-name, super() undefined (#30-#32)
               ;; 0.8.0: :hide-scope (#35)
               (:file "name-lookup-test")
               ;; 0.8.0: operator and attribute-value hooks (#36, #37)
               (:file "hooks-test")
               ;; 0.10.0: :rest-keywords entry option (#41)
               (:file "rest-keywords-test")
               ;; 0.11.0: review fixes (#44-#47, template-backend-jinja#28)
               (:file "review-fixes-test")
               ;; 0.12.0: #49 keys as names, #51 :total-value-size
               (:file "keys-budget-test")
               ;; 0.13.0: operators dispatch on the syntax (#50)
               (:file "operator-syntax-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
