(defpackage #:template-protocol
  (:use #:cl)
  (:nicknames #:stack-template)
  (:export
   ;; conditions (conditions.lisp); restarts are CL's USE-VALUE and CONTINUE
   #:template-error #:template-error-name #:template-error-line
   #:template-error-column
   #:template-syntax-error #:template-error-message
   #:template-forbidden-error #:template-error-kind #:template-error-form
   #:template-error-profile
   #:template-unsupported-emitter #:template-error-emitter #:template-error-reason
   #:template-backend-missing #:template-error-role #:template-error-key
   #:template-undefined-error #:template-error-variable
   #:template-render-error #:template-error-cause
   #:template-limit-exceeded #:template-error-limit #:template-error-limit-value
   #:template-not-found #:template-profile-unavailable
   ;; IR (ir.lisp)
   #:validate-ir #:validate-template #:template-text-only-p
   ;; registries (registries.lisp)
   #:register-template-filter #:find-template-filter #:define-template-filter
   #:register-template-test #:find-template-test #:define-template-test
   #:register-template-global #:find-template-global #:define-template-global
   #:register-template-method #:find-template-method #:define-template-method
   ;; trust profiles (profiles.lisp)
   #:template-profile-permits-p #:find-template-profile
   #:register-template-profile #:builtin-template-profile
   #:template-profile-name #:template-profile-allow-lisp-p
   #:template-profile-safe-entries-only-p #:*template-policy-backend*
   ;; context data model and runtime (data.lisp)
   #:template-dict #:template-dict-p #:template-dict-entries
   #:template-undefined #:template-undefined-p #:template-undefined-name
   #:template-get #:template-lookup #:template-method #:template-iterate
   #:template-truthy-p #:template-string #:template-write-string
   ;; 0.2.0: namespaces, assignment hook, variables for (:lisp …) (data.lisp)
   #:template-namespace #:make-template-namespace #:template-namespace-p
   #:template-set-attribute #:template-variable
   ;; 0.2.3: generic data access, ordered namespace attributes (data.lisp,
   ;; expression.lisp), the render's environment (registries.lisp), render
   ;; errors from registry entries (expression.lisp)
   #:template-items #:template-length #:template-equal #:template-compare
   #:template-contains-p #:template-namespace-attributes
   #:current-template-environment #:signal-template-render-error
   ;; emitters (emitter.lisp)
   #:emitter #:text-emitter #:text-emitter-stream
   #:builder-emitter #:builder-emitter-stack
   #:begin-element #:end-element #:emit-text #:emit-value #:emitter-result
   #:emitter-events #:emitter-requires-elements-p #:emitter-inline-code
   ;; 0.2.0: captures (emitter.lisp)
   #:emitter-capture-emitter #:emitter-capture-result
   #:register-emitter #:find-emitter
   ;; environment (environment.lisp)
   #:template-environment #:make-template-environment #:*template-environment*
   #:environment-profile #:environment-undefined #:environment-emitter
   #:environment-limits
   ;; 0.2.4: limits for operators and front-end entries (codegen.lisp)
   #:check-template-limit
   ;; expressions (expression.lisp)
   #:evaluate-expression
   ;; code generator (codegen.lisp)
   #:generate-code #:*template-compile-mode*
   ;; compile and render (render.lisp)
   #:template #:template-name #:template-ir #:template-emitter-class
   #:render-context #:make-render-context
   #:compile-template #:render-template #:render-string #:find-template
   ;; front ends (lisp-syntax.lisp)
   #:template-syntax #:lisp-syntax #:register-syntax #:find-syntax
   #:parse-template
   ;; deftemplate (deftemplate.lisp)
   #:deftemplate
   ;; 0.3.0: loaders (loader.lisp), templates by name (render.lisp), the
   ;; syntax of a file extension (lisp-syntax.lisp), the render data,
   ;; the emitter of (:indent …) (emitter.lisp)
   #:template-loader
   #:template-loader-source
   #:string-loader
   #:directory-loader
   #:make-string-loader
   #:make-directory-loader
   #:make-system-loader
   #:environment-loader
   #:environment-syntax
   #:get-template
   #:find-syntax-by-extension
   #:render-context-data
   #:line-prefix-emitter
   #:template-value-string
   #:template-macro
   #:template-macro-name
   #:template-module
   #:template-module-name
   #:template-add
   #:template-concat
   #:emitter-attribute-value
   #:find-permitted-template-entry
   #:*template-nesting-limit*
   #:*untrusted-template-limits*
   #:+default-template-cache-size+
   #:environment-cache
   #:template-multiply
   #:template-modulo
   ;; 0.13.0 (#50): every operator generic takes the syntax first
   ;; (expression.lisp, "operators dispatch on the syntax"); the syntax
   ;; of the template being rendered (data.lisp)
   #:template-subtract
   #:template-divide
   #:template-floor-divide
   #:template-power
   #:template-negate
   #:current-template-syntax))

(in-package #:template-protocol)
