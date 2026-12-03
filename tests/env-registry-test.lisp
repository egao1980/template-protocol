(in-package #:template-protocol/tests)

;;; 0.2.1: per-environment registries (src/registries.lisp header,
;;; "PER-ENVIRONMENT REGISTRIES"). Every rendering case runs in both modes.

;; Global entries that environments shadow below.
(define-template-filter ("t-env-shadowed" :safe t) (s)
  (format nil "global:~A" s))
(define-template-global "t-env-unsafe-global" ()
  "global")
(define-template-filter ("t-env-safe-global" :safe t) (s)
  (format nil "safe:~A" s))

(defun upcase-env ()
  (env :profile :untrusted
       :filters `(("t-env-fmt" ,#'string-upcase :safe t))
       :globals `(("t-env-who" ,(lambda () "upper") :safe t))
       :tests `(("t-env-ok" ,(lambda (x) (equal x "u")) :safe t))
       :methods `((string "t-env-twice" ,(lambda (s) (concatenate 'string s s))
                          :safe t))))

(defun downcase-env ()
  (let ((e (env :profile :untrusted)))
    (register-template-filter "t-env-fmt" #'string-downcase :safe t :environment e)
    (register-template-global "t-env-who" (lambda () "lower") :safe t :environment e)
    (register-template-test "t-env-ok" (lambda (x) (equal x "d")) :safe t :environment e)
    (register-template-method 'string "t-env-twice" (lambda (s) (concatenate 'string s "|" s))
                              :safe t :environment e)
    e))

(defparameter +env-ir+
  '((:value (:filter "t-env-fmt" "aB"))
    (:text " ")
    (:value (:global "t-env-who"))
    (:text " ")
    (:if (:test "t-env-ok" "u") ((:text "u")) ((:text "-")))
    (:if (:test "t-env-ok" "d") ((:text "d")) ((:text "-")))
    (:text " ")
    (:value (:method "x" "t-env-twice"))))

(deftest env-registries-same-name-different-functions
  (dolist (mode +modes+)
    (ok (equal (render +env-ir+ :env (upcase-env) :mode mode) "AB upper u- xx")
        (format nil "~(~A~): initarg entries" mode))
    (ok (equal (render +env-ir+ :env (downcase-env) :mode mode) "ab lower -d x|x")
        (format nil "~(~A~): registered with :environment" mode))))

(deftest env-registries-not-global
  (ok (null (find-template-filter "t-env-fmt" nil)) "not in the global registry")
  (ok (null (find-template-filter "t-env-fmt")) "not in *template-environment*")
  (ok (find-template-filter "t-env-fmt" (upcase-env)) "in its environment")
  (ok (find-template-method "s" "t-env-twice" (upcase-env)))
  (ok (null (find-template-method 1 "t-env-twice" (upcase-env))) "typed by object"))

(deftest env-entry-shadows-global
  (let ((shadowing (env :filters `(("t-env-shadowed" ,(lambda (s) (format nil "env:~A" s))
                                                   :safe t)))))
    (dolist (mode +modes+)
      (ok (equal (render '((:value (:filter "t-env-shadowed" "x"))) :env shadowing :mode mode)
                 "env:x")
          (format nil "~(~A~): the environment's entry wins" mode))
      (ok (equal (render '((:value (:filter "t-env-shadowed" "x"))) :env (env) :mode mode)
                 "global:x")
          (format nil "~(~A~): other environments see the global entry" mode)))))

(deftest env-unknown-name-still-signals
  (dolist (ir '(((:value (:filter "t-env-fmt" "x")))
                ((:value (:global "t-env-who")))
                ((:if (:test "t-env-ok" 1) ((:text "a"))))
                ((:value (:method "x" "t-env-twice")))))
    (ok (signals (compile-template ir :env (env)) 'template-forbidden-error)
        (format nil "unknown outside its environment: ~S" ir))
    (ok (signals (validate-ir ir) 'template-forbidden-error))
    (ok (equal (validate-ir ir :environment (upcase-env)) ir)
        "known to VALIDATE-IR given the environment"))
  (ok (signals (compile-template '((:value (:filter "t-env-nowhere" "x"))) :env (upcase-env))
               'template-forbidden-error)
      "unknown in the environment and globally"))

(deftest env-safe-flag-is-per-entry
  (let ((ir '((:value (:global "t-env-unsafe-global")))))
    (ok (signals (compile-template ir :env (env :profile :untrusted)) 'template-forbidden-error)
        "the global entry is not :safe")
    (dolist (mode +modes+)
      (ok (equal (render ir :mode mode
                            :env (env :profile :untrusted
                                      :globals `(("t-env-unsafe-global" ,(lambda () "env")
                                                                        :safe t))))
                 "env")
          (format nil "~(~A~): a :safe environment entry is permitted" mode))))
  (let ((ir '((:value (:filter "t-env-safe-global" "x")))))
    (ok (equal (render ir :env (env :profile :untrusted)) "safe:x") "the global entry is :safe")
    (ok (signals (compile-template
                  ir :env (env :profile :untrusted
                               :filters `(("t-env-safe-global" ,#'identity))))
                 'template-forbidden-error)
        "an environment entry without :safe is refused by :untrusted")
    (ok (equal (render ir :env (env :profile :trusted
                                    :filters `(("t-env-safe-global" ,#'identity))))
               "x")
        ":trusted takes it")
    (ok (signals (validate-template ir :profile :untrusted
                                       :environment (env :filters `(("t-env-safe-global"
                                                                     ,#'identity))))
                 'template-forbidden-error)
        "VALIDATE-TEMPLATE asks with the environment entry's flag")))

(deftest env-cache-does-not-mix-environments
  (dolist (mode +modes+)
    (let ((*template-compile-mode* mode)
          (up (upcase-env))
          (down (downcase-env)))
      (let ((a (compile-template +env-ir+ :env up))
            (b (compile-template +env-ir+ :env down)))
        (ok (not (eq a b)) (format nil "~(~A~): one template per environment" mode))
        (ok (eq a (compile-template +env-ir+ :env up)) "cached within the environment")
        (ok (equal (render-template a nil :env down) "AB upper u- xx")
            "a template renders in the environment it was compiled in")
        (ok (equal (render-template b nil :env up) "ab lower -d x|x"))))))

(deftest env-generated-code-has-no-function-objects
  (let ((code (generate-code +env-ir+ :text)))
    (ok (tree-contains-equal-p "t-env-fmt" code) "the name is looked up at render time")
    (labels ((no-functions-p (x)
               (cond ((functionp x) nil)
                     ((consp x) (and (no-functions-p (car x)) (no-functions-p (cdr x))))
                     (t t))))
      (ok (no-functions-p code) "dumpable: no function object in the form"))))

(deftest env-evaluate-expression-and-template-method
  (ok (equal (evaluate-expression '(:filter "t-env-fmt" "aB") nil :env (upcase-env)) "AB"))
  (ok (equal (evaluate-expression '(:filter "t-env-fmt" "aB") nil :env (downcase-env)) "ab"))
  (let ((e (env :profile :trusted
                :methods `((string "t-env-twice" ,(lambda (s) (concatenate 'string s "!")))))))
    (dolist (mode +modes+)
      (ok (equal (render '((:value (:lisp (template-method "a" "t-env-twice")))) :env e :mode mode)
                 "a!")
          (format nil "~(~A~): TEMPLATE-METHOD resolves in the render's environment" mode)))))
