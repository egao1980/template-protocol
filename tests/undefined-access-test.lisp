(in-package #:template-protocol/tests)

;;; 0.2.0 undefined mode :shallow (Jinja's default Undefined) and access into
;;; undefined values under :strict. Rules: src/data.lisp (UNDEFINED MODES),
;;; src/conditions.lisp (TEMPLATE-UNDEFINED-ERROR's KEY).

(deftest shallow-mode-environment
  (ok (eq (handler-case (environment-undefined (env :undefined :shallow)) (error () nil))
          :shallow)
      "MAKE-TEMPLATE-ENVIRONMENT takes :shallow")
  (ok (signals (env :undefined :bogus) 'type-error) "unknown modes are still refused")
  (ok (eq (environment-undefined (env)) :lenient) "the default stays :lenient"))

(deftest shallow-mode-renders-like-lenient
  (check-rows
   `(("{{ missing }}" ((:text "[") (:value (:var "missing")) (:text "]")) "[]")
     ("{% if missing %}" ((:if (:var "missing") ((:text "y")) ((:text "n")))) "n")
     ("{{ user.nope }}  (a missing key of a defined object)"
      ((:text "[") (:value (:get (:var "user") "nope")) (:text "]")) "[]" ,(ctx "user" (ctx)))
     ("{{ not missing }}"
      ((:value (:not (:var "missing")))) "True"))
   :env (env :undefined :shallow)))

(deftest shallow-mode-access-into-undefined
  (dolist (mode +modes+)
    (let ((env (env :undefined :shallow)))
      (let ((c (condition-of (lambda () (render '((:value (:get (:var "missing") "a") (:at 2 9)))
                                                :env env :mode mode :name "t"))
                             'template-undefined-error)))
        (ok c (format nil "~(~A~): {{ missing.a }} signals" mode))
        (ok (and c (equal (template-error-variable c) "missing"))
            (format nil "~(~A~): VARIABLE is the undefined name" mode))
        (ok (and c (equal (template-error-key c) "a"))
            (format nil "~(~A~): KEY is the key" mode))
        (ok (and c (equal (list (template-error-name c) (template-error-line c)
                                (template-error-column c))
                          '("t" 2 9)))
            (format nil "~(~A~): template name and position" mode)))
      (let ((c (condition-of (lambda () (render '((:value (:get (:get (:var "user") "nope") "x")))
                                                :data (ctx "user" (ctx)) :env env :mode mode))
                             'template-undefined-error)))
        (ok (and c (equal (list (template-error-variable c) (template-error-key c))
                          '("nope" "x")))
            (format nil "~(~A~): {{ user.nope.x }}: the missing key is the name" mode)))
      (ok (condition-of (lambda () (render '((:if (:get (:var "missing") "a") ((:text "y"))))
                                           :env env :mode mode))
                        'template-undefined-error)
          (format nil "~(~A~): {% if missing.a %} signals too" mode))
      (ok (equal (handler-bind ((template-undefined-error
                                  (lambda (c) (declare (ignore c)) (use-value "V"))))
                   (render '((:text "[") (:value (:get (:var "missing") "a")) (:text "]"))
                           :env env :mode mode))
                 "[V]")
          (format nil "~(~A~): USE-VALUE gives the access's value" mode))
      (ok (equal (handler-bind ((template-undefined-error
                                  (lambda (c) (declare (ignore c)) (continue))))
                   (render '((:text "[") (:value (:get (:var "missing") "a")) (:text "]"))
                           :env env :mode mode))
                 "[]")
          (format nil "~(~A~): CONTINUE makes it undefined" mode))
      (ok (equal (handler-case
                     (render '((:if (:and (:var "missing") (:get (:var "missing") "a"))
                                ((:text "y")) ((:text "n"))))
                             :env env :mode mode)
                   (error (c) c))
                 "n")
          (format nil "~(~A~): {% if missing and missing.a %} short-circuits" mode)))))

(deftest strict-mode-access-into-undefined
  (dolist (mode +modes+)
    (let ((seen '()))
      ;; IGNORE-ERRORS outside: its handler would otherwise run first
      ;; (CLHS 9.1.4.1) and unwind before this handler records anything.
      (ignore-errors
        (handler-bind ((template-undefined-error
                         (lambda (c)
                           (push (list (template-error-variable c) (template-error-key c)) seen)
                           (continue))))
          (render '((:value (:get (:var "missing") "a")))
                  :env (env :undefined :strict) :mode mode)))
      (ok (equal (reverse seen) '(("missing" nil) ("missing" "a")))
          (format nil "~(~A~): first the missing name, then the access (got ~S)" mode
                  (reverse seen))))))

(deftest lenient-and-chainable-keep-their-rules
  (check-rows '(("{{ missing.a.b }} under :lenient (T0 rule, no error)"
                 ((:text "[") (:value (:get (:get (:var "missing") "a") "b")) (:text "]")) "[]"))
              :env (env :undefined :lenient))
  (check-rows '(("{{ missing.a.b }} under :chainable"
                 ((:text "[") (:value (:get (:get (:var "missing") "a") "b")) (:text "]")) "[]"))
              :env (env :undefined :chainable)))

(deftest undefined-error-key-slot
  (let ((c (make-condition 'template-undefined-error :variable "m" :key "a")))
    (ok (equal (template-error-key c) "a"))
    (ok (search "\"a\"" (princ-to-string c)) "the report names the key"))
  (ok (null (template-error-key (make-condition 'template-undefined-error :variable "m")))
      "KEY defaults to NIL"))
