(in-package #:template-protocol/tests)

;;; 0.10.0: the entry option :REST-KEYWORDS (#41). Brief: template.md
;;; "Arbitrary keyword arguments (0.10.0)". A filter, test, global or method
;;; registered with it gets the (:kw NAME ...) pairs whose NAME it does not
;;; list as one string-keyed EQUAL hash table, keyword argument
;;; :REST-KEYWORDS. Every rendering case runs in both modes.

(defun %rk-string (table)
  "\"k=v;...\" of TABLE, keys sorted with STRING<; \"-\" when TABLE is not an
EQUAL hash table."
  (if (and (hash-table-p table) (eq (hash-table-test table) 'equal))
      (format nil "~{~A~^;~}"
              (sort (loop for k being the hash-keys of table using (hash-value v)
                          collect (format nil "~A=~A" k (template-string v)))
                    #'string<))
      "-"))

;;; Called through variables, so the compiler does not check the new keyword
;;; against the old lambda lists (an unknown keyword is a full WARNING).
(defparameter *rk-register-global* 'register-template-global)
(defparameter *rk-register-filter* 'register-template-filter)
(defparameter *rk-register-method* 'register-template-method)

(define-template-global ("t-rk-global" :safe t :rest-keywords t) (s &key rest-keywords)
  (format nil "~A[~A]" s (%rk-string rest-keywords)))

(define-template-global ("t-rk-sep" :safe t :rest-keywords '("sep")) (a b &key (sep ",") rest-keywords)
  (format nil "~A~A~A[~A]" a sep b (%rk-string rest-keywords)))

(define-template-global ("t-rk-plain" :safe t) (s &rest more)
  (format nil "~A~S" s more))

(define-template-filter ("t-rk-filter" :safe t :rest-keywords t) (v &key rest-keywords)
  (format nil "~A{~A}" v (%rk-string rest-keywords)))

(define-template-test ("t-rk-test" :safe t :rest-keywords t) (v &key rest-keywords)
  (and (hash-table-p rest-keywords) (equal (gethash "want" rest-keywords) v)))

(deftest rest-keywords-global
  (check-rows
   (list
    (list "g('a', user='u', n=1)"
          '((:value (:global "t-rk-global" "a" (:kw "user" "u") (:kw "n" 1))))
          "a[n=1;user=u]")
    (list "names keep their case"
          '((:value (:global "t-rk-global" "a" (:kw "User" "u") (:kw "user" "v"))))
          "a[User=u;user=v]")
    (list "no keyword arguments: an empty mapping"
          '((:value (:global "t-rk-global" "a")))
          "a[]")
    (list "a name no keyword symbol exists for"
          '((:value (:global "t-rk-global" "a" (:kw "zq_no_such_keyword_41" (:var "x")))))
          "a[zq_no_such_keyword_41=7]" (ctx "x" 7))
    (list "values are evaluated"
          '((:value (:global "t-rk-global" "a" (:kw "k" (:op "+" 1 2)))))
          "a[k=3]")
    (list "a name given twice: the later value"
          '((:value (:global "t-rk-global" "a" (:kw "k" 1) (:kw "k" 2))))
          "a[k=2]")
    (list "a global reached through (:call-name ...)"
          '((:value (:call-name "t-rk-global" ("a" (:kw "q" 2)))))
          "a[q=2]"))))

(deftest rest-keywords-listed-names
  (check-rows
   (list
    (list "a listed name is a keyword argument, the rest go to the mapping"
          '((:value (:global "t-rk-sep" "a" "b" (:kw "sep" "-") (:kw "who" "w"))))
          "a-b[who=w]")
    (list "listed name absent: its default"
          '((:value (:global "t-rk-sep" "a" "b")))
          "a,b[]"))))

(deftest rest-keywords-filter-and-test
  (check-rows
   (list
    (list "v|f(a=1)"
          '((:value (:filter "t-rk-filter" "v" (:kw "a" 1) (:kw "Zq_41" "z"))))
          "v{Zq_41=z;a=1}")
    (list "x is t(want=x)"
          '((:if (:test "t-rk-test" "x" (:kw "want" "x")) ((:text "yes")) ((:text "no"))))
          "yes"))))

(deftest rest-keywords-method
  (let ((env (env)))
    (funcall *rk-register-method* 'string "t-rk-m"
             (lambda (s &key rest-keywords) (format nil "~A<~A>" s (%rk-string rest-keywords)))
             :safe t :rest-keywords t :environment env)
    (check-rows
     (list (list "s.m(k=1)" '((:value (:method "s" "t-rk-m" (:kw "k" 1)))) "s<k=1>"))
     :env env)
    (ok (eq (nth-value 2 (find-template-method "s" "t-rk-m" env)) t)
        "find-template-method: the option is the third value")))

(deftest rest-keywords-define-template-method
  (ok (eval '(define-template-method (string "t-rk-dm" :safe t :rest-keywords t)
                 (s &key rest-keywords)
               (format nil "~A<~A>" s (%rk-string rest-keywords))))
      "define-template-method takes :rest-keywords")
  (check-rows
   (list (list "s.dm(Q=1)" '((:value (:method "s" "t-rk-dm" (:kw "Q" 1)))) "s<Q=1>"))))

(deftest rest-keywords-environment-entries
  (let ((env (handler-case
                 (env :globals (list (list "t-rk-env"
                                           (lambda (&key rest-keywords) (%rk-string rest-keywords))
                                           :safe t :rest-keywords t))
                      :filters (list (list "t-rk-envf"
                                           (lambda (v &key rest-keywords)
                                             (format nil "~A/~A" v (%rk-string rest-keywords)))
                                           :safe t :rest-keywords '("zz"))))
               (error (c) c))))
    (ok (typep env 'template-environment)
        (format nil "environment entries take :rest-keywords (got ~A)" env))
    (when (typep env 'template-environment)
      (check-rows
       (list (list "environment global" '((:value (:global "t-rk-env" (:kw "a" 1)))) "a=1")
             (list "environment filter" '((:value (:filter "t-rk-envf" "v" (:kw "b" 2)))) "v/b=2"))
       :env env)
      (ok (equal (nth-value 2 (find-template-filter "t-rk-envf" env)) '("zz"))
          "an environment entry's option is the third value"))))

(deftest rest-keywords-find-third-value
  (ok (eq (nth-value 2 (find-template-global "t-rk-global")) t))
  (ok (equal (nth-value 2 (find-template-global "t-rk-sep")) '("sep")))
  (ok (null (nth-value 2 (find-template-global "t-rk-plain")))
      "no option: NIL")
  (ok (eq (nth-value 2 (find-template-filter "t-rk-filter")) t))
  (ok (eq (nth-value 2 (find-template-test "t-rk-test")) t)))

(deftest rest-keywords-default-unchanged
  (dolist (mode +modes+)
    (ok (condition-of
         (lambda ()
           (render '((:value (:global "t-rk-plain" "a" (:kw "zq_no_such_keyword_41" 1))))
                   :mode mode))
         'template-render-error)
        (format nil "~(~A~): without the option an unknown name is still a render error" mode))
    (ok (equal (render '((:value (:global "t-rk-plain" "a" (:kw "safe" 1)))) :mode mode)
               "a(:SAFE 1)")
        (format nil "~(~A~): without the option a known keyword is passed as before" mode))))

(deftest rest-keywords-option-checked
  (ok (signals (funcall *rk-register-global* "t-rk-bad" #'identity :rest-keywords 5) 'type-error)
      ":rest-keywords 5: TYPE-ERROR at registration")
  (ok (signals (funcall *rk-register-filter* "t-rk-bad" #'identity :rest-keywords '(:sep)) 'type-error)
      "a list of non-strings: TYPE-ERROR at registration")
  (ok (null (find-template-global "t-rk-bad"))
      "a refused entry is not registered"))
