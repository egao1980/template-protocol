(in-package #:template-protocol/tests)

;;; Brief: "Safety" (profiles, items 1-5) and the sandbox suite of
;;; "Conformance and tests". Limits: src/environment.lisp header.

(defvar *side-effect* nil)

(defparameter +lisp-everywhere+
  '(((:value (:lisp (setf *side-effect* t))))
    ((:if (:lisp (setf *side-effect* t)) ((:text "a"))))
    ((:for ("x" (:lisp (setf *side-effect* t))) ((:text "a"))))
    ((:let (("a" (:lisp (setf *side-effect* t)))) (:text "a")))
    ((:element :p ((:attr :id (:lisp (setf *side-effect* t))))))
    ((:value (:filter "t-upper" (:lisp (setf *side-effect* t)))))
    ((:value (:list 1 (:dict ("k" (:lisp (setf *side-effect* t)))))))
    (:template (:macros (("m" () (:value (:lisp (setf *side-effect* t))))))
     (:call "m" ()))
    (:template (:macros (("m" ("a") (:value (:var "a")))))
     (:call "m" ((:lisp (setf *side-effect* t)))))
    ((:raise (:lisp (setf *side-effect* t)))))
  "(:lisp …) in every position.")

(deftest untrusted-refuses-before-compiling
  (dolist (ir +lisp-everywhere+)
    (setf *side-effect* nil)
    (ok (signals (compile-template ir :env (env :profile :untrusted)) 'template-forbidden-error)
        (format nil "refused: ~S" ir))
    (ok (null *side-effect*) "nothing ran")))

(deftest untrusted-registry-entries
  (let ((env (env :profile :untrusted)))
    (dolist (ir '(((:value (:filter "t-shell" "x")))
                  ((:if (:test "t-unsafe-test" 1) ((:text "a"))))
                  ((:value (:global "t-env")))
                  ((:value (:method "s" "t-unsafe-method")))
                  ((:value (:method "s" "__class__")))))
      (ok (signals (compile-template ir :env env) 'template-forbidden-error)
          (format nil "refused: ~S" ir)))
    (ok (equal (render '((:value (:filter "t-upper" (:method " a " "t-strip")))
                         (:if (:test "t-even" 2) ((:text "!"))))
                       :env env)
               "A!")
        ":safe entries render")))

(deftest trusted-allows-lisp
  (setf *side-effect* nil)
  (ok (equal (render '((:value (:lisp (progn (setf *side-effect* t) "ran"))))
                     :env (env :profile :trusted))
             "ran"))
  (ok *side-effect*))

(deftest attribute-probes
  (dolist (mode +modes+)
    (ok (equal (render '((:value (:get (:var "s") "__class__"))) :data (ctx "s" "abc") :mode mode)
               "")
        (format nil "~(~A~): __class__ on a string" mode))
    (ok (equal (render '((:value (:get (:var "o") "secret")))
                       :data (ctx "o" (make-instance 'opaque)) :mode mode)
               "")
        (format nil "~(~A~): slots of an object that did not opt in" mode))
    (ok (equal (render '((:value (:get (:var "p") "x")))
                       :data (ctx "p" (make-instance 'point :x 5)) :mode mode)
               "5")
        (format nil "~(~A~): an object that opted in" mode))))

(defun limit-condition (ir limits &key (mode :compile) data)
  (condition-of (lambda () (render ir :data data :env (env :limits limits) :mode mode))
                'template-limit-exceeded))

(deftest loop-limit
  (dolist (mode +modes+)
    (ok (equal (render '((:for ("i" (:global "t-range" 10)) ((:text "x"))))
                       :env (env :limits '(:loop-iterations 10)) :mode mode)
               "xxxxxxxxxx")
        (format nil "~(~A~): at the limit" mode))
    (let ((c (limit-condition '((:for ("i" (:global "t-range" 11)) ((:text "x"))))
                              '(:loop-iterations 10) :mode mode)))
      (ok c (format nil "~(~A~): over the limit" mode))
      (ok (and c (eq (template-error-limit c) :loop-iterations)
               (eql (template-error-limit-value c) 10))
          (format nil "~(~A~): limit and value" mode)))
    (ok (limit-condition '((:for ("i" (:global "t-range" 6)) ((:text "x")))
                           (:for ("i" (:global "t-range" 6)) ((:text "x"))))
                         '(:loop-iterations 10) :mode mode)
        (format nil "~(~A~): counted over the whole render" mode))
    (ok (limit-condition '((:for ("i" (:global "t-range" 1000000)) ((:text "x"))))
                         '(:loop-iterations 1000) :mode mode)
        (format nil "~(~A~): a huge loop stops early" mode))
    (let ((signals 0))
      (ok (equal (handler-bind ((template-limit-exceeded
                                  (lambda (c) (declare (ignore c)) (incf signals) (continue))))
                   (render '((:for ("i" (:global "t-range" 15)) ((:text "x"))))
                           :env (env :limits '(:loop-iterations 10)) :mode mode))
                 "xxxxxxxxxxxxxxx")
          (format nil "~(~A~): CONTINUE lifts the limit" mode))
      (ok (= signals 1) (format nil "~(~A~): for the rest of the render" mode)))))

(defparameter +countdown+
  '(:template (:macros (("down" ("n")
                         (:if (:op ">" (:var "n") 0)
                          ((:text "x") (:call "down" ((:op "-" (:var "n") 1))))))))
    (:call "down" ((:var "n")))))

(defparameter +forever+
  '(:template (:macros (("loop" () (:call "loop" ()))))
    (:call "loop" ())))

(deftest recursion-limit
  (dolist (mode +modes+)
    (ok (equal (render +countdown+ :data (ctx "n" 5) :env (env :limits '(:recursion 10)) :mode mode)
               "xxxxx")
        (format nil "~(~A~): under the limit" mode))
    (let ((c (limit-condition +countdown+ '(:recursion 10) :mode mode :data (ctx "n" 20))))
      (ok (and c (eq (template-error-limit c) :recursion))
          (format nil "~(~A~): deep recursion" mode)))
    (let ((c (limit-condition +forever+ '(:recursion 50) :mode mode)))
      (ok (and c (eq (template-error-limit c) :recursion))
          (format nil "~(~A~): endless recursion stops at the limit" mode)))))

(deftest output-limit
  (dolist (mode +modes+)
    (ok (equal (render '((:text "abcde")) :env (env :limits '(:output-size 5)) :mode mode)
               "abcde")
        (format nil "~(~A~): at the limit" mode))
    (let ((c (limit-condition '((:text "abc") (:text "def")) '(:output-size 5) :mode mode)))
      (ok (and c (eq (template-error-limit c) :output-size)
               (eql (template-error-limit-value c) 5))
          (format nil "~(~A~): text over the limit" mode)))
    (ok (limit-condition '((:value "abcdef")) '(:output-size 5) :mode mode)
        (format nil "~(~A~): values count" mode))
    (ok (limit-condition '((:for ("i" (:global "t-range" 100000)) ((:text "xxxxxxxxxx"))))
                         '(:output-size 1000) :mode mode)
        (format nil "~(~A~): giant output stops early" mode))))

(deftest custom-profile-in-environment
  (let ((env (env :profile (stack-policy:parse-policy
                            '(defpolicy no-loops (:default :permit)
                              (forbid :action "op" :resource "for"))))))
    (ok (signals (compile-template '((:for ("x" (:var "xs")) ((:text "a")))) :env env)
                 'template-forbidden-error))
    (ok (equal (render '((:text "a")) :env env) "a"))))
