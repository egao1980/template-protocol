(in-package #:template-protocol/tests)

;;; 0.11.0: fixes from the 2026-12-17 review (cl-stack#892):
;;; #44 thread-safe caches, #45 nesting limit, #46 core untrusted limits,
;;; #47 bounded compile cache and generic "*" / "%", and the profile check
;;; on late-bound globals and FIND-PERMITTED-TEMPLATE-ENTRY
;;; (template-backend-jinja#28).

;;; ---- #44: one environment, several threads ----

(defun compile-in-threads (env threads count)
  "COUNT compiles per thread in ENV: a distinct source and a shared one each
time. (values errors templates-of-the-shared-source)."
  (let* ((lock (concurrency-protocol:make-lock))
         (errors '())
         (shared '())
         (workers
           (loop for th below threads
                 collect (let ((th th))
                           (concurrency-protocol:make-thread
                            (lambda ()
                              (handler-case
                                  (dotimes (i count)
                                    (compile-template
                                     (list (list :text (format nil "t~D-~D" th i)))
                                     :env env)
                                    (let ((tp (compile-template '((:text "same")) :env env)))
                                      (concurrency-protocol:with-lock (lock)
                                        (push tp shared))))
                                (serious-condition (c)
                                  (concurrency-protocol:with-lock (lock)
                                    (push c errors))))))))))
    (mapc #'concurrency-protocol:join-thread workers)
    (values errors shared)))

(deftest concurrent-compiles-in-one-environment
  (let ((*template-compile-mode* :interpret)
        (env (env)))
    (multiple-value-bind (errors shared) (compile-in-threads env 4 1500)
      (ok (null errors) (format nil "no condition: ~S" (first errors)))
      (ok (= (length shared) 6000) "every compile returned")
      (ok (every (lambda (tp) (eq tp (first shared))) shared)
          "an equal source gives one template"))
    (ok (equal (render-template (compile-template '((:text "after")) :env env) nil :env env)
               "after")
        "the environment still works")))

;;; ---- #45: nesting ----

(defun nested (n wrap seed)
  (let ((x seed))
    (dotimes (i n x) (setf x (funcall wrap x)))))

(defun nesting-error-p (thunk)
  (let ((c (condition-of thunk 'template-syntax-error)))
    (and c (search (princ-to-string *template-nesting-limit*)
                   (princ-to-string c))
         t)))

(deftest deep-nesting-is-a-syntax-error
  (ok (integerp *template-nesting-limit*))
  (dolist (case (list (list "not" (lambda (x) (list :not x)) 1 20000 :value)
                      (list "neg" (lambda (x) (list :neg x)) 1 20000 :value)
                      (list "left +" (lambda (x) (list :op "+" x 1)) 1 30000 :value)
                      (list "list" (lambda (x) (list :list x)) 1 20000 :value)
                      (list "if" (lambda (body) (list (list :if 1 body)))
                            '((:text "a")) 20000 :ops)))
    (destructuring-bind (what wrap seed n kind) case
      (let ((ir (if (eq kind :value)
                    (list (list :value (nested n wrap seed)))
                    (nested n wrap seed))))
        (ok (nesting-error-p (lambda () (compile-template ir :env (env))))
            (format nil "~A x ~D: template-syntax-error naming the limit" what n))
        (ok (nesting-error-p (lambda () (validate-ir ir)))
            (format nil "~A x ~D: validate-ir too" what n))))))

(deftest nesting-under-the-limit-compiles
  (let ((depth (- *template-nesting-limit* 10)))
    (dolist (mode +modes+)
      (ok (equal (render (list (list :value (nested depth (lambda (x) (list :op "+" x 1)) 0)))
                         :mode mode)
                 (princ-to-string depth))
          (format nil "~(~A~): ~D nested +" mode depth))
      (ok (equal (render (nested depth (lambda (body) (list (list :if 1 body))) '((:text "a")))
                         :mode mode)
                 "a")
          (format nil "~(~A~): ~D nested :if" mode depth)))
    (let ((*template-nesting-limit* 20))
      (ok (nesting-error-p
           (lambda () (compile-template (list (list :value (nested 30 (lambda (x) (list :not x)) 1)))
                                        :env (env))))
          "the limit is a special variable"))))

;;; ---- #46: an untrusted environment has limits of its own ----

(defun nested-loops (n)
  (nested n (lambda (body) (list (list :for (list "x" '(:var "xs")) body))) '((:text "a"))))

(deftest untrusted-default-limits
  (ok (getf *untrusted-template-limits* :loop-iterations) "the defaults are public")
  (dolist (mode +modes+)
    (dolist (env (list (env :profile :untrusted) (env)))
      (let ((c (condition-of (lambda () (render (nested-loops 20) :data (ctx "xs" #(1 2))
                                                                  :env env :mode mode))
                             'template-limit-exceeded)))
        (ok (and c (eq (template-error-limit c) :loop-iterations)
                 (eql (template-error-limit-value c)
                      (getf *untrusted-template-limits* :loop-iterations)))
            (format nil "~(~A~): 2^20 iterations stop" mode))))
    (ok (equal (length (render (nested-loops 10) :data (ctx "xs" #(1 2))
                               :env (env :profile :untrusted :limits '(:loop-iterations nil))
                               :mode mode))
               1024)
        (format nil "~(~A~): an explicit NIL is no limit" mode))
    (ok (condition-of (lambda () (render (nested-loops 4) :data (ctx "xs" #(1 2))
                                         :env (env :profile :untrusted
                                                   :limits '(:loop-iterations 10))
                                         :mode mode))
                      'template-limit-exceeded)
        (format nil "~(~A~): a given key replaces the default" mode))
    (ok (equal (length (render (nested-loops 17) :data (ctx "xs" #(1 2))
                               :env (env :profile :trusted) :mode mode))
               131072)
        (format nil "~(~A~): :trusted gets no defaults" mode))))

(deftest untrusted-default-output-and-value-limits
  (let ((env (env)))
    (ok (condition-of (lambda () (render '((:value (:op "*" "a" 100000000))) :env env))
                      'template-limit-exceeded)
        ":value-size")
    (ok (condition-of (lambda () (render '((:value (:op "**" 10 100000))) :env env))
                      'template-limit-exceeded)
        ":integer-digits")
    (ok (condition-of (lambda () (render +forever+ :env env)) 'template-limit-exceeded)
        ":recursion")))

;;; ---- #47: a bounded compile cache, :render-source not cached ----

(defun cache-entries (env)
  (getf (stack-cache:cache-stats (environment-cache env)) :entries))

(deftest compile-cache-is-bounded
  (let ((*template-compile-mode* :interpret))
    (let ((env (env :cache 16)))
      (dotimes (i 10000)
        (compile-template (list (list :text (princ-to-string i))) :env env))
      (ok (<= (cache-entries env) 16) "at most the bound")
      (let ((tp (compile-template '((:text "x")) :env env)))
        (ok (eq tp (compile-template '((:text "x")) :env env)) "still caches")))
    (let ((env (env)))
      (dotimes (i 3000)
        (render-template (list (list :text (princ-to-string i))) nil :env env))
      (ok (<= (cache-entries env) +default-template-cache-size+) "the default bound"))
    (ok (null (environment-cache (env :cache nil))) ":cache nil: no cache")))

(deftest render-source-is-not-cached-in-the-environment
  (let* ((*template-compile-mode* :interpret)
         (env (env))
         (tp (compile-template '((:render-source (:var "s"))) :env env :name "outer"))
         (before (cache-entries env)))
    (dotimes (i 50)
      (ok (equal (render-template tp (ctx "s" (list (list :text (princ-to-string i)))) :env env)
                 (princ-to-string i))))
    (ok (= (cache-entries env) before) "50 distinct sources, no new entry")))

;;; ---- #47: "*" and "%" are generic ----

(defclass tally () ((n :initarg :n :reader tally-n)))

(defmethod template-multiply (syntax (a tally) b)
  (declare (ignore syntax))
  (format nil "tally*~A" b))
(defmethod template-modulo (syntax (a tally) b)
  (declare (ignore syntax))
  (format nil "tally%~A" b))

(deftest multiply-and-modulo-are-generic
  (dolist (mode +modes+)
    (ok (equal (render '((:value (:op "*" (:var "t") 3)) (:text " ")
                         (:value (:op "%" (:var "t") 4)))
                       :data (ctx "t" (make-instance 'tally :n 1)) :mode mode)
               "tally*3 tally%4")
        (format nil "~(~A~): methods on a backend class" mode))
    (ok (equal (render '((:value (:op "*" 3 "ab"))) :mode mode) "ababab")
        (format nil "~(~A~): int * str" mode))
    (ok (same (evaluate-expression '(:op "*" (:list 1 2) 2) nil) #(1 2 1 2))
        (format nil "~(~A~): list * int" mode))
    (ok (same (evaluate-expression '(:op "*" 2 (:list 1)) nil) #(1 1))
        (format nil "~(~A~): int * list" mode))
    (let ((c (condition-of (lambda () (render '((:value (:op "*" (:list 0) (:op "**" 10 9))))
                                              :env (env :limits '(:value-size 1000))
                                              :mode mode))
                           'template-limit-exceeded)))
      (ok (and c (eq (template-error-limit c) :value-size))
          (format nil "~(~A~): list * int checks :value-size first" mode)))
    (ok (condition-of (lambda () (render '((:value (:op "*" "a" "b"))) :mode mode))
                      'template-render-error)
        (format nil "~(~A~): str * str is still an error" mode))))

;;; ---- template-backend-jinja#28: no entry past the profile at render time ----

(deftest late-global-needs-the-profile
  (dolist (mode +modes+)
    (let* ((env (env :profile :untrusted))
           (*template-compile-mode* mode)
           (tp (compile-template '((:value (:call-name "later" (2)))) :env env))
           (called nil))
      (register-template-global "later" (lambda (n) (setf called t) (format nil "LATER~A" n))
                                :environment env)
      (ok (signals (render-template tp nil :env env) 'template-forbidden-error)
          (format nil "~(~A~): an unsafe global registered after compiling" mode))
      (ok (not called) (format nil "~(~A~): not called" mode))
      (register-template-global "later" (lambda (n) (format nil "OK~A" n))
                                :environment env :safe t)
      (ok (equal (render-template tp nil :env env) "OK2")
          (format nil "~(~A~): a safe one is called" mode)))))

(deftest find-permitted-template-entry-asks-the-profile
  (let ((untrusted (env :profile :untrusted
                        :filters `(("secret" ,#'string-upcase)
                                   ("fine" ,#'string-downcase :safe t))
                        :tests `(("probe" ,#'evenp))))
        (trusted (env :profile :trusted :filters `(("secret" ,#'string-upcase)))))
    (ok (signals (find-permitted-template-entry :filter "secret" :environment untrusted)
                 'template-forbidden-error)
        "an unsafe filter is refused")
    (ok (signals (find-permitted-template-entry :test "probe" :environment untrusted)
                 'template-forbidden-error)
        "an unsafe test is refused")
    (let ((c (condition-of (lambda () (find-permitted-template-entry :filter "secret"
                                                                     :environment untrusted))
                           'template-forbidden-error)))
      (ok (and c (eq (template-error-kind c) :filter)) "kind :filter"))
    (ok (eq (find-permitted-template-entry :filter "fine" :environment untrusted)
            #'string-downcase)
        "a safe filter is returned")
    (ok (eq (find-permitted-template-entry :filter "secret" :environment trusted)
            #'string-upcase)
        "trusted: any entry")
    (ok (null (find-permitted-template-entry :filter "nope" :environment untrusted))
        "no entry: NIL")
    (ok (signals (find-permitted-template-entry :global "t-env") 'template-forbidden-error)
        "default: the current environment (untrusted)")))
