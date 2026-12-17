(in-package #:template-protocol/tests)

;;; 0.12.0: #49 mapping keys as names, #51 per-render value budget.

;;; ---- #49: keyword keys are iterated as their names ----

(defun keyword-table ()
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash :a h) 1)
    h))

(deftest items-of-keyword-keys-are-names
  (ok (equal (coerce (template-items (template-dict '(:a 1))) 'list) '("a"))
      "plist dict")
  (ok (equal (coerce (template-items (template-dict '((:a . 1)))) 'list) '("a"))
      "alist dict")
  (ok (equal (coerce (template-items (keyword-table)) 'list) '("a"))
      "EQUAL table")
  (ok (equal (coerce (template-items (template-dict '(:null 1 "b" 2))) 'list)
             '(:null "b"))
      ":null and string keys stay as they are")
  (dolist (mode +modes+)
    (dolist (m (list (template-dict '(:a 1)) (keyword-table)))
      (ok (equal (render '((:for ("k" (:var "m"))
                            ((:value (:op "==" (:var "k") "a")) (:text "=")
                             (:value (:get (:var "m") (:var "k"))))))
                         :data (ctx "m" m) :mode mode)
                 "True=1")
          (format nil "~(~A~): a :for sees the name, and the name finds the value"
                  mode)))))

;;; ---- #51: :total-value-size ----

(defun big-filter (x)
  (declare (ignore x))
  (check-template-limit :value-size 900)
  "x")

(defun ten-values (&key filter)
  (list (list :for (list "i" (list :list 1 2 3 4 5 6 7 8 9 10))
              (list (list :value (if filter
                                     '(:filter "big" (:var "i"))
                                     '(:op "*" "a" 900)))))))

(defun budget-env (limits)
  (env :limits limits :filters (list (list "big" 'big-filter :safe t))))

(deftest total-value-size-bounds-a-render
  (ok (integerp (getf *untrusted-template-limits* :total-value-size))
      "an untrusted default")
  (ok (> (getf *untrusted-template-limits* :total-value-size)
         (getf *untrusted-template-limits* :value-size))
      "more than one value")
  (dolist (mode +modes+)
    (dolist (filter '(nil t))
      (let* ((env (budget-env '(:value-size 1000 :total-value-size 5000)))
             (c (condition-of (lambda () (render (ten-values :filter filter)
                                                 :env env :mode mode))
                              'template-limit-exceeded)))
        (ok (and c (eq (template-error-limit c) :total-value-size)
                 (eql (template-error-limit-value c) 5000))
            (format nil "~(~A~) ~:[core *~;front-end check~]: ten values of 900 stop"
                    mode filter))
        (ok (equal (length (handler-bind ((template-limit-exceeded #'continue))
                             (render (ten-values :filter filter) :env env :mode mode)))
                   (if filter 10 9000))
            (format nil "~(~A~): CONTINUE lifts it" mode))
        (ok (equal (length (render (ten-values :filter filter)
                                   :env (budget-env '(:value-size 1000 :total-value-size 9000))
                                   :mode mode))
                   (if filter 10 9000))
            (format nil "~(~A~): at the limit is fine" mode))
        (ok (equal (length (render (ten-values :filter filter)
                                   :env (env :profile :trusted
                                             :filters (list (list "big" 'big-filter :safe t)))
                                   :mode mode))
                   (if filter 10 9000))
            (format nil "~(~A~): no limit when none is named" mode))))))
