(in-package #:template-protocol/tests)

;;; Brief: "Context data model" (json-protocol's model), "Safety" item 4.
;;; Rules: src/data.lisp header.

(deftest template-get-mappings
  (ok (equal (multiple-value-list (template-get (ctx "a" 1) "a")) '(1 t)))
  (let ((h (make-hash-table)))
    (setf (gethash :people h) "p")
    (ok (equal (template-get h "people") "p") "keyword keys match by downcased name"))
  (ok (equal (template-get (template-dict '(:a 1 :b 2)) "b") 2) "a wrapped plist")
  (ok (equal (template-get (template-dict '(("a" . 1) ("b" . 2))) "a") 1) "a wrapped alist")
  (ok (template-dict-p (template-dict '(:a 1))))
  (ok (template-undefined-p (template-get '(:a 1) "a")) "a bare plist is a sequence")
  (ok (null (nth-value 1 (template-get (ctx "a" 1) "zz"))) "missing: found-p NIL")
  (ok (template-undefined-p (template-get (ctx "a" 1) "zz"))))

(deftest template-get-sequences
  (ok (equal (template-get (vector "a" "b" "c") 1) "b"))
  (ok (equal (template-get (vector "a" "b" "c") -1) "c"))
  (ok (equal (template-get (list "a" "b") 0) "a"))
  (ok (equal (template-get "abc" 2) "c"))
  (ok (template-undefined-p (template-get (vector 1) 5))))

(deftest template-get-sandbox
  (ok (template-undefined-p (template-get "abc" "__class__")) "no Lisp-level attributes")
  (ok (template-undefined-p (template-get (make-instance 'opaque) "secret"))
      "CLOS objects without a method expose nothing")
  (ok (equal (template-get (make-instance 'point :x 3) "x") 3) "opt-in through a method")
  (ok (template-undefined-p (template-get (make-instance 'point :x 3) "secret"))))

(deftest template-truth
  (dolist (row `((nil nil) (:null nil) (0 nil) (0.0 nil) ("" nil) (,(vector) nil)
                 (,(ctx) nil) (,(template-dict '()) nil)
                 (,(make-instance 'template-undefined) nil)
                 (t t) (1 t) ("a" t) ("0" t) (,(vector 1) t) ((1) t) (,(ctx "a" 1) t)))
    (destructuring-bind (value expected) row
      (ok (eq (and (template-truthy-p value) t) expected)
          (format nil "truthy ~S → ~S" value expected)))))

(deftest template-strings
  (dolist (row `(("a" "a") (#\b "b") (42 "42") (-3 "-3") (:null "")
                 (,(make-instance 'template-undefined) "")))
    (destructuring-bind (value expected) row
      (ok (equal (template-string value) expected)
          (format nil "string ~S → ~S" value expected))))
  (ok (equal (with-output-to-string (s) (template-write-string 12 s)) "12")))

(deftest template-lookup-scopes
  (ok (equal (template-lookup (make-render-context (ctx "a" 1)) "a") 1))
  (ok (template-undefined-p (template-lookup (make-render-context (ctx "a" 1)) "b")))
  (ok (equal (template-lookup (make-render-context (template-dict '(:a 2))) "a") 2))
  (ok (template-undefined-p (template-lookup (make-render-context nil) "a")) "NIL context"))

(defun collect-loop (iterable &rest keys)
  (let ((out '()))
    (template-iterate iterable
                      (lambda (item loop)
                        (push (cons item (mapcar (lambda (k) (template-get loop k)) keys))
                              out)))
    (nreverse out)))

(deftest template-iterate-loop-object
  (ok (same (collect-loop (vector "a" "b" "c") "index" "index0" "first" "last" "length")
            '(("a" 1 0 t nil 3) ("b" 2 1 nil nil 3) ("c" 3 2 nil t 3))))
  (ok (same (collect-loop (list "a" "b") "revindex" "revindex0")
            '(("a" 2 1) ("b" 1 0))))
  (ok (let ((next (mapcar #'second (collect-loop (vector "a" "b" "c") "nextitem"))))
        (and (equal (first next) "b") (equal (second next) "c")
             (template-undefined-p (third next))))
      "nextitem; undefined at the end")
  (ok (same (mapcar #'car (collect-loop (ctx "k" 1))) '("k")) "mappings iterate keys")
  (ok (null (collect-loop :null)) ":null iterates nothing")
  (ok (null (collect-loop (make-instance 'template-undefined))) "undefined iterates nothing"))
