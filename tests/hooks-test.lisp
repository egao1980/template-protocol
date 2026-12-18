(in-package #:template-protocol/tests)

;;; 0.8.0: operator hooks TEMPLATE-ADD / TEMPLATE-CONCAT (#36) and the
;;; emitter hook EMITTER-ATTRIBUTE-VALUE (#37). API: the issue comments.
;;; Every rendering case runs in both modes.

;;; ---- #36: a backend value with its own + and ~ ----

(defclass t-markup ()
  ((string :initarg :string :reader t-markup-string))
  (:documentation "A stand-in for a backend's safe-html."))

(defun t-markup (s) (make-instance 't-markup :string s))

(defun %t-escape (s)
  (with-output-to-string (out)
    (loop for c across (template-string s)
          do (if (char= c #\<) (write-string "&lt;" out) (write-char c out)))))

(defmethod template-add (syntax (a t-markup) b)
  (declare (ignore syntax))
  (t-markup (concatenate 'string (t-markup-string a) (%t-escape b))))

(defmethod template-add (syntax a (b t-markup))
  (declare (ignore syntax))
  (t-markup (concatenate 'string (%t-escape a) (t-markup-string b))))

(defmethod template-concat (syntax (a t-markup) b)
  (declare (ignore syntax))
  (t-markup (concatenate 'string (t-markup-string a) "~" (%t-escape b))))

(define-template-filter ("t-markup-str" :safe t) (m)
  (if (typep m 't-markup) (format nil "M[~A]" (t-markup-string m)) (template-string m)))

(deftest operator-hooks-defaults
  (ok (equal (template-add nil 1 2) 3))
  (ok (equal (template-add nil "a" "b") "ab"))
  (ok (equalp (template-add nil (vector 1) (vector 2)) #(1 2)))
  (ok (equal (template-concat nil 1 "a") "1a"))
  (ok (signals (template-add nil 1 "a") 'error)
      "default + on a number and a string: an error"))

(deftest operator-hooks-dispatch
  (let ((m (ctx "m" (t-markup "<i>")))
        (s (ctx "s" "b")))
    (check-rows
     (list
      (list "+ on a backend value and a string: its method"
            '((:value (:filter "t-markup-str" (:op "+" (:var "m") "<b>"))))
            "M[<i>&lt;b>]" m)
      (list "either side"
            '((:value (:filter "t-markup-str" (:op "+" "<b>" (:var "m")))))
            "M[&lt;b><i>]" m)
      (list "~ on a backend value"
            '((:value (:filter "t-markup-str" (:op "~" (:var "m") 1))))
            "M[<i>~1]" m)
      (list "core semantics unchanged: numbers" '((:value (:op "+" 1 2))) "3")
      (list "strings" '((:value (:op "+" "a" (:var "s")))) "ab" s)
      (list "~ on anything" '((:value (:op "~" (:var "s") 2))) "b2" s)))))

(deftest operator-hooks-limits
  (dolist (mode +modes+)
    (ok (condition-of (lambda ()
                        (render '((:value (:op "+" (:var "s") (:var "s"))))
                                :data (ctx "s" "abcdef")
                                :env (env :limits '(:value-size 8)) :mode mode))
                      'template-limit-exceeded)
        (format nil "~(~A~): the default + keeps :value-size" mode))))

;;; ---- #40: operand type errors read as Jinja's (0.9.0) ----

(defclass op-probe () ())

(deftest operand-type-messages
  (dolist (mode +modes+)
    (loop for (ir expected) in
          `((((:value (:op "+" "a" 1))) "unsupported operand type(s) for +: 'str' and 'int'")
            (((:value (:op "-" (:list 1) 1))) "unsupported operand type(s) for -: 'list' and 'int'")
            (((:value (:op "*" 1.5 "a"))) "unsupported operand type(s) for *: 'float' and 'str'")
            (((:value (:op "/" 1 (:var "n")))) "unsupported operand type(s) for /: 'int' and 'NoneType'")
            (((:value (:op "//" (:var "o") 2))) "unsupported operand type(s) for //: 'op-probe' and 'int'")
            (((:value (:op "%" 1 (:var "o")))) "unsupported operand type(s) for %: 'int' and 'op-probe'")
            (((:value (:op "**" "a" 2))) "unsupported operand type(s) for **: 'str' and 'int'")
            (((:value (:op "+" (:var "o") 1))) "unsupported operand type(s) for +: 'op-probe' and 'int'")
            (((:value (:neg "a"))) "bad operand type for unary -: 'str'"))
          do (let ((c (condition-of (lambda ()
                                      (render ir :data (ctx "o" (make-instance 'op-probe) "n" :null)
                                                 :mode mode))
                                    'template-render-error)))
               (ok (and c
                        (typep (template-error-cause c) 'type-error)
                        (search expected (princ-to-string c))
                        (not (search "#<" (princ-to-string c))))
                   (format nil "~(~A~): ~S → ~A (got ~A)" mode ir expected
                           (and c (princ-to-string c))))))))

;;; ---- #37: EMITTER-ATTRIBUTE-VALUE ----

(defclass parts-builder (list-builder) ()
  (:documentation "Records each dynamic attribute value's parts."))

(defmethod emitter-attribute-value ((e parts-builder) tag name parts)
  (list :tag tag :name name :parts parts))

(defun parts-render (ir data mode &key (emitter 'parts-builder))
  (render ir :data data :emitter emitter :mode mode))

(deftest attribute-value-hook
  (dolist (mode +modes+)
    (let ((got (parts-render '((:element :a ((:attr :id "lit")
                                             (:attr :title (:var "n"))
                                             (:attr :href ((:text "u?q=") (:value (:var "q")))))))
                             (ctx "n" 3 "q" (vector 1))
                             mode))
          (want (list (list :a
                            (list (cons :id "lit")
                                  (list* :title :tag :a :name :title
                                         (list :parts (list (cons :expr 3))))
                                  (list* :href :tag :a :name :href
                                         (list :parts (list (cons :text "u?q=")
                                                            (cons :value (vector 1))))))))))
      (ok (equalp got want)
          (format nil "~(~A~): parts with raw values, literal attributes untouched (got ~S)"
                  mode got)))
    (let* ((got (parts-render '((:element "p" ((:if (:var "on") ((:attr "data-x" (:var "m")))))))
                              (ctx "on" t "m" (t-markup "<i>"))
                              mode))
           (v (ignore-errors (cdr (first (second (first got)))))))
      (ok (and (equal (getf v :name) "data-x")
               (equal (getf v :tag) "p")
               (typep (cdr (first (getf v :parts))) 't-markup))
          (format nil "~(~A~): conditional attributes, a backend value keeps its type" mode)))
    (let ((got (parts-render '((:indent "  " (:element :b ((:attr :k (:var "n"))))))
                             (ctx "n" 1) mode))
          (want (list (list :text "  ")
                      (list :b (list (list* :k :tag :b :name :k
                                            (list :parts (list (cons :expr 1)))))))))
      (ok (equalp got want)
          (format nil "~(~A~): :indent forwards it (got ~S)" mode got)))))

(deftest attribute-value-hook-default
  (let ((e (make-instance 'list-builder)))
    (ok (equal (emitter-attribute-value e :a :b (list (cons :text "x") (cons :value 1)
                                                      (cons :value "y")))
               "x1y"))
    (ok (equal (emitter-attribute-value e :a :b (list (cons :expr 2))) "2")))
  (dolist (mode +modes+)
    (ok (equal (parts-render '((:element :a ((:attr :t ((:text "a ") (:value (:var "c"))))
                                             (:attr :u (:var "n")))))
                             (ctx "c" "b" "n" 4) mode :emitter 'list-builder)
               '((:a ((:t . "a b") (:u . "4")))))
        (format nil "~(~A~): the default joins as before" mode))))
