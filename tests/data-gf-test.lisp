(in-package #:template-protocol/tests)

;;; 0.2.3: generic data access (src/data.lisp header, "0.2.3: generic data
;;; access"), ordered namespace attributes (#10), the render's environment
;;; (#11), render errors from registry entries (#12). Every rendering case
;;; runs in both modes.

;;; ---- A test-local sequence and mapping (backend values) ----

(defclass t-seq ()
  ((items :initarg :items :reader t-seq-items))
  (:documentation "A backend value that acts as a sequence (a Jinja tuple)."))

(defun t-seq (&rest items) (make-instance 't-seq :items (coerce items 'simple-vector)))

(defmethod template-items ((object t-seq)) (t-seq-items object))

(defmethod template-get ((object t-seq) key)
  (let* ((items (t-seq-items object))
         (n (length items)))
    (if (and (integerp key) (<= (- n) key) (< key n))
        (values (svref items (mod key n)) t)
        (values (template-get nil key) nil))))

(defmethod template-string ((object t-seq))
  (format nil "(~{~A~^, ~})" (map 'list #'template-string (t-seq-items object))))

(defmethod template-truthy-p ((object t-seq)) (plusp (length (t-seq-items object))))

(defmethod template-contains-p (syntax (container t-seq) item)
  (and (find item (t-seq-items container) :test (lambda (x y) (template-equal syntax x y))) t))

(defmethod template-equal (syntax (a t-seq) (b t-seq))
  (let ((x (t-seq-items a)) (y (t-seq-items b)))
    (and (= (length x) (length y))
         (every (lambda (p q) (template-equal syntax p q)) x y))))

(defmethod template-compare (syntax (a t-seq) (b t-seq))
  ;; Lexicographic, as Python tuples.
  (let ((x (t-seq-items a)) (y (t-seq-items b)))
    (loop for i below (min (length x) (length y))
          for order = (template-compare syntax (svref x i) (svref y i))
          unless (eql order 0) do (return order)
          finally (return (- (length x) (length y))))))

(defclass t-map ()
  ((entries :initarg :entries :reader t-map-entries))
  (:documentation "A backend value that acts as a mapping (an alist inside)."))

(defun t-map (&rest alist) (make-instance 't-map :entries alist))

(defmethod template-items ((object t-map)) (mapcar #'car (t-map-entries object)))

(defmethod template-get ((object t-map) key)
  (let ((cell (assoc key (t-map-entries object) :test #'equal)))
    (if cell (values (cdr cell) t) (values (template-get nil key) nil))))

(defmethod template-string ((object t-map))
  (format nil "{~{~A~^, ~}}"
          (mapcar (lambda (c) (format nil "~A: ~A" (car c) (template-string (cdr c))))
                  (t-map-entries object))))

(defmethod template-truthy-p ((object t-map)) (and (t-map-entries object) t))

(define-template-filter ("t-length" :safe t) (x) (template-length x))

(defun yes-no (test) `(:if ,test ((:text "y")) ((:text "n"))))

(deftest backend-sequence
  (let ((data (ctx "s" (t-seq 1 2 3) "s2" (t-seq 1 2 3) "s3" (t-seq 1 2 4)
                   "e" (t-seq) "v" (vector 1 2 3))))
    (check-rows
     `(("{% for x in s %}{{ x }}/{{ loop.length }} {% endfor %}"
        ((:for ("x" (:var "s")) ((:value (:var "x")) (:text "/")
                                 (:value (:get (:var "loop") "length")) (:text " "))))
        "1/3 2/3 3/3 " ,data)
       ("{% for a, b in [s, s3] %}{{ b }}{% endfor %}: unpacking reads TEMPLATE-GET"
        ((:for (("a" "b") (:list (:var "s") (:var "s3"))) ((:value (:var "b")))))
        "22" ,data)
       ("{{ s|length }} {{ e|length }}"
        ((:value (:filter "t-length" (:var "s"))) (:text " ")
         (:value (:filter "t-length" (:var "e"))))
        "3 0" ,data)
       ("2 in s, 5 in s"
        (,(yes-no '(:op "in" 2 (:var "s"))) ,(yes-no '(:op "in" 5 (:var "s"))))
        "yn" ,data)
       ("truthiness: s, e, not e, e or 'x'"
        (,(yes-no '(:var "s")) ,(yes-no '(:var "e")) ,(yes-no '(:not (:var "e")))
         (:value (:or (:var "e") "x")))
        "ynyx" ,data)
       ("s == s2, s != s3, s == v"
        (,(yes-no '(:op "==" (:var "s") (:var "s2")))
         ,(yes-no '(:op "!=" (:var "s") (:var "s3")))
         ,(yes-no '(:op "==" (:var "s") (:var "v"))))
        "yyn" ,data)
       ("s < s3, s3 <= s, s >= s2"
        (,(yes-no '(:op "<" (:var "s") (:var "s3")))
         ,(yes-no '(:op "<=" (:var "s3") (:var "s")))
         ,(yes-no '(:op ">=" (:var "s") (:var "s2"))))
        "yny" ,data)
       ("s[0] s[-1] s.x"
        ((:value (:get (:var "s") 0)) (:value (:get (:var "s") -1))
         (:value (:get (:var "s") "x")))
        "13" ,data)
       ("{{ s }} {{ e }}"
        ((:value (:var "s")) (:text " ") (:value (:var "e")))
        "(1, 2, 3) ()" ,data)
       ("s in [s2]: sequence membership uses TEMPLATE-EQUAL"
        (,(yes-no '(:op "in" (:var "s") (:list (:var "s2")))))
        "y" ,data)))))

(deftest backend-mapping
  (let ((data (ctx "m" (t-map '("a" . 1) '("b" . 2)) "e" (t-map))))
    (check-rows
     `(("{% for k in m %}{{ k }}={{ m[k] }} {% endfor %}"
        ((:for ("k" (:var "m")) ((:value (:var "k")) (:text "=")
                                 (:value (:get (:var "m") (:var "k"))) (:text " "))))
        "a=1 b=2 " ,data)
       ("{{ m.b }}{{ m.zz }}" ((:value (:get (:var "m") "b")) (:value (:get (:var "m") "zz")))
        "2" ,data)
       ("{{ m|length }}" ((:value (:filter "t-length" (:var "m")))) "2" ,data)
       ("'a' in m, 'z' in m: default TEMPLATE-CONTAINS-P asks TEMPLATE-GET"
        (,(yes-no '(:op "in" "a" (:var "m"))) ,(yes-no '(:op "in" "z" (:var "m"))))
        "yn" ,data)
       ("m, e" (,(yes-no '(:var "m")) ,(yes-no '(:var "e"))) "yn" ,data)
       ("{{ m }}" ((:value (:var "m"))) "{a: 1, b: 2}" ,data)))))

(deftest data-gf-defaults
  (ok (equalp (template-items "ab") #("a" "b")))
  ;; 0.12.0 (#49): keyword keys are iterated as their names
  (ok (equal (template-items (template-dict '(:x 1 :y 2))) '("x" "y")))
  (ok (equalp (template-items :null) #()))
  (ok (equal (mapcar #'template-length (list "abc" (vector 1 2) '(1 2 3 4) (ctx "a" 1)
                                             (template-dict '(:a 1 :b 2)) nil :null))
             '(3 2 4 1 2 0 0)))
  (ok (signals (template-length 5) 'template-render-error) "a number has no length")
  (ok (equal (mapcar #'template-truthy-p (list 0 1 "" "a" #() (vector 1) :null t))
             '(nil t nil t nil t nil t)))
  (ok (template-equal nil 1 1.0))
  (ok (not (template-equal nil 1 "1")))
  (ok (equal (list (template-compare nil 1 2) (template-compare nil "b" "a")
                   (template-compare nil 2 2))
             '(-1 1 0)))
  (ok (signals (template-compare nil 1 "a") 'type-error))
  (ok (template-contains-p nil "abc" "b"))
  (ok (template-contains-p nil (vector 1 2) 2))
  (ok (template-contains-p nil (ctx "a" 1) "a"))
  (ok (not (template-contains-p nil nil 1)))
  (ok (signals (template-contains-p nil 5 1) 'type-error)))

;;; ---- #10: namespace attributes in insertion order ----

(deftest namespace-attributes-ordered
  (let ((ns (make-template-namespace :attributes '(("z" . 1) ("a" . 2)))))
    (ok (equal (template-namespace-attributes ns) '(("z" . 1) ("a" . 2)))
        ":attributes alist, in order")
    (template-set-attribute ns "m" 3)
    (template-set-attribute ns "z" 4)
    (ok (equal (template-namespace-attributes ns) '(("z" . 4) ("a" . 2) ("m" . 3)))
        "a new name goes last; setting an existing one keeps its place"))
  (let* ((names (loop for i from 60 downto 1 collect (format nil "k~D" i)))
         (ns (make-template-namespace)))
    (dolist (n names) (template-set-attribute ns n n))
    (ok (equal (mapcar #'car (template-namespace-attributes ns)) names)
        "many attributes keep insertion order"))
  (ok (equal (template-namespace-attributes
              (make-instance 'template-namespace :attributes (template-dict '(:b 1 :a 2))))
             '(("b" . 1) ("a" . 2)))
      "the :attributes initarg takes a mapping; keyword keys become names")
  (ok (equal (template-namespace-attributes
              (make-template-namespace (template-dict '(:x 1 :y 2)) :attributes '(("x" . 9))))
             '(("x" . 9) ("y" . 2)))
      "mappings, then :attributes, later ones winning")
  (let ((copy (make-template-namespace
               (make-template-namespace :attributes '(("q" . 1) ("p" . 2))))))
    (ok (equal (template-namespace-attributes copy) '(("q" . 1) ("p" . 2)))
        "copying a namespace keeps its order"))
  (dolist (mode +modes+)
    (let ((ns (make-template-namespace)))
      (render '((:set-attr (:var "ns") "c" 1) (:set-attr (:var "ns") "a" 2)
                (:set-attr (:var "ns") "c" 3))
              :data (ctx "ns" ns) :mode mode)
      (ok (equal (template-namespace-attributes ns) '(("c" . 3) ("a" . 2)))
          (format nil "~(~A~): (:set-attr …) order" mode)))))

;;; ---- #11: the render's environment ----

(define-template-filter ("t-apply" :safe t) (value filter-name)
  ;; Jinja's map('f') on one value: FILTER-NAME resolves in the render's env.
  (funcall (find-template-filter filter-name) value))

(define-template-global ("t-env-of-render" :safe t) ()
  (current-template-environment))

(deftest render-environment-reaches-entries
  (let ((up (env :filters `(("t-cur" ,#'string-upcase :safe t))))
        (down (env :filters `(("t-cur" ,#'string-downcase :safe t)))))
    (dolist (mode +modes+)
      (ok (equal (render '((:value (:filter "t-apply" "aB" "t-cur"))) :env up :mode mode) "AB")
          (format nil "~(~A~): filter by name in the first environment" mode))
      (ok (equal (render '((:value (:filter "t-apply" "aB" "t-cur"))) :env down :mode mode) "ab")
          (format nil "~(~A~): and in the second" mode))
      (let ((seen nil))
        (register-template-global "t-env-capture"
                                  (lambda () (setf seen (current-template-environment)) "")
                                  :safe t :environment up)
        (render '((:value (:global "t-env-capture"))) :env up :mode mode)
        (ok (eq seen up) (format nil "~(~A~): CURRENT-TEMPLATE-ENVIRONMENT" mode))))
    (ok (eq (evaluate-expression '(:global "t-env-of-render") nil :env down) down)
        "EVALUATE-EXPRESSION binds it too")
    (ok (null (find-template-filter "t-cur")) "outside a render: *template-environment*")
    (ok (eq (current-template-environment) *template-environment*))))

;;; ---- #12: render errors from registry entries ----

(define-template-filter ("t-fail" :safe t) (x)
  (signal-template-render-error "bad ~A" x)
  "not reached")

(define-template-test ("t-fail" :safe t) (x)
  (signal-template-render-error "bad test ~A" x))

(deftest entry-render-errors
  (dolist (mode +modes+)
    (let ((c (condition-of
              (lambda () (render '((:text "a") (:value (:filter "t-fail" 1 (:at 4 9))))
                                 :mode mode :name "page"))
              'template-render-error)))
      (ok (and c (equal (list (template-error-name c) (template-error-line c)
                              (template-error-column c) (template-error-message c))
                        '("page" 4 9 "bad 1")))
          (format nil "~(~A~): name, line, column, message" mode)))
    (ok (equal (handler-bind ((template-render-error (lambda (c) (declare (ignore c))
                                                       (use-value "U"))))
                 (render '((:value (:filter "t-fail" 1)) (:text "!")) :mode mode))
               "U!")
        (format nil "~(~A~): USE-VALUE is the expression's value" mode))
    (ok (equal (handler-bind ((template-render-error (lambda (c) (declare (ignore c))
                                                       (continue))))
                 (render '((:text "[") (:value (:filter "t-fail" 1)) (:text "]")) :mode mode))
               "[]")
        (format nil "~(~A~): CONTINUE makes it undefined" mode))
    (ok (equal (handler-bind ((template-render-error (lambda (c) (declare (ignore c))
                                                       (use-value 7))))
                 (render `(,(yes-no '(:test "t-fail" 1))) :mode mode))
               "y")
        (format nil "~(~A~): a test's USE-VALUE becomes T" mode)))
  (ok (equal (handler-bind ((template-render-error (lambda (c) (declare (ignore c))
                                                     (use-value 7))))
               (signal-template-render-error "outside"))
             7)
      "outside an entry it returns the restart's value"))
