(in-package #:template-protocol/tests)

;;; 0.3.0: loaders, templates by name at render time, block overrides,
;;; line prefixes, sources rendered at render time, any render data
;;; (src/ir.lisp header, "0.3.0 ADDITIONS"; src/loader.lisp). Every
;;; rendering case runs in both modes.

;;; ---- A tiny text front end for the tests ----
;;; "{x}" is (:value (:var "x")), "{.}" (:value (:data)), "{>p}" (:include "p");
;;; the rest is text. OPEN and CLOSE are the delimiters.

(defclass t-mini-syntax (template-syntax)
  ((open :initarg :open :initform "{" :reader t-mini-open)
   (close :initarg :close :initform "}" :reader t-mini-close)))

(defmethod parse-template ((syntax t-mini-syntax) source &key name)
  (declare (ignore name))
  (let ((open (t-mini-open syntax)) (close (t-mini-close syntax))
        (ops '()) (start 0))
    (loop for o = (search open source :start2 start)
          do (let ((text (subseq source start (or o (length source)))))
               (when (plusp (length text)) (push (list :text text) ops)))
             (unless o (return))
             (let* ((from (+ o (length open)))
                    (c (search close source :start2 from))
                    (tag (subseq source from c)))
               (push (cond ((string= tag ".") '(:value (:data)))
                           ((and (plusp (length tag)) (char= (char tag 0) #\>))
                            (list :include (subseq tag 1)))
                           (t (list :value (list :var tag))))
                     ops)
               (setf start (+ c (length close)))))
    (list* :template (list :syntax :t-mini) (nreverse ops))))

(register-syntax :t-mini 't-mini-syntax :extensions '("mini"))

(defvar *t-angle-syntax* (make-instance 't-mini-syntax :open "<" :close ">"))

(define-template-global ("t-angle-syntax" :safe t) () *t-angle-syntax*)

(defun loader (&rest names-and-sources)
  (make-string-loader (loop for (n s) on names-and-sources by #'cddr collect (cons n s))))

(defun check-include-rows (rows &rest env-args)
  "Rows (DESCRIPTION IR EXPECTED [DATA]) in an environment made of ENV-ARGS
(no cache), both modes."
  (check-rows rows :env (apply #'env :cache nil env-args)))

(defparameter *fixtures*
  (asdf:system-relative-pathname "template-protocol" "tests/templates/"))

;;; ---- loaders ----

(deftest string-loader-source
  (let ((l (loader "a" "A" "b.mini" "B")))
    (ok (typep l 'string-loader))
    (ok (typep l 'template-loader))
    (ok (equal (multiple-value-list (template-loader-source l "a")) '("A" nil)))
    (ok (equal (multiple-value-list (template-loader-source l "b.mini")) '("B" :t-mini))
        "the syntax of the name's extension")
    (ok (null (template-loader-source l "c")))
    (ok (null (template-loader-source l :a)) "names are strings")
    (let ((h (make-hash-table :test 'equal)))
      (setf (gethash "h" h) "H")
      (ok (equal (template-loader-source (make-string-loader h) "h") "H") "a hash table"))
    (ok (signals (make-string-loader '((:a . "x"))) 'type-error))))

(deftest function-and-null-loaders
  (ok (null (template-loader-source nil "x")))
  (ok (equal (multiple-value-list
              (template-loader-source (lambda (n) (values (format nil "<~A>" n) :t-mini)) "x"))
             '("<x>" :t-mini))))

(deftest directory-loader-source
  (let ((l (make-directory-loader *fixtures* :extensions '("mini"))))
    (ok (typep l 'directory-loader))
    (ok (equal (multiple-value-list (template-loader-source l "greet.mini"))
               (list (format nil "Hello, {name}!~%") :t-mini)))
    (ok (equal (template-loader-source l "greet") (format nil "Hello, {name}!~%"))
        "an extension is tried")
    (ok (equal (template-loader-source l "sub/inner") "[{x}]") "subdirectories")
    (ok (equal (multiple-value-list (template-loader-source l "plain.txt")) '("plain" nil))
        "no syntax for an unregistered extension")
    (testing "names never leave the directory"
      (dolist (name '("../template-protocol.asd" "sub/../greet.mini" "/etc/passwd" ""
                      "sub//inner.mini" "*.mini" "sub\\inner.mini" "c:greet.mini" "sub"))
        (ok (null (template-loader-source l name)) name)))
    (ok (null (template-loader-source l "missing"))))
  (testing "several directories, in order; a directory given without a slash"
    (let ((l (make-directory-loader
              (list (merge-pathnames "sub/" *fixtures*)
                    (string-right-trim "/" (namestring *fixtures*)))
              :extensions '("mini"))))
      (ok (equal (template-loader-source l "inner") "[{x}]"))
      (ok (equal (template-loader-source l "greet") (format nil "Hello, {name}!~%")))))
  (testing "make-system-loader"
    (let ((l (make-system-loader "template-protocol" "tests/templates" :extensions '("mini"))))
      (ok (equal (template-loader-source l "sub/inner") "[{x}]")))))

(deftest find-syntax-by-extension-lookup
  (ok (eq (find-syntax-by-extension "mini") :t-mini))
  (ok (eq (find-syntax-by-extension ".mini") :t-mini))
  (ok (eq (find-syntax-by-extension "MINI") :t-mini))
  (ok (null (find-syntax-by-extension "nope"))))

(deftest get-template-by-name
  (let ((env (env :loader (loader "g.mini" "Hi {name}" "ir" '((:text "IR"))) :cache nil)))
    (ok (equal (render-template (get-template "g.mini" :env env) (ctx "name" "Ann") :env env)
               "Hi Ann"))
    (ok (equal (render-template (get-template "ir" :env env) nil :env env) "IR")
        "IR sources")
    (let ((c (condition-of (lambda () (get-template "nope" :env env)) 'template-not-found)))
      (ok c)
      (ok (equal (template-error-name c) "nope")))
    (ok (equal (handler-bind ((template-not-found
                                (lambda (c) (declare (ignore c)) (use-value '((:text "U"))))))
                 (render-template (get-template "nope" :env env) nil :env env))
               "U")
        "USE-VALUE gives a source"))
  (testing "cached in the environment"
    (let ((env (env :loader (loader "g.mini" "Hi"))))
      (ok (eq (get-template "g.mini" :env env) (get-template "g.mini" :env env))))))

;;; ---- :include ----

(deftest include-table
  (check-include-rows
   `(("static name" ((:text "[") (:include "p") (:text "]")) "[P1]" ,(ctx "x" 1))
     ("dynamic name" ((:include (:var "n"))) "P1" ,(ctx "n" "p" "x" 1))
     ("a sequence of names: the first found" ((:include (:list "nope" "q" "p"))) "Q")
     ("ignore-missing" ((:text "a") (:include "nope" :ignore-missing t) (:text "b")) "ab")
     ("undefined names nothing" ((:include (:var "zz") :ignore-missing t)) "")
     ("sees :let" ((:let (("x" 5)) (:include "p"))) "P5" ,(ctx "x" 1))
     ("sees loop targets" ((:for ("x" (:list 1 2)) ((:include "p")))) "P1P2")
     ("sees :set in the frame" ((:set "x" 7) (:include "p")) "P7")
     ("a :set not reached yet reads the data" ((:include "p") (:set "x" 7)) "P3" ,(ctx "x" 3))
     ("cannot assign the includer's names" ((:set "x" 1) (:include "setter") (:value (:var "x")))
      "S2:1")
     ("sees macro parameters"
      (:template (:macros (("m" ("x") (:include "p")))) (:call "m" (9))) "P9")
     ("nested includes" ((:include "outer")) "<P4>" ,(ctx "x" 4))
     ("recursion" ((:include "node")) "a(b(c()))" ,(ctx "name" "a" "kids" (vector (ctx "name" "b" "kids" (vector (ctx "name" "c" "kids" #())))))))
   :profile :trusted
   :loader (loader "p" '((:text "P") (:value (:var "x")))
                   "q" '((:text "Q"))
                   "setter" '((:set "x" 2) (:text "S") (:value (:var "x")) (:text ":"))
                   "outer" '((:text "<") (:include "p") (:text ">"))
                   "node" '((:value (:var "name")) (:text "(")
                            (:for ("n" (:var "kids"))
                             ((:let (("name" (:get (:var "n") "name"))
                                     ("kids" (:get (:var "n") "kids")))
                                (:include "node"))))
                            (:text ")"))
                   "callm" '((:call "m" ())))))

(deftest include-syntax
  (testing "the loader's syntax (file extension)"
    (check-include-rows `(("" ((:include "g.mini")) "Hi Bo" ,(ctx "name" "Bo")))
                        :loader (loader "g.mini" "Hi {name}")))
  (testing "the environment's syntax"
    (check-include-rows `(("" ((:include "g")) "Hi Bo" ,(ctx "name" "Bo")))
                        :syntax :t-mini :loader (loader "g" "Hi {name}")))
  (testing "the including template's syntax, when the environment has none"
    (dolist (mode +modes+)
      (let* ((*template-compile-mode* mode)
             (env (env :cache nil :loader (loader "g" "Hi {name}")))
             (template (compile-template "<{>g}>" :syntax :t-mini :env env)))
        (ok (equal (render-template template (ctx "name" "Bo") :env env) "<Hi Bo>")
            (string-downcase mode))))))

(deftest include-macros-not-shared
  (dolist (mode +modes+)
    (let ((c (condition-of (lambda ()
                             (render '(:template (:macros (("m" () (:text "M"))))
                                       (:include "callm"))
                                     :env (env :cache nil :loader (loader "callm" '((:call "m" ()))))
                                     :mode mode))
                           'template-render-error)))
      (ok c (string-downcase mode))
      (ok (and c (equal (template-error-name c) "callm")) "the condition names the included template"))))

(deftest include-not-found
  (dolist (mode +modes+)
    (let ((env (env :cache nil :loader (loader))))
      (let ((c (condition-of (lambda () (render '((:include "nope")) :env env :mode mode))
                             'template-not-found)))
        (ok c (string-downcase mode))
        (ok (and c (equal (template-error-name c) "nope"))))
      (ok (equal (handler-bind ((template-not-found
                                  (lambda (c) (declare (ignore c))
                                    (use-value '((:text "U") (:value (:var "x")))))))
                   (render '((:let (("x" 1)) (:include "nope"))) :env env :mode mode))
                 "U1")
          "USE-VALUE: a source, rendered in place")
      (ok (equal (handler-bind ((template-not-found #'continue))
                   (render '((:text "a") (:include "nope") (:text "b")) :env env :mode mode))
                 "ab")
          "CONTINUE: nothing"))))

(deftest include-untrusted
  (let ((l (loader "ok" '((:text "fine"))
                   "evil" '((:value (:lisp (+ 1 2)))))))
    (check-include-rows '(("loader templates" ((:include "ok")) "fine")) :loader l)
    (dolist (mode +modes+)
      (ok (condition-of (lambda () (render '((:include "evil")) :env (env :loader l :cache nil)
                                                                 :mode mode))
                        'template-forbidden-error)
          "what is included is validated with the profile"))
    (ok (equal (validate-template '((:include (:var "n") :ignore-missing t)) :profile :untrusted)
               '((:include (:var "n") :ignore-missing t))))))

(deftest include-depth-limit
  (dolist (mode +modes+)
    (let ((env (env :cache nil :limits '(:include-depth 3)
                    :loader (loader "loop" '((:text "x") (:include "loop"))))))
      (let ((c (condition-of (lambda () (render '((:include "loop")) :env env :mode mode))
                             'template-limit-exceeded)))
        (ok (and c (eq (template-error-limit c) :include-depth)) (string-downcase mode))))))

;;; ---- :indent ----

(deftest indent-table
  (check-include-rows
   `(("every line, not a final newline"
      ((:text "a") (:indent "  " (:text ,(format nil "l1~%l2~%"))) (:text "b"))
      ,(format nil "a  l1~%  l2~%b"))
     ("values get the prefix before them, not inside"
      ((:indent "> " (:text ,(format nil "|~%")) (:value (:var "v")) (:text ,(format nil "~%|~%"))))
      ,(format nil "> |~%> <~%->~%> |~%") ,(ctx "v" (format nil "<~%->")))
     ("empty lines are prefixed" ((:indent "-" (:text ,(format nil "a~%~%b"))))
      ,(format nil "-a~%-~%-b"))
     ("CR LF" ((:indent " " (:text ,(format nil "a~C~%b" #\Return))))
      ,(format nil " a~C~% b" #\Return))
     ("an empty body writes nothing" ((:text "a") (:indent "  ") (:text "b")) "ab")
     ("nested prefixes add up" ((:indent "1" (:indent "2" (:text ,(format nil "x~%y")))))
      ,(format nil "12x~%12y"))
     ("a computed prefix; across loops"
      ((:indent (:var "p") (:for ("x" (:list 1 2)) ((:value (:var "x")) (:text ,(format nil "~%"))))))
      ,(format nil "..1~%..2~%") ,(ctx "p" ".."))
     ("around an include"
      ((:text ,(format nil "\\~%")) (:indent " " (:include "p")) (:text ,(format nil "/~%")))
      ,(format nil "\\~% |~% <~%->~% |~%/~%") ,(ctx "content" (format nil "<~%->")))
     ("not a frame: :set inside is seen after" ((:indent "" (:set "x" 1)) (:value (:var "x"))) "1")
     ("captures inside are not prefixed"
      ((:indent "#" (:value (:capture (:text ,(format nil "a~%b"))))))
      ,(format nil "#a~%b")))
   :loader (loader "p" `((:text ,(format nil "|~%")) (:value (:var "content") :as :raw)
                         (:text ,(format nil "~%|~%"))))))

(deftest indent-counts-output
  (dolist (mode +modes+)
    (ok (condition-of (lambda ()
                        (render `((:indent "0123456789" (:text ,(format nil "a~%b~%c"))))
                                :env (env :limits '(:output-size 20)) :mode mode))
                      'template-limit-exceeded)
        (string-downcase mode))))

;;; ---- blocks ----

(deftest block-table
  (check-include-rows
   `(("no override: the block's body" ((:block "b" (:text "D"))) "D")
     ("an override" ((:include "parent" :blocks (("b" (:text "O"))))) "<O|e>")
     ("overrides only for that include"
      ((:include "parent" :blocks (("b" (:text "1")))) (:include "parent")) "<1|e><D|e>")
     ("(:call-super) renders the next definition"
      ((:include "parent" :blocks (("b" (:text "(") (:call-super) (:text ")"))))) "<(D)|e>")
     ("the caller's override wins over the callee's (multi-level)"
      ((:include "middle" :blocks (("b" (:text "C"))))) "<C|m>")
     ("the callee's override when the caller has none" ((:include "middle")) "<M|m>")
     ("super through the layers"
      ((:include "middle" :blocks (("b" (:text "C") (:call-super))))) "<CM|m>")
     ("super of a super"
      ((:include "middle-super" :blocks (("b" (:text "C") (:call-super))))) "<CMD|m>")
     ("an override sees the block site's variables"
      ((:let (("x" "include-site"))
         (:include "loop-parent" :blocks (("b" (:value (:var "x")))))))
      "[1][2]")
     ("the block's own body is lexical" ((:include "loop-parent")) "[x1][x2]")
     ("block site names fall back to the include site, then the data"
      ((:let (("y" "Y")) (:include "parent" :blocks (("b" (:value (:var "y")) (:value (:var "z")))))))
      "<YZ|e>" ,(ctx "z" "Z"))
     ("blocks inside an override resolve through every layer"
      ((:include "nest-middle" :blocks (("inner" (:text "I"))))) "<(I)|e>")
     ("an override body is a frame"
      ((:set "x" 1) (:include "parent" :blocks (("b" (:set "x" 2) (:value (:var "x"))))) (:value (:var "x")))
      "<2|e>1")
     ("an override uses its own template's macros"
      (:template (:macros (("m" () (:text "M!"))))
                 (:include "parent" :blocks (("b" (:call "m" ()))))) "<M!|e>")
     ("break inside a block inside a loop"
      ((:for ("x" (:list 1 2 3)) ((:block "b" (:if (:op "==" (:var "x") 2) ((:break)))
                                          (:value (:var "x"))))))
      "1"))
   :loader (loader "parent" '((:text "<") (:block "b" (:text "D")) (:text "|")
                              (:block "e" (:text "e")) (:text ">"))
                   "middle" '((:include "parent" :blocks (("b" (:text "M")) ("e" (:text "m")))))
                   "middle-super" '((:include "parent" :blocks (("b" (:text "M") (:call-super))
                                                               ("e" (:text "m")))))
                   "loop-parent" '((:for ("x" (:list 1 2))
                                    ((:text "[") (:block "b" (:text "x") (:value (:var "x")))
                                     (:text "]"))))
                   "nest-middle" '((:include "parent"
                                    :blocks (("b" (:text "(") (:block "inner" (:text "i"))
                                              (:text ")"))))))))

(deftest extends-header
  (check-include-rows
   `(("the child's blocks override the parent's; the rest does not render"
      (:template (:extends "parent")
                 (:text "ignored")
                 (:block "b" (:text "child ") (:call-super)))
      "<child D|e>")
     ("multi-level" (:template (:extends "child") (:block "e" (:text "E"))) "<C|E>"))
   :loader (loader "parent" '((:text "<") (:block "b" (:text "D")) (:text "|")
                              (:block "e" (:text "e")) (:text ">"))
                   "child" '(:template (:extends "parent") (:block "b" (:text "C"))))))

;;; ---- :render-source ----

(deftest render-source-table
  (check-include-rows
   `(("the template's header syntax by default" (:template (:syntax :t-mini) (:render-source (:var "src")))
      "Hi Al" ,(ctx "src" "Hi {name}" "name" "Al"))
     ("a keyword" ((:render-source "Hi {name}" :syntax :t-mini)) "Hi Al" ,(ctx "name" "Al"))
     ("a syntax object from an expression (other delimiters)"
      ((:render-source "Hi <name> {name}" :syntax (:global "t-angle-syntax"))) "Hi Al {name}"
      ,(ctx "name" "Al"))
     ("in the current scope" ((:for ("name" (:list "a" "b")) ((:render-source "<{name}>" :syntax :t-mini))))
      "<a><b>")
     ("as a value, through :capture"
      ((:value (:filter "t-upper" (:capture (:render-source "hi {name}" :syntax :t-mini)))))
      "HI AL" ,(ctx "name" "Al")))
   :loader (loader))
  (testing "the environment's syntax when the template has none"
    (check-include-rows `(("" (:template () (:render-source "Hi {name}")) "Hi Al" ,(ctx "name" "Al")))
                        :syntax :t-mini))
  (testing "validated with the profile"
    (dolist (mode +modes+)
      (ok (condition-of (lambda () (render '((:render-source "x" :syntax :lisp-evil)) :mode mode))
                        'template-backend-missing)
          "an unknown syntax"))))

(deftest render-source-cache
  (dolist (mode +modes+)
    (let* ((parses 0)
           (env (env :cache nil))
           (counting (make-instance 't-counting-syntax :counter (lambda () (incf parses)))))
      (register-template-global "t-counting-syntax" (constantly counting) :safe t :environment env)
      (ok (equal (render '((:for ("x" (:list 1 2 3))
                                 ((:render-source "{x}" :syntax (:global "t-counting-syntax")))))
                         :env env :mode mode)
                 "123"))
      (ok (= parses 1) (format nil "~(~A~): one parse per render" mode)))))

(defclass t-counting-syntax (t-mini-syntax)
  ((counter :initarg :counter :reader t-counter)))

(defmethod parse-template :before ((syntax t-counting-syntax) source &key name)
  (declare (ignore source name))
  (funcall (t-counter syntax)))

;;; ---- (:data): any render data ----

(deftest data-any-value
  (check-include-rows
   `(("a string" ((:value (:data))) "Hello" "Hello")
     ("a number" ((:value (:data))) "85" 85)
     ("no names in a non-mapping" ((:value (:var "x")) (:text "|") (:value (:data))) "|85" 85)
     ("a vector" ((:for ("x" (:data)) ((:value (:var "x"))))) "12" #(1 2))
     ("a mapping" ((:value (:get (:data) "k"))) "v" ,(ctx "k" "v"))
     ("included templates see the same data" ((:include "d")) "85" 85))
   :loader (loader "d" '((:value (:data)))))
  (ok (equal (evaluate-expression '(:data) 85) 85)))

;;; ---- validation ----

(deftest include-validation
  (dolist (ir '(((:include))
                ((:include "p" :bogus 1))
                ((:include "p" :ignore-missing 3))
                ((:include "p" :blocks ((b (:text "x")))))
                ((:include "p" :blocks (("b" . 3))))
                ((:include :p))
                ((:indent))
                ((:render-source))
                ((:render-source "x" :bogus 1))
                ((:value (:data 1)))))
    (ok (condition-of (lambda () (validate-ir ir)) 'template-syntax-error) (prin1-to-string ir)))
  (ok (validate-ir '((:include "p" :blocks (("b" (:call-super)))))) ":call-super in an override")
  (ok (condition-of (lambda () (validate-ir '((:for ("x" (:var "xs"))
                                               ((:include "p" :blocks (("b" (:break)))))))))
                    'template-syntax-error)
      "an override is a loop boundary")
  (ok (condition-of (lambda () (validate-template '((:include "p" :blocks (("b" (:value (:lisp 1))))))
                                                  :profile :untrusted))
                    'template-forbidden-error)
      "override bodies are checked with the profile")
  (ok (template-text-only-p '((:include "p"))))
  (ok (template-text-only-p '((:render-source "x"))))
  (ok (not (template-text-only-p '((:include "p" :blocks (("b" (:element :p ())))))))))
