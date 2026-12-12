(in-package #:template-protocol)

;;; Front ends (brief: "Roles and registration", "Front ends decide
;;; structure"). A front end is a TEMPLATE-SYNTAX subclass with a method on
;;; PARSE-TEMPLATE, registered under a keyword. Front ends only build IR:
;;; they never call READ or intern symbols.
;;;
;;; The Lisp-native syntax (:lisp, LISP-SYNTAX) takes forms, not text. Its
;;; source is IR: a list of ops, which becomes
;;; (:template (:syntax :lisp) . OPS), or a whole :template form, returned
;;; as is (EQUAL). It emits :element directly. A string source:
;;; TEMPLATE-SYNTAX-ERROR (the Lisp syntax has no reader). It does not
;;; validate (VALIDATE-TEMPLATE does).

(defclass template-syntax () ()
  (:documentation "Base class of front ends."))

(defclass lisp-syntax (template-syntax) ()
  (:documentation "The Lisp-native (sexp) front end."))

(defgeneric parse-template (syntax source &key name)
  (:documentation "Parse SOURCE into IR. SYNTAX is a TEMPLATE-SYNTAX instance or
a registered keyword (FIND-SYNTAX). NAME goes into conditions."))

(defmethod parse-template ((syntax symbol) source &key name)
  (parse-template (find-syntax syntax) source :name name))

(defmethod parse-template ((syntax lisp-syntax) source &key name)
  (let ((*template-name* (or name *template-name*)))
    (cond ((stringp source)
           (%signal 'template-syntax-error
                    :message "the Lisp syntax takes forms, not text (it has no reader)"))
          ((and (consp source) (eq (car source) :template)) source)
          ((listp source) (list* :template (list :syntax :lisp) source))
          (t (%signal 'template-syntax-error
                      :message (format nil "not a list of ops or a :template form: ~S"
                                       source))))))

;;; Syntax registry (given).

(defvar *syntaxes* (list (list :lisp 'lisp-syntax)))

(defun register-syntax (keyword class &key extensions)
  "Register the front-end class CLASS as KEYWORD; EXTENSIONS: file
extensions (strings) it handles."
  (check-type keyword keyword)
  (setf *syntaxes* (cons (list* keyword class extensions)
                         (remove keyword *syntaxes* :key #'car)))
  keyword)

(defun find-syntax (keyword)
  "An instance of the front end registered as KEYWORD. Unknown:
TEMPLATE-BACKEND-MISSING (role :syntax) with USE-VALUE (a syntax instance or
keyword)."
  (restart-case
      (let ((entry (assoc keyword *syntaxes*)))
        (cond ((typep keyword 'template-syntax) keyword)
              (entry (make-instance (second entry)))
              (t (error 'template-backend-missing :role :syntax :key keyword))))
    (use-value (value)
      :report "Use another syntax."
      :interactive (lambda () (list (eval (read))))
      (find-syntax value))))

(defun find-syntax-by-extension (extension)
  "0.3.0: the keyword of the syntax registered for the file EXTENSION (a
string, with or without a leading dot; compared with STRING-EQUAL), or NIL."
  (let ((extension (string-left-trim "." (string extension))))
    (car (find-if (lambda (entry)
                    (member extension (cddr entry) :test #'string-equal))
                  *syntaxes*))))
