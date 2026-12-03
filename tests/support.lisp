(in-package #:template-protocol/tests)

;;; Shared helpers for the T0 contract. Brief: cl-stack
;;; docs/capabilities/template.md. Tests use only the public API of
;;; template-protocol (and policy-protocol's PARSE-POLICY for a custom
;;; profile).

(defparameter +modes+ '(:compile :interpret)
  "Every rendering case runs in both modes (brief: \"Compile or interpret\").")

(defun ctx (&rest plist)
  "An EQUAL hash table with string keys from PLIST (\"k\" v …)."
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on plist by #'cddr do (setf (gethash k h) v))
    h))

(defun env (&rest args)
  (apply #'make-template-environment args))

(defun render (ir &key data (env (env)) emitter (mode :compile) name)
  "Compile IR (ops or a :template form) in ENV and render it over DATA."
  (let ((*template-compile-mode* mode))
    (render-template (compile-template ir :env env :emitter emitter :name name)
                     data :env env)))

(defun same (a b)
  "Structural equality: strings with STRING=, vectors and hash tables
element-wise, numbers with =, everything else EQL."
  (cond ((and (stringp a) (stringp b)) (string= a b))
        ((or (stringp a) (stringp b)) nil)
        ((and (numberp a) (numberp b)) (and (eq (floatp a) (floatp b)) (= a b)))
        ((and (vectorp a) (vectorp b))
         (and (= (length a) (length b)) (every #'same a b)))
        ((and (hash-table-p a) (hash-table-p b))
         (and (= (hash-table-count a) (hash-table-count b))
              (loop for k being the hash-keys of a using (hash-value v)
                    always (multiple-value-bind (v2 found) (gethash k b)
                             (and found (same v v2))))))
        ((and (consp a) (consp b))
         (and (same (car a) (car b)) (same (cdr a) (cdr b))))
        (t (eql a b))))

(defun tree-contains-p (item tree)
  (cond ((eql item tree) t)
        ((consp tree) (or (tree-contains-p item (car tree))
                          (tree-contains-p item (cdr tree))))
        (t nil)))

(defun tree-contains-equal-p (item tree)
  (cond ((equal item tree) t)
        ((consp tree) (or (tree-contains-equal-p item (car tree))
                          (tree-contains-equal-p item (cdr tree))))
        (t nil)))

(defun two-arg-lambda-p (form)
  "Is FORM (lambda (a b) …) with two symbol parameters?"
  (and (consp form) (eq (first form) 'lambda)
       (consp (second form)) (= (length (second form)) 2)
       (every #'symbolp (second form))
       (notany (lambda (s) (member s lambda-list-keywords)) (second form))))

(defun find-two-arg-lambda (tree)
  (cond ((two-arg-lambda-p tree) tree)
        ((consp tree) (or (find-two-arg-lambda (car tree))
                          (find-two-arg-lambda (cdr tree))))
        (t nil)))

(defun condition-of (thunk type)
  "The condition of TYPE THUNK signals (unwinding), or NIL (also when THUNK
fails with another error, so the assertions after it still run)."
  (handler-case
      (block nil
        (handler-bind ((condition (lambda (c) (when (typep c type) (return c)))))
          (funcall thunk)
          nil))
    (error () nil)))

;;; ---- Registry entries the tests use (names prefixed t-) ----

(define-template-filter ("t-upper" :safe t) (s) (string-upcase s))
(define-template-filter ("t-pad" :safe t) (s width &key (char " "))
  (with-output-to-string (o)
    (write-string s o)
    (loop repeat (- width (length s)) do (write-string char o))))
(define-template-filter ("t-boom" :safe t) (x)
  (declare (ignore x))
  (error "t-boom failed"))
(define-template-filter "t-shell" (s) s)              ; not :safe
(define-template-test ("t-even" :safe t) (n) (evenp n))
(define-template-test "t-unsafe-test" (x) (declare (ignore x)) t)
(define-template-global ("t-range" :safe t) (n)
  (let ((v (make-array n)))
    (dotimes (i n v) (setf (aref v i) i))))
(define-template-global "t-env" () "secret")          ; not :safe
(define-template-method (string "t-strip" :safe t) (s)
  (string-trim " " s))
(define-template-method (string "t-unsafe-method") (s) s)

;;; ---- A CLOS object that opts in, and one that does not ----

(defclass point () ((x :initarg :x) (secret :initform "hidden")))
(defclass opaque () ((secret :initform "hidden")))

(defmethod template-get ((p point) key)
  (if (equal key "x")
      (values (slot-value p 'x) t)
      (call-next-method)))

;;; ---- A builder emitter: element events become nested lists ----
;;; Result: a list of nodes; an element node is (TAG ATTRS . CHILDREN),
;;; text is (:text STRING), a value is (:value VALUE POSITION).

(defclass list-builder (builder-emitter)
  ((root :initform (list :root) :accessor list-builder-root)))

(defun %builder-top (e)
  (or (first (builder-emitter-stack e)) (list-builder-root e)))

(defun %builder-add (e node)
  (let ((top (%builder-top e)))
    (setf (cdr (last top)) (list node))))

(defmethod begin-element ((e list-builder) tag attrs)
  (let ((node (list tag attrs)))
    (%builder-add e node)
    (push node (builder-emitter-stack e))))

(defmethod end-element ((e list-builder) tag)
  (assert (equal tag (first (pop (builder-emitter-stack e))))))

(defmethod emit-text ((e list-builder) string)
  (%builder-add e (list :text string)))

(defmethod emit-value ((e list-builder) value position)
  (%builder-add e (list :value value position)))

(defmethod emitter-result ((e list-builder))
  (rest (list-builder-root e)))

;;; ---- A text emitter with its own inline code for :text ----

(defvar *inline-calls* 0)
(defvar *gf-text-calls* 0)

(defclass inline-emitter (text-emitter) ())

(defun note-inline-text (emitter string)
  (incf *inline-calls*)
  (write-string string (text-emitter-stream emitter)))

(defmethod emitter-inline-code ((e inline-emitter) event emitter-form arg-forms)
  (if (eq event :text)
      `(note-inline-text ,emitter-form ,@arg-forms)
      nil))

(defmethod emit-text :before ((e inline-emitter) string)
  (declare (ignore string))
  (incf *gf-text-calls*))

;;; ---- The brief's example ----

(defparameter +ul-text-ir+
  '((:text "<ul>")
    (:for ("x" (:var "xs"))
     ((:text "<li>") (:value (:var "x")) (:text "</li>")))
    (:text "</ul>"))
  "Brief, \"Example: one template, two emitters\": plain Jinja's text-only IR.")

(defparameter +ul-structural-ir+
  '((:element :ul ()
     (:for ("x" (:var "xs"))
      ((:element :li () (:value (:var "x") :as :text))))))
  "The same template from the HTML-aware mode.")
