(in-package #:template-protocol/tests)

;;; Shared helpers for the 0.2.0 IR contract. Rules: the "0.2.0 ADDITIONS"
;;; section of src/ir.lisp, the 0.2.0 parts of src/data.lisp and
;;; src/emitter.lisp. Brief: cl-stack docs/capabilities/template.md ("The
;;; IR", "Scopes"). Each table row is (DESCRIPTION IR EXPECTED [DATA]); the
;;; description is the Jinja source the IR lowers from, where there is one.

(defun check-rows (rows &key (env (env)))
  "Render every row in both modes and compare with STRING=."
  (dolist (mode +modes+)
    (dolist (row rows)
      (destructuring-bind (description ir expected &optional data) row
        (let ((got (handler-case (render ir :data data :env env :mode mode)
                     (error (c) (format nil "#<error ~A: ~A>" (type-of c) c)))))
          (ok (equal got expected)
              (format nil "~(~A~): ~A → ~S (got ~S)" mode description expected got)))))))

(defun calls-with-argument (string form)
  "The call forms in FORM (not under QUOTE) that have STRING as a direct
argument: a runtime call that receives the name."
  (let ((found '()))
    (labels ((walk (x)
               (when (consp x)
                 (unless (eq (car x) 'quote)
                   (when (and (symbolp (car x))
                              (%proper-list-p* x)
                              (member string (cdr x) :test #'equal))
                     (push x found))
                   (loop for tail on x
                         while (consp tail)
                         do (walk (car tail)))))))
      (walk form))
    found))

(defun %proper-list-p* (x)
  (handler-case (list-length x) (type-error () nil)))

;;; A side-effect global for short-circuit tests.

(defvar *ticks* 0)

(define-template-global ("t-tick" :safe t) ()
  (incf *ticks*)
  "")

;;; A text emitter whose captures come back upcased: shows that captures go
;;; through EMITTER-CAPTURE-EMITTER / EMITTER-CAPTURE-RESULT.

(defclass upcase-capture-emitter (text-emitter) ())

(defmethod emitter-capture-result ((e upcase-capture-emitter))
  (string-upcase (call-next-method)))

;;; A tree for recursive loops: a{b{c}}, d.

(defun node (name &rest children)
  (ctx "name" name "children" (coerce children 'vector)))

(defun tree-data ()
  (ctx "tree" (vector (node "a" (node "b" (node "c"))) (node "d"))))

(defun chain-data (depth)
  "A tree that is a chain DEPTH nodes deep."
  (let ((n (node "leaf")))
    (loop repeat (1- depth) do (setf n (node "n" n)))
    (ctx "tree" (vector n))))
