(in-package #:template-protocol/tests)

;;; 0.6.0: modules (template-protocol#26): limits lifted inside a module
;;; or an include without context hold for the whole render; a module
;;; written by (:value …) is its captured output, not escaped twice; modules
;;; imported without context are cached across renders in a caching
;;; environment. Rules: "0.6.0 ADDITIONS" in src/ir.lisp.

;;; A test-only escaping emitter: values are escaped (< > &) unless they are
;;; T-SAFE, and a capture comes back T-SAFE.

(defstruct t-safe (string "" :type string))

(defclass t-escaping-emitter (text-emitter) ())

(defmethod emitter-inline-code ((e t-escaping-emitter) event emitter-form arg-forms)
  (declare (ignore event emitter-form arg-forms))
  nil)

(defun t-escape (string)
  (with-output-to-string (s)
    (loop for ch across string
          do (case ch
               (#\< (write-string "&lt;" s))
               (#\> (write-string "&gt;" s))
               (#\& (write-string "&amp;" s))
               (t (write-char ch s))))))

(defmethod emit-value ((e t-escaping-emitter) value position)
  (declare (ignore position))
  (write-string (if (t-safe-p value) (t-safe-string value) (t-escape (template-string value)))
                (text-emitter-stream e)))

(defmethod emitter-capture-result ((e t-escaping-emitter))
  (make-t-safe :string (call-next-method)))

(defmethod template-string ((value t-safe))
  (t-safe-string value))

(define-template-filter ("t-module-name" :safe t) (x)
  (template-module-name x))

(defvar *module-runs* 0)

(define-template-global ("t-module-run" :safe t) ()
  (incf *module-runs*))

(defun module-loader (&rest more)
  (apply #'loader
         "counted" '(:template
                     (:macros (("loop3" () (:for ("i" (:list 1 2 3)) ((:value (:var "i")))))))
                     (:set "n" (:global "t-module-run"))
                     (:text "body"))
         "loops" '((:for ("i" (:list 1 2 3)) ((:text "."))))
         "markup" '((:text "<b>"))
         more))

(deftest module-lifted-limits
  (dolist (mode +modes+)
    (dolist (op '((:set "f" (:import "loops"))
                  (:include "loops" :with-context nil)))
      (let ((signals 0))
        (let ((out (handler-bind ((template-limit-exceeded
                                    (lambda (c) (declare (ignore c))
                                      (incf signals) (continue))))
                     (render `(,op (:for ("i" (:list 1 2 3)) ((:text "x"))))
                             :env (env :cache nil :loader (module-loader)
                                       :limits '(:loop-iterations 2))
                             :mode mode))))
          (ok (and (= signals 1) (search "xxx" out))
              (format nil "~(~A~): a limit lifted in ~S holds for the importer (~D signals)"
                      mode (car op) signals)))))))

(deftest module-output-not-escaped-twice
  (dolist (mode +modes+)
    (let ((*template-compile-mode* mode)
          (env (env :cache nil :loader (module-loader))))
      (ok (equal (render-template
                  (compile-template '((:set "f" (:import "markup"))
                                      (:value (:var "f")) (:value (:var "x"))
                                      (:value (:capture (:text "<c>"))))
                                    :env env :emitter 't-escaping-emitter)
                  (ctx "x" "<i>") :env env)
                 "<b>&lt;i&gt;<c>")
          (format nil "~(~A~): a module's output is a safe value" mode)))))

(deftest module-cache
  (dolist (mode +modes+)
    (let ((m (string-downcase mode)))
      (flet ((runs (env ir n &rest render-args)
               (setf *module-runs* 0)
               (let ((outs (loop repeat n
                                 collect (let ((*template-compile-mode* mode))
                                           (apply #'render-template
                                                  (compile-template ir :env env) nil :env env
                                                  render-args)))))
                 (values *module-runs* outs))))
        (let ((ir '((:set "f" (:import "counted")) (:value (:get (:var "f") "n"))
                    (:call (:get (:var "f") "loop3") ()))))
          (multiple-value-bind (count outs) (runs (env :loader (module-loader)) ir 3)
            (ok (= count 1) (format nil "~A: imported once in a caching environment (~D)" m count))
            (ok (every (lambda (o) (equal o "1123")) outs)
                (format nil "~A: the cached module's exports and macros work (~S)" m outs)))
          (ok (= (runs (env :cache nil :loader (module-loader)) ir 3) 3)
              (format nil "~A: no cache, no module cache" m))
          (ok (= (runs (env :loader (module-loader))
                       '((:set "f" (:import "counted" :with-context t))) 3)
                 3)
              (format nil "~A: imports with context are not cached" m))
          (let ((env (env :loader (module-loader))))
            (runs env ir 1)
            (let ((c (condition-of (lambda () (runs env ir 1 :limits '(:loop-iterations 2)))
                                   'template-limit-exceeded)))
              (ok (and c (eq (template-error-limit c) :loop-iterations))
                  (format nil "~A: a cached module's macros count against this render's limits"
                          m)))
            (ok (equal (nth-value 1 (runs env ir 1)) '("1123"))
                (format nil "~A: and not against an earlier render's counters" m))))
        (let* ((source '((:set "v" "one")))
               (env (env :loader (lambda (name)
                                   (and (equal name "changing") source))))
               (ir '((:value (:get (:import "changing") "v")))))
          (ok (equal (nth-value 1 (runs env ir 1)) '("one")) (format nil "~A: first source" m))
          (setf source '((:set "v" "two")))
          (ok (equal (nth-value 1 (runs env ir 1)) '("two"))
              (format nil "~A: a new source is a new module" m)))))))

(deftest module-name-and-callee-errors
  ;; #28: the module's name; #27: callee errors
  (dolist (mode +modes+)
    (let ((m (string-downcase mode))
          (env (env :cache nil :loader (module-loader))))
      (flet ((run (ir) (render ir :env env :mode mode :data (ctx "x" 1))))
        (ok (equal (run '((:value (:filter "t-module-name" (:import "markup"))))) "markup")
            (format nil "~A: template-module-name" m))
        (let ((c (condition-of (lambda () (run '((:value (:call-expr (:var "x") ())))))
                               'template-render-error)))
          (ok (and c (stringp (template-error-message c))
                   (search "Not a macro" (template-error-message c)))
              (format nil "~A: a callee that is not a macro has a message" m)))
        (dolist (ir '(((:value (:call-expr (:get (:import "markup") "nope") ())))
                      ((:call (:var "nope") ()))))
          (let ((c (condition-of (lambda () (run ir)) 'template-undefined-error)))
            (ok (and c (equal (template-error-variable c) "nope"))
                (format nil "~A: an undefined callee is undefined: ~S" m ir))))
        (ok (equal (handler-bind ((template-undefined-error #'continue))
                     (run '((:text "a") (:call (:var "nope") ()) (:text "b"))))
                   "ab")
            (format nil "~A: CONTINUE renders nothing" m))))))
