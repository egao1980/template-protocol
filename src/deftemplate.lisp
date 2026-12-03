(in-package #:template-protocol)

;;; DEFTEMPLATE (brief: "(a) deftemplate").
;;;
;;; (deftemplate NAME (&key emitter params) . BODY)
;;;   BODY: Lisp-syntax ops. EMITTER: an emitter designator (default :text).
;;;   PARAMS: the context names the template expects (strings; metadata).
;;; At macroexpansion time the macro builds the IR (the :lisp front end),
;;; validates it with the :trusted profile, runs the emitter capability
;;; check and calls GENERATE-CODE; every refusal is signalled then. The
;;; expansion contains the generated (lambda (ctx emitter) …) form itself
;;; (no call to COMPILE-TEMPLATE, GENERATE-CODE or COMPILE at load or run
;;; time), so the file compiler compiles it. Loading the expansion makes a
;;; TEMPLATE (name NAME, trusted, no limits) and stores it as
;;; (FIND-TEMPLATE 'NAME); the form returns NAME. RENDER-TEMPLATE accepts
;;; NAME.

(defvar *deftemplate-environment* (make-template-environment :profile :trusted)
  "The environment of DEFTEMPLATE templates: :trusted, no limits.")

(defmacro deftemplate (name (&key (emitter :text) params) &body body)
  "Define the trusted template NAME (file header)."
  (declare (ignore params))             ; metadata in T0
  (check-type name (and symbol (not null)))
  (let* ((*template-name* name)
         (*template-position* nil)
         (ir (validate-template (parse-template :lisp body :name name)
                                 :profile :trusted
                                 :environment *deftemplate-environment*))
         (class (%check-emitter ir emitter))
         (code (generate-code ir class)))
    `(progn
       (setf (find-template ',name)
             (make-instance 'template
                            :name ',name
                            :ir ',ir
                            :emitter-class (find-class ',(class-name class))
                            :function ,code
                            :environment *deftemplate-environment*))
       ',name)))
