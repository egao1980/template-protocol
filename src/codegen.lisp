(in-package #:template-protocol)

;;; One code generator, two entry points (brief: "One code generator").
;;;
;;; (generate-code ir emitter-class) → (lambda (CTX EMITTER) …), a form
;;; whose two required parameters are the RENDER-CONTEXT and the emitter.
;;; IR is a validated :template form or list of ops (GENERATE-CODE does not
;;; ask the profile). EMITTER-CLASS is an emitter designator (FIND-EMITTER)
;;; or NIL.
;;;   Known class: first the capability check (emitter.lisp: :elements /
;;;     :text-only refusals, TEMPLATE-UNSUPPORTED-EMITTER with USE-VALUE),
;;;     then each event's code comes from EMITTER-INLINE-CODE on the class
;;;     prototype; where that is NIL, a call to the event's GF.
;;;   NIL: every event is a call to the event's GF (any emitter works).
;;; Template data enters the form only as quoted strings, numbers and IR
;;; fragments; names resolve through the registries when the form is made.
;;; The limit counters (environment.lisp) live in the generated code and are
;;; read from the RENDER-CONTEXT. (:lisp FORM) is spliced in as code.
;;;
;;; *TEMPLATE-COMPILE-MODE*: :compile (COMPILE the form), :interpret (walk
;;; the IR with the same runtime functions and limits), :auto (default:
;;; :interpret on ECL, else :compile). Both give the same output and the
;;; same conditions.

(defvar *template-compile-mode* :auto
  ":compile, :interpret or :auto. Read by COMPILE-TEMPLATE.")

(defun generate-code (ir emitter-class)
  "The form (lambda (ctx emitter) …) that renders IR (file header)."
  (declare (ignore ir emitter-class))
  (%not-implemented 'generate-code))
