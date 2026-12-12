(in-package #:template-protocol)

;;; The emitter protocol (brief: "The emitter protocol"). Emitters receive
;;; events, like SAX:
;;;   (begin-element emitter tag attrs)   ATTRS an alist (name . string),
;;;                                       values already computed, in IR order
;;;                                       (conditional :attr ops that are off
;;;                                       are absent)
;;;   (end-element emitter tag)
;;;   (emit-text emitter string)          literal template text
;;;   (emit-value emitter value position) POSITION :text, :attr or :raw
;;;   (emitter-result emitter)            what RENDER-TEMPLATE returns
;;;
;;; Capabilities are asked of the class prototype at compile time:
;;;   EMITTER-EVENTS               the events the emitter takes, a subset of
;;;                                (:begin-element :end-element :text :value)
;;;   EMITTER-REQUIRES-ELEMENTS-P  true for builders: text-only IR
;;;                                (TEMPLATE-TEXT-ONLY-P) is refused
;;;   EMITTER-INLINE-CODE          the code of one event, or NIL
;;; IR with :element ops given to an emitter without :begin-element, or
;;; text-only IR given to a builder: TEMPLATE-UNSUPPORTED-EMITTER (reason
;;; :elements / :text-only) before compiling, with USE-VALUE (another emitter).
;;;
;;; TEXT-EMITTER: a stream emitter that treats every position the same (no
;;; escaping, :as ignored) and has no element events. Made without :stream it
;;; writes to a string of its own and EMITTER-RESULT returns that string; made
;;; with :stream it writes there and EMITTER-RESULT returns NIL. Registered as
;;; :text.

(defclass emitter () ()
  (:documentation "Base class of every emitter."))

(defclass text-emitter (emitter)
  ((stream :initarg :stream :initform nil :reader text-emitter-stream)
   (own-stream-p :initform nil))
  (:documentation "Character-stream emitter; no escaping, no elements."))

(defmethod initialize-instance :after ((e text-emitter) &key stream)
  (unless stream
    (setf (slot-value e 'stream) (make-string-output-stream)
          (slot-value e 'own-stream-p) t)))

(defclass builder-emitter (emitter)
  ((stack :initform '() :accessor builder-emitter-stack
          :documentation "The open elements, innermost first."))
  (:documentation "Base class of emitters that build objects from element
events (html-protocol nodes, canvas components, sexp data)."))

(defgeneric begin-element (emitter tag attrs)
  (:documentation "An element opens. TAG a keyword or string, ATTRS an alist."))
(defgeneric end-element (emitter tag)
  (:documentation "The element TAG closes."))
(defgeneric emit-text (emitter string)
  (:documentation "Literal template text."))
(defgeneric emit-value (emitter value position)
  (:documentation "A value at POSITION (:text, :attr or :raw)."))
(defgeneric emitter-result (emitter)
  (:documentation "What RENDER-TEMPLATE returns for this emitter."))

(defmethod begin-element ((e emitter) tag attrs)
  (declare (ignore tag attrs))
  (error 'template-unsupported-emitter :emitter e :reason :elements))
(defmethod end-element ((e emitter) tag)
  (declare (ignore tag))
  (error 'template-unsupported-emitter :emitter e :reason :elements))
(defmethod emitter-result ((e emitter)) nil)

(defgeneric emitter-events (emitter)
  (:documentation "The events EMITTER (a class prototype) takes.")
  (:method ((e emitter)) '(:begin-element :end-element :text :value))
  (:method ((e text-emitter)) '(:text :value)))

(defgeneric emitter-requires-elements-p (emitter)
  (:documentation "True when EMITTER (a class prototype) refuses text-only IR.")
  (:method ((e emitter)) nil)
  (:method ((e builder-emitter)) t))

(defgeneric emitter-inline-code (emitter event emitter-form arg-forms)
  (:documentation "Asked by GENERATE-CODE when the emitter class is known:
the form for EVENT (:begin-element :end-element :text :value) given the form
EMITTER-FORM that evaluates to the emitter and the argument forms ARG-FORMS
(those of the event GF after the emitter). NIL: GENERATE-CODE emits a call to
the event's GF. EMITTER is the class prototype.")
  (:method ((e emitter) event emitter-form arg-forms)
    (declare (ignore event emitter-form arg-forms))
    nil))

(defgeneric emitter-attribute-value (emitter tag name parts)
  (:documentation "0.8.0: the value a dynamic (:attr NAME VALUE) of the
element TAG puts in the BEGIN-ELEMENT alist. PARTS, in order: (:text .
STRING) literal template text and (:value . OBJECT) for a value part of an
attribute made of parts; ((:expr . OBJECT)) for an attribute that is one
expression. OBJECT is the expression's value, of any type. Called in both
modes for every attribute but a literal string one. Default method: the
string of before (literal text as is, a :value part through
TEMPLATE-WRITE-STRING, an :expr through TEMPLATE-STRING).")
  (:method (emitter tag name parts)
    (declare (ignore emitter tag name))
    (if (and parts (null (rest parts)) (eq (car (first parts)) :expr))
        (template-string (cdr (first parts)))
        (with-output-to-string (s)
          (loop for (kind . x) in parts
                do (ecase kind
                     (:text (write-string x s))
                     ((:value :expr) (template-write-string x s))))))))

;;; Text emitter methods.

(defmethod emit-text ((e text-emitter) string)
  (write-string string (text-emitter-stream e))
  nil)

(defmethod emit-value ((e text-emitter) value position)
  (declare (ignore position))
  (template-write-string value (text-emitter-stream e))
  nil)

(defmethod emitter-result ((e text-emitter))
  (and (slot-value e 'own-stream-p)
       (get-output-stream-string (text-emitter-stream e))))

(defmethod emitter-inline-code ((e text-emitter) event emitter-form arg-forms)
  "Inline code for :text and :value (no GF calls), per the brief's example."
  (case event
    (:text `(write-string ,(first arg-forms) (text-emitter-stream ,emitter-form)))
    (:value `(template-write-string ,(first arg-forms)
                                    (text-emitter-stream ,emitter-form)))
    (t nil)))

;;; ---- 0.2.0: captures (ir.lisp header, :capture, :call-expr, :recurse) ----
;;;
;;; A capture renders ops into a fresh emitter and turns what it got into a
;;; value. Generated code inside a capture calls the event GFs on the
;;; capture emitter (no inline code of the outer class).

(defgeneric emitter-capture-emitter (emitter)
  (:documentation "A fresh emitter that collects the output of a capture made
while EMITTER is active. Default (any EMITTER): a fresh TEXT-EMITTER with its
own string. TEXT-EMITTER and its subclasses: a fresh instance of the same
class (MAKE-INSTANCE with no initargs), writing to its own string, so the
captured text follows the active emitter's rules (escaping, for example).")
  (:method ((e emitter))
    (make-instance 'text-emitter))
  (:method ((e text-emitter))
    (make-instance (class-of e))))

(defgeneric emitter-capture-result (capture-emitter)
  (:documentation "The value of a capture whose output went to CAPTURE-EMITTER
(made by EMITTER-CAPTURE-EMITTER). Default: (EMITTER-RESULT capture-emitter),
a string for a text emitter. An escaping emitter returns a value it will
not escape again (T2: html-protocol's safe-html).")
  (:method ((e emitter))
    (emitter-result e)))

;;; Emitter registry (given).

;;; ---- 0.3.0: line prefixes ((:indent …), ir.lisp header) ----
;;;
;;; A LINE-PREFIX-EMITTER passes every event to TARGET and writes PREFIX (as
;;; text) before the first event and after each newline of a text event,
;;; except a newline that ends the output: that one only makes the prefix
;;; pending for the next event. Values are passed on unchanged.

(defclass line-prefix-emitter (emitter)
  ((target :initarg :target :reader line-prefix-emitter-target)
   (prefix :initarg :prefix :reader line-prefix-emitter-prefix)
   (context :initarg :context :initform nil
            :documentation "The RENDER-CONTEXT whose :output-size counts the prefixes.")
   (pending :initform t :accessor %line-prefix-pending))
  (:documentation "0.3.0: the emitter of an (:indent PREFIX . BODY)."))

(defun %line-prefix-emitter (ctx target prefix)
  (make-instance 'line-prefix-emitter :target target :context ctx
                                      :prefix (template-string prefix)))

(defun %write-prefix (e)
  (let ((prefix (line-prefix-emitter-prefix e)))
    (when (plusp (length prefix))
      (let ((ctx (slot-value e 'context)))
        (when ctx (%note-text ctx (length prefix))))
      (emit-text (line-prefix-emitter-target e) prefix))))

(defun %flush-prefix (e)
  (when (%line-prefix-pending e)
    (setf (%line-prefix-pending e) nil)
    (%write-prefix e)))

(defmethod emit-text ((e line-prefix-emitter) string)
  (let ((n (length string))
        (target (line-prefix-emitter-target e)))
    (when (plusp n)
      (%flush-prefix e)
      (loop with start = 0
            for newline = (position #\Newline string :start start)
            do (cond ((null newline)
                      (emit-text target (subseq string start))
                      (return))
                     (t
                      (emit-text target (subseq string start (1+ newline)))
                      (setf start (1+ newline))
                      (if (< start n)
                          (%write-prefix e)
                          (progn (setf (%line-prefix-pending e) t)
                            (return))))))))
  nil)

(defmethod emit-value ((e line-prefix-emitter) value position)
  (%flush-prefix e)
  (emit-value (line-prefix-emitter-target e) value position))

(defmethod begin-element ((e line-prefix-emitter) tag attrs)
  (%flush-prefix e)
  (begin-element (line-prefix-emitter-target e) tag attrs))

(defmethod emitter-attribute-value ((e line-prefix-emitter) tag name parts)
  (emitter-attribute-value (line-prefix-emitter-target e) tag name parts))

(defmethod end-element ((e line-prefix-emitter) tag)
  (%flush-prefix e)
  (end-element (line-prefix-emitter-target e) tag))

(defmethod emitter-capture-emitter ((e line-prefix-emitter))
  (emitter-capture-emitter (line-prefix-emitter-target e)))

(defvar *emitters* (list (cons :text 'text-emitter)))

(defun register-emitter (keyword class)
  "Register the emitter class CLASS (a name or class) as KEYWORD."
  (check-type keyword keyword)
  (setf *emitters* (acons keyword class (remove keyword *emitters* :key #'car)))
  keyword)

(defun find-emitter (designator)
  "An emitter class (a class object) or instance for DESIGNATOR: a registered
keyword, a class name, a class, or an emitter instance (returned as is). An
unknown keyword: TEMPLATE-BACKEND-MISSING (role :emitter) with USE-VALUE."
  (restart-case
      (etypecase designator
        (emitter designator)
        (class designator)
        (keyword
         (let ((entry (assoc designator *emitters*)))
           (if entry
               (find-emitter (cdr entry))
               (error 'template-backend-missing :role :emitter :key designator))))
        (symbol (find-class designator)))
    (use-value (value)
      :report "Use another emitter."
      :interactive (lambda () (list (eval (read))))
      (find-emitter value))))

;;; Capability check (asked of the class prototype, before compiling).

(defvar *prototypes* (make-hash-table :test 'eq)
  "emitter class → prototype (ALLOCATE-INSTANCE: no initialization).")

(defun %prototype (class)
  (or (gethash class *prototypes*)
      (setf (gethash class *prototypes*) (allocate-instance class))))

(defun %emitter-class (designator)
  "The emitter class (a class object) for DESIGNATOR (FIND-EMITTER)."
  (let ((x (find-emitter designator)))
    (if (typep x 'emitter) (class-of x) x)))

(defun %check-emitter (ir designator)
  "The emitter class for DESIGNATOR after the capability check of IR:
TEMPLATE-UNSUPPORTED-EMITTER (:elements / :text-only) with USE-VALUE
(another emitter designator, checked in turn)."
  (let* ((class (%emitter-class designator))
         (proto (%prototype class)))
    (flet ((refuse (reason)
             (restart-case (%signal 'template-unsupported-emitter
                                    :emitter designator :reason reason)
               (use-value (other)
                 :report "Use another emitter."
                 :interactive (lambda ()
                                (format *query-io* "Emitter designator: ")
                                (force-output *query-io*)
                                (list (read *query-io*)))
                 (return-from %check-emitter (%check-emitter ir other))))))
      (cond ((and (not (member :begin-element (emitter-events proto)))
                  (%has-element-p ir))
             (refuse :elements))
            ((and (emitter-requires-elements-p proto) (template-text-only-p ir))
             (refuse :text-only)))
      class)))
