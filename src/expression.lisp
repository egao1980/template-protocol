(in-package #:template-protocol)

;;; Expressions (brief: "Expressions"; shapes in ir.lisp). Values:
;;;   string / number      itself
;;;   :true :false :none   T, NIL, :null
;;;   (:list x…)           a fresh simple vector
;;;   (:dict (k v)…)       a fresh EQUAL hash table, keys the values of K
;;;   (:var n)             TEMPLATE-LOOKUP
;;;   (:get o k)           TEMPLATE-GET (undefined when missing; strict mode
;;;                        signals TEMPLATE-UNDEFINED-ERROR)
;;;   (:slice o s e st)    Python slicing of strings and vectors (negative
;;;                        indices and steps); result of the same kind
;;;   (:op …)  "+" "-" "*" "**" "%" on numbers as Python (% and "//" floor);
;;;            "+" on two strings concatenates; "/" true division; "~" the
;;;            TEMPLATE-STRINGs concatenated; "==" "!=" EQUAL on strings,
;;;            = on numbers, EQUALP otherwise; "<" … on numbers and strings;
;;;            "in": substring, element (by "=="), or key of a mapping.
;;;            Comparisons and "in" give T or NIL.
;;;   (:neg x) (:not x)    -x; T / NIL by TEMPLATE-TRUTHY-P
;;;   (:and …) (:or …)     Python: short-circuit, the value is the deciding
;;;                        operand (the last one when none decides);
;;;                        (:and) is T, (:or) NIL
;;;   (:cond t a b)        a if t (truthy) else b; only one branch evaluated
;;;   (:filter …) (:test …) (:method …) (:global …) through the registries;
;;;                        :test gives T or NIL
;;;   (:lisp form)         the value of FORM (trusted only); 0.2.0: FORM sees
;;;                        template variables only through TEMPLATE-VARIABLE
;;;   (:capture . body)    0.2.0: the captured output of BODY (ir.lisp header)
;;;   (:call-expr …)       0.2.0: a macro's captured output, evaluated lazily
;;;   (:recurse iter)      0.2.0: the captured output of the recursive :for
;;; An error inside a registered function, or an operand of the wrong type:
;;; TEMPLATE-RENDER-ERROR (cause: the original condition) with USE-VALUE
;;; (the expression's value) and CONTINUE (undefined).

;;; ---- Guards: one place turns foreign errors into TEMPLATE-RENDER-ERROR ----

(defun %render-error (cause &optional message)
  "Signal TEMPLATE-RENDER-ERROR about CAUSE. USE-VALUE: the value of the
failing expression; CONTINUE: undefined."
  (restart-case (%signal 'template-render-error :cause cause :message message)
    (use-value (value)
      :report "Use a value for the failing expression."
      :interactive (lambda ()
                     (format *query-io* "Value: ")
                     (force-output *query-io*)
                     (list (read *query-io*)))
      value)
    (continue ()
      :report "Treat the failing expression as undefined."
      (%undefined-value))))

(defvar *entry-exit* nil
  "0.2.3: while a registry entry runs (%CALL-ENTRY), a function of one value
that leaves the entry with that value as the expression's value.")

(defun signal-template-render-error (format-control &rest format-arguments)
  "0.2.3: for filters, tests, globals and methods: signal
TEMPLATE-RENDER-ERROR whose message is FORMAT-CONTROL applied to
FORMAT-ARGUMENTS and whose name, line and column are those of the template
expression being evaluated. Restarts: USE-VALUE (the value of the failing
expression) and CONTINUE (undefined). Called from an entry during a render
it does not return: a restart leaves the entry and its value is the
expression's (a test's is made T or NIL). Elsewhere it returns the restart's
value. Unhandled it enters the debugger, as ERROR does."
  (let ((value (%render-error nil (apply #'format nil format-control format-arguments))))
    (if *entry-exit*
        (funcall *entry-exit* value)
        value)))

(defun %guarded (thunk)
  "FUNCALL THUNK. A foreign ERROR unwinds out of it and becomes a
TEMPLATE-RENDER-ERROR (the original as cause); TEMPLATE-ERRORs pass through."
  (let ((cause (block guarded
                 (handler-bind ((error (lambda (c)
                                         (unless (typep c 'template-error)
                                           (return-from guarded c)))))
                   (return-from %guarded (funcall thunk))))))
    (%render-error cause)))

(defun %guarded-call (function &rest args)
  (%guarded (lambda () (apply function args))))

(defun %raise (value)
  "(:raise VALUE): TEMPLATE-RENDER-ERROR whose message is VALUE's string.
CONTINUE skips the op."
  (restart-case (%signal 'template-render-error :message (template-string value))
    (continue ()
      :report "Skip the :raise op."
      nil)))

(defun %no-macro (name)
  (%render-error (make-condition 'simple-error
                                 :format-control "No macro ~S"
                                 :format-arguments (list name))))

;;; ---- Operators (Python / Jinja semantics) ----

(defun %wrong-type (datum expected)
  (error 'type-error :datum datum :expected-type expected))

(define-condition %operand-type-error (type-error)
  ((operator :initarg :operator :reader %operand-operator)
   (operands :initarg :operands :reader %operand-operands))
  (:documentation "0.9.0 (#40): an arithmetic operator on a value of the
wrong type. A TYPE-ERROR (datum the bad operand, expected NUMBER) that
reports as Jinja does, by type name: no printed object.")
  (:report (lambda (c s)
             (let ((names (mapcar #'%value-type-name (%operand-operands c))))
               (if (rest names)
                   (format s "unsupported operand type(s) for ~A: '~A' and '~A'"
                           (%operand-operator c) (first names) (second names))
                   (format s "bad operand type for unary ~A: '~A'"
                           (%operand-operator c) (first names)))))))

(defun %value-type-name (x)
  "0.9.0: the Python / Jinja type name of X for an error message: int,
float, str, bool, NoneType, list, dict, Undefined; another object: its
class name, downcased (never its printed form)."
  (cond ((integerp x) "int")
        ((realp x) "float")
        ((numberp x) "complex")
        ((or (stringp x) (characterp x)) "str")
        ((or (eq x t) (null x)) "bool")
        ((json-protocol:null-p x) "NoneType")
        ((template-undefined-p x) "Undefined")
        ((or (vectorp x) (consp x)) "list")
        ((or (hash-table-p x) (template-dict-p x)) "dict")
        ((symbolp x) (string-downcase (symbol-name x)))
        (t (string-downcase (symbol-name (class-name (class-of x)))))))

(defun %numbers (a b &optional (operator "+"))
  "A and B numbers, else %OPERAND-TYPE-ERROR naming OPERATOR (0.9.0)."
  (unless (and (numberp a) (numberp b))
    (error '%operand-type-error :datum (if (numberp a) b a) :expected-type 'number
                                :operator operator :operands (list a b))))

;;; 0.2.4 limits (environment.lisp): :value-size for the strings and
;;; sequences "*", "+" and "~" build, :integer-digits for the integers "*"
;;; and "**" build, both checked before the value is built.

(defun %digits-at-least (bits)
  "A lower bound of the decimal digits of an integer of BITS bits."
  (max 1 (floor (* (max 0 (1- bits)) 30103) 100000)))

(defun %check-product-digits (a b)
  "Integers A and B: their product's digits against :integer-digits."
  (let ((la (integer-length a)) (lb (integer-length b)))
    (when (and (> la 1) (> lb 1))
      (check-template-limit :integer-digits (%digits-at-least (+ la lb -1))))))

(defun %check-power-digits (a b)
  "Integers A and B: the digits of A ** B against :integer-digits."
  (let ((la (integer-length a)))
    (when (and (> la 1) (/= b 0))
      (check-template-limit :integer-digits
                            (%digits-at-least (1+ (* (1- la) (abs b))))))))

(defun %op-add (a b)
  (cond ((and (numberp a) (numberp b)) (+ a b))
        ((and (stringp a) (stringp b))
         (check-template-limit :value-size (+ (length a) (length b)))
         (concatenate 'string a b))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (check-template-limit :value-size (+ (length a) (length b)))
         (concatenate 'simple-vector a b))
        (t (%numbers a b))))

(defun %op-sub (a b) (%numbers a b "-") (- a b))

(defun %repeat (sequence count)
  "Python SEQUENCE * COUNT: a string or a vector repeated (none for COUNT
below 1), :value-size checked first."
  (let ((n (max count 0)))
    (check-template-limit :value-size (* (length sequence) n))
    (if (stringp sequence)
        (with-output-to-string (s) (loop repeat n do (write-string sequence s)))
        (let ((out (make-array (* (length sequence) n)))
              (len (length sequence)))
          (dotimes (i n out)
            (replace out sequence :start1 (* i len)))))))

(defun %op-mul (a b)
  (cond ((and (numberp a) (numberp b))
         (when (and (integerp a) (integerp b)) (%check-product-digits a b))
         (* a b))
        ;; 0.11.0: a string or vector repeated, the count on either side
        ((and (vectorp a) (integerp b)) (%repeat a b))
        ((and (integerp a) (vectorp b)) (%repeat b a))
        (t (%numbers a b "*"))))

(defun %op-div (a b)
  (%numbers a b "/")
  (let ((r (/ a b)))
    (if (floatp r) r (float r 1d0))))

(defun %op-floordiv (a b)
  (%numbers a b "//")
  (let ((q (floor a b)))
    (if (and (integerp a) (integerp b)) q (float q 1d0))))

(defun %op-mod (a b) (%numbers a b "%") (mod a b))

(defun %op-pow (a b)
  (%numbers a b "**")
  (when (and (integerp a) (integerp b)) (%check-power-digits a b))
  (expt a b))

(defun %op-concat (a b)
  (let ((a (template-string a)) (b (template-string b)))
    (check-template-limit :value-size (+ (length a) (length b)))
    (concatenate 'string a b)))

;;; ---- 0.13.0 (#50): operators dispatch on the syntax ----
;;;
;;; Every operator of the expression language calls a generic function whose
;;; first argument is SYNTAX: the syntax object of the template being
;;; rendered (CURRENT-TEMPLATE-SYNTAX: the header :syntax through
;;; FIND-SYNTAX, NIL outside a render; a macro keeps the syntax of the
;;; template that defined it; EVALUATE-EXPRESSION takes :SYNTAX). Both modes
;;; pass the same object.
;;;
;;;   + TEMPLATE-ADD        - TEMPLATE-SUBTRACT    * TEMPLATE-MULTIPLY
;;;   / TEMPLATE-DIVIDE     // TEMPLATE-FLOOR-DIVIDE  % TEMPLATE-MODULO
;;;   ** TEMPLATE-POWER     ~ TEMPLATE-CONCAT      unary - TEMPLATE-NEGATE
;;;   == != TEMPLATE-EQUAL  < <= > >= TEMPLATE-COMPARE  in TEMPLATE-CONTAINS-P
;;;
;;; A front end specialises SYNTAX on its own class to own the value rules
;;; of its language on plain Lisp data (T, NIL, numbers, strings, vectors,
;;; hash tables), which every syntax shares: Jinja's bools as ints, say. A
;;; backend value type specialises an operand and leaves SYNTAX unspecialised.
;;; The default methods (SYNTAX unspecialised) are the rules of 0.12.0 for
;;; every syntax. A method may assume: operands are evaluated values (never
;;; IR), in source order (left, right); == and the comparisons do not call
;;; the generic function when both operands are reals (numeric order, every
;;; syntax); an error it signals becomes a TEMPLATE-RENDER-ERROR in a
;;; template. A method that calls another operator passes SYNTAX on.

(defgeneric template-add (syntax a b)
  (:documentation "0.8.0: \"+\" (both modes); 0.13.0: SYNTAX first (see
\"operators dispatch on the syntax\"). Default method: + on two numbers,
concatenation of two strings or two sequences (limit :value-size), else
TEMPLATE-RENDER-ERROR.")
  (:method (syntax a b)
    (declare (ignore syntax))
    (%op-add a b)))

(defgeneric template-subtract (syntax a b)
  (:documentation "0.13.0: \"-\" (both modes). Default method: - on two
numbers, else TEMPLATE-RENDER-ERROR.")
  (:method (syntax a b)
    (declare (ignore syntax))
    (%op-sub a b)))

(defgeneric template-divide (syntax a b)
  (:documentation "0.13.0: \"/\" (both modes). Default method: true division
of two numbers (a float), else TEMPLATE-RENDER-ERROR.")
  (:method (syntax a b)
    (declare (ignore syntax))
    (%op-div a b)))

(defgeneric template-floor-divide (syntax a b)
  (:documentation "0.13.0: \"//\" (both modes). Default method: floor
division of two numbers (an integer for two integers, else a float), else
TEMPLATE-RENDER-ERROR.")
  (:method (syntax a b)
    (declare (ignore syntax))
    (%op-floordiv a b)))

(defgeneric template-power (syntax a b)
  (:documentation "0.13.0: \"**\" (both modes). Default method: EXPT of two
numbers (limit :integer-digits), else TEMPLATE-RENDER-ERROR.")
  (:method (syntax a b)
    (declare (ignore syntax))
    (%op-pow a b)))

(defgeneric template-negate (syntax x)
  (:documentation "0.13.0: unary \"-\" (both modes). Default method: - of a
number, else TEMPLATE-RENDER-ERROR.")
  (:method (syntax x)
    (declare (ignore syntax))
    (%op-neg x)))

(defgeneric template-concat (syntax a b)
  (:documentation "0.8.0: \"~\" (both modes); 0.13.0: SYNTAX first. Default
method: the TEMPLATE-STRING of both, joined (limit :value-size).")
  (:method (syntax a b)
    (declare (ignore syntax))
    (%op-concat a b)))

(defgeneric template-multiply (syntax a b)
  (:documentation "0.11.0: \"*\" (both modes); 0.13.0: SYNTAX first. Default
method: * on two numbers (limit :integer-digits), a string or sequence
repeated by an integer on either side (limit :value-size), else
TEMPLATE-RENDER-ERROR.")
  (:method (syntax a b)
    (declare (ignore syntax))
    (%op-mul a b)))

(defgeneric template-modulo (syntax a b)
  (:documentation "0.11.0: \"%\" (both modes); 0.13.0: SYNTAX first. Default
method: Python's floor modulo on two numbers, else TEMPLATE-RENDER-ERROR. A
front end owns string formatting (Python's str % x) with a method on its
syntax class.")
  (:method (syntax a b)
    (declare (ignore syntax))
    (%op-mod a b)))

(defgeneric template-equal (syntax a b)
  (:documentation "0.2.3: \"==\" (and \"!=\", \"in\" on sequences): true when A
equals B; 0.13.0: SYNTAX first. Not called when both are reals (=). Default
method: = on two numbers, STRING= on two strings, false when only one side
is a number or string, EQUALP otherwise.")
  (:method (syntax a b)
    (declare (ignore syntax))
    (cond ((and (numberp a) (numberp b)) (= a b))
          ((and (stringp a) (stringp b)) (string= a b))
          ((or (numberp a) (numberp b) (stringp a) (stringp b)) nil)
          (t (equalp a b)))))

(defun %op-eq (syntax a b)
  (if (and (realp a) (realp b))         ; fast path: no backend class is a real
      (= a b)
      (and (template-equal syntax a b) t)))

(defun %op-ne (syntax a b) (not (%op-eq syntax a b)))

(defgeneric template-compare (syntax a b)
  (:documentation "0.2.3: the order of A and B for \"<\" \"<=\" \">\" \">=\": a
negative integer (A first), 0 (equal) or a positive integer (B first); NIL
when they are unordered (every comparison is then false); 0.13.0: SYNTAX
first. Not called when both are reals. Default method: reals numerically,
strings by CHAR<; anything else is a type error (a TEMPLATE-RENDER-ERROR in
a template).")
  (:method (syntax a b)
    (declare (ignore syntax))
    (cond ((and (realp a) (realp b)) (cond ((< a b) -1) ((> a b) 1) (t 0)))
          ((and (stringp a) (stringp b))
           (cond ((string< a b) -1) ((string> a b) 1) (t 0)))
          (t (%wrong-type (if (or (realp a) (stringp a)) b a) '(or real string))))))

(defun %compare (syntax a b numeric test)
  (if (and (realp a) (realp b))         ; fast path: no backend class is a real
      (and (funcall numeric a b) t)
      (let ((order (template-compare syntax a b)))
        (and order (funcall test order 0) t))))

(defun %op-lt (syntax a b) (%compare syntax a b #'< #'<))
(defun %op-le (syntax a b) (%compare syntax a b #'<= #'<=))
(defun %op-gt (syntax a b) (%compare syntax a b #'> #'>))
(defun %op-ge (syntax a b) (%compare syntax a b #'>= #'>=))

(defgeneric template-contains-p (syntax container item)
  (:documentation "0.2.3: \"in\": is ITEM in CONTAINER? 0.13.0: SYNTAX first.
Default methods: a substring of a string (ITEM must be a string), an element
of a vector or proper list (by \"==\": TEMPLATE-EQUAL with SYNTAX), a key of a
mapping (TEMPLATE-GET finds it); undefined contains nothing; a number,
character or symbol is a type error. Other objects: TEMPLATE-GET finds ITEM
(a mapping). A backend sequence defines its own method (see also
TEMPLATE-ITEMS).")
  (:method (syntax container item)
    (declare (ignore syntax))
    (and (nth-value 1 (template-get container item)) t))
  (:method (syntax (container string) item)
    (declare (ignore syntax))
    (unless (stringp item) (%wrong-type item 'string))
    (and (search item container) t))
  (:method (syntax (container vector) item)
    (and (find item container :test (lambda (x y) (%op-eq syntax x y))) t))
  (:method (syntax (container list) item)
    (and (%proper-list-p container)
         (find item container :test (lambda (x y) (%op-eq syntax x y)))
         t))
  (:method (syntax (container null) item)
    (declare (ignore syntax item))
    nil)
  (:method (syntax (container template-undefined) item)
    (declare (ignore syntax item))
    nil)
  (:method (syntax (container number) item)
    (declare (ignore syntax item))
    (%wrong-type container 'sequence))
  (:method (syntax (container character) item)
    (declare (ignore syntax item))
    (%wrong-type container 'sequence))
  (:method (syntax (container symbol) item)
    (declare (ignore syntax item))
    (%wrong-type container 'sequence)))

(defun %op-in (syntax item container)
  (and (template-contains-p syntax container item) t))

(defun %op-neg (x)
  (unless (numberp x)
    (error '%operand-type-error :datum x :expected-type 'number
                                :operator "-" :operands (list x)))
  (- x))

(defparameter +operator-functions+
  '(("+" . template-add) ("-" . template-subtract) ("*" . template-multiply)
    ("/" . template-divide) ("//" . template-floor-divide) ("%" . template-modulo)
    ("**" . template-power) ("~" . template-concat)
    ("==" . %op-eq) ("!=" . %op-ne) ("<" . %op-lt) ("<=" . %op-le)
    (">" . %op-gt) (">=" . %op-ge) ("in" . %op-in))
  "Operator string → the runtime function both modes call, with the syntax
(CURRENT-TEMPLATE-SYNTAX) and the two operands. 0.13.0: every arithmetic
operator is its generic function; == and != go through TEMPLATE-EQUAL, the
comparisons through TEMPLATE-COMPARE, in through TEMPLATE-CONTAINS-P, unless
both operands are reals.")

(defun %operator-function (operator)
  (or (cdr (assoc operator +operator-functions+ :test #'string=))
      (error "Unknown template operator ~S" operator)))

(defun %slice (object start stop step)
  "Python slicing of strings, vectors and lists; the result is of the same kind."
  (flet ((absent-p (x) (or (null x) (eq x :null) (template-undefined-p x)))
         (need-integer (x) (unless (integerp x) (%wrong-type x 'integer)) x))
    (let* ((seq (cond ((stringp object) object)
                      ((vectorp object) object)
                      ((and (listp object) (%proper-list-p object))
                       (coerce object 'simple-vector))
                      (t (%wrong-type object 'sequence))))
           (n (length seq))
           (step (if (absent-p step) 1 (need-integer step))))
      (when (zerop step)
        (error "slice step cannot be zero"))
      (multiple-value-bind (lower upper) (if (plusp step) (values 0 n) (values -1 (1- n)))
        (flet ((bound (x default)
                 (if (absent-p x)
                     default
                     (let ((v (need-integer x)))
                       (if (minusp v) (max (+ v n) lower) (min v upper))))))
          (let* ((from (bound start (if (plusp step) lower upper)))
                 (to (bound stop (if (plusp step) upper lower)))
                 (items (loop for i = from then (+ i step)
                              while (if (plusp step) (< i to) (> i to))
                              collect (elt seq i))))
            (cond ((stringp object) (coerce items 'string))
                  ((listp object) items)
                  (t (coerce items 'simple-vector)))))))))

(defun %make-dict (keys-and-values)
  "A fresh EQUAL hash table from the flat list K V K V …"
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on keys-and-values by #'cddr do (setf (gethash k h) v))
    h))

;;; ---- Registry calls ----

(defun %keyword-arguments (names-and-values)
  "The flat list (\"name\" value …) as keyword arguments. The keyword is the
existing one (FIND-SYMBOL in KEYWORD); none: an error (render error)."
  (loop for (name value) on names-and-values by #'cddr
        for keyword = (find-symbol (string-upcase name) :keyword)
        unless keyword
          do (error "No keyword argument ~S is known" name)
        collect keyword
        collect value))

(defun %entry-keyword-arguments (rest-keywords names-and-values)
  "The keyword tail for an entry with the option REST-KEYWORDS (registries.lisp
header). NIL: (%KEYWORD-ARGUMENTS NAMES-AND-VALUES). Otherwise :REST-KEYWORDS
and one fresh EQUAL table of the pairs whose name is not listed (later duplicate
wins), then the listed pairs as keywords, the later of a duplicate first."
  (if (null rest-keywords)
      (%keyword-arguments names-and-values)
      (let ((table (make-hash-table :test 'equal))
            (listed '()))
        (loop for (name value) on names-and-values by #'cddr
              do (if (and (consp rest-keywords)
                          (member name rest-keywords :test #'string=))
                     (setf listed (list* name value listed))
                     (setf (gethash name table) value)))
        (list* :rest-keywords table (%keyword-arguments listed)))))

(defun find-permitted-template-entry (kind name &key (environment (current-template-environment))
                                                  object)
  "0.11.0 (template-backend-jinja#28): the registry entry NAME of KIND
(:filter :test :global, or :method of OBJECT) in ENVIRONMENT's registries
then the global ones, as FIND-TEMPLATE-* return it: (values FUNCTION SAFE
REST-KEYWORDS); NIL when there is none. An entry ENVIRONMENT's profile
does not permit (TEMPLATE-PROFILE-PERMITS-P with its :safe flag):
TEMPLATE-FORBIDDEN-ERROR, kind KIND, form (KIND NAME). For names resolved
at render time (map('name'), a global bound after compiling): the
validator only sees names written in the template."
  (multiple-value-bind (fn safe rest-keywords)
      (ecase kind
        (:filter (find-template-filter name environment))
        (:test (find-template-test name environment))
        (:global (find-template-global name environment))
        (:method (find-template-method object name environment)))
    (cond ((null fn) nil)
          ((template-profile-permits-p (environment-profile environment)
                                       (string-downcase (symbol-name kind)) name
                                       :safe safe)
           (values fn safe rest-keywords))
          (t (%signal 'template-forbidden-error
                      :kind kind :form (list kind name)
                      :profile (environment-profile environment))))))

(defun %call-entry (env kind name args keyword-args)
  "Call the registry entry NAME of KIND (:filter :test :global :method),
resolved in ENV's registries then the global ones, with the positional ARGS
(for :method the object first) and KEYWORD-ARGS (a flat list of name strings
and values), passed as the entry's REST-KEYWORDS option says
(%ENTRY-KEYWORD-ARGUMENTS). Errors: TEMPLATE-RENDER-ERROR."
  (multiple-value-bind (fn safe-p rest-keywords)
      (ecase kind
        (:filter (find-template-filter name env))
        (:test (find-template-test name env))
        (:global (find-template-global name env))
        (:method (find-template-method (first args) name env)))
    (declare (ignore safe-p))
    (if (null fn)
        (%render-error (make-condition 'simple-error
                                       :format-control "No template ~(~A~) ~S~@[ for ~S~]"
                                       :format-arguments
                                       (list kind name (and (eq kind :method) (first args)))))
        (let ((value (block entry
                       (let ((*entry-exit* (lambda (v) (return-from entry v))))
                         (%guarded (lambda ()
                                     (apply fn (append args (%entry-keyword-arguments
                                                             rest-keywords keyword-args)))))))))
          (if (eq kind :test) (and value t) value)))))

(defun %split-call-args (args)
  "(values POSITIONAL KEYWORDS): KEYWORDS a list of (NAME EXPR) from (:kw …)."
  (let ((positional '()) (keywords '()))
    (dolist (a args)
      (if (and (consp a) (eq (car a) :kw))
          (push (list (second a) (third a)) keywords)
          (push a positional)))
    (values (nreverse positional) (nreverse keywords))))

;;; ---- The interpreter's expression evaluator ----

(defvar *interpreter-loop* nil
  "0.2.2: NIL or the (break-thunk . continue-thunk) of the innermost :for of
the op being run (codegen.lisp: %RUN-OP-1). The ops of a (:capture …) in its
expressions run with it: (:break) / (:continue) may leave a capture (ir.lisp
header).")

(defun %eval-expr (x ctx &optional emitter)
  "The value of the validated expression X in the RENDER-CONTEXT CTX. Same
runtime functions as the generated code (codegen.lisp: %GEN-EXPR). EMITTER
is the active emitter (captures write to its capture emitter), or NIL."
  (cond ((or (stringp x) (realp x)) x)
        ((eq x :true) t)
        ((eq x :false) nil)
        ((eq x :none) :null)
        (t (multiple-value-bind (core pos) (%strip-at x)
             (if pos
                 (let ((*template-position* pos)) (%eval-form core ctx emitter))
                 (%eval-form core ctx emitter))))))

(defun %eval-call-args (args ctx &optional emitter)
  "(values POSITIONAL-VALUES KEYWORD-ARGS)."
  (multiple-value-bind (positional keywords) (%split-call-args args)
    (values (mapcar (lambda (e) (%eval-expr e ctx emitter)) positional)
            (loop for (name e) in keywords
                  collect name collect (%eval-expr e ctx emitter)))))

(defun %eval-lisp (form ctx)
  "(:lisp FORM) in the interpreter: EVAL in the null lexical environment;
TEMPLATE-VARIABLE reads CTX's frames and data."
  (let ((*template-variable-reader* (lambda (name) (template-lookup ctx name))))
    (eval form)))

(defun %eval-form (core ctx &optional emitter)
  (flet ((ev (e) (%eval-expr e ctx emitter)))
    (destructuring-bind (head &rest a) core
      (ecase head
        (:var (if (rest a)
                  (multiple-value-bind (value found) (%lookup-found ctx (first a))
                    (if found value (ev (third a))))
                  (template-lookup ctx (first a))))
        (:get (%get ctx (ev (first a)) (ev (second a))))
        (:slice (%guarded-call #'%slice (ev (first a)) (ev (second a))
                               (ev (third a)) (ev (fourth a))))
        (:op (%guarded-call (%operator-function (first a)) *template-value-syntax*
                            (ev (second a)) (ev (third a))))
        (:neg (%guarded-call #'template-negate *template-value-syntax* (ev (first a))))
        (:not (not (template-truthy-p (ev (first a)))))
        (:and (let ((v t))
                (dolist (e a v)
                  (setf v (ev e))
                  (unless (template-truthy-p v) (return v)))))
        (:or (let ((v nil))
               (dolist (e a v)
                 (setf v (ev e))
                 (when (template-truthy-p v) (return v)))))
        (:cond (if (template-truthy-p (ev (first a))) (ev (second a)) (ev (third a))))
        ((:filter :test)
         (let ((x (ev (second a))))
           (multiple-value-bind (positional keywords) (%eval-call-args (cddr a) ctx emitter)
             (%call-entry (render-context-environment ctx) head (first a)
                          (cons x positional) keywords))))
        (:global
         (multiple-value-bind (positional keywords) (%eval-call-args (rest a) ctx emitter)
           (%call-entry (render-context-environment ctx) :global (first a)
                        positional keywords)))
        (:method
         (let ((object (ev (first a))))
           (multiple-value-bind (positional keywords) (%eval-call-args (cddr a) ctx emitter)
             (%call-entry (render-context-environment ctx) :method (second a)
                          (cons object positional) keywords))))
        (:list (coerce (mapcar #'ev a) 'simple-vector))
        (:dict (%make-dict (loop for (k v) in a collect (ev k) collect (ev v))))
        (:lisp (%eval-lisp (first a) ctx))
        ;; 0.2.0 (ir.lisp header); the runtime is in codegen.lisp
        (:capture (%capture emitter
                            (lambda (ce)
                              (%in-frame (ctx (%make-frame (render-context-frame ctx)))
                                (%run-ops a ctx ce *interpreter-loop*)))))
        (:call-expr (%interpret-call-expr a ctx emitter))
        (:recurse (let ((iterable (ev (first a)))
                        (recurse (render-context-recurse ctx)))
                    (%recurse ctx emitter
                              (lambda (ce) (funcall recurse iterable ce)))))
        (:data (render-context-data ctx))
        ;; 0.5.0 (ir.lisp header, 0.5.0 ADDITIONS); the runtime is in codegen.lisp
        (:import (%interpret-import a ctx emitter))
        (:macro (%interpreter-macro-value (first a) ctx))
        (:call-name (multiple-value-bind (value found) (%lookup-found ctx (first a)) ; 0.7.0
                      (multiple-value-bind (positional keywords)
                          (%eval-call-args (second a) ctx emitter)
                        (%call-name ctx emitter (first a) value found positional keywords))))))))

(defun evaluate-expression (expression context &key (env *template-environment*)
                                                 (syntax *template-value-syntax*))
  "The value of EXPRESSION (validated with ENV's profile) for CONTEXT (a
mapping, NIL, or a RENDER-CONTEXT), in ENV's undefined mode. This is the
interpreter's expression evaluator; generated code computes the same values.
Captures write to the capture emitter of a fresh TEXT-EMITTER. 0.13.0:
SYNTAX (a syntax object, or a keyword FIND-SYNTAX knows) is the syntax the
operators get (CURRENT-TEMPLATE-SYNTAX); default the current one, NIL
outside a render."
  (let ((x (%expression-validate expression (environment-profile env) env))
        (ctx (if (typep context 'render-context)
                 context
                 (make-render-context context :env env))))
    (let ((*render-environment* (render-context-environment ctx))
          (*render-context* ctx)
          (*entry-exit* nil)
          (*template-value-syntax* (if (keywordp syntax) (find-syntax syntax) syntax)))
      (%eval-expr x ctx nil))))
