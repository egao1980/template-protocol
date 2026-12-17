(in-package #:template-protocol)

;;; The IR (brief: "The IR"). Normative for T0.
;;;
;;; Plain lists with keyword heads, compared with EQUAL. Names from templates
;;; are strings and are never interned.
;;;
;;; TEMPLATE  (:template HEADER . BODY), HEADER a plist with the keys
;;;           :params (strings) :extends (string) :macros (MACRO...)
;;;           :syntax (keyword) :source (anything); unknown keys are a
;;;           syntax error. BODY is a list of ops.
;;; MACRO     (NAME (PARAM...) . BODY), NAME a string, PARAM a string or
;;;           (STRING DEFAULT-EXPR).
;;;
;;; POSITIONS. Any op or expression form may end with (:at LINE COLUMN),
;;; LINE and COLUMN positive integers. It is not an argument: validators
;;; and the generator read it and otherwise ignore it. A condition about a
;;; form carries the position of that form, or of the nearest enclosing
;;; form that has one.
;;;
;;; CONTENT OPS
;;;   (:text STRING)
;;;   (:value EXPR [:as POSITION])   POSITION :text (default) :attr :raw
;;;   (:element TAG (ATTR...) . BODY) TAG a keyword or a string; each ATTR is
;;;                                  an :attr op, or an :if op whose branches
;;;                                  hold only :attr ops
;;;   (:attr NAME VALUE)             NAME a keyword or string; VALUE a string,
;;;                                  an expression, or a list of :text /
;;;                                  :value ops (its parts). Only inside an
;;;                                  :element's attribute list.
;;; CONTROL OPS
;;;   (:if TEST THEN [ELSE])         THEN, ELSE lists of ops
;;;   (:for (TARGETS ITER &key filter recursive) BODY &key else)
;;;                                  TARGETS a string or a list of strings;
;;;                                  BODY and :else lists of ops
;;;   (:break) (:continue)           only inside a :for body (not inside a
;;;                                  macro defined elsewhere, nor inside a
;;;                                  :caller body). 0.2.2: they may leave
;;;                                  :capture forms (NEW EXPRESSION FORMS).
;;;   (:let ((NAME EXPR)...) . BODY)
;;;   (:call NAME (ARG...) &key caller) NAME a string; ARG an expression or
;;;                                  (:kw "name" EXPR); :caller a list of ops.
;;;                                  Inside a macro body (:call "caller" ())
;;;                                  renders the caller.
;;;   (:block NAME . BODY)           NAME a string
;;;   (:call-super)                  only inside a :block
;;;   (:raise EXPR)
;;;
;;; EXPRESSIONS
;;;   a string, a real number, :true, :false, :none
;;;   (:var NAME) (:get OBJ KEY) (:slice OBJ START END STEP)
;;;   (:op OPERATOR A B)  OPERATOR one of the strings
;;;        "+" "-" "*" "/" "//" "%" "**" "~" "==" "!=" "<" "<=" ">" ">=" "in"
;;;   (:neg X) (:not X) (:and X...) (:or X...) (:cond TEST A B)
;;;   (:filter NAME X . ARGS) (:test NAME X . ARGS) (:method OBJ NAME . ARGS)
;;;   (:global NAME . ARGS)   ARGS expressions or (:kw "name" EXPR)
;;;   (:list X...) (:dict (K V)...)
;;;   (:lisp FORM)            any Lisp form; only the :trusted profile allows it
;;;   NAME is always a string. START END STEP are expressions (:none = absent).
;;;
;;; VALIDATION (two steps, both before any code is generated):
;;;   VALIDATE-IR: shape. A list headed by a keyword that is not an op (in op
;;;     position) or not an expression form (in expression position), a
;;;     filter / test / global name not registered, or a method name not
;;;     registered for any type: TEMPLATE-FORBIDDEN-ERROR (kind :op for ops and
;;;     expression forms; :filter, :test, :global, :method for names). A known op or form
;;;     with the wrong shape (missing or extra arguments, a symbol where a
;;;     name string goes, a bad :as position, an unknown operator string, a
;;;     keyword literal other than :true :false :none, :break outside :for,
;;;     a non-list body): TEMPLATE-SYNTAX-ERROR.
;;;   VALIDATE-TEMPLATE: VALIDATE-IR, then the profile
;;;     (TEMPLATE-PROFILE-PERMITS-P) is asked once per op and expression form
;;;     (kind :op, name the op's keyword name downcased, e.g. "for", "lisp",
;;;     "var") and once per filter, test, method and global (with SAFE the
;;;     registry entry's :safe flag). A refusal: TEMPLATE-FORBIDDEN-ERROR with
;;;     the profile designator as given, the refused form (for a registry
;;;     name, the whole (:filter …) / (:test …) / (:method …) / (:global …)
;;;     form) and its kind.
;;;   0.2.1: both take :ENVIRONMENT (default *TEMPLATE-ENVIRONMENT*); names
;;;     and :safe flags resolve in its registries first (registries.lisp).
;;;   Both establish USE-VALUE around each signal: the refused form is
;;;   replaced by the restart's value, which is validated in its place, and
;;;   the function returns the IR with the replacement (a fresh list; the
;;;   input is never modified). Without a replacement they return IR itself.
;;;
;;; ===================== 0.2.0 ADDITIONS (normative) =====================
;;;
;;; NEW OPS
;;;   (:set NAME EXPR)               NAME a string. Assign EXPR's value to
;;;                                  NAME in the innermost scope (SCOPES).
;;;                                  Jinja {% set x = E %}; block set is
;;;                                  (:set NAME (:capture . BODY)), with a
;;;                                  filter (:set NAME (:filter F (:capture
;;;                                  . BODY) ARGS...)) — no third argument.
;;;   (:set-attr TARGET ATTR EXPR)   TARGET an expression, ATTR a string.
;;;                                  (TEMPLATE-SET-ATTRIBUTE target attr value),
;;;                                  data.lisp: only a TEMPLATE-NAMESPACE takes
;;;                                  it; anything else is TEMPLATE-RENDER-ERROR
;;;                                  (CONTINUE skips the op). Jinja
;;;                                  {% set ns.a = E %}.
;;;   (:call NAME (ARG...) &key caller caller-params)
;;;                                  :call gains :caller-params (PARAM...),
;;;                                  PARAM as a macro's (a string or (STRING
;;;                                  DEFAULT-EXPR)); only together with
;;;                                  :caller. Inside the macro,
;;;                                  (:call "caller" (ARG...)) and
;;;                                  (:call-expr "caller" (ARG...)) bind them
;;;                                  like a macro call binds its parameters.
;;;                                  Jinja {% call(x) m() %}.
;;;
;;; NEW EXPRESSION FORMS
;;;   (:capture . BODY)              BODY a list of ops, a scope. Renders BODY
;;;                                  into (EMITTER-CAPTURE-EMITTER active-emitter)
;;;                                  (emitter.lisp) and its value is
;;;                                  (EMITTER-CAPTURE-RESULT capture-emitter):
;;;                                  a string for the text emitter. Nothing
;;;                                  reaches the active emitter. Without an
;;;                                  active emitter (EVALUATE-EXPRESSION) the
;;;                                  capture emitter of a fresh TEXT-EMITTER.
;;;                                  (:call-super) and (:recurse …) keep the
;;;                                  enclosing rule. 0.2.2: so do (:break) and
;;;                                  (:continue): inside a :for body they leave
;;;                                  any number of enclosing captures and act
;;;                                  on the innermost :for. The op holding the
;;;                                  outermost of those captures is abandoned
;;;                                  at that point: no assignment (a :set or
;;;                                  :set-attr keeps the old value), nothing
;;;                                  reaches the active emitter, the capture
;;;                                  emitters are dropped. Jinja 3.1.6 {% set
;;;                                  x %}..{% break %}..{% endset %} and
;;;                                  {% filter %} blocks in a loop: the block
;;;                                  is compiled inline with a local buffer.
;;;   (:call-expr NAME (ARG...) &key caller caller-params)
;;;                                  Same arguments as :call. The macro's
;;;                                  output, captured as by (:capture …): call
;;;                                  NAME with its output going to a capture
;;;                                  emitter; the value is the capture result.
;;;                                  Evaluated only where and when the form is
;;;                                  evaluated, so (:and …), (:or …) and
;;;                                  (:cond …) short-circuit it. NAME "caller"
;;;                                  inside a macro: the caller's output. An
;;;                                  unknown NAME: TEMPLATE-RENDER-ERROR when
;;;                                  evaluated (as for :call). Jinja m(args)
;;;                                  and caller(args) inside expressions.
;;;   (:recurse ITER)                Only inside the body (or :else) of a :for
;;;                                  whose spec has :recursive T, when that
;;;                                  :for is the innermost enclosing :for and
;;;                                  no macro boundary lies between them
;;;                                  (:capture does not count as a boundary).
;;;                                  Runs that same :for (targets, :filter,
;;;                                  body, :else) over ITER one level deeper
;;;                                  and returns its output, captured as by
;;;                                  (:capture …). Each recursive run starts
;;;                                  from the bindings visible at the :for
;;;                                  itself (not those of the calling
;;;                                  iteration). Jinja loop(children).
;;;   :recursive                     in a :for spec: T or NIL (other values
;;;                                  are a syntax error). The loop object
;;;                                  gains "depth" (from 1) and "depth0" (from
;;;                                  0), the recursion level, in every :for.
;;;
;;; SCOPES. Scopes are a chain of frames. These open a frame: the template
;;; body; a macro body (on each call); each iteration of a :for body (and
;;; its :else); a :let body (the frame holds the :let's bindings); a :block
;;; body; a :caller body (on each call of the caller); a :capture body.
;;; :if branches and :element bodies do NOT open a frame.
;;;   (:set NAME EXPR) writes NAME in the innermost frame: from that op to
;;;   the end of the frame, NAME is EXPR's value. It shadows outer frames
;;;   and the render data; a second :set of NAME in the same frame replaces
;;;   the value. When the frame ends the outer values are visible again,
;;;   unchanged.
;;;   (:var NAME) looks in the frames innermost first, then in the render
;;;   data (TEMPLATE-LOOKUP's rules). Globals stay outside the variable
;;;   chain: they are reached only through (:global …), as in 0.1.0.
;;;   A :for iteration starts from the bindings at the start of the loop
;;;   plus the targets and "loop": a :set in one iteration is seen neither
;;;   by the next iteration nor after the loop. A :set inside an :if branch
;;;   belongs to the frame around the :if, so it is visible after the :if.
;;;   A macro body sees its parameters and its own :set names, then the
;;;   TOP-LEVEL frame (the names :set writes in the template body's frame,
;;;   :if branches included, with the values they have when the macro is
;;;   called; a name not yet set falls through), then the render data. It never sees the caller's locals (loop targets,
;;;   :let bindings, :set inside loops or other frames). A :caller body
;;;   sees the frames of its call site. Namespaces (data.lisp) are heap
;;;   values: a :set-attr is visible wherever the namespace is reachable.
;;;
;;; COMPILE MODE RESOLVES NAMES STATICALLY. In the code GENERATE-CODE
;;; makes, every name the template binds (:set, :let, :for targets and
;;; "loop", macro and caller parameters) is a Lisp lexical variable: one
;;; LET per frame, SETQ for a :set that writes a name already bound in the
;;; same frame, and a loop body that starts with (let ((x x)) …) for each
;;; name it sets, so it reads the outer value until it sets its own and
;;; the outer variable is unchanged after the loop. A name read before
;;; any :set of it in the frame that will hold it reads the outer value
;;; (or the render data). Only names the template never binds compile to a
;;; render-data lookup. No runtime call receives a bound name's string
;;; (scope-test checks this). Template-level :set names the macros read
;;; are variables around the macros' LABELS. Interpret mode implements the
;;; same rules with a real chain of frames. Both modes give the same
;;; output on every case of the scoping table (scope-test).
;;;
;;; (:lisp FORM), both modes (template-protocol#3): FORM sees no lexical
;;; variable or function of the generated code and none of the
;;; interpreter's; it reads template variables only through
;;; (TEMPLATE-VARIABLE name) (data.lisp), which returns what (:var name)
;;; would at that point (frames, then render data, in the render's
;;; undefined mode).
;;;
;;; VALIDATION. Every new op and form goes through VALIDATE-IR (shape, as
;;; above) and VALIDATE-TEMPLATE (the profile is asked with kind "op" and
;;; the names "set", "set-attr", "capture", "call-expr", "recurse"). The
;;; built-in :untrusted profile permits them all (none evaluates Lisp).
;;; (:lisp …) anywhere inside them is refused under :untrusted as
;;; everywhere else. TEMPLATE-TEXT-ONLY-P and the emitter capability check
;;; look into :capture bodies and :caller bodies of :call-expr too.
;;;
;;; LIMITS. :recursion counts the depth of macro calls (:call and
;;; :call-expr) and of :recurse levels together. :output-size counts every
;;; character passed to EMIT-TEXT / EMIT-VALUE, inside captures too, and
;;; again when a captured value is written by (:value …).
;;;
;;; ===================== 0.3.0 ADDITIONS (normative) =====================
;;;
;;; Other templates at render time: by name through the environment's
;;; loader (loader.lisp), or from a source string. Front ends use them for
;;; Jinja include / extends, Mustache partials, parents and lambdas,
;;; Handlebars partials.
;;;
;;; NEW OPS
;;;   (:include NAME &key ignore-missing blocks)
;;;                 NAME an expression, evaluated at render time: a string,
;;;                 or a sequence of strings (the first one the loader has).
;;;                 Undefined, :none or NIL names nothing. The template comes
;;;                 from the render's environment's loader
;;;                 (TEMPLATE-LOADER-SOURCE) and is compiled in that
;;;                 environment (its profile and registries; COMPILE-TEMPLATE's
;;;                 cache) for the class of the active emitter, with the
;;;                 loader's syntax, else the environment's, else the
;;;                 including template's header :syntax. It renders into the
;;;                 active emitter. Not found: TEMPLATE-NOT-FOUND (USE-VALUE a
;;;                 source, CONTINUE renders nothing), or nothing at all with
;;;                 :ignore-missing T.
;;;                 SCOPE: the included template sees the variables visible
;;;                 at the :include (frames, values at that moment), then the
;;;                 render data; it cannot assign them. Macros are not shared.
;;;                 :blocks ((BLOCK-NAME . OPS)...) are block overrides for
;;;                 the render of the included template (BLOCKS below).
;;;                 :include-depth (a limits key) counts the nesting of
;;;                 :include and :render-source.
;;;   (:indent PREFIX . BODY)
;;;                 PREFIX an expression (its TEMPLATE-STRING). BODY renders
;;;                 with PREFIX written at the start of every output line:
;;;                 before BODY's first event, and after each newline that a
;;;                 TEXT event writes, except a newline that ends BODY's
;;;                 output. Newlines inside values start no prefix (Mustache
;;;                 standalone partial indentation). Not a frame (as :if).
;;;                 Captures inside BODY are not prefixed.
;;;   (:render-source SOURCE &key syntax)
;;;                 SOURCE an expression: a template source (a string; IR is
;;;                 taken too). Compiled at render time in the render's
;;;                 environment (validated with its profile, cached as by
;;;                 COMPILE-TEMPLATE and per render) with SYNTAX, then
;;;                 rendered like an :include of it (same SCOPE, no blocks).
;;;                 SYNTAX a keyword literal or an expression giving a syntax
;;;                 designator (a keyword or a TEMPLATE-SYNTAX instance, e.g.
;;;                 one carrying Mustache delimiters; return the same object
;;;                 for the same options so the cache hits). Default: the
;;;                 template's header :syntax, else the environment's.
;;;                 Mustache lambdas.
;;;
;;; NEW EXPRESSION FORM
;;;   (:data)       The render data itself, whatever it is (RENDER-TEMPLATE
;;;                 takes any value: a mapping, a string, a number...).
;;;                 Mustache's root context; (:var NAME) still looks NAME up
;;;                 in it (a non-mapping has no names).
;;;
;;; BLOCKS. (:block NAME . BODY) now renders the first definition of NAME
;;; in the override layers of the render, outermost first, else BODY. Each
;;; :include with :blocks adds a layer inside those already active for the
;;; included render (so a caller's overrides win over the ones its callee
;;; passes on: Mustache multi-level parents, Jinja extends). An override
;;; body renders at the block's site: it sees the variables visible there
;;; (as an :include does), not those around its :include; it is a frame,
;;; a loop boundary and may hold (:call-super), which renders the next
;;; definition of the block (the next layer's, finally BODY). Blocks inside
;;; an override body resolve through all layers again.
;;; :extends (header): the template renders as
;;;   (:include EXTENDS :blocks ((NAME . BODY)...)) of every :block in its
;;; body (at any depth); the rest of the body does not render.
;;;
;;; VALIDATION. The profile is asked with kind "op" and the names
;;; "include", "indent", "render-source", "data"; the built-in profiles
;;; permit them. An :untrusted template reaches only the templates its
;;; environment's loader offers; whatever it includes or renders from a
;;; source is validated with the same profile. TEMPLATE-TEXT-ONLY-P counts
;;; :include and :render-source as text.


;;; ===================== 0.4.0 ADDITIONS (normative) =====================
;;;
;;; NEW EXPRESSION SHAPE (template-protocol#17)
;;;   (:var NAME :default EXPR)
;;;                 NAME looked up as (:var NAME): the frames, then the
;;;                 render data. Bound there (any value, :null and an
;;;                 undefined value included): that value, and EXPR is not
;;;                 evaluated. Unbound: EXPR's value, with no undefined
;;;                 handling for NAME in any :undefined mode (no
;;;                 TEMPLATE-UNDEFINED-ERROR under :strict); EXPR itself is
;;;                 evaluated as usual. Same rules in both compile modes.
;;;                 For front ends' hidden variables, e.g. Mustache's
;;;                 context stack (:var " mustache-stack" :default :none).
;;;                 (:var NAME) without :default is unchanged.
;;;
;;; VALIDATION. :default is the only key, given once, with an expression
;;; (validated as any other); anything else is TEMPLATE-SYNTAX-ERROR. The
;;; profile is asked "var" as before, plus whatever EXPR holds.


;;; VALUE OUTPUT (template-protocol#18)
;;;   (TEMPLATE-VALUE-STRING SYNTAX VALUE) → string, a generic function.
;;;   SYNTAX is the rendering template's syntax object: its header :syntax
;;;   through FIND-SYNTAX, NIL for IR without one (raw IR, DEFTEMPLATE) or
;;;   an unregistered keyword. Default method: (TEMPLATE-STRING VALUE).
;;;   The value of a (:value …), and of a :value part of an attribute, is
;;;   written through it (TEMPLATE-WRITE-STRING, which the text emitter and
;;;   its inline code use; *TEMPLATE-VALUE-SYNTAX* holds the syntax object
;;;   during a render), in both compile modes. An :include or
;;;   :render-source renders with its own template's syntax; a block
;;;   override body with the syntax of the template that wrote it. Emitters
;;;   that stringify values themselves call TEMPLATE-WRITE-STRING or
;;;   TEMPLATE-VALUE-STRING. :output-size counts the written string.
;;;   Front ends specialise SYNTAX on their class (Mustache: true / false).


;;; ===================== 0.5.0 ADDITIONS (normative) =====================
;;;
;;; Macros as values, imported templates (modules), callees that are
;;; expressions, an :extends that is an expression (template-protocol#20).
;;; Jinja import, from ... import, with context, {% set m = macro %},
;;; {% extends expr %}.
;;;
;;; NEW EXPRESSION FORMS
;;;   (:import NAME &key with-context)
;;;                 A module: the template NAME (evaluated as :include's: a
;;;                 string, or a sequence, the first the loader has),
;;;                 compiled in the render's environment and validated with
;;;                 its profile, its body run once into a capture emitter of
;;;                 the active emitter (nothing reaches the importer's
;;;                 output). Value: a TEMPLATE-MODULE. WITH-CONTEXT T: the
;;;                 body and its macros see the variables visible at the
;;;                 :import (values then), then the render data, as an
;;;                 :include does; NIL (default): neither. :include-depth
;;;                 counts nested imports. Missing: TEMPLATE-NOT-FOUND,
;;;                 USE-VALUE a source, CONTINUE the value is undefined.
;;;   (:macro NAME)
;;;                 The macro NAME of this template's :macros header as a
;;;                 TEMPLATE-MACRO. It closes over the top-level frame, as
;;;                 (:call NAME ...) does. Unknown NAME:
;;;                 TEMPLATE-RENDER-ERROR when evaluated.
;;;
;;; CALLEE EXPRESSIONS
;;;   (:call NAME (ARG...) ...), (:call-expr NAME (ARG...) ...): NAME is a
;;;   string (unchanged: a macro of this template or "caller") or an
;;;   expression form, evaluated at render time. Its value must be a
;;;   TEMPLATE-MACRO; the call then works as a static one (arguments,
;;;   defaults, :caller / :caller-params, active or captured output,
;;;   :recursion counted). Any other value, undefined included:
;;;   TEMPLATE-RENDER-ERROR, USE-VALUE a value in its place, CONTINUE
;;;   nothing (:call) or undefined (:call-expr). :call-expr evaluates its
;;;   callee only when the form is evaluated.
;;;
;;; MODULES. TEMPLATE-STRING of a module is its body's captured output.
;;; TEMPLATE-GET on it gives its exports: the names :set in its body's
;;; top-level frame (values at the end of the body) and every header macro
;;; (as TEMPLATE-MACRO values). Names starting with _ are private. A
;;; missing name reads as for any mapping. A module's macros close over the
;;; module's top-level frame and view; errors inside them name the
;;; imported template; a caller body passed to one sees its call site.
;;;
;;; :EXTENDS EXPRESSION. The header :extends is a string or an expression
;;; form, evaluated at render time against the render data (top-level :set
;;; names are not visible). The template renders as
;;; (:include EXTENDS :blocks ...) as before.
;;;
;;; DATA MODEL. TEMPLATE-MACRO (reader TEMPLATE-MACRO-NAME) and
;;; TEMPLATE-MODULE are exported classes, truthy heap values (:set, macro
;;; arguments and loop variables carry them). Only TEMPLATE-MACRO values
;;; are callable from templates.
;;;
;;; VALIDATION. (:import ...) takes one name expression and only
;;; :with-context (T or NIL). (:macro ...) takes one string. A callee is a
;;; string or an expression form; :extends likewise; anything else is
;;; TEMPLATE-SYNTAX-ERROR. The profile is asked kind "op" with "import"
;;; and "macro"; callee and :extends expressions are checked as any
;;; expression. The built-in profiles permit both. TEMPLATE-TEXT-ONLY-P
;;; counts imports (inside :value) and callee calls as text.


;;; ===================== 0.6.0 ADDITIONS (normative) =====================
;;;
;;; Block and include options a front end selects, modules
;;; (template-protocol#21-#24, #26). Defaults keep 0.5.0's behaviour; the
;;; Jinja front end selects Jinja 3.1's (reference outputs in
;;; tests/block-scope-test.lisp).
;;;
;;; :INCLUDE OPTIONS
;;;   (:include NAME &key ignore-missing blocks with-context inherit-blocks)
;;;   :inherit-blocks  T (default): the included render sees the active
;;;                 override layers, then its :blocks (Mustache partials).
;;;                 NIL: only its :blocks (Jinja include: an included
;;;                 template's blocks are its own, #21).
;;;   :with-context  T (default): SCOPE as in 0.3.0. NIL: the included
;;;                 template sees no variables and no render data, only
;;;                 the environment's globals, and no override layers
;;;                 (Jinja include ... without context, #24); it renders
;;;                 in a child context (limits and counters shared with
;;;                 the render). It takes no :blocks.
;;;   Both T or NIL; anything else is TEMPLATE-SYNTAX-ERROR.
;;;   Macros: an include sees no macro of the includer. A front end passes
;;;   them as values, (:let (("m" (:macro "m"))) (:include ...)): Jinja
;;;   with context passes the includer's top-level macros.
;;;
;;; UNSCOPED BLOCKS (#22)
;;;   (:block NAME [:scoped T-OR-NIL] . BODY). :scoped T (default): as
;;;   before, BODY sees the variables at the block's site. :scoped NIL:
;;;   BODY sees only the template's top-level frame (the names :set there,
;;;   values when the block renders) and what the template sees beyond it
;;;   (an :include's view, the render data); not loop targets, :let
;;;   bindings, :set names of inner frames or macro parameters around it.
;;;   Override bodies render at the site with that same view. An unscoped
;;;   body is a loop and recursion boundary ((:break), (:continue),
;;;   (:recurse ...) of an outer :for are syntax errors inside it) and has
;;;   no caller. Jinja {% block %} (unscoped) and {% block scoped %}.
;;;
;;; BLOCK REFERENCES (#23)
;;;   (:block-ref NAME)  NAME a string. Renders block NAME's active
;;;                 definition as a (:block NAME) would: the override
;;;                 layers outermost first, ending with the own body of
;;;                 the template being rendered (the innermost template
;;;                 without :extends whose render is in progress, so the
;;;                 root of an extends chain). It sees the template's top
;;;                 level, as an unscoped block (Jinja self.NAME(), which
;;;                 never sees locals). A scoped own body whose BODY holds
;;;                 (:break), (:continue) or (:recurse ...) is not
;;;                 referenced (only overrides are). No definition at all:
;;;                 TEMPLATE-RENDER-ERROR, CONTINUE renders nothing.
;;;   (:call-super) with no next definition (in a block's own body, or the
;;;   last override of a block with none): TEMPLATE-RENDER-ERROR, CONTINUE
;;;   renders nothing (Jinja: no parent block). 0.5.0 rendered nothing.
;;;
;;; LIMITS (#21, #26). An environment with the :untrusted profile whose
;;; limits (and RENDER-TEMPLATE :LIMITS) do not name :include-depth gets
;;; :include-depth 64. Child contexts (imports, includes without context)
;;; count against the render's limits, and a limit lifted with CONTINUE
;;; inside one stays lifted for the whole render.
;;;
;;; MODULES (#26)
;;;   (:value M) of a TEMPLATE-MODULE writes M's captured output, the
;;;   capture result of the active emitter's capture emitter (a safe value
;;;   for an escaping emitter, so it is not escaped again).
;;;   Cache: in an environment with CACHE true, a module imported without
;;;   context is kept by (TEMPLATE capture-emitter-class). TEMPLATE comes
;;;   from COMPILE-TEMPLATE's cache (loader, name, syntax, profile, emitter
;;;   class, source), so the brief's key holds: a new source is a new
;;;   module. Its body runs once per environment; later imports get the
;;;   same module (Jinja caches imports without context). Its macros count
;;;   against the limits of the render that calls them. With context, or
;;;   CACHE NIL: a new module per import. A cached module is shared: do not
;;;   render the same environment from several threads at once.
;;;
;;; CALLEES (#27). A callee value that is undefined (a missing name or
;;; export): TEMPLATE-UNDEFINED-ERROR with its name as the variable, in
;;; every :undefined mode (Jinja: calling an undefined raises). Any other
;;; non-macro: TEMPLATE-RENDER-ERROR whose message is "Not a macro: ...".
;;; Restarts as before (USE-VALUE a value, CONTINUE nothing / undefined).
;;;
;;; DATA MODEL (#28). TEMPLATE-MODULE-NAME (exported): the imported
;;; template's name.
;;;
;;; VALIDATION. The profile is asked kind "op" with "block-ref"; the
;;; built-in profiles permit it. :block takes only :scoped, once.


;;; ===================== 0.7.0 ADDITIONS (normative) =====================
;;;
;;; Name lookup a front end selects (template-protocol#30-#32). Defaults
;;; keep 0.6.0's behaviour except (:call-super) below; Jinja 3.1 reference
;;; outputs in tests/name-lookup-test.lisp.
;;;
;;; HIDDEN NAMES (#30)
;;;   (:include NAME ... :hide (NAME...)), (:import NAME :with-context T
;;;   :hide (NAME...)): the included template (the module) does not see the
;;;   bindings of these names in the frames visible at the op (any frame:
;;;   loop targets and "loop", :let, :set, macro parameters, the view of an
;;;   enclosing include). It looks them up in the render data, so an
;;;   unbound one is undefined as usual (TEMPLATE-UNDEFINED-ERROR under
;;;   :strict). Other names are unchanged. Jinja: an include or import with
;;;   context never receives the "loop" of an enclosing for (front end:
;;;   :hide ("loop") inside a :for). Jinja still passes a "loop" :set at the
;;;   template's top level; :hide does not (the render data only).
;;;   VALIDATION: a list of strings, given once, only with context
;;;   (:with-context NIL, or an :import without :with-context T, with
;;;   :hide is TEMPLATE-SYNTAX-ERROR).
;;;
;;; CALLED NAMES (#31)
;;;   (:call-name NAME (ARG...))  NAME a string; ARG as for :call-expr (an
;;;                 expression or (:kw "name" EXPR)). NAME bound as a
;;;                 variable ((:var NAME): frames, then render data): its
;;;                 value is called as a :call-expr callee (a TEMPLATE-MACRO:
;;;                 its captured output; anything else: CALLEES of 0.6.0,
;;;                 TEMPLATE-RENDER-ERROR "Not a macro: ..." or, undefined,
;;;                 TEMPLATE-UNDEFINED-ERROR). Unbound: the global NAME of the
;;;                 render's environment, called as (:global NAME ARG...).
;;;                 Neither: TEMPLATE-UNDEFINED-ERROR naming NAME in every
;;;                 :undefined mode (USE-VALUE a value, CONTINUE undefined).
;;;                 Jinja name lookup for a call: the context, then the
;;;                 globals ({{ m() }} in an included template reaches a
;;;                 macro the includer passes as a variable).
;;;   VALIDATION: the profile is asked kind "op" with "call-name". When NAME
;;;   is a global registered in the environment, it is also checked as
;;;   (:global NAME ...) (refused: TEMPLATE-FORBIDDEN-ERROR, kind :global).
;;;   An unregistered NAME is only a variable and needs no permission, so
;;;   :untrusted accepts it. The built-in profiles permit "call-name".
;;;
;;; NO PARENT BLOCK (#32)
;;;   (:call-super) with no next definition (a block's own body in a root
;;;   template, the own body of a parent's block reached from a child, the
;;;   last override of a block with no own body) signals
;;;   TEMPLATE-UNDEFINED-ERROR (0.6.0: TEMPLATE-RENDER-ERROR) with the block
;;;   name as TEMPLATE-ERROR-VARIABLE and TEMPLATE-ERROR-MESSAGE "there is
;;;   no parent block called 'b'." (Jinja's UndefinedError), in every
;;;   :undefined mode. USE-VALUE writes a value as (:value ...) would;
;;;   CONTINUE renders nothing.
;;;   TEMPLATE-UNDEFINED-ERROR gains a MESSAGE slot (reader
;;;   TEMPLATE-ERROR-MESSAGE, NIL by default); when set, the report is it.


;;; ===================== 0.8.0 ADDITIONS (normative) =====================
;;;
;;; HIDE SCOPE (#35)
;;;   (:include NAME ... :hide (NAME...) :hide-scope SCOPE), same on
;;;   (:import NAME :with-context T :hide (NAME...) :hide-scope SCOPE).
;;;   SCOPE :all (default, 0.7.0): a hidden name reads the render data.
;;;   :inner: only bindings inside the running template's top-level frame
;;;   are hidden; the lookup goes on at the top-level frame (its :set names,
;;;   then the view the template was given, then the render data). Jinja: a
;;;   top-level {% set loop %} reaches an include inside a for. VALIDATION:
;;;   :all or :inner, once, only with :hide (else TEMPLATE-SYNTAX-ERROR).
;;;
;;; OPERATOR HOOKS (#36)
;;;   (:op "+" A B) calls the GF TEMPLATE-ADD, (:op "~" A B) TEMPLATE-CONCAT
;;;   (expression.lisp), both modes. Default methods: the 0.7.0 behaviour. A
;;;   backend defines them for its own value types (safe-html + string).
;;;
;;; ATTRIBUTE VALUES (#37)
;;;   Each (:attr NAME VALUE) whose VALUE is not a literal string goes
;;;   through the GF EMITTER-ATTRIBUTE-VALUE (emitter tag name parts)
;;;   (emitter.lisp): PARTS (:text . STRING) / (:value . OBJECT) for an
;;;   attribute made of parts, ((:expr . OBJECT)) for one expression; the
;;;   objects are the expression values, untouched. Its value goes in the
;;;   BEGIN-ELEMENT alist. Default method: the 0.7.0 string. LINE-PREFIX-
;;;   EMITTER forwards it to its target.


;;; ===================== 0.9.0 ADDITIONS (normative) =====================
;;;
;;; HIDE SCOPE :loop (#39)
;;;   (:include NAME ... :hide (NAME...) :hide-scope :loop), same on
;;;   (:import NAME :with-context T :hide (NAME...) :hide-scope :loop):
;;;   only the bindings a :for makes (its targets and "loop") inside the
;;;   running template are hidden. The lookup goes on past them: a :let,
;;;   :set or macro parameter around the :for (or inside it) is seen, then
;;;   the view the template was given, then the render data. Jinja: an
;;;   include / import with context never gets a for's own loop, but a
;;;   {% with loop = ... %} around the for is passed. VALIDATION: as 0.8.0,
;;;   SCOPE one of :all, :inner, :loop.
;;;
;;; OPERAND TYPE ERRORS (#40)
;;;   + - * / // % ** and :neg on values of the wrong type signal
;;;   TEMPLATE-RENDER-ERROR whose cause is a TYPE-ERROR reporting by type
;;;   name, as Jinja: "unsupported operand type(s) for +: 'str' and 'int'",
;;;   "bad operand type for unary -: 'str'". Type names: int, float, str,
;;;   bool, NoneType, list, dict, Undefined, else the class name downcased.
;;;   No printed object.


;;; ---- Dynamic state shared by the validator, generated code and the
;;; interpreter: the template name and the nearest enclosing position. ----

(defvar *template-name* nil
  "The name of the template being compiled or rendered (for conditions).")

(defvar *template-position* nil
  "(LINE COLUMN) of the nearest enclosing (:at …), or NIL.")

(defun %signal (type &rest initargs)
  "ERROR of TYPE with INITARGS; :name, :line and :column come from
*TEMPLATE-NAME* and *TEMPLATE-POSITION* unless INITARGS give them."
  (apply #'error type
         (append initargs
                 (list :name *template-name*
                       :line (first *template-position*)
                       :column (second *template-position*)))))

(defun %proper-list-p (x)
  (handler-case (list-length x) (type-error () nil)))

(defparameter +ops+
  '(:text :value :element :attr :if :for :break :continue :let :call :block
    :call-super :raise :set :set-attr :include :indent :render-source :block-ref)
  "Op heads. :attr is an op only inside an :element's attribute list.
:set and :set-attr are 0.2.0; :include, :indent and :render-source 0.3.0;
:block-ref 0.6.0.")

(defparameter +expression-forms+
  '(:var :get :slice :op :neg :not :and :or :cond :filter :test :method :global
    :list :dict :lisp :capture :call-expr :recurse :data :import :macro :call-name)
  "Expression form heads. :capture, :call-expr and :recurse are 0.2.0; :data
0.3.0; :import and :macro 0.5.0; :call-name 0.7.0.")

(defparameter +operators+
  '("+" "-" "*" "/" "//" "%" "**" "~" "==" "!=" "<" "<=" ">" ">=" "in"))

(defun %position-form-p (x)
  (and (consp x) (eq (car x) :at)))

(defun %strip-at (form)
  "(values CORE POSITION) without checking the position."
  (let ((last (car (last form))))
    (if (and (consp form) (cdr form) (%position-form-p last))
        (values (butlast form) (rest last))
        (values form nil))))

(defun %block-parts (args)
  "0.6.0: (values NAME SCOPED BODY) of a validated :block's arguments,
(NAME [:scoped T-OR-NIL] . BODY). SCOPED defaults to T."
  (let ((tail (rest args)) (scoped t))
    (loop while (and (consp tail) (keywordp (car tail)))
          do (when (eq (car tail) :scoped)
               (setf scoped (cadr tail)))
             (setf tail (cddr tail)))
    (values (first args) scoped tail)))

;;; ---- Validator ----

(defstruct (vcx (:copier %copy-vcx))
  (in-for nil) (in-block nil)
  (recursive nil)      ; the innermost :for is :recursive (no macro between)
  (check nil)          ; ask the profile?
  (profile nil)        ; the resolved profile (NIL: unknown designator, refuse)
  (designator nil)     ; the designator as given, for conditions
  (environment nil))   ; whose registries names resolve in (registries.lisp)

(defun %vcx-with (cx &rest changes &key (in-for nil in-for-p) (in-block nil in-block-p)
                                        (recursive nil recursive-p))
  (declare (ignore changes))
  (let ((new (%copy-vcx cx)))
    (when in-for-p (setf (vcx-in-for new) in-for))
    (when in-block-p (setf (vcx-in-block new) in-block))
    (when recursive-p (setf (vcx-recursive new) recursive))
    new))

(defun %refuse (type &rest initargs)
  "Signal TYPE; its USE-VALUE replaces the form under the innermost
%VALIDATING with the restart's value, validated again in its place."
  (restart-case (apply #'%signal type initargs)
    (use-value (new)
      :report "Use another form in its place."
      :interactive (lambda ()
                     (format *query-io* "Replacement IR: ")
                     (force-output *query-io*)
                     (list (read *query-io*)))
      (throw '%replace (list new)))))

(defun %syntax (control &rest args)
  (%refuse 'template-syntax-error :message (apply #'format nil control args)))

(defmacro %validating ((var form) &body body)
  "Run BODY with VAR bound to FORM; a USE-VALUE replacement re-runs BODY with
VAR bound to the replacement."
  (let ((r (gensym "R")))
    `(let ((,var ,form))
       (loop (let ((,r (catch '%replace (return (progn ,@body)))))
               (setf ,var (first ,r)))))))

(defun %split-at (form)
  "(values CORE POSITION). A trailing (:at LINE COLUMN) needs positive integers."
  (multiple-value-bind (core pos) (%strip-at form)
    (when pos
      (unless (and (%proper-list-p pos) (= (length pos) 2)
                   (typep (first pos) '(integer 1)) (typep (second pos) '(integer 1)))
        (%syntax "a position is (:at LINE COLUMN), positive integers: ~S"
                 (car (last form)))))
    (values core pos)))

(defun %rebuild (head args pos)
  (append (list head) args (and pos (list (list* :at pos)))))

(defun %arity (args min max what)
  (let ((n (length args)))
    (unless (and (>= n min) (or (null max) (<= n max)))
      (%syntax "~A: wrong number of arguments (~D): ~S" what n args))))

(defun %need-string (x what)
  (unless (stringp x)
    (%syntax "~A must be a string, got ~S" what x))
  x)

(defun %plist-check (plist keys what)
  (unless (and (%proper-list-p plist) (evenp (length plist)))
    (%syntax "~A: options must be a plist, got ~S" what plist))
  (loop for (k nil) on plist by #'cddr
        unless (member k keys)
          do (%syntax "~A: unknown option ~S" what k)))

(defun %ask (cx kind name form errkind &optional safe)
  "Ask the profile (validate-template's pass only)."
  (when (vcx-check cx)
    (let ((profile (vcx-profile cx)))
      (unless (and profile (template-profile-permits-p profile kind name :safe safe))
        (%refuse 'template-forbidden-error :kind errkind :form form
                                           :profile (vcx-designator cx))))))

(defun %head-name (head)
  (string-downcase (symbol-name head)))

(defvar *template-nesting-limit* 256
  "0.11.0 (#45): the deepest nesting of ops and expression forms the
validator accepts (VALIDATE-IR, VALIDATE-TEMPLATE, COMPILE-TEMPLATE); one
level more is a TEMPLATE-SYNTAX-ERROR naming the limit. Recursive code
(the validator, the code generator, the interpreter, SBCL's compiler)
walks the IR, so this keeps a hostile source from exhausting the control
stack. Front ends with recursive parsers count against the same limit.")

(defvar *nesting-depth* 0
  "The nesting of the op or expression form being validated.")

(defmacro %nested (&body body)
  "Run BODY one nesting level deeper (%CHECK-NESTING checks it)."
  `(let ((*nesting-depth* (1+ *nesting-depth*)))
     ,@body))

(defun %check-nesting ()
  "Past *TEMPLATE-NESTING-LIMIT*: TEMPLATE-SYNTAX-ERROR (USE-VALUE replaces
the form at this level)."
  (when (> *nesting-depth* *template-nesting-limit*)
    (%syntax "nested deeper than ~D levels (*template-nesting-limit*)"
             *template-nesting-limit*)))

(defun %v-ops (ops cx)
  (%validating (ops ops)
    (unless (%proper-list-p ops)
      (%syntax "a body must be a list of ops, got ~S" ops))
    (mapcar (lambda (op) (%v-op op cx)) ops)))

(defun %v-op (op cx)
  (%nested
   (%validating (op op)
     (%check-nesting)
     (unless (and (consp op) (%proper-list-p op) (keywordp (car op)))
       (%syntax "an op must be a list headed by a keyword, got ~S" op))
     (multiple-value-bind (core pos) (%split-at op)
       (let ((*template-position* (or pos *template-position*))
             (head (car core))
             (args (cdr core)))
         (unless (member head +ops+)
           (%refuse 'template-forbidden-error :kind :op :form op
                                              :profile (vcx-designator cx)))
         (%ask cx "op" (%head-name head) op :op)
         (%rebuild head (%v-op-args head args cx) pos))))))

(defun %v-hide (options with-context what)
  "0.7.0: the :hide option of :include / :import: given at most once, a list
of strings, only with context. 0.8.0: :hide-scope :all or :inner, at most
once, only with :hide. 0.9.0: or :loop."
  (let ((n (loop for (k nil) on options by #'cddr count (eq k :hide)))
        (s (loop for (k nil) on options by #'cddr count (eq k :hide-scope))))
    (when (> n 1)
      (%syntax "~A: :hide given more than once" what))
    (when (> s 1)
      (%syntax "~A: :hide-scope given more than once" what))
    (when (and (= s 1) (/= n 1))
      (%syntax "~A :hide-scope needs :hide" what))
    (when (= s 1)
      (unless (member (getf options :hide-scope) '(:all :inner :loop))
        (%syntax "~A :hide-scope must be :ALL, :INNER or :LOOP, got ~S" what
                 (getf options :hide-scope))))
    (when (= n 1)
      (let ((names (getf options :hide)))
        (unless (and (%proper-list-p names) (every #'stringp names))
          (%syntax "~A :hide must be a list of strings, got ~S" what names))
        (unless with-context
          (%syntax "~A :hide needs :with-context T" what))))))

(defun %v-op-args (head args cx)
  (ecase head
    (:text (%arity args 1 1 ":text")
     (%need-string (first args) "the text of :text")
     args)
    (:value (%arity args 1 nil ":value")
     (%plist-check (rest args) '(:as) ":value")
     (let ((as (getf (rest args) :as :text)))
       (unless (member as '(:text :attr :raw))
         (%syntax ":value :as must be :text, :attr or :raw, got ~S" as)))
     (cons (%v-expr (first args) cx) (rest args)))
    (:element (%arity args 2 nil ":element")
     (destructuring-bind (tag attrs &rest body) args
       (unless (or (keywordp tag) (stringp tag))
         (%syntax ":element tag must be a keyword or a string, got ~S" tag))
       (list* tag (%v-attrs attrs cx) (%v-ops body cx))))
    (:attr (%syntax ":attr is allowed only in an :element's attribute list"))
    (:if (%arity args 2 3 ":if")
     (list* (%v-expr (first args) cx)
            (mapcar (lambda (branch) (%v-ops branch cx)) (rest args))))
    (:for (%arity args 2 nil ":for")
     (destructuring-bind (spec body &rest options) args
       (%plist-check options '(:else) ":for")
       (unless (and (%proper-list-p spec) (>= (length spec) 2))
         (%syntax ":for needs (TARGETS ITER &key filter recursive), got ~S" spec))
       (destructuring-bind (targets iter &rest spec-options) spec
         (%plist-check spec-options '(:filter :recursive) ":for")
         (unless (member (getf spec-options :recursive) '(t nil))
           (%syntax ":for :recursive must be T or NIL, got ~S" (getf spec-options :recursive)))
         (unless (or (stringp targets)
                     (and (consp targets) (%proper-list-p targets)
                          (every #'stringp targets)))
           (%syntax ":for targets must be a string or a list of strings, got ~S" targets))
         (let ((new-spec (list* targets (%v-expr iter cx)
                                (loop for (k v) on spec-options by #'cddr
                                      collect k
                                      collect (if (eq k :filter) (%v-expr v cx) v))))
               (recursive (getf spec-options :recursive)))
           (list* new-spec
                  (%v-ops body (%vcx-with cx :in-for t :recursive recursive))
                  (loop for (k v) on options by #'cddr
                        collect k
                        collect (%v-ops v (%vcx-with cx :recursive recursive))))))))
    ((:break :continue) (%arity args 0 0 (%head-name head))
     (unless (vcx-in-for cx)
       (%syntax "(~S) is allowed only inside a :for body" head))
     args)
    (:let (%arity args 1 nil ":let")
     (destructuring-bind (bindings &rest body) args
       (unless (%proper-list-p bindings)
         (%syntax ":let bindings must be a list, got ~S" bindings))
       (cons (mapcar (lambda (b)
                       (unless (and (consp b) (%proper-list-p b) (= (length b) 2)
                                    (stringp (first b)))
                         (%syntax "a :let binding is (NAME EXPR), NAME a string, got ~S" b))
                       (list (first b) (%v-expr (second b) cx)))
                     bindings)
             (%v-ops body cx))))
    (:call (%v-call ":call" args cx))
    (:block (%arity args 1 nil ":block")
            (%need-string (first args) "a :block name")
            (let ((tail (rest args)) (options '()))
              ;; 0.6.0: (:block NAME [:scoped T-OR-NIL] . BODY)
              (loop while (and (consp tail) (keywordp (car tail)))
                    do (unless (eq (car tail) :scoped)
                         (%syntax ":block: unknown option ~S" (car tail)))
                       (unless (consp (cdr tail))
                         (%syntax ":block: ~S needs a value" (car tail)))
                       (unless (member (cadr tail) '(t nil))
                         (%syntax ":block :scoped must be T or NIL, got ~S" (cadr tail)))
                       (when options
                         (%syntax ":block: :scoped given twice"))
                       (setf options (list :scoped (cadr tail))
                             tail (cddr tail)))
              (let ((scoped (getf options :scoped t)))
                (list* (first args)
                       (append options
                               (%v-ops tail (if scoped
                                                (%vcx-with cx :in-block t)
                                                ;; unscoped: a loop and recursion boundary
                                                (%vcx-with cx :in-block t :in-for nil :recursive nil))))))))
    (:call-super (%arity args 0 0 ":call-super")
     (unless (vcx-in-block cx)
       (%syntax "(:call-super) is allowed only inside a :block"))
     args)
    (:block-ref (%arity args 1 1 ":block-ref")
                (%need-string (first args) "a :block-ref name")
                args)
    (:raise (%arity args 1 1 ":raise")
     (list (%v-expr (first args) cx)))
    ;; 0.2.0 (file header, NEW OPS)
    (:set (%arity args 2 2 ":set")
     (list (%need-string (first args) "a :set name")
           (%v-expr (second args) cx)))
    (:set-attr (%arity args 3 3 ":set-attr")
     (list (%v-expr (first args) cx)
           (%need-string (second args) "a :set-attr attribute name")
           (%v-expr (third args) cx)))
    (:include (%arity args 1 nil ":include")
              (destructuring-bind (name &rest options) args
                (%plist-check options '(:ignore-missing :blocks :with-context :inherit-blocks :hide :hide-scope)
                              ":include")
                (dolist (key '(:ignore-missing :with-context :inherit-blocks))
                  (unless (member (getf options key) '(t nil))
                    (%syntax ":include ~S must be T or NIL, got ~S" key (getf options key))))
                (when (and (not (getf options :with-context t)) (getf options :blocks))
                  (%syntax ":include :with-context NIL takes no :blocks"))
                (%v-hide options (getf options :with-context t) ":include")
                (list* (%v-expr name cx)
                       (loop for (k v) on options by #'cddr
                             collect k
                             collect (ecase k
                                       ((:ignore-missing :with-context :inherit-blocks :hide :hide-scope) v)
                                       (:blocks (%v-overrides v cx)))))))
    (:indent (%arity args 1 nil ":indent")
             (cons (%v-expr (first args) cx) (%v-ops (rest args) cx)))
    (:render-source (%arity args 1 nil ":render-source")
                    (destructuring-bind (source &rest options) args
                      (%plist-check options '(:syntax) ":render-source")
                      (list* (%v-expr source cx)
                             (loop for (k v) on options by #'cddr
                                   collect k
                                   collect (if (or (null v)
                                                   (and (keywordp v) (not (member v '(:true :false :none)))))
                                               v
                                               (%v-expr v cx))))))))

(defun %v-overrides (blocks cx)
  "0.3.0: the :blocks of an :include, ((NAME . OPS)...). Each body is a block
body (:call-super allowed) and a loop and recursion boundary."
  (unless (%proper-list-p blocks)
    (%syntax ":include :blocks must be a list, got ~S" blocks))
  (mapcar (lambda (b)
            (unless (and (consp b) (stringp (car b)) (%proper-list-p (cdr b)))
              (%syntax "a block override is (NAME . OPS), NAME a string, got ~S" b))
            (cons (car b)
                  (%v-ops (cdr b) (%vcx-with cx :in-for nil :recursive nil :in-block t))))
          blocks))

(defun %v-call (what args cx)
  "The arguments of :call and :call-expr: NAME (ARG...) &key caller
caller-params. :caller-params only together with :caller."
  (%arity args 2 nil what)
  (destructuring-bind (name call-args &rest options) args
    (setf name (cond ((stringp name) name) ; 0.5.0: or a callee expression
                     ((consp name) (%v-expr name cx))
                     (t (%syntax "a ~A name must be a string or an expression form, got ~S"
                                 what name))))
    (%plist-check options '(:caller :caller-params) what)
    (when (and (loop for (k nil) on options by #'cddr thereis (eq k :caller-params))
               (not (loop for (k nil) on options by #'cddr thereis (eq k :caller))))
      (%syntax "~A: :caller-params needs a :caller" what))
    (unless (%proper-list-p call-args)
      (%syntax "~A arguments must be a list, got ~S" what call-args))
    (list* name (%v-call-args call-args cx)
           (loop for (k v) on options by #'cddr
                 collect k
                 collect (ecase k
                           (:caller (%v-ops v (%vcx-with cx :in-for nil))) ; 0.2.2: a boundary
                           (:caller-params (%v-params v ":caller-params" cx)))))))

(defun %v-attrs (attrs cx)
  (%validating (attrs attrs)
    (unless (%proper-list-p attrs)
      (%syntax "an :element attribute list must be a list, got ~S" attrs))
    (mapcar (lambda (a) (%v-attr a cx)) attrs)))

(defun %v-attr (attr cx)
  (%validating (attr attr)
    (unless (and (consp attr) (%proper-list-p attr) (keywordp (car attr)))
      (%syntax "an attribute is an :attr or :if op, got ~S" attr))
    (multiple-value-bind (core pos) (%split-at attr)
      (let ((*template-position* (or pos *template-position*))
            (head (car core))
            (args (cdr core)))
        (unless (member head '(:attr :if))
          (%refuse 'template-forbidden-error :kind :op :form attr
                                             :profile (vcx-designator cx)))
        (%ask cx "op" (%head-name head) attr :op)
        (%rebuild head
                  (ecase head
                    (:attr (%arity args 2 2 ":attr")
                     (destructuring-bind (name value) args
                       (unless (or (keywordp name) (stringp name))
                         (%syntax ":attr name must be a keyword or a string, got ~S" name))
                       (list name (%v-attr-value value cx))))
                    (:if (%arity args 2 3 ":if (attributes)")
                     (list* (%v-expr (first args) cx)
                            (mapcar (lambda (branch) (%v-attrs branch cx)) (rest args)))))
                  pos)))))

(defun %attr-parts-p (value)
  "Is VALUE (an :attr value) a list of :text / :value parts?"
  (or (null value) (and (consp value) (consp (first value)))))

(defun %v-attr-value (value cx)
  (if (%attr-parts-p value)
      (%validating (value value)
        (unless (%proper-list-p value)
          (%syntax "attribute parts must be a list, got ~S" value))
        (mapcar (lambda (part)
                  (unless (and (consp part) (member (car part) '(:text :value)))
                    (%syntax "an attribute part is a :text or :value op, got ~S" part))
                  (%v-op part cx))
                value))
      (%v-expr value cx)))

(defun %v-call-args (args cx)
  (mapcar (lambda (a)
            (if (and (consp a) (eq (car a) :kw))
                (%validating (a a)
                  (unless (and (%proper-list-p a) (= (length a) 3) (stringp (second a)))
                    (%syntax "a keyword argument is (:kw NAME EXPR), NAME a string, got ~S" a))
                  (list :kw (second a) (%v-expr (third a) cx)))
                (%v-expr a cx)))
          args))

(defun %v-expr (x cx)
  (%nested
   (%validating (x x)
     (%check-nesting)
     (cond ((or (stringp x) (realp x) (member x '(:true :false :none)))
            x)
           ((not (and (consp x) (%proper-list-p x) (keywordp (car x))))
            (%syntax "not an expression: ~S" x))
           (t
            (multiple-value-bind (core pos) (%split-at x)
              (let ((*template-position* (or pos *template-position*))
                    (head (car core))
                    (args (cdr core)))
                (cond ((eq head :kw)
                       (%syntax "(:kw …) is allowed only as a call argument: ~S" x))
                      ((not (member head +expression-forms+))
                       (%refuse 'template-forbidden-error :kind :op :form x
                                                          :profile (vcx-designator cx))))
                (%ask cx "op" (%head-name head) x :op)
                (%rebuild head (%v-expr-args head args x cx) pos))))))))

(defun %v-entry (cx kind errkind name form)
  "Check that the registry NAME exists, then ask the profile."
  (multiple-value-bind (fn safe)
      (ecase errkind
        (:filter (find-template-filter name (vcx-environment cx)))
        (:test (find-template-test name (vcx-environment cx)))
        (:global (find-template-global name (vcx-environment cx)))
        (:method (find-template-method :any name (vcx-environment cx))))
    (unless fn
      (%refuse 'template-forbidden-error :kind errkind :form form
                                         :profile (vcx-designator cx)))
    (%ask cx kind name form errkind safe)))

(defun %v-expr-args (head args form cx)
  (flet ((exprs (list) (mapcar (lambda (e) (%v-expr e cx)) list)))
    (ecase head
      (:var (unless (or (= (length args) 1)
                        (and (= (length args) 3) (eq (second args) :default)))
              (%syntax ":var takes NAME or NAME :default EXPR, got ~S" args))
            (%need-string (first args) "a :var name")
            (if (rest args)
                (let ((default (%v-expr (third args) cx)))
                  (if (eq default (third args))
                      args
                      (list (first args) :default default)))
                args))
      (:get (%arity args 2 2 ":get") (exprs args))
      (:slice (%arity args 4 4 ":slice") (exprs args))
      (:op (%arity args 3 3 ":op")
       (unless (and (stringp (first args))
                    (member (first args) +operators+ :test #'string=))
         (%syntax "unknown operator ~S" (first args)))
       (cons (first args) (exprs (rest args))))
      ((:neg :not) (%arity args 1 1 (%head-name head)) (exprs args))
      ((:and :or :list) (exprs args))
      (:cond (%arity args 3 3 ":cond") (exprs args))
      (:dict (mapcar (lambda (pair)
                       (unless (and (consp pair) (%proper-list-p pair) (= (length pair) 2))
                         (%syntax "a :dict entry is (KEY VALUE), got ~S" pair))
                       (exprs pair))
                     args))
      ((:filter :test)
       (%arity args 2 nil (%head-name head))
       (%need-string (first args) (format nil "a ~(~A~) name" head))
       (%v-entry cx (%head-name head) head (first args) form)
       (list* (first args) (%v-expr (second args) cx) (%v-call-args (cddr args) cx)))
      (:global
       (%arity args 1 nil ":global")
       (%need-string (first args) "a :global name")
       (%v-entry cx "global" :global (first args) form)
       (cons (first args) (%v-call-args (rest args) cx)))
      (:method
       (%arity args 2 nil ":method")
       (%need-string (second args) "a :method name")
       (%v-entry cx "method" :method (second args) form)
       (list* (%v-expr (first args) cx) (second args) (%v-call-args (cddr args) cx)))
      (:lisp (%arity args 1 1 ":lisp") args)
      ;; 0.2.0 (file header, NEW EXPRESSION FORMS)
      ;; 0.2.2: (:break) / (:continue) may leave a capture (no :in-for change).
      (:capture (%v-ops args cx))
      (:call-expr (%v-call ":call-expr" args cx))
      (:recurse (%arity args 1 1 ":recurse")
       (unless (vcx-recursive cx)
         (%syntax "(:recurse …) is allowed only inside a :recursive :for (no macro between)"))
       (exprs args))
      (:data (%arity args 0 0 ":data") args)
      ;; 0.5.0 (file header, 0.5.0 ADDITIONS)
      (:import (unless (member (length args) '(1 3 5 7))
                 (%syntax ":import takes NAME [:with-context T-OR-NIL] [:hide (NAME...)] [:hide-scope SCOPE], got ~S"
                          args))
               (%plist-check (rest args) '(:with-context :hide :hide-scope) ":import")
               (unless (member (getf (rest args) :with-context) '(t nil))
                 (%syntax ":import :with-context must be T or NIL, got ~S"
                          (getf (rest args) :with-context)))
               (%v-hide (rest args) (getf (rest args) :with-context) ":import")
               (cons (%v-expr (first args) cx) (rest args)))
      (:macro (%arity args 1 1 ":macro")
              (%need-string (first args) "a :macro name")
              args)
      ;; 0.7.0 (file header, 0.7.0 ADDITIONS)
      (:call-name
       (%arity args 2 2 ":call-name")
       (%need-string (first args) "a :call-name name")
       (unless (%proper-list-p (second args))
         (%syntax ":call-name arguments must be a list, got ~S" (second args)))
       (when (find-template-global (first args) (vcx-environment cx))
         (%v-entry cx "global" :global (first args) form))
       (list (first args) (%v-call-args (second args) cx))))))

(defun %v-params (params what cx)
  (unless (%proper-list-p params)
    (%syntax "~A must be a list, got ~S" what params))
  (mapcar (lambda (p)
            (cond ((stringp p) p)
                  ((and (consp p) (%proper-list-p p) (= (length p) 2) (stringp (first p)))
                   (list (first p) (%v-expr (second p) cx)))
                  (t (%syntax "a parameter is NAME or (NAME DEFAULT), NAME a string, got ~S" p))))
          params))

(defun %v-macro (m cx)
  (%validating (m m)
    (unless (and (consp m) (%proper-list-p m) (>= (length m) 2))
      (%syntax "a macro is (NAME (PARAM...) . BODY), got ~S" m))
    (destructuring-bind (name params &rest body) m
      (%need-string name "a macro name")
      (let ((mcx (%vcx-with cx :in-for nil :in-block nil :recursive nil)))
        (list* name (%v-params params "macro parameters" mcx) (%v-ops body mcx))))))

(defun %v-template (ir cx)
  (unless (>= (length ir) 2)
    (%syntax "a template is (:template HEADER . BODY), got ~S" ir))
  (destructuring-bind (header &rest body) (rest ir)
    (%plist-check header '(:params :extends :macros :syntax :source) ":template header")
    (let ((new-header
            (loop for (k v) on header by #'cddr
                  collect k
                  collect (ecase k
                            (:params (%v-params v ":params" cx))
                            (:extends (cond ((stringp v) v) ; 0.5.0: or an expression form
                                            ((consp v) (%v-expr v cx))
                                            (t (%syntax ":extends must be a string or an expression form, got ~S" v))))
                            (:macros
                             (unless (%proper-list-p v)
                               (%syntax ":macros must be a list, got ~S" v))
                             (mapcar (lambda (m) (%v-macro m cx)) v))
                            (:syntax (unless (keywordp v)
                                       (%syntax ":syntax must be a keyword, got ~S" v))
                             v)
                            (:source v)))))
      (list* :template new-header (%v-ops body cx)))))

(defun %validate (ir cx)
  (let ((*template-position* nil)
        (*nesting-depth* 0))
    (%validating (ir ir)
      (cond ((and (consp ir) (eq (car ir) :template) (%proper-list-p ir))
             (%v-template ir cx))
            (t (%v-ops ir cx))))))

(defun validate-ir (ir &key (environment *template-environment*))
  "Check the shape of IR (a :template form or a list of ops), see the file
header. Filter, test, global and method names resolve in ENVIRONMENT's
registries, then the global ones (registries.lisp). Return the IR (with
USE-VALUE replacements). Signals TEMPLATE-SYNTAX-ERROR or
TEMPLATE-FORBIDDEN-ERROR."
  (let ((new (%validate ir (make-vcx :environment environment))))
    (if (equal new ir) ir new)))

(defun validate-template (ir &key (profile :untrusted)
                                 (environment *template-environment*))
  "VALIDATE-IR, then check every op, expression form, filter, test, method
and global of IR against PROFILE (a profile designator, see profiles.lisp).
Registry names and their :safe flags come from ENVIRONMENT's registries,
then the global ones. Return the IR. Signals TEMPLATE-FORBIDDEN-ERROR with
the source position."
  (let* ((shaped (validate-ir ir :environment environment))
         (new (%validate shaped (make-vcx :check t
                                          :profile (find-template-profile profile)
                                          :designator profile
                                          :environment environment))))
    (if (equal new ir) ir new)))

(defun %expression-validate (expression profile environment)
  "Shape and PROFILE check of one expression, names resolved in ENVIRONMENT;
the expression (maybe replaced)."
  (let* ((*template-position* nil)
         (*nesting-depth* 0)
         (shaped (%v-expr expression (make-vcx :environment environment))))
    (%v-expr shaped (make-vcx :check t :profile (find-template-profile profile)
                              :designator profile :environment environment))))

;;; ---- Walking the op tree (no checks; IR already validated or lenient) ----

(defun %map-ops (fn ir)
  "Call FN on every op of IR (a :template form or a list of ops): body,
macros, :if / :for branches, :let / :block / :element bodies, :caller, and
0.2.0 the bodies of :capture forms and the :caller of :call-expr forms
inside expressions; 0.3.0 :indent bodies and the :blocks of :include."
  (labels ((ops (list)
             (when (%proper-list-p list)
               (dolist (op list) (one op))))
           (expr (x)
             ;; Ops nested in expressions; (:lisp …) holds Lisp, not IR.
             (when (and (consp x) (%proper-list-p x))
               (case (car x)
                 (:lisp nil)
                 (:capture (ops (rest (%strip-at x))))
                 (:call-expr
                  (let ((core (%strip-at x)))
                    (expr (second core)) (mapc #'expr (third core))
                    (when (and (%proper-list-p (cdddr core)) (evenp (length (cdddr core))))
                      (ops (getf (cdddr core) :caller)))))
                 (t (mapc #'expr x)))))
           (one (op)
             (when (and (consp op) (keywordp (car op)) (%proper-list-p op))
               (let ((core (%strip-at op)))
                 (funcall fn core)
                 ;; The expression parts (bodies are walked below).
                 (case (car core)
                   (:element (expr (third core)))
                   ((:for :let :indent :include) (expr (second core)))
                   (:if (expr (second core)))
                   (:call (expr (second core)) (expr (third core)))
                   (:block nil)
                   (t (expr (rest core))))
                 (case (car core)
                   (:element (ops (cdddr core)))
                   (:if (ops (third core)) (ops (fourth core)))
                   (:for (ops (third core))
                         (when (%proper-list-p (cdddr core))
                           (ops (getf (cdddr core) :else))))
                   ((:let :block :indent) (ops (cddr core)))
                   (:include
                    (let ((options (cddr core)))
                      (when (and (%proper-list-p options) (evenp (length options))
                                 (%proper-list-p (getf options :blocks)))
                        (dolist (b (getf options :blocks))
                          (when (consp b) (ops (cdr b)))))))
                   (:call (when (%proper-list-p (cdddr core))
                            (ops (getf (cdddr core) :caller)))))))))
    (cond ((and (consp ir) (eq (car ir) :template) (%proper-list-p ir))
           (let ((header (second ir)))
             (when (and (%proper-list-p header) (evenp (length header)))
               (dolist (m (getf header :macros))
                 (when (consp m) (ops (cddr m))))))
           (ops (cddr ir)))
          (t (ops ir)))))

(defun template-text-only-p (ir)
  "True when IR (a :template form or a list of ops) has no :element op
anywhere (body, macros, blocks, :if / :for branches) and at least one :text,
:value, or (0.3.0) :include or :render-source op, or (0.5.0) a :call of a
callee expression: the output of a plain-text front end. Builder emitters
refuse it."
  (let ((element nil) (text nil))
    (%map-ops (lambda (op)
                (case (car op)
                  (:element (setf element t))
                  ((:text :value :include :render-source) (setf text t))
                  (:call (unless (stringp (second op)) (setf text t)))))
              ir)
    (and text (not element))))

(defun %has-element-p (ir)
  (%map-ops (lambda (op) (when (eq (car op) :element) (return-from %has-element-p t)))
            ir)
  nil)
