# template-protocol

Templates for [cl-stack](https://github.com/egao1980/cl-stack). Every template, whatever its syntax, becomes one small sexp IR. A front end turns template source into IR. A validator checks the IR against a trust profile (a [policy-protocol](https://github.com/egao1980/policy-protocol) policy). One code generator turns the IR into a Lisp lambda that calls an emitter, and the emitter decides what comes out: a string, escaped markup, octets, html-protocol nodes or other objects.

This repo is the core (nickname `stack-template`): the IR and its validator, the expression language, the emitter protocol and the text emitter, the Lisp-native front end and `deftemplate`, the code generator and interpreter, the context data model (json-protocol's), registries for filters, tests, methods and globals, sandbox limits and conditions. Jinja, Mustache, HTML-aware parsing and markup or node emitters live in `template-backend-<name>` repos.

Brief: cl-stack [`docs/capabilities/template.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/template.md).

```lisp
(stack-template:render-template
 '((:text "<ul>")
   (:for ("x" (:var "xs"))
    ((:text "<li>") (:value (:var "x")) (:text "</li>")))
   (:text "</ul>"))
 (let ((h (make-hash-table :test 'equal)))
   (setf (gethash "xs" h) #(1 2 3))
   h))
;; => "<ul><li>1</li><li>2</li><li>3</li></ul>"
```

| System | |
|--------|--|
| `template-protocol` | package `template-protocol` (`stack-template`) |
| `template-protocol/tests` | the sealed Rove contract (T0, and the 0.2.0 IR) |

Status: **0.1.0 published (T0). 0.2.0 IR contract** (team-solve): scoped `(:set …)` with lexical scopes, namespaces and `(:set-attr …)`, `(:capture …)`, macro calls as expressions (`(:call-expr …)`), caller parameters, recursive loops (`(:recurse …)`), the `:shallow` undefined mode, and `(:lisp …)` reading template variables through `template-variable`. The rules are in the "0.2.0 ADDITIONS" section of `src/ir.lisp`; implemented and published as 0.2.0.

**0.2.1**: per-environment registries. `make-template-environment` takes `:filters`, `:tests`, `:globals` and `:methods` entry lists, and `register-template-*` takes `:environment`. Names resolve in the environment's registry first, then the global one: in validation, in the profile's `:safe` check, in generated code and in the interpreter. A template resolves names in the environment it was compiled in (`src/registries.lisp` header).

**0.3.0**: other templates at render time. Loaders (`make-string-loader`, `make-directory-loader`, `make-system-loader`, any `template-loader-source` method) and `get-template`. New IR: `(:include NAME &key ignore-missing blocks)` (name computed at render time, block overrides, the caller's variables visible), `(:indent PREFIX . BODY)` (a prefix on every output line), `(:render-source SOURCE &key syntax)` (compile and render a source in place), `(:data)` (the render data, which may now be any value). `(:block …)`, `(:call-super)` and the `:extends` header work through the same override layers. `find-syntax-by-extension`. Rules: the "0.3.0 ADDITIONS" section of `src/ir.lisp`.

**0.4.0**: `(:var NAME :default EXPR)`: NAME's value when bound (frames or render data), else EXPR's, with no undefined handling in any `:undefined` mode (#17). `(template-value-string syntax value)`: the output of `(:value …)` goes through this GF with the rendering template's syntax object (NIL for IR without a header `:syntax`); the default is `template-string`, front ends specialise it on their syntax class (#18). Rules: the "0.4.0 ADDITIONS" section of `src/ir.lisp`.

**0.5.0**: macros as values, imports, dynamic `:extends` (#20). `(:import NAME &key with-context)` renders another template once and gives a `template-module`: its header macros and top-level `:set` names as exports (names starting with `_` stay private), its output as its string. `(:macro NAME)` gives a macro of this template as a `template-macro`. `:call` / `:call-expr` take an expression as callee; its value must be a `template-macro`. The header `:extends` may be an expression (a name or a list of names). Rules: the "0.5.0 ADDITIONS" section of `src/ir.lisp`.

**0.6.0**: block and include options a front end selects (Jinja semantics), modules. `(:include NAME :inherit-blocks nil)` starts with no override layers (#21); `:with-context nil` renders it with no variables and no data (#24). `(:block NAME :scoped nil . BODY)` sees the template's top level and the data, not the locals around it (#22). `(:block-ref NAME)` renders the block's active definition through the whole chain (Jinja `self.NAME()`); `(:call-super)` with no next definition and an unknown `:block-ref` signal `template-render-error` (#23). `:untrusted` environments bound `:include-depth` at 64 unless the limits name it. A limit lifted inside a module or include holds for the whole render; `(:value module)` writes the module's capture result (no double escaping); modules imported without context are cached in a caching environment (#26). Rules: the "0.6.0 ADDITIONS" section of `src/ir.lisp`.

**0.7.0**: name lookup a front end selects (Jinja semantics). `(:include NAME :hide ("loop"))` (and `:import … :with-context t :hide …`) keeps those names of the include site from the included template; it reads them from the render data (#30). `(:call-name NAME (ARG...))` calls the variable NAME when bound (a `template-macro`), else the global NAME; neither is `template-undefined-error` (#31). `(:call-super)` with no next definition now signals `template-undefined-error` naming the block, message `there is no parent block called 'b'.` (was `template-render-error`; #32). Rules: the "0.7.0 ADDITIONS" section of `src/ir.lisp`.

**0.8.0**: hooks for backends. `:hide-scope :inner` on an `:include` / `:import` with `:hide` hides only bindings inside the template's top-level frame, so a top-level `:set` of the name still reaches the included template (Jinja; #35). `(:op "+" …)` and `(:op "~" …)` call the GFs `template-add` and `template-concat`; a backend adds methods for its value types (#36). `(emitter-attribute-value emitter tag name parts)` gives an emitter each dynamic attribute value as parts (`(:text . string)`, `(:value . object)`, `(:expr . object)`) before `begin-element`, so it can check or escape by value type (#37). Default methods keep 0.7.0 output. Tests compile without warnings (#34). Rules: the "0.8.0 ADDITIONS" section of `src/ir.lisp`.

**0.10.0**: entry option `:rest-keywords` (`t` or a list of names kept as keywords) on `register-template-*`, `define-template-*` and environment entry lists: the other `(:kw "name" …)` arguments reach the entry as one string-keyed `EQUAL` table, keyword `:rest-keywords`, names as written (Python `**kwargs`, #41). `find-template-*` return the option as a third value. Brief: template.md "Arbitrary keyword arguments (0.10.0)".

**0.9.0**: `:hide-scope :loop` on an `:include` / `:import` with `:hide` hides only the bindings a `:for` makes (its targets and `loop`); a `:let` or `:set` of the name around the loop still reaches the included template, as Jinja passes `{% with loop = 'W' %}{% for %}{% import … with context %}` (#39). Arithmetic on the wrong types (`+ - * / // % **`, unary `-`) is a `template-render-error` reading as Jinja's, `unsupported operand type(s) for +: 'str' and 'int'`, by type name, never a printed object (#40). Rules: the "0.9.0 ADDITIONS" section of `src/ir.lisp`.

**0.11.0**: fixes from the 2026-12-17 review.
- Compile and module caches are cache-protocol LRU stores: safe to share between threads (#44), bounded (`:cache` takes an entry count; `t` is `+default-template-cache-size+`, 1024). `(:render-source …)` results stay in the render's memo (#47). `environment-cache` gives the store.
- IR nested deeper than `*template-nesting-limit*` (256) is a `template-syntax-error`, not a control stack overflow (#45).
- `:untrusted` environments get every limit in `*untrusted-template-limits*` their limits do not name (loops 100000, recursion 64, output and value size 16M, integer digits 4300, include depth 64). An explicit `nil` is still no limit (#46).
- `find-permitted-template-entry`: find a filter, test, global or method and ask the profile; for names resolved at render time. `(:call-name …)` uses it for a global bound after compiling (template-backend-jinja#28).
- `*` and `%` call the GFs `template-multiply` and `template-modulo`; `*` repeats a string or list by an integer on either side (#47).

**0.12.0**:
- `template-items` of a hash table or `template-dict` yields a keyword key (not `:null`) as its downcased name, the string `template-get` finds it by: `{% for k in d %}{{ k == 'name' }}` is true for a key `:name` (#49). Callers that iterated keyword keys now get strings.
- Limit `:total-value-size`: every `:value-size` count of one render (the core's and a front end's own `check-template-limit` calls) adds to it, so many values each under `:value-size` are bounded too. `:untrusted` default 64 million; CONTINUE lifts it as for the other limits (#51).

**0.13.0**: operators dispatch on the syntax (#50). Breaking: every operator generic takes the syntax of the template being rendered first.
- `template-add`, `template-concat`, `template-multiply`, `template-modulo`, `template-equal`, `template-compare`, `template-contains-p`: `(gf syntax a b)`. New: `template-subtract`, `template-divide`, `template-floor-divide`, `template-power` (`- / // **`), `template-negate` (unary `-`).
- A front end owns its value rules on plain data with methods on its syntax class: `(defmethod template-add ((s my-syntax) a b) …)`. A backend value type leaves SYNTAX unspecialised: `(defmethod template-add (s (a my-value) b) …)`. Default methods keep the 0.12.0 rules for every syntax.
- `(current-template-syntax)`: the syntax object of the template being rendered (NIL outside a render), for entries that apply an operator. `evaluate-expression` takes `:syntax` (object or keyword).
- Rules: the "operators dispatch on the syntax" section of `src/expression.lisp`.

Tests: `cl-repo test --system template-protocol` (or `./check-feature.sh`).

MIT licence.
