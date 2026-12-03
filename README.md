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

Status: **0.1.0 published (T0). 0.2.0 IR contract** (team-solve): scoped `(:set …)` with lexical scopes, namespaces and `(:set-attr …)`, `(:capture …)`, macro calls as expressions (`(:call-expr …)`), caller parameters, recursive loops (`(:recurse …)`), the `:shallow` undefined mode, and `(:lisp …)` reading template variables through `template-variable`. The rules are in the "0.2.0 ADDITIONS" section of `src/ir.lisp`; the new behaviour is stubbed and its tests fail until it is implemented.

Tests: `cl-repo test --system template-protocol` (or `./check-feature.sh`).

MIT licence.
