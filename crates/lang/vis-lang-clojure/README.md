# vis-lang-clojure

Vis embeds the Clojure tools from `jvm/src`. Install Clojure CLI and a JDK. Run `clojure -M:test` in `jvm` to test the library.

Use the shared language tools to select tests and reload live code.

```python
await clj.run_tests(paths=["test"], keyword="adds")
await clj.repl_start()
await clj.repl_eval(code="(require 'app.service)")
# After editing app.core, reload it before its dependent.
await clj.repl_refresh(namespaces=["app.core", "app.service"])
```

Refresh reloads only the named, already loaded namespaces. List dependencies first.
The session keeps its bindings. Values built from earlier definitions can stay stale.

`run_tests` and `repl_start` install the dependencies when their files changed: `clojure -P`, `lein deps` or `bb prepare`.
A `deps.edn` without a test runner leaves the tests to `lein test`, when there is a `project.clj`.
A project with only `shadow-cljs.edn` has no such step: its npm launcher downloads them. `check` needs no dependencies. Turn the install off with the setting `sync_clojure_dependencies`.

The tools run in the gateway, on a thread of their session. The JVMs run as shells in the session jail. No extension install is needed.
