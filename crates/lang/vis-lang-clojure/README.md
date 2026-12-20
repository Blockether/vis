# vis-lang-clojure

Vis embeds the Clojure tools from `jvm/src`. Install Clojure CLI and a JDK. Run `clojure -M:test` in `jvm` to test the library.

Use the shared language tools to select tests and reload live code.

```python
await lang.run_tests(language="clojure", paths=["test"], keyword="adds")
await lang.repl_start(language="clojure")
await lang.repl_eval(language="clojure", code="(require 'app.service)")
# After editing app.core, reload it before its dependent.
await lang.repl_refresh(language="clojure", namespaces=["app.core", "app.service"])
```

Refresh reloads only the named, already loaded namespaces. List dependencies first.
The session keeps its bindings. Values built from earlier definitions can stay stale.

The gateway runs this worker in the native package jail. No extension install is needed.
