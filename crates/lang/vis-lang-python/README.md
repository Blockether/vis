# vis-lang-python

Use `py` for Ruff formatting and checks, pytest,
coverage and a managed REPL per project. Run `py.check()` after edits.

Use `py.run_tests(paths="test_one.py", keyword="adds")`
to select tests by file and name. Omit both filters for pytest discovery.
Check `is_passed` for the verdict.

After editing a loaded module, call
`py.repl_refresh(modules="sample")`. Pass a list in
dependency order to reload several modules. REPL globals survive a refresh.
Existing imports and instances can still refer to old code.

`extension()` builds the worker and `declaration()` gives its package declaration.
`src/repl_driver.py` runs inside the project interpreter.

`tests/mcp_repl.py` drives a live REPL through Vis. Point `VIS_HOME` at a test install.
