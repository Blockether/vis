# vis-lang-python

Use `py` for Ruff formatting and checks, pytest,
coverage and a managed REPL per project. Run `py.check()` after edits.

Use `py.run_tests(paths="test_one.py", keyword="adds")`
to select tests by file and name. Omit both filters for pytest discovery.
Check `is_passed` for the verdict.

Tests, checks and `py.repl_start()` first make the environment of the project ready
(`src/environment.rs`). `uv.lock` or `[tool.uv]` takes `uv sync`, Poetry and Pipenv projects take
their own tool, and `[project]` or `requirements.txt` takes `uv pip`, or pip without uv.
An install runs only when a dependency file changed. On a ready project no extra program starts.
`sync_dependencies` turns installs off. The virtualenv of the project always wins. A project
without one uses the system interpreter when that has each requirement, and also when the
install fails. The summary line of a result names the Python that ran, and why.

`.python-version` and `requires-python` choose the Python for a new virtualenv and the system
interpreter (`src/version.rs`). It can come from `PATH`, pyenv, mise or asdf. A virtualenv whose
Python does not fit `requires-python` stays: Vis installs nothing into it and says so.

After editing a loaded module, call
`py.repl_refresh(modules="sample")`. Pass a list in
dependency order to reload several modules. REPL globals survive a refresh.
Existing imports and instances can still refer to old code.

`extension()` builds the worker and `declaration()` gives its package declaration.
`src/repl_driver.py` runs inside the project interpreter.

`tests/mcp_repl.py` drives a live REPL through Vis. Point `VIS_HOME` at a test install.
