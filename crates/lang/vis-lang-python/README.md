# vis-lang-python

The Python tools the gateway serves as `py.*`: Ruff format and check, pytest runs,
coverage, affected tests and one managed REPL per project. Hooks keep edited
Python parseable.

`extension()` builds the worker; `declaration()` gives its package declaration.
`src/repl_driver.py` runs inside the project interpreter.

`tests/mcp_repl.py` drives a live REPL through Vis; point `VIS_HOME` at a test install.
