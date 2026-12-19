# vis-lang-javascript

JavaScript and TypeScript tools for Vis: `js.check`, `js.format`, `js.run_tests` and a
persistent Node or Bun REPL (`js.repl_*`). The gateway runs it as a built-in extension worker.

- `extension()` builds the worker; `declaration()` gives the package declaration.
- Tool docs live in `declaration.json`. The REPL driver is `src/driver.mjs` and `src/driver/`.
- Needs Node 22.18+ or Bun 1.4.5+. Script tests: `node tests/driver.mjs node|bun [--nest]`.
