# vis-lang-javascript

Use `lang` with `language="javascript"` for JavaScript and TypeScript checks,
formatting, tests and a persistent Node or Bun REPL.

Use `lang.run_tests(language="javascript", paths="one.test.js", keyword="adds")`
to select tests by file and name. Omit both filters for the runner's default
discovery. Check `is_passed` for the verdict.

- `extension()` builds the worker and `declaration()` gives the package declaration.
- Tool docs live in `declaration.json`. The REPL driver is `src/driver.mjs` and `src/driver/`.
- Use Node 22.18+ or Bun 1.4.5+. Run `node tests/driver.mjs node|bun [--nest]`.
