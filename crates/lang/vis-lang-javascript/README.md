# vis-lang-javascript

Use `js` for JavaScript and TypeScript checks,
formatting, tests and a persistent Node or Bun REPL.

Use `js.run_tests(paths="one.test.js", keyword="adds")`
to select tests by file and name. Omit both filters for the runner's default
discovery. Check `is_passed` for the verdict.

Add `coverage=True` to measure lines and branches. Each runner writes lcov, and `vis_lang::coverage`
reads it. Bun gives no branches. Vitest needs `@vitest/coverage-v8` in the project. A limit for
coverage in the settings of Jest or Vitest does not fail the run.

- Each tool that needs the packages installs them first with npm, pnpm, Yarn or Bun, but only
  when a dependency file changed. The code is in `src/deps.rs` and `src/pnp.rs`. Test the real
  managers with `cargo test -p vis-lang-javascript --test prepare -- --ignored`.
- `extension()` builds the worker and `declaration()` gives the package declaration.
- Tool docs live in `declaration.json`. The REPL driver is `src/driver.mjs` and `src/driver/`.
- Use Node 22.18+ or Bun 1.4.5+. Run `node tests/driver.mjs node|bun [--nest]`.
