# Babashka runtime package

The package tool reads one JSON request from standard input. It writes one JSON reply to standard output.

- `files` returns the paths to copy into the snapshot. It reads `babashka/bb.edn` from the package root.
- `prepare` reads that file in the snapshot. It resolves dependencies in `cache_dir` and copies the classpath dependencies to `out_dir`. The snapshot stays read-only.

The `prepared.classpath` array keeps classpath order. Each item has a `root` (`snapshot` or `out_dir`) and a relative `path`. Keep these paths relative when you move the snapshot and artifacts. The runtime worker must resolve them at bind time.

The installer copies the artifacts into the snapshot. `classpath.json` is for legacy installs. The extension worker uses `prepared.classpath`.

- `inspect` checks the locator and function names against the validated `vis-extension.json`. It does not run the extension.
- `extension_worker.clj` serves `vis-runtime/1` over the control socket. It loads the extension only at `bind`.
- `extension_sdk.bb` is the `vis.extension` API. To refresh the UI API from the shared contract, run `clojure -M packages/vis-runtime-babashka/generate_ui.clj` from the Vis root.

Run the package tests with `bb --config bb-test.edn test` from this directory. The dependency test uses a local Maven fixture. On a cold cache, Babashka downloads the Clojure tools and standard dependencies.
