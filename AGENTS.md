# Vis guidance

Only decisions that the code cannot show. Contracts live in namespaces, invariants in tests.

## Invariants
- `apps/vis-tui/` is a separate project: gateway over HTTP, never the engine.
- `packages/vis-contract/` schemas own shared wire keys, vocabulary and bounds. No paired catalogs.
- Owners: `extension/core.clj` tool descriptions, params and wire keys; `config/` merged configuration;
  `resources/vis-docs/site.json` doc titles and navigation.
- `sandbox/` is host policy, `python/` host execution.
  The runtime repository also owns its host shims and SDK.
- `runtimes.lock` pins the bundled runtime packages. Runtime code lives in its own repository (for example, `~/vis-python-runtime`).
- `display-pack.lock` pins the syntax colors of the JVM clients. Grammars live in their own repository
  (`~/vis-display-pack`), never in Vis.
- A `vis.ui` builder has one path `vis.ui.<domain>[.<part>]`, one lowercase word per part, no alias
  (`test_ui_names.py`).
- Gateway output -> `wire/->wire` and `wire/json-str`. A bad encoding can break event replay.
- Gateway request -> `gateway-client/request!` (`com.blockether.vis.internal.gateway.client`): it starts the daemon and
  adds authentication. No hand-built curl authentication.
- The Companion relay has no device-token store and accepts no OAuth callbacks.
- GraalVM CE from `.graalvm-version` through `bin/require-graalvm`. Never Oracle GraalVM.
- `apps/vis-docs/` is the public Extension Center, never a `doc()` page.
- The gateway (`src/com/blockether/vis/internal/`) and `packages/vis-contract/` are runtime-neutral. Knowledge of
  one runtime (including Python) lives in that runtime: dependency and classpath rules, entry files,
  handler binding, language rules, prompt text. A runtime id is an open string. The gateway does not interpret
  data under it. No runtime depends on another.
- Runtime debt can only go down across repository paths and text, except in `runtimes.lock`,
  the default runtime ID in `resources/META-INF/vis/distribution.json`, `audit/README.md`,
  `CHANGELOG.md` and the two guard baselines (`runtime_neutral_test.clj`).

## Decide
- Request changes files -> verify, commit only its changes, push to `main`. Analysis-only, preview or
  local-only -> no commit. Release or deploy -> only on request.
- Touch a sibling repository -> finish it there too and update its pin in `deps.edn` or `runtimes.lock`.
- Change `packages/vis-contract/` -> change engine, TUI, Companion and SDK with it.
- Value that another program reads -> test it against a `packages/vis-contract/` schema or fixture.
- Defect a person or a program would see -> test that fails without the fix. Constants, prose, styles,
  markup, snapshots, delegation -> no test. Tests -> `lazytest.core`, `set-ns-context!`/`around-each`;
  the runner ignores `clojure.test`.
- Delete a test that names an issue, report or fixture -> `Drops-Test:` trailer. Before each push ->
  `bin/check-test-drops` prints it.
- Add a host shim -> `apropos-resource-test/regenerate!`.
- Change `resources/vis-docs/` or the README -> read the `vis-docs` skill first.
- Show or review an Activity or view design -> use engine fixtures and the production renderers.
  Never use a hand-made HTML mock or hand-made story data. The engine writes the fixture from real
  results (`shell-gallery-test/regenerate!` is the model). Companion shows it in a Storybook story,
  the TUI in a `cap/shot!` PNG. Attach the pictures from both clients in each theme that you changed.
- Companion control -> `apps/vis-companion/src/components/ui.tsx`.
- Tracked text (prompts, docs, commits) -> Simplified English, ASD-STE100. Chat -> exempt.
- Commit -> human identity, `type(scope): summary` under 72 characters, trailer `Vis-Session: <bare-uuid>`.
  Not every change needs an issue. Do not make an issue only for a commit. When an issue exists, put
  its number in the summary; after the push, comment on it and close it only when fully fixed.
- Other sessions' changes -> keep them out of commits; cannot separate -> stop and report.
- Check or hook fails -> fix it, never bypass. Full-build failure outside your diff -> report it.
- `audit/README.md` -> only `clojure -M:audit` (network) writes it.

## Commands
Run each project's tools from its own directory.
- One namespace -> `clojure -M:test --namespace my.ns-test` or `--var my.ns-test/my-test`.
- Full suite -> `clojure -M:test`, one JVM. Locally it skips `release-bundle-test` unless a launcher,
  workflow or build file changed; CI and `VIS_TEST_ALL=1` run it. CI uses one JVM on macOS and one
  JVM per Linux runner.
- Selected parts in one JVM -> `VIS_TEST_PART=core,other clojure -M:test`.
- Lint with reflection warnings -> `clojure -M:lint`.
- Native -> `clojure -T:build native`, then `clojure -M:test-native`. JVM tests do not prove the binary.
- Look at Activity -> Companion: `npm run storybook` in `apps/vis-companion`, story `Session/Activity`,
  theme from the toolbar or `&globals=theme:<id>`. TUI: `write-gallery!` in
  `com.blockether.vis.tui.shell-gallery-test` from a REPL in `apps/vis-tui`.
- TUI reflection -> `clojure -T:build check` in `apps/vis-tui`; the TUI native build also fails on it.
- Coverage -> `bin/check-coverage engine|sdk`; the CI minimum needs the full suite.
- Companion Android Gradle -> stock JDK 21.
- `harbor run --path e2e` -> paid model calls; only for editing tools and workflows.
