# Companion frame gate

Run from `apps/vis-companion`:

```sh
npm ci
npx playwright install chromium webkit
npm run build:web
npm run test:frames
npm run test:frames -- --jumps 80
npm run test:frames -- --compare /path/to/old/dist-web dist-web --legacy-baseline
npm run test:frames -- --compare dist-web dist-web --repeat 5
```

The gate serves a built app and a local fake gateway. It uses no credentials or
external services. `--dir` defaults to `dist-web`. Use `--engine chromium` or
`--engine webkit` to isolate a failure. Compare both builds on the same host;
font and layout metrics are not a cross-host contract. The fixture uses the
app's bundled JetBrains Mono font, a fixed UTC calendar and fixed viewport sizes.

The transcript mixes 256 turns of synthetic and scrubbed replay data. The five
captured turns keep the original turn order, iteration positions and paragraph
shape. IDs, times, requests and prose are replaced. Code, tool results, paths,
metadata and attachments are not copied. The gateway preloads history to isolate
frame parity from paging. Live text uses the contract attach-stream fixture and
advances only after the previous batch is observed.

Each build prints elapsed milliseconds, frame sample counts and guard defects.
Ctrl/Cmd+F opens in-session Find. The gate checks the count, landed turn ID and
visible match against the fixture, including matches outside the mounted feed.
It also snapshots exposed accessibility roles, names and states for mounted
content and checks each article's absolute position and total size. It does not
exercise a native screen reader. Find and accessibility are validated per build,
not compared to pre-virtualization checkpoints. Every other checkpoint must
match exactly. `--legacy-baseline` skips Find/feed checks only on the first old
build; `--without-search` is for testing the mount work before integrating Find.

The optional jump sweep checks the pixel error for 80 outline clicks per engine.

The DOM frame guard sees missing rows or laid-out text boxes and reading-line
drift, but cannot detect compositor-only flashes or count frames a browser does
not deliver.

Run the gate locally for now. A comparison to a build with known blank frames
still exits nonzero even when the candidate is clean and every checkpoint matches.
