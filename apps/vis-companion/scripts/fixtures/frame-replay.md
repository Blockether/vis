# Companion frame gate

Run from `apps/vis-companion`:

```sh
npm ci
npx playwright install chromium webkit
npm run build:web
npm run test:frames
npm run test:frames -- --compare /path/to/old/dist-web dist-web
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

Each build prints elapsed milliseconds, frame sample counts, any guard defects,
Find counts, and the accessibility hash. Comparison prints the first differing
field in every changed checkpoint. A guard failure, incorrect Find count, or
checkpoint mismatch exits nonzero. Compare reports defects even if both builds
have them. The Playwright accessibility snapshot measures exposed roles, labels
and states, not native assistive technology output. `window.find` measures text
search exposure, not browser Find toolbar behavior. The DOM frame guard sees
missing rows or laid-out text boxes and reading-line drift, but cannot detect
compositor-only flashes or count frames a browser does not deliver.

Run the gate locally for now. Chromium still reports blank DOM samples in both
the pre-unmount reference and the reverted build. Identical checkpoints do not
make a failed guard pass.
