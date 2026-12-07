# vis-wasm dependencies and size

| Dependency | Use | WASM state | Size cost |
| --- | --- | --- | --- |
| `vis-core` | The gateway and ports. No routes in JavaScript. | Core is WASM-safe. | Already in the raw build; the build below keeps the full reply body. |
| `vis-config` | Use the same configuration paths, precedence and transaction contract as native. | Already in `vis-core`; no native YAML parser in the gateway WASM. | The browser OPFS adapter links the path and read-set code, not a second catalog. |
| `futures-core` | Poll the existing core byte stream. | No I/O. | Already in `vis-core`; uses its `Stream` trait. |
| `vis-codec` | Decode compression frames in SQLite `vis_text`. | Already in the core. | Only the storage worker module links the SQLite text decoder. |
| `serde_json` | Database calls and canonical journal rows. | Already in the core. | No separate download. |
| `vis-events` | Hub and portable journal contract. | Already in the core. | Links journal encode and recovery into the gateway WASM. |
| `futures-util` | Local mutex for event admission and hydration. | No I/O. | Shared dependency of `js-sys`; links the lock implementation. |
| `vis-providers` | Object-safe `HttpPort` for Fetch. | WASM-safe. | Linked when a host attaches the port; not used by default. |
| `vis-config/browser-yaml` | Decode authored YAML in the storage worker. | Separate optional WASM module. | No YAML parser in boot WASM. |
| `vis-engine` | Run and queue turns in the browser. | WASM-safe. | Linked into the optional turn worker, not the boot module. |
| `vis-model` | Select the provider and run shared codec logic. | WASM-safe. | Linked into the optional turn worker. |
| `vis-guest` | Encode and decode `vis-runtime/1` frames. | WASM-safe. | Linked into the optional turn worker. No runtime is bundled. |
| `@sqlite.org/sqlite-wasm` 3.54.1-build1 | Official SQLite and the OPFS access-handle pool VFS. | Dedicated browser worker only. | Lazy module and SQLite WASM, measured separately. |
| `wasm-bindgen` 0.2.130 | Typed bridge for strings, bytes, classes and imported browser calls. | WASM target only. | Part of the typed bridge total below. |
| `js-sys` 0.3.107 | `Date`, `Promise`, `Function`, and copied `Uint8Array` chunks. | WASM target only. | Part of the typed bridge total below. No `web-sys` feature set. |
| `wasm-bindgen-futures` 0.4.80 | Promise bridge and local spawner. | WASM target only. | Part of the typed bridge total below. |

`bin/web-package` uses the CLI at the same `wasm-bindgen` version. It uses
`--target web`, not a bundler. CI uses Node 22 to load the same output, test the
boundary and measure the files. Neither the CLI nor Node is part of the browser
payload. The package step runs Binaryen 130 on the main and turn modules after
`wasm-bindgen`. It uses Binaryen `wasm-split` to move route bodies out of the
boot module. This adds no crate or runtime dependency. See [Size](../SIZE.md)
for the measured cost and the comparison with `-Oz`.

## Size on base `3b06eef`

Release profile, Rust 1.100.1, no `wasm-opt`. The command `node web/sizes.mjs`
uses gzip level 9 and Brotli quality 11. The old raw build exports a status-only
synchronous `GET` with caller-managed memory. It cannot serve bytes or streams.
The typed build keeps one gateway, handles request bodies, returns bytes and
streams, and adds real browser ports and the memory settings store.

| File or group | Raw bytes | Gzip | Brotli |
| --- | ---: | ---: | ---: |
| Old raw status-only WASM | 670,946 | 327,574 | 293,311 |
| Generated gateway WASM | 682,450 | 337,040 | 303,810 |
| Generated binding JS | 26,611 | 5,602 | 4,920 |
| All eight boot files | 717,813 | 346,528 | 311,886 |

The full generated WASM adds 11,504 raw bytes and 9,466 gzip bytes over the raw
status placeholder. The generated JS adds 5,602 gzip bytes; HTML and handwritten
modules add 3,886. The pre-bindgen linked module is about 1.1 MB; the CLI removes
binding metadata and rewrites the module. These totals do not isolate the cost of
each dependency or compare two equal ABIs. An earlier status-only probe
compared raw, typed sync and typed async on an older base. A raw async and stream ABI was not built; it would need
manual future, wake, cancel and buffer lifetimes. Use the typed boundary: it
supports these operations, fits the 512 KiB gzip gate, and has no raw pointer
exports in the crate's source.

Boot files at that base: `index.html`, `demo.js`, `page.js`, `worker.js`, `worker-host.js`,
`config.js`, `storage.js`, `transport.js`, `pkg/vis_wasm.js`, and `pkg/vis_wasm_bg.wasm`. No model,
SQLite, guest runtime or test fixture loads on this path.

## Durable browser payload

`node web/sizes.mjs --storage` measures the Wave 6 package on macOS,
with Rust 1.100.1 and Binaryen 130. The SQLite worker loads only if the page
asks for a durable store. It uses its own small `browser_storage` module for
the shared schema and `vis_text`. The table counts distinct files.

| File or group | Raw bytes | Gzip | Brotli |
| --- | ---: | ---: | ---: |
| Gateway WASM | 1,236,293 | 441,081 | 354,272 |
| Generated binding JS | 27,373 | 5,750 | 5,059 |
| Boot total | 1,276,558 | 452,371 | 363,901 |
| SQLite worker | 5,459 | 2,258 | 1,895 |
| SQLite JS | 656,872 | 178,577 | 143,883 |
| SQLite WASM | 879,084 | 406,582 | 352,905 |
| Storage bindings | 7,761 | 2,126 | 1,897 |
| Storage WASM | 234,286 | 79,467 | 68,260 |
| Lazy total | 1,783,462 | 669,010 | 568,840 |

The lazy group is not part of the boot limit. The durable worker does not
fetch another copy of the gateway WASM. The OpenAPI route fetches a distinct
asset only when it needs a response body. Only the chat path loads the provider
Fetch module and the turn worker. Run `node web/sizes.mjs --storage --turns`
to measure all lazy files.

## Full inference host dependencies

The `full` Cargo feature uses the existing JS Promise and byte-array
bindings. It does not link native ORT or Sherpa. The browser package
loads official ONNX Runtime Web 1.30.0 in a dedicated Worker. Use the Wasm
execution provider, with WebGPU optional. The providers cost 3,677,976 B
and 6,616,651 B gzip respectively, each outside boot. Piper loads the
pinned eSpeak NG 1.0.2 Wasm and JS (9,177,196 B gzip) only on preparation.
See [release sizes](../SIZE.md#full-browser-inference) and
[model staging](../subsystems/inference.md#full-browser-speech).
