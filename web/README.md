# Browser gateway demo

Run `bin/web-demo [port]`. Select **Start a chat with a provider** to send a
message, or **Check gateway health** to start without a provider. See
[Browser setup and hosting](../docs/BROWSER.md) for deployment, credentials,
provider access and the remote runtime.

## Checks

`bin/check` builds the static site and runs the Node boundary test. It checks
lazy reads, gzip request bytes, auth, leases, settings, ETags, redirects and
stream cancellation. `bin/web-test` runs the browser tests in Chromium.

Run the Chromium proof after `bin/web-package`:

```sh
cargo build --locked -j2 -p vis-golden --example browser_replay
node web/browser-golden.mjs
node web/browser-golden.mjs --durable settings read-fresh-events read-fresh-turns
```

Set `VIS_CHROMIUM` to the path of an installed Chromium binary if needed. The
script uses one isolated profile per set and the native golden replay logic
for template bindings, captures, normalization and comparisons. It exits with
a failure if a reply differs; it does not change fixture files.

| Golden set (Chrome 157.0.8103.80) | Match | Diff | Missing | Differing fields |
| --- | ---: | ---: | ---: | --- |
| `health` | 6 | 1 | 0 | APNs `key_source`. Both OpenAPI replies match. |
| `auth` | 9 | 0 | 0 | — |
| `clients` | 4 | 2 | 0 | APNs `key_source`. |
| `read-fresh-openapi` | 1 | 0 | 0 | — |
| `read-fresh-events` | 5 | 0 | 0 | — |
| `settings` | 5 | 10 | 0 | Settings revision, SDK State, provider and model replies. |
| `read-fresh-turns` | 5 | 10 | 4 | Without a provider, the browser does not load the turn store. Some context, attachment and transcript replies also differ. |

The browser has no APNs key file. The replay reports that as a wire difference;
it does not hide it with a browser normalization rule.

Fetch does not let the page set `Accept-Encoding`, `Origin`, or the preflight
`Access-Control-Request-*` headers. The `auth` case checks same-origin OPTIONS
without forged headers, compares the full OPTIONS capture at the WASM boundary,
and checks actual preflight on a second loopback origin. That peer confirms that
Fetch exposes `ETag` but hides `Set-Cookie`, `Access-Control-Allow-Origin` and an
unexposed `X-Hidden-Probe`. Manual Fetch redirects hide all response headers and
the raw status (`opaqueredirect`, status `0`); the boundary compares the 301 and
`Location`, and Fetch in follow mode reaches 200. No network framing or
connection headers are part of the Service Worker transport.
