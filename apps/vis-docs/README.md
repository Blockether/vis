# Vis docs

Cloudflare serves Docs, Plugin SDK, Design System and the generated Python reference. The site needs no running gateway.
Open [the manual](https://vis.blockether.com/) or [the API reference](https://vis.blockether.com/python-sdk-api/).

## Reference pages

Install dependencies with `npm ci` in both `apps/vis-companion` and `apps/vis-docs`.
For live edits, use the [Companion dev server](../../docs/dev/DEV.md) on port 15274.
Its watcher serves [Docs](http://127.0.0.1:15274/docs/), [Plugin SDK](http://127.0.0.1:15274/sdk/)
and [Design System](http://127.0.0.1:15274/design/). On save, `vis-manual` renders the edited page and updates its search entries.
Changes to the navigation or renderer rebuild the manual. Cargo builds the renderer if it is missing or out of date.

Run `npm run build` in `apps/vis-docs` for the public site. The manual, `/sdk/` and `/design/` share Companion's
`DesignLayout` and the manual fonts. One React root renders all three sections. Design System imports examples as they approach the viewport.
The SDK page reads the same catalog as the offline generator. The public Design System shows source and
variables for demos that require frames, blob images or inline SVG styles. Use the local Design System for
those live previews.

## Manual renderer

`build.mjs` renders the manual Markdown with `cargo run --bin vis-manual -- --public`.
Vite compiles the portal from TypeScript, including search, navigation and syntax highlighting. [Documentation stylesheet](../../resources/vis-docs/assets/theme.css)

| Part | Behavior |
| --- | --- |
| Runtime manuals | `tools/test-env stage` stages the core runtime from this checkout and external packages from `contract/engine/runtimes.lock`. The renderer checks and lists their pages under **Runtime manuals**. Without staged packages, it omits them and skips their tests. |
| Theme | Owns button type and states, docs shortcuts and store links. CSP blocks inline CSS and scripts. |
| Header search | The renderer writes one row per section to `assets/search.json` with anchors for both outputs. `assets/search.js` filters that same-origin static file in the browser, without an external service. |

## Python SDK API reference

`npm run build` uses pdoc pinned by the local SDK's `docs` extra. Run `tools/sdk-source` from the repo root to find the SDK.
The HTML and search index follow `main` and may include APIs ahead of PyPI.
[API reference](https://vis.blockether.com/python-sdk-api/) · [pdoc](https://pdoc.dev/)

- Public `blockether.vis` exports select pages. `blockether.vis.aio` shows async entity methods. Use sync pages for operation parameters and returns.
- The `pdoc/` template builds module and symbol indexes. Public classes show methods from private bases.
- The build moves inline CSS and JavaScript into content-addressed assets for CSP. It needs no engine, gateway or model calls.
- Edit SDK docstrings and type annotations. Generated HTML stays in ignored `dist/`. Keep module intros short and link the manual. Document symbol contracts here and test examples offline. Put installation, API choices and walkthroughs in the SDK or plugin guides. [SDK guide](../../resources/vis-docs/python-sdk.md)

SDK source changes trigger the docs workflow. It installs the extra and
builds, tests and publishes the reference with the verified `main` site.

## Council diagrams

After editing Mermaid sources in `resources/vis-docs/assets/diagrams/`, run
`npm run diagrams` and `npm test`. The generator rebuilds two committed SVGs
with Mermaid CLI 11.17.0 via `npm exec` (network on first use), embeds JetBrains
Mono and records source hashes. Static and embedded docs serve the same SVGs
and sources without a Mermaid runtime, remote renderer or browser script.

## Public discovery

`npm run build` derives discovery from renderer records and pdoc pages.
`discovery.js` owns the metadata for both.
Change the canonical origin there and rebuild. Local previews use production
URLs at `https://vis.blockether.com`. Embedded/live docs keep their own metadata.

| Output | Contents |
| --- | --- |
| Public HTML | Canonical URL, page description, Open Graph, Twitter, Blockether publisher JSON-LD, shared PNG favicons, Apple touch icon and web manifest. Titles name Vis and Blockether. |
| Icons | Run `node apps/vis-docs/brand.mjs` from the repo root to rebuild the Vis logos, native icons and launch screens. The browser, touch and manifest icons reuse `apps/vis-companion/public/vis-logo.png` with the same proportions and transparency. `vis-cut-*` browser PNGs, `vis-icon-*` manifest PNGs, `vis-cut.ico`, `vis.webmanifest` and the default `/favicon.ico` use local artwork. |
| Link previews | Separate opaque 1200×630 PNG with margins and declared dimensions. |
| `/robots.txt` | Points to `/sitemap.xml`, which lists generated `/sitemap-docs.xml` and `/sitemap-python-sdk.xml`. Duplicate index pages are excluded. |
| `/llms.txt` | Indexes manual Markdown and generated API HTML. Each manual page has a `.md` URL and HTML alternate link. |
| `/llms-full.txt` | Full manual text and an API reference link. |

Production checks cover sitemaps, agent indexes, raw Markdown and favicon signatures.
`llms.txt` helps discovery. Site permissions control access, and agents decide
whether to use the index. Search engines decide indexing and ranking.

## Local development

Use Node 22.12+, npm, Python 3.12+ and the toolchain in `rust-toolchain.toml`.
Run from the repo root.

```sh
python3 -m venv .venv
. .venv/bin/activate
python -m pip install "$(tools/sdk-source)[docs]"
```

The build uses `python3` from `PATH` or the interpreter set in `PYTHON`. Without
pdoc it uses a disposable uv environment with the pinned extra. [uv](https://docs.astral.sh/uv/)

Run from this directory.

```sh
npm --prefix ../vis-companion ci
npm ci
npm test
npm run dev
```

Wrangler serves the built files at [127.0.0.1:4178](http://127.0.0.1:4178/).
The tests use Wrangler locally for the home page rewrite, redirects, search indexes,
headers and missing paths. Run `npm run lint` for JavaScript checks.

## Deployment

[The docs workflow](../../.github/workflows/docs.yml) builds and tests the site.
It deploys one change at a time from `main` when its inputs change or on manual dispatch.

Set up a GitHub `docs` environment limited to `main`.

| Setting | Value |
| --- | --- |
| `DOCS_HOSTNAME` | A public hostname such as `docs.example.com` in an active Cloudflare zone. Omit the scheme and path. |
| `CLOUDFLARE_ACCOUNT_ID` | The account ID as a GitHub secret. |
| `CLOUDFLARE_API_TOKEN` | A GitHub secret scoped to the account and zone for static asset and Custom Domain deployment, plus Zone → Single Redirect → Edit. |

`deploy.mjs` writes an ignored Wrangler config for the custom domain. It disables
preview URLs and `workers.dev`. The domain manages DNS and the hostname certificate.
Keep competing CNAMEs out of the zone.

The [HTTPS helper](../../scripts/cloudflare-https.mjs) sets up a 308 redirect for
the hostname. It keeps the method, path and query. The workflow checks the manual,
SDK, search indexes, site assets and redirects. It retries during propagation.

For registrar-managed DNS, import and verify records and keep them DNS-only
during the move. Disable old DNSSEC and check old DS records have cleared
before switching nameservers. Re-enable DNSSEC after activation. The move
affects the whole domain, including email.
