# Vis docs

One Cloudflare Worker serves the manual and Extension Center on the same origin.

| URL | Response |
| --- | --- |
| `/`, `/*.html` | Generated docs |
| `/extensions/`, `/extensions/<owner>/<repository>[/<project-folder>]` | Worker-rendered catalog |
| `/api/*` | Catalog API |

JavaScript adds filtering, navigation, search, command copying and submission.
The site runs without a Vis gateway, Python web server or browser database credentials.

## Manual renderer and generated API reference

`build.mjs` renders the manual Markdown with `cargo run --bin vis-manual -- --public`.
It copies the stylesheet, font and highlighter byte-for-byte. [Documentation stylesheet](../../resources/vis-docs/assets/theme.css)

| Part | Behavior |
| --- | --- |
| Runtime manuals | `tools/test-env stage` stages the core runtime from this checkout and external packages from `contract/engine/runtimes.lock`. The renderer checks and lists their pages under **Runtime manuals**. Without staged packages, it omits them and skips their tests. |
| Theme | Owns button type and states, docs shortcuts and store links. `web/style.css` adds catalog layout. CSP blocks inline CSS and scripts. |
| Catalog renderer | Worker and browser share `web/render.js`. Docs links stay on this origin. The catalog link is public-site-only. Local/live rendering still works and `doc()` and embedded docs omit the catalog link. |
| Header search | The renderer writes one row per section to `assets/search.json` with anchors for both outputs. `assets/search.js` filters that same-origin static file in the browser, without Worker code, D1 or a third party. |

## Python SDK API reference

`npm run build` uses pdoc pinned by the local SDK's `docs` extra. Run `tools/sdk-source` from the repo root to find the SDK.
The HTML and search index follow `main` and may include APIs ahead of PyPI.
[API reference](https://vis.blockether.com/python-sdk-api/) · [pdoc](https://pdoc.dev/)

- Public `blockether.vis` exports select pages. `blockether.vis.aio` shows async entity methods. Use sync pages for operation parameters and returns.
- The `pdoc/` template builds module and symbol indexes. Public classes show methods from private bases.
- The build moves inline CSS and JavaScript into content-addressed assets for CSP. It needs no engine, gateway or model calls.
- Edit SDK docstrings and type annotations. Generated HTML stays in ignored `dist/`. Keep module intros short and link the manual. Document symbol contracts here and test examples offline. Put installation, API choices and walkthroughs in the SDK or extension guides. [SDK guide](../../resources/vis-docs/python-sdk.md)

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
`web/discovery.js` owns the accessible header icon and shared head metadata.
Change the canonical origin there and rebuild. Local previews use production
URLs at `https://vis.blockether.com`. Embedded/live docs keep their own metadata.

| Output | Contents |
| --- | --- |
| Public HTML | Canonical URL, page description, Open Graph, Twitter, Blockether publisher JSON-LD, shared PNG favicons, Apple touch icon and web manifest. Titles name Vis and Blockether. Extension titles include the owner and details describe the repository in JSON-LD. Catalog navigation updates titles and canonical and social metadata. HTML is server-rendered. |
| Icons | Run `node apps/vis-docs/brand.mjs` from the repo root to rebuild the Vis logos, native icons and launch screens. The browser, touch and manifest icons reuse `apps/vis-companion/public/vis-logo.png` with the same proportions and transparency. `vis-cut-*` browser PNGs, `vis-icon-*` manifest PNGs, `vis-cut.ico`, `vis.webmanifest` and the default `/favicon.ico` use local artwork. |
| Link previews | Separate opaque 1200×630 PNG with margins and declared dimensions. |
| `/robots.txt` | Points to `/sitemap.xml`, which lists generated `/sitemap-docs.xml`, `/sitemap-python-sdk.xml` and live `/extensions/sitemap.xml`. Filter URLs and duplicate index pages are excluded. |
| `/llms.txt` | Indexes manual Markdown and generated API HTML. Each manual page has a `.md` URL and HTML alternate link. |
| `/llms-full.txt` | Full manual text and an API reference link. |
| `/extensions/llms.txt` | Approved entries and the public JSON API link. Shares the UI and catalog sitemap's 60-second snapshot. Database failures return uncached 503 on these indexes. |
| API responses and errors | `noindex`. |

Static discovery files stay available if the catalog database is down. Production
checks cover sitemaps, agent indexes, raw Markdown and favicon signatures.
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
npm ci
npm run db:init
npm run dev
```

Wrangler runs the Worker and empty local D1 under `.wrangler/` without creating
Cloudflare resources or deploying. `npm run build` rebuilds the manual, Python
API reference and catalog assets.
[Local docs](http://127.0.0.1:4178) · [Local catalog](http://127.0.0.1:4178/extensions/)

To enable submissions, set public `TURNSTILE_SITE_KEY` and server-only
`TURNSTILE_SECRET_KEY` in ignored `.dev.vars`, with a widget for the serving
hostname. Both steps check success, hostname and action. Tests mock verification,
including failures and replay. Optional server-only `GITHUB_TOKEN` raises the
GitHub quota. Keep secrets out of assets, Git, screenshots and client config.

## Repository submission and moderation

1. In a public GitHub project folder, add `vis-extension.json` with a runtime ID and entry locator for each item in `implementations`. Python projects also need `pyproject.toml` and `extension.py`. Commit a canonical version like `1.2.0` or `2.0.0rc1` and publish a GitHub Release tagged `vVERSION` or `PACKAGE-NAME/vVERSION`. Wheels, release assets and PyPI are optional. [Extension schema](https://vis.blockether.com/schema/extension.json) · [Greeter example](examples/vis-greeter)
2. Choose **Add a repository** and enter `https://github.com/owner/repository`. Leave **Project folder** empty for root or enter a path like `extensions/greeting`. Set **Release tag** for monorepos and prereleases. The default is GitHub's latest stable release. Register each repo/folder once.
3. Pass the anti-spam check and choose **Review repository**. The Worker verifies the published release and full commit SHA, matches the tag to `project.version` and checks the contract, declared entries, Python manifest, source and skill directories.
4. Review the release, checks, dependencies, manifest and pinned source. Pass the second anti-spam check and choose **Submit for review**. The Worker checks the tag still points to the reviewed SHA before saving. Keep the reference.
5. Approve each version separately. Later GitHub Releases queue automatically without another form, approval or installation.

The dialog fills the phone viewport in both orientations, respects safe areas
and keeps X visible while scrolling. X or Escape closes it and returns focus
to **Add a repository**. Touch devices open it with the keyboard hidden.

The Worker reads metadata only from `api.github.com`, rejects redirects, bounds
request bodies, responses and time, and pins source reads to a full commit SHA.
It uses inspected catalog metadata and skips archives and code execution.
Check manifests with the SDK before approval. It owns PEP 440/508, runtime
compatibility and installation.

| Catalog field | Rules |
| --- | --- |
| Name | Lowercase GitHub `owner/repository`. `project.name` is the package name. Inspection matches `owner.login`, `name` and `full_name` to the URL. The owner is the GitHub account or organization. Cards show repo then owner. Detail and review headings, search ordering and discovery use the full name. |
| Package | A repo/folder pair identifies one listing. API `name` is the Python package identifier for installation and release tags. API `repository` and `owner` identify GitHub. |
| Tags | `project.keywords` supplies up to two unique author-defined lowercase slugs of 1–24 characters. Cards, details and previews show them. Categories stay in the manifest, outside catalog navigation and URL filters. |
| Filters | **All extensions**, **Official** and **Tags** counts reflect the search. Tag counts also apply **Official**. Select a filter again to clear it. **All extensions** clears both filters and keeps the search. Links keep sort order and work without JavaScript. **Official** and its badge use reviewed publisher identities only. |
| Detail URLs | Cards, release links and indexes use lowercase owner/repo, for example `/extensions/example/github-tools`. Monorepos append the case-sensitive folder, as in `/extensions/example/extensions/plugins/greeting`. URL-encode each segment. Hash URLs redirect and keep queries such as `?version=1.2.0`. Internal IDs and ID-based routes still work. |
| Install identifier | `vis-agent extension install` accepts `owner/repository`, `owner/repository/folder`, the repo URL or the detail URL as one argument. Omit `--subdirectory`. |

Only approved listings, releases and comments are public. Pending entries
stay in private `submissions`. Resubmitting the same commit is safe. Every
reviewed version keeps its SHA, including rejections. If a tag moves, publish
a new version. Approval keeps the listing date. The newest approved stable
release stays the default after a backport. Prereleases are selectable.

| Count | How it works |
| --- | --- |
| GitHub stars | Repository-wide, separate from catalog votes. Each tick refreshes up to five oldest repos, deduplicating monorepos and checking each at most hourly. Catalog and version responses overlay the latest count and `stars_checked_at` on reviewed metadata. Zero is valid. Errors keep the prior count and delay retries. Catalog size affects refresh time and list caching adds up to 60 seconds. License and source dates come from release inspection. |
| Downloads | After fetching an approved install, update, rollback or sync, the installer sends bodyless `POST /api/extensions/<id>/downloads` and receives `204`. An `Origin` header gets `403`. Each address counts once per listing and UTC day, including shared networks. `download_marks` stores a purpose-specific HMAC of the address and scheduled cleanup deletes older days. Catalog and detail `downloads` defaults to zero. Listing deletion removes counts. `DO_NOT_TRACK` skips reporting. Report failures leave installation running. |

`GET /api/extensions/ID` and `GET /api/extensions/owner/repository[/folder]`
return the default version, `latest_version` and approved `releases` summaries.
For example, use `/api/extensions/Blockether/vis-everystate`. Owner and repo names
ignore case. Folders keep case and need URL encoding per segment. Add
`?version=1.2.0` for full metadata. Pending, rejected and unknown versions get 404.

On details, use version deep links, release notes and commit links. **Project**
(default) and **Global** copy a version-pinned, scoped multiline shell command.
Commands use shared syntax colours and copy as plain text with continuations.
If the Clipboard API fails, the page tries browser selection and leaves the
command selected for manual copying if needed. Add `--save` to write the declaration
to `vis.yml`. Deploy the API and use a Vis build with `versions`, `update`
and `rollback` support. [Save an install](../../resources/vis-docs/extension-packages.md#save-an-installation-in-configuration) · [Installation guide](../../resources/vis-docs/extension-packages.md)

Use Cloudflare-authenticated Wrangler for moderation. It defaults to local D1.

```sh
npm run moderate -- list
npm run moderate -- list-sync
npm run moderate -- approve SUBMISSION_ID
npm run moderate -- reject SUBMISSION_ID
npm run moderate -- remove EXTENSION_ID
```

Replace `SUBMISSION_ID` with the full 24-character reference. Review before
approving or rejecting. Add `--remote` for production. Approval saves the
immutable release, updates the public listing, then removes the pending entry.
Retry interruptions safely. Catalog snapshots can lag by 60 seconds.

`remove` takes the `id` from `/api/extensions`. It deletes the listing with its
comments, votes, download counts and pending releases. Reviewed versions keep
their commits. For a first-party extension, first remove its entry from
`firstPartyExtensions`, or the catch-up lists it again.

Maintainers can publish reviewed releases on `main` in the protected `docs`
environment with approval and Cloudflare credentials. There is no
`vis-agent extension publish` command or anonymous publishing API. Submissions
still require Turnstile.
[Publish reviewed extension](../../.github/workflows/extension-publish.yml)

| First-party publishing | Behavior |
| --- | --- |
| Release dispatch | The first-party repo sends its release tag and commit with `VIS_EXTENSION_PUBLISH_TOKEN`, scoped to `Actions: Read and write` on `Blockether/vis`. Without it the release warns and skips dispatch. The catalog lists the release after a short delay. |
| Catch-up | Runs every 15 minutes. GitHub may delay runs by hours or drop them. For each repo, it checks the newest GitHub release and releases from the last 7 days, including superseded releases. It publishes only unlisted releases and skips the build if all exist. Repeats preserve reviewed commits. |
| Registry | `firstPartyExtensions` in `web/discovery.js` is the only list. Entries are official unless `official: false`. Dispatch without inputs to publish each repo's newest release. |

Review source and dependencies. Start with an existing package version and
published release with matching tag. The workflow publishes catalog entries only.
Supply the repo URL, folder (empty for root), release tag and full lowercase SHA.

```sh
gh workflow run extension-publish.yml --repo Blockether/vis --ref main \
  -f repository_url=https://github.com/example/extensions \
  -f subdirectory=tools/greeting \
  -f release_tag=v1.2.0 \
  -f revision=FULL_SHA
```

Open the returned run URL and check for success. Allow for the cache delay,
then verify the version and SHA.

```sh
vis-agent extension versions example/extensions/tools/greeting
```

The operator command checks public GitHub metadata and the tag/SHA match
without running repo code. It uses the same moderation writes and preserves
reviewed commits. Use authenticated local Wrangler.

```sh
npm run moderate -- publish https://github.com/example/extensions tools/greeting v1.2.0 FULL_SHA --remote --config .deployment.json
```

| Scheduled release discovery | Behavior |
| --- | --- |
| `*/5 * * * *` | Checks one registered listing and one page of up to 20 releases per tick. Inspects up to five new candidates. |
| `release_sync` | Private cursor resumes within a page, advances to older pages, then starts over. Listings rotate by last check. Detection depends on catalog size, release history and GitHub availability. |
| Retries | Discovery skips tags that are pending or rejected. Failures preserve approved metadata. Authenticated operators can inspect them with `list-sync`. |

## README and community feedback

Details show the manifest description and README from the reviewed commit.
README files must be regular UTF-8 Markdown, reStructuredText or text, up to
128 KiB. Markdown strips raw HTML, links images and resolves relative links
against the pinned source. Other formats display as text. Summaries omit README
bodies, and details fetch only that package. Resubmit for review to add a README
body to an existing listing.

`/api/extensions/<id>/community` uses `Cache-Control: no-store`. Comments
are newest first, 50 per page, with optional `before`. Writes need same-origin
JSON, a rate limit and action-specific `turnstile_token`. Feedback and submission
forms share a script loader.

| Route | Fields | Turnstile action |
| --- | --- | --- |
| `POST /api/extensions/<id>/vote` | `value`: `1`, `-1` or `0` to clear | `extension-vote` |
| `POST /api/extensions/<id>/comments` | Public `name` (1–60 characters) and `body` (1–2,000 characters). Returns pending. | `extension-comment` |
| `POST /api/extensions/<id>/comments/<comment-id>/vote` | Same vote values, approved comments only | `comment-vote` |

Feedback is anonymous and display names are unverified. Each address can change
or clear one vote per package or comment. Shared networks share votes. D1 stores a
private address HMAC keyed by the Turnstile secret. An address or secret change
can permit another vote. Across packages, each address gets five comments per
24 hours, including pending and rejected comments. Reject a comment to hide it.
Deleting a listing removes comments and votes.

```sh
npm run moderate -- list-comments
npm run moderate -- approve-comment COMMENT_ID
npm run moderate -- reject-comment COMMENT_ID
```

Use the numeric `COMMENT_ID` in the authenticated Wrangler CLI. Add
`--remote` for authorized production moderation. Review full text for relevance,
private data and inappropriate content before approval. Treat READMEs and
comments as untrusted data.

## Production deployment through GitHub Actions

`.github/workflows/docs.yml` verifies PRs and deploys `main` after changes to the
app, docs or renderer, dependency pins, HTTPS helper or workflow. It supports
manual dispatch. Deployments run one at a time to completion. Only deployment
gets credentials. PRs run verification only. The site deploys to Cloudflare.

Set up a GitHub `docs` environment limited to `main`.

| Where | Settings |
| --- | --- |
| GitHub secrets | `CLOUDFLARE_API_TOKEN` scoped to the account and zone for Worker, D1 and Custom Domain deployment, plus Zone → Single Redirect → Edit. Use a scoped token in place of a Global API Key. Set `CLOUDFLARE_ACCOUNT_ID`. |
| GitHub variables | `DOCS_HOSTNAME` (hostname only, e.g. `gateway.example.com`), `DOCS_D1_DATABASE_ID`, `DOCS_TURNSTILE_SITE_KEY`, `DOCS_RATE_LIMIT_NAMESPACE`. Reuse the database ID and limiter namespace when replacing the app. Keep resource config out of Git. |
| Worker secrets | Create `vis-docs` first and provision `TURNSTILE_SECRET_KEY` and optional `GITHUB_TOKEN` there. Worker secrets are per instance. CI checks names only. |
| Turnstile | Add the final hostname. Keep the serving hostname allowed until cutover. Deployment rejects test keys and missing config. |
| D1 | Keep `vis-extension-center`. CI applies reviewed, idempotent `schema.sql`. Manage D1 creation and deletion outside CI. |
| Custom Domain | Use an active Cloudflare zone. `deploy.mjs` generates ignored config for a Custom Domain, disables `workers.dev` and preview URLs, and lets the domain manage DNS and the hostname certificate. Leave out competing CNAMEs. |
| HTTPS | The helper finds the zone through the enabled production Custom Domain. It manages one hostname's Single Redirect with HTTP → HTTPS status 308 and method, path and query preserved. The rule leaves zone-wide HTTPS, DNS, certs and other rules alone. Static assets bypass the Worker. |
| CI verification | Checks docs, authoring guide, catalog, CSS, highlighter and API over HTTPS, and exact HTTP redirects with GET, HEAD, encoded paths and queries. Retries during propagation and fails on bad content or redirects. Keeps response bodies and secrets out of logs. |

[HTTPS helper](../../scripts/cloudflare-https.mjs)

For registrar-managed DNS, import and verify records and keep them DNS-only
during the move. Disable old DNSSEC and check old DS records have cleared
before switching nameservers. Re-enable DNSSEC after activation. The move
affects the whole domain, including email.

Test the site and update links before retiring the old GitHub Pages site or
catalog Worker. Handle those and registrar settings outside the workflow.
The relay has its own Worker, Custom Domain and deployment.
Keep `.dev.vars`, `.env` and `.deployment.json` out of Git.

| Read or write | Behavior and limits |
| --- | --- |
| Catalog reads | D1 is available only through the Worker binding. List and discovery reads share a 60-second snapshot across filters. Search and sort reuse it. |
| Detail reads | Primary-key lookups cached 60 seconds per extension and version. Noncanonical `MAJOR.MINOR.PATCH[aN\|bN\|rcN]` versions get 404 before querying. |
| Writes | Same-origin, bounded JSON, Turnstile and rate limiting. The binding allows 10 attempts per minute per IP per Cloudflare location. Submission establishes no repo ownership. |
| Interactive GitHub requests | Shared D1 budget of 1,200 calls/hour, charged in blocks of 16 before calls. Over budget, `/api/preview` and `/api/submissions` return 429 with `Retry-After`. Scheduled discovery is exempt. One inspection can make about 90 calls, one per declared source or skill directory. Combining file checks in one recursive tree read is open work. |
| Review queue | Up to 500 pending submissions. New submissions get 429 until moderators clear space. |
| Workers Free | Use Free for a hard shared ceiling. 100,000 requests/day and 10 ms CPU/request. |
| D1 Free | 5 million rows read and 100,000 written per day. 500 MB/database and 5 GB/account. D1 stops queries at the limits. |

Monitor live CPU and usage when catalogs or manifests grow.
[Workers pricing](https://developers.cloudflare.com/workers/platform/pricing/) · [D1 pricing](https://developers.cloudflare.com/d1/platform/pricing/) · [D1 limits](https://developers.cloudflare.com/d1/platform/limits/) · [Turnstile plans](https://developers.cloudflare.com/turnstile/plans/)

## Installation and verification

GitHub installs use the reviewed revision and require Git on `PATH` and
`--trust`. [Installing and sharing extensions](https://vis.blockether.com/extension-packages.html)

```sh
vis-agent extension install ./examples/vis-greeter --project --trust
npm test
npm run lint
npm run build
npx wrangler deploy --dry-run
```

| Suite | Coverage |
| --- | --- |
| Worker and local D1 | GitHub/Turnstile HTTP fixtures, generated links and assets, shared CSS, CSP, SSR, cache, pinned previews, moderation, input bounds and metadata escaping |
| Wrangler harness | Production routing, static assets and headers, including the home rewrite and docs without a catalog schema |
| UI | Same-origin routing, keyboard/mobile navigation and async forms |
| SDK and native installation | Execution of installed extensions |

`web/catalog.fixture.json` holds test and review examples. Previews use real
Worker HTML and assets with labeled API fixtures. The `sharp` override fixes
Wrangler's local image-decoder advisory. Production ships no image decoder.
