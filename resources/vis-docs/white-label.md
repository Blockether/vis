# White label

A white label gives the Vis web app your name, logo, header links, and theme. Use it when your
team or customers should see your brand instead of Vis in the header.

## When to use

- **You want your logo and your name in the web app.** Write [a brand](#what-a-brand-has), then
  choose [where to set it](#where-to-set-the-brand).
- **You want links to your own pages in the header.** Add [icon links](#icon-links).
- **You want one fixed look.** Give the brand [one theme](#one-theme).
- **You build the web app yourself.** Read [Put the brand in the
  build](#put-the-brand-in-the-build).

To set the brand of a running gateway from a program, read [White label API](white-label-api.md).
To install or serve the web app, read [Runtime distributions](distributions.md).

## What a brand has

A brand is a JSON object with optional keys. When neither the gateway nor the build sets a key,
the web app uses the Vis default.

```json
{
  "name": "Acme",
  "logo": "/acme-logo.svg",
  "href": "https://acme.example",
  "links": [
    {"icon": "book", "label": "Handbook", "href": "https://acme.example/handbook"},
    {"icon": "chat", "label": "Support", "href": "https://acme.example/support"}
  ],
  "theme": {
    "base": "tokyonight-night",
    "label": "Acme Night",
    "colors": {"--bg": "#101010", "--primary": "#e11d48"}
  }
}
```

| Key | Result |
|---|---|
| `name` | Name beside the logo and in the page title. At most 24 characters. |
| `logo` | Image in the header, on start screens, and on the browser tab. |
| `href` | Address the logo opens in a new tab. Starts with `http://` or `https://`. |
| `links` | Up to six [icon links](#icon-links) in the header. |
| `theme` | The [only theme](#one-theme) available in the web app. |

Use one of these values for `logo`:

- An `https://` address.
- A web app path such as `/acme-logo.svg`.
- A base64 `data:image/` URL for PNG, JPEG, WebP, or SVG. At most 262,144 characters.

If the merged brand has a `logo` but no `name`, the header shows the logo without a separate name.
Omit `name` if the logo already contains it.

## Where the brand shows

| Place | What changes |
|---|---|
| Header | Logo, name, link behind them, and icon links. |
| Browser tab | Page title and tab icon. |
| Start, empty, and error screens | Logo. |
| Settings | Hides **Theme** while the brand sets a theme. |

Only the web app served at the gateway address uses the brand. The Companion phone app, terminal, and HTML
transcript export keep the Vis look. Other web app messages still say Vis. To rename the agent
itself, set [one fixed name](configuration.md#one-fixed-name).

## Icon links

Each link needs all three keys. Links appear in list order before the search control. The header
hides them in windows narrower than 640 pixels.

| Key | Value |
|---|---|
| `icon` | An icon name from the table. |
| `label` | Tooltip and screen reader name. At most 40 characters. |
| `href` | Address that starts with `http://` or `https://`. Opens in a new tab. |

| Topic | Icon names |
|---|---|
| Work | `app`, `review`, `checklist`, `dashboard`, `activity`, `chart` |
| Code | `code`, `terminal`, `files`, `search`, `git`, `branch` |
| People and time | `calendar`, `clock`, `mail`, `chat`, `users`, `globe` |
| Systems | `database`, `cloud`, `server`, `shield`, `lock`, `key` |
| Other | `settings`, `tools`, `rocket`, `flask`, `music`, `image`, `book`, `lightning` |

## One theme

A brand can replace colors in a theme that Vis ships. The app ignores each person's theme choice
until you remove the brand theme. Then the previous choice applies again.

| Key | Value |
|---|---|
| `base` | Required starting theme. |
| `colors` | CSS variables from that theme, each with a `#rrggbb` color. |
| `label` | Your name for the theme. |

Valid `base` values are `blockether-light`, `blockether-dark`, `high-contrast-dark`, `paper`,
`solarized-dark`, `solarized-light`, `tokyonight-day`, `tokyonight-moon`, `tokyonight-night`,
`tokyonight-storm`, `vis-dark`, and `vis-light`.

For all variables, see `apps/vis-companion/src/lib/themes.generated.css` in the Vis repository.
Examples include `--bg`, `--fg`, `--primary`, `--accent`, and `--link-fg`. On a phone, `--bg` also
sets the browser bar color.

## Where to set the brand

Keep private data out of a brand. Anyone who can reach the gateway address can read it before
connecting.

| Place | Use it when | How |
|---|---|---|
| The gateway | You run a release or want to change the brand without a build. | [White label API](white-label-api.md) |
| The build | You build the web app and want the brand in its files. | [Put the brand in the build](#put-the-brand-in-the-build) |

If you set both, the gateway brand overrides the build brand key by key. The gateway saves its
brand in `~/.vis/gateway/web-brand.json`. Reload an open page to see a change.

## Put the brand in the build

You need a Vis checkout, Node.js, and npm.

1. Save the brand as JSON, for example `brand.json`.
2. If the logo uses a web app path, put the image in `apps/vis-companion/public/`.
3. Build the web app with `VIS_WEB_BRAND`:

   ```bash
   cd apps/vis-companion
   npm ci
   VIS_WEB_BRAND=/path/to/brand.json npm run build:web
   ```

4. Set `VIS_WEB_DIR` to `apps/vis-companion/dist-web` before you start the gateway.
   The gateway serves the branded build.

A relative `VIS_WEB_BRAND` path starts at `apps/vis-companion`. An invalid brand value stops the
build. The error names the invalid key.

## Troubleshooting

| Problem | What to check |
| --- | --- |
| The page shows the old brand | Reload the page. |
| The build stops with a `VIS_WEB_BRAND` error | Fix the key named in the error. |
| The gateway rejects the theme | Check that `base` names a Vis theme and that every key in `colors` belongs to that theme. |
| The header has no icon links | Widen the window past 640 pixels. |

## See also

- To read, set, or remove a gateway brand with Python or HTTP, read [White label API](white-label-api.md).
- To install the web app or serve a build with `VIS_WEB_DIR`, read [Runtime distributions](distributions.md).
- To give the agent a name that nobody can change, read [Configuration](configuration.md#one-fixed-name).
- To run a shared service for your team, read [Running a gateway](gateway-service.md).
