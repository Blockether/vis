# White label

A white label gives the Vis web app your name, logo, header links, and theme.

## What a brand has

A brand is a JSON object with optional keys.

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
    "colors": {"--vis-color-bg": "#101010", "--vis-color-primary": "#e11d48"}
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

For `logo`, use an `https://` URL, a web app path like `/acme-logo.svg`, or a base64 `data:image/`
URL up to 262,144 characters (PNG, JPEG, WebP, or SVG). If the logo contains the name, leave
`name` out of both brands to show just the logo in the header.

## Where the brand shows

| Place | What changes |
|---|---|
| Header | Logo, name, link behind them, and icon links. |
| Browser tab | Page title and tab icon. |
| Start, empty, and error screens | Logo. |
| Settings | Hides **Theme** while the brand sets a theme. |

Only the web app at the gateway address uses the brand. Its other messages still say Vis.
The Companion phone app, terminal, and HTML transcript export keep the Vis look.
[Rename the agent](configuration.md#one-fixed-name).

## Icon links

All three keys are required. Links appear in order before search and hide below 640 pixels.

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

Removing the brand theme restores each person's last theme choice.

| Key | Value |
|---|---|
| `base` | Required. Choose `blockether-light`, `blockether-dark`, `high-contrast-dark`, `paper`, `solarized-dark`, `solarized-light`, `tokyonight-day`, `tokyonight-moon`, `tokyonight-night`, `tokyonight-storm`, `vis-dark`, or `vis-light`. |
| `colors` | `--vis-color-*` names with `#rrggbb` values. Start with the [main colors](#main-colors). On phones, `--vis-color-bg` also sets the browser bar color. |
| `label` | Your name for the theme. |

### Main colors

All other colors follow these nine. Change the ones you need.

| Name | Paints |
|---|---|
| `--vis-color-bg` | Page |
| `--vis-color-surface` | Panels and lists |
| `--vis-color-fg` | Text |
| `--vis-color-primary` | Main buttons and highlights |
| `--vis-color-primary-fg` | Text on `primary` |
| `--vis-color-ok` | Success |
| `--vis-color-err` | Errors |
| `--vis-color-warning` | Warnings |
| `--vis-color-link-fg` | Links |

If you change `bg`, change `surface` and `fg` too, so text stays readable.
To change one part only, set its own name, such as `--vis-color-input-field-bg`.
The full list is in `apps/vis-companion/src/lib/themes.generated.css`.

## Where to set the brand

Anyone who can reach the gateway can read the brand before connecting. Keep private data out.

| Place | Use it when | How |
|---|---|---|
| The gateway | You run a release or want to change the brand without a build. | [White label API](white-label-api.md) |
| The build | You build the web app and want the brand in its files. | [Put the brand in the build](#put-the-brand-in-the-build) |

For each key, Vis takes the first value from the gateway brand, build brand, or Vis defaults.
The gateway saves overrides in `~/.vis/gateway/web-brand.json`.

## Put the brand in the build

You need a Vis checkout, Node.js, and npm.

1. Save the brand as JSON, such as `brand.json`.
2. Put logos referenced by web app path in `apps/vis-companion/public/`.
3. Build with `VIS_WEB_BRAND`. Relative paths start at `apps/vis-companion`.

   ```bash
   cd apps/vis-companion
   npm ci
   VIS_WEB_BRAND=/path/to/brand.json npm run build:web
   ```

4. To serve the build, set `VIS_WEB_DIR` to `apps/vis-companion/dist-web` before starting the gateway.

- [Install or serve a web build](distributions.md)
- [Run a shared gateway](gateway-service.md)

## Troubleshooting

| Problem | What to check |
| --- | --- |
| The page shows the old brand | Reload the page. |
| The build stops with a `VIS_WEB_BRAND` error | Fix the key named in the error. |
| The gateway rejects the theme | Check that `base` names a Vis theme and that every key in `colors` is a `--vis-color-*` name from the list. Older names such as `--bg` need the `--vis-color-` prefix. |
| The header has no icon links | Widen the window past 640 pixels. |
