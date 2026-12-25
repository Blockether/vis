# vis-companion dependencies

Sizes are minified and gzipped.

| Name | Reason | Size cost |
| --- | --- | --- |
| `lucide-react` | Shared icons for controls, files, loading and test results. | About 40 KB for the mapped icons and wrappers, measured with Rolldown and gzip. |
| `clsx` | `cn()` joins conditional class names. | About 0.3 KB. |
| `tailwind-merge` | `cn()` removes a class when a later class sets the same property, so a caller can change a component class. | About 8 KB. |
| `class-variance-authority` | `cva()` gives each component its `variant` and `size` classes. | About 0.5 KB. |
| `@radix-ui/react-slot` | `asChild`: a component gives its props and classes to its child element. | About 1 KB. |
| `@radix-ui/react-switch` | `Switch`: the switch role, keyboard and form value. | About 2 KB, with Radix parts that the other Radix packages share. |
| `@radix-ui/react-checkbox` | `Checkbox`: the checkbox role, the mixed state, keyboard and form value. | About 2 KB, with shared Radix parts. |
| `@lobehub/icons-static-svg` | Provider logos in the usage bar. | About 4.5 KB for eight SVGs. |
| `oxlint` | Lint the app, its tests and its scripts with the shared rules in `tools/oxlint.json`. | None: development only, and React Doctor already installs it. |

The markdown renderer (`apps/vis-companion/src/lib/markdown-render.ts`) uses the parts of
`react-markdown` by name. They were already in the bundle through `react-markdown`, so they add nothing.

| Name | Reason | Size cost |
| --- | --- | --- |
| `unified` | One frozen processor for each kind of markdown, made once. | None: same version as `react-markdown`'s. |
| `remark-parse` | Parses markdown into a syntax tree. | None: same version as `react-markdown`'s. |
| `remark-rehype` | Turns the syntax tree into an HTML tree, which the renderer keeps. | None: same version as `react-markdown`'s. |
| `hast-util-to-jsx-runtime` | Builds React elements from a kept HTML tree with the components of each render. | None: same version as `react-markdown`'s. |
| `html-url-attributes` | The attributes that hold URLs, for the same URL check as `react-markdown`. | None: same version as `react-markdown`'s. |
| `unist-util-visit` | Walks the HTML tree once before it is kept. | None: same version as `react-markdown`'s. |
| `remark-math@6.0.0` | Parse inline and display math before Markdown handles escapes. | 1.3 KiB plugin source plus the math syntax extensions. |
| `rehype-katex@7.0.1` | Render formulas in the cached message tree. | 4.1 KiB plugin source plus HTML helpers. |
| `katex@0.16.47` | Typeset math offline with local fonts. | 266 KiB minified JS, 23 KiB CSS and 254 KiB WOFF2 fonts. |

## Bundled fonts

| Package | Reason | Size cost |
| --- | --- | --- |
| `@fontsource-variable/atkinson-hyperlegible-mono@5.3.1` | Offline code face for the Braille preset | 59 KB of WOFF2 files |
| `@fontsource-variable/atkinson-hyperlegible-next@5.3.1` | Offline text face for the Braille preset | 111 KB of WOFF2 files |
| `@fontsource-variable/inter@5.3.2` | Fallback for missing glyphs | 453 KB of WOFF2 files |
| `@fontsource-variable/dm-sans@5.3.1` | Offline text face for the DM Sans preset | 116 KB of font files |
| `@fontsource-variable/fira-code@5.3.1` | Offline code face for the Fira Code preset | 110 KB of font files |
| `@fontsource-variable/geist@5.3.1` | Offline text face for the Geist preset | 172 KB of font files |
| `@fontsource-variable/geist-mono@5.3.1` | Offline code face for the Geist Mono preset | 148 KB of font files |
| `@fontsource-variable/manrope@5.3.2` | Offline text face for the Manrope preset | 74 KB of font files |
| `@fontsource-variable/nunito@5.3.1` | Offline text face for the Nunito preset | 288 KB of font files |
| `@fontsource-variable/rubik@5.3.1` | Offline text face for the Rubik preset | 254 KB of font files |
| `@fontsource-variable/schibsted-grotesk@5.3.1` | Offline text face for the Schibsted Grotesk preset | 140 KB of font files |
| `@fontsource/dm-mono@5.3.1` | Offline code face for the DM Mono preset | 133 KB of font files |
| `@fontsource/ibm-plex-mono@5.3.2` | Offline code face for the IBM Plex Mono preset | 326 KB of font files |

## Build

| Name | Reason | Size cost |
| --- | --- | --- |
| `oxc-transform-react@0.164.0` | React Compiler in Rust for the app build, its unit tests and `scripts/react-compiler-lint.mjs`. The web build takes 0.8 s, not 13 s with Babel. | 11.6 MB on disk with the binary of one platform, zero bundled bytes |

`oxc-transform-react` is new, so its version is exact. Before an update, read its fixes for wrong code
and run all unit tests: they run compiled code.
