# vis-companion dependencies

The rows are the npm packages that the shadcn/ui component registry
(`apps/vis-companion/src/components/ui/`) adds. Sizes are minified and gzipped.

| Name | Reason | Size cost |
| --- | --- | --- |
| `clsx` | `cn()` joins conditional class names. | About 0.3 KB. |
| `tailwind-merge` | `cn()` removes a class when a later class sets the same property, so a caller can change a component class. | About 8 KB. |
| `class-variance-authority` | `cva()` gives each component its `variant` and `size` classes. | About 0.5 KB. |
| `@radix-ui/react-slot` | `asChild`: a component gives its props and classes to its child element. | About 1 KB. |
| `@radix-ui/react-switch` | `Switch`: the switch role, keyboard and form value. | About 2 KB, with Radix parts that the other Radix packages share. |
| `@radix-ui/react-checkbox` | `Checkbox`: the checkbox role, the mixed state, keyboard and form value. | About 2 KB, with shared Radix parts. |
| `@lobehub/icons-static-svg` | Provider logos in the usage bar. | About 4.5 KB for eight SVGs. |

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

## Bundled fonts

| Package | Reason | Size cost |
| --- | --- | --- |
| `@fontsource-variable/inter@5.3.2` | Default text font, available offline | 453 KB of WOFF2 files |

## Optional fonts

Companion loads Latin and Latin Extended in regular and italic from jsDelivr
when selected. The files add no bytes to the app bundle.

| Fontsource package | Reason | Download |
| --- | --- | --- |
| `@fontsource-variable/geist@5.3.1` | Sans serif for text | 95 KB |
| `@fontsource-variable/source-sans-3@5.3.2` | Text pair for Source Code Pro | 177 KB |
| `@fontsource-variable/source-code-pro@5.3.2` | Code pair for Source Sans 3 | 112 KB |
| `@fontsource-variable/roboto-mono@5.3.1` | Monospaced alternative for code | 115 KB |
