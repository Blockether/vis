# Companion and each other UI

## Rules
- `apps/vis-companion/src/components/<Name>/<Name>.tsx`: everything that takes its data by props. One folder for each.
  The file exports `<Name>`, alone or with its parts, such as `Tabs` and `TabList`. Any other component gets its own folder.
  `Icons` is the one set of many.
  Its tests and private helpers live beside it. Export the public API from `index.ts`.
  Import named exports from the folder, such as `import { Button } from '@/components/Button'`.
  Local examples can import their sibling implementation directly.
  Its `<Name>.example.tsx` puts it in the design system. `npm run lint` and each build stop when a folder breaks one of these rules.
- `<Name>/<Name>.css` holds all style of one component or scene: its local overrides, its private
  `--layout-*` names, its slot colours and its rules. List the file in `src/components.css`; never import CSS from a `.tsx`.
  What two folders use stays shared: `tokens.css` (scales, heights, effects), `layout.css` (edges, rows, touch reach),
  `typography.css` (type roles), `colors.css` (colour roles), `index.css` (page, scrolling, hosts).
- `src/scenes/<Name>/`: everything that talks to a gateway, or that draws something that does. A component never imports a scene.
  A hook that reads a gateway for a scene lives in `src/hooks/`.
- A helper of one component stays in its folder. Shared class roles and hooks of controls live in `src/lib/ui/`.
- Progress or a failure above the composer: add a line in `PhaseAndQueue` of `SessionFooter.tsx`.
  A running turn folds it into the ring beside the queue. Never a new row component.
- Use `Button` for actions. Pass `copy` and `label` for clipboard actions. Keep task state in a hook or its owner.
  Show actions in their existing examples. A different verb or icon does not need another gallery entry.
- Use `Input` for text and `Input multiline` for notes. Use `bare` only inside a custom frame.
  Use `FileInput` from the same module for file pickers. It resets before calling `onFiles`.
  Use `SearchTrigger` from `SearchInput` to open search. Group related toggles with `ToggleGroup`.
- Use shared corner roles. Keep square defaults outside Modern. No pills.
- Define shared roles in `src/tokens.css`. Override them with an unlayered `:root` rule.
  Colours: `--palette-<role>` in `src/lib/themes.generated.css`. Gateway branding uses `--vis-color-<role>` on the wire.
  A theme sets nine main colours. Derive all others from them with `var`, `color-mix` or `oklab(from ...)`, never a plain value.
  Icons take a role (`iconSize`), never a size.
- Keep label weight fixed on hover, focus, press, preview and selection.
- Icon buttons: glyph only. No background, border, box, shadow or padding on icons or toolbars.
  Use ink colour for hover, pressed and selected states.
  The shared icon button has an invisible 44px reach. `icon-row` spaces a row of them, so neighbours split the gap.
  `row-reach` keeps the reach of a control inside its own row of a list.
  Tab names and their close actions share one background and foreground. Keep the cross visible on touch and keyboard.
- Apply these rules to mockups too. Test rendered controls, including open and active states.
- For every UI change, inspect the rendered result on desktop and mobile in light and dark themes.
  Check alignment, spacing, hierarchy, clipping and interactive states. Fix visible issues and inspect again before pushing.
- Use the generated types of `src/lib/wire.generated.ts`. Never `Record<string, unknown>` or `as unknown as`.
- Companion relay: no device tokens or OAuth callbacks.
- Take the client of a gateway from `clientFor(conn)`: the list and the open session then share their reads.

## Design system

Open [the design system](http://127.0.0.1:15274/) on the dev machine. It shows each folder of `src/components/`
with Companion's stylesheet, and nothing else: no scenes, no proposals. `#button` opens the section of `Button`.
Search the left navigation by component, slot or variable. On a phone the sidebar icon opens navigation.
The header icon cycles through Auto, Light and Dark. Variables shows the theme values and copies CSS references.
All variables has two groups. Global holds the nine base colours and the typography, spacing and height scales.
Semantic holds the derived colours and interface roles, including icons, effects and control shapes.
Search across both groups. Clearing the query restores their previous expansion state.
Script shows the source.

The example stands beside the component, in `<Name>.example.tsx`:

```tsx
import { useState } from 'react';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { Button } from './Button';

export const group = 'Controls';

export default function ButtonExample() {
  const style = useVariants('Default', 'Outline');
  const [disabled, setDisabled] = useState(false);
  return (
    <Example component="Button" summary="Choose a style and try disabling the button." variants={style}>
      <Preview controls={<Checkbox checked={disabled} onCheckedChange={setDisabled}>Disabled</Checkbox>}>
        <Button variant={style.selected === 'Outline' ? 'outline' : 'default'} disabled={disabled}>Retry</Button>
      </Preview>
    </Example>
  );
}
```

`group` is one of `src/design/groups.ts`. Show the states that ship, including disabled, busy, empty and error.
Keep one live example. Use `useVariants` for mutually exclusive modes and `Preview` for independent options.
Keep the options available when the sample is disabled. Keep state local and pass data through props.
Use separate rows when the reader needs to compare items side by side.

Run `npm run test:design` in `apps/vis-companion` while the dev web is up. It checks that each component draws,
that nothing is clipped, that text has 3:1 contrast, that no touch area covers a neighbour, the page itself and
the production build. `node scripts/check-design.mjs Button Tabs` checks
two sections. Look at a changed component on phone and desktop in light and dark, also open, hovered and focused.
Check a changed screen in the running app.

The browser checks of whole screens open `tests/pages/index.html?page=RunCases&state=open`. A page there exists only
for a check in `scripts/`. Data that tests and these pages share is in `src/test-data/`.

For Visualize comparisons, export the real control or screen as the unchanged reference.
`npm run design:fragment -- --page RunCases --state closed --selector .transcript-column --out steps.html` reads the
same design server. Leave out `--page` for a section of the design system. Select one complete subtree, including its layout and typography classes.
The static fragment includes real DOM, SVGs, responsive CSS and the local Latin fonts.
Add `--variant "Compact=compact.css"` once per proposal to compare CSS overrides on the same DOM.
The first copy always keeps the original styles.
React handlers, portals and external assets stay in the app. Use compact, self-contained specimens.
For interactive alternatives, use `openDesign` and `designMarkup` from `scripts/design-fragment.mjs`
to capture each state. Share one `designTemplate` with `designStyles`, call `mount` for each copy
and apply only the proposed changes. `test:design` compares the exported transcript pixel for
pixel with Companion in both themes at phone and desktop widths.

The gallery and plugin SDK share `themeLayers` in `src/design/properties.ts`. Only `src/tokens.css`
and `src/lib/themes.generated.css` supply public properties. Use scoped selectors for local changes.
Keep the two layers disjoint and the total
between 150 and 200. Run `npm run gen:plugin-theme` after changing the shared sheets.
Plugins link the checkout root as `vis-sdk-ts`. Import source by name with `vis-sdk-ts/components/Button`,
`vis-sdk-ts/lib/utils` or `vis-sdk-ts/hooks/<name>`. Import `vis-sdk-ts/styles.css` directly in the plugin view.
See the [plugin guide](../../plugins/README.md) for setup. Run `npm test` in `plugins/`
to rebuild the public example and test the SDK. Keep personal plugins in `~/.vis/plugins/<id>/`.
[Vis Docs](http://127.0.0.1:15274/docs/), [Vis Plugin SDK](http://127.0.0.1:15274/sdk/) and the design system share
`DesignLayout`, the manual fonts and the appearance controls. One Vite process watches all three.
Saving a manual page refreshes Docs and its search index. Saving a contract or binding refreshes
the SDK catalog that reads it. Shared components update through Vite. Run
`npm --prefix apps/vis-docs run build` to generate the public site.
Plugin API opens first. Edit the notice to compare session calls and a React panel dispatch. Search by language
for shared calls from `vis_lang::CALLS`, or enter a plugin method. Switch to [HTTP](http://127.0.0.1:15274/sdk/#http/index)
to search gateway routes and wire types separately. Both modes support browser history.
With Companion dependencies installed, run
`npm run sdk:map -- --open` at the repository root for an offline copy. Use `--out /tmp/vis-sdk.html` to choose a file.

## Theme typography

Set public names on `:root` in an unlayered rule or on the root style. Remove an override to restore
the active theme. Shared defaults live in `src/tokens.css`.
`src/typography.css` maps them to the existing type roles.

- Set `--font-app` and `--font-code` to font stacks. Modern uses the desktop system font.
  Set `--font-size-adjust` to the x-height ratio or `none`. Modern matches JetBrains Mono at 0.55.
- Pair `--text-<step>` with `--leading-<step>`. Use lengths for both. Layout uses the line
  heights in calculations. The steps are chip, meta, ui, body, title, message, subhead, head and display.
- Set `--weight-<role>` for regular, label, heading, strong, brand and display.
- Scope local typography to the element. Target portalled menu items separately.
  Diagrams and visualization frames share the message size.
  Visualization frames take their font when the frame opens.

For example, set the body size for the app and use a larger draft. Keep the transcript at the body size.

```css
:root {
  --text-body: 14px;
  --leading-body: 21px;
}
.type-composer {
  font-size: 16px;
  line-height: 24px;
}
```

Keep the phone input minimum and touch targets intact.
Run `npm run test:typography` and `npm run test:spacing` in `apps/vis-companion` to check the cascade,
component isolation, reset and layout on phone, tablet and desktop.

## Theme layout

Set lengths on `:root` as for typography. Remove them to restore the current theme and density.
Components use the private `--layout-*` names for spacing.

- The shared spacing steps are `--space-xs`, `--space-sm`, `--space-md`, `--space-lg`, `--space-xl` and `--space-xxl`.
  Intermediate padding follows the neighbouring steps. Use `--edge`, `--row-gap` and `--section-gap`
  for pane insets and gaps. The queue and draft share the composer inset.
- Layout has three heights. Use the same names in Companion and the plugin SDK.
  Regenerate the SDK with `node scripts/gen-plugin-theme.mjs` from Companion.
  Replace old component height overrides and rebuild plugins that use them.
- `--control-radius` and `--surface-radius` set the two corner defaults. Use scoped selectors for exceptions. The composer starts
  square in every theme. Icon buttons and full screens stay flat.
- The pointer sets control heights. Section gaps follow width. Preserve safe areas and
  touch targets. Keep the offscreen session height in sync with its visible row.

| Token | Mouse | Touch | Use |
|---|---:|---:|---|
| `--height-lg` | 28px | 28px | Headers, tabs and navigation rows |
| `--height-md` | 28px | 28px | Buttons, inputs, pickers and sliders |
| `--height-sm` | 24px | 28px | Small actions and transcript rows |

```css
:root {
  --edge: 14px;
  --height-md: 36px;
}
:root .search-band {
  border-radius: 6px;
}
```

Run `npm run test:layout` for the defaults, component overrides and reset in Chromium and WebKit.

## Narrow windows

A narrow desktop window keeps mouse heights. A touch tablet keeps touch heights.
Allow 44px of vertical reach for touch. Reserve space for invisible hit areas.
Stacked targets can grow to fill that space. Text can wrap.

The viewport sets icon sizes. Touch conversations use their own width for
the transcript and composer. Below 480px of height a wide touch conversation
also uses the phone step.

| Width | Action icon | Row icon | Small mark |
|---|---:|---:|---:|
| Below 360px | 16 | 14 | 12 |
| 360 to 639px | 18 | 15 | 13 |
| 640px and up, touch | 20 | 16 | 14 |
| 640px and up, mouse | 16 | 14 | 12 |

Below 640px the chip and small label steps are 10px and the meta step is 11px.
Their line heights stay. Theme and Mode share a picker width (176px,
160px below 360px). They stack when their panel is narrower than 32rem.
The available width of the activity list determines where step details appear.

- Give each shared UI file a named slot. Bind it to a shared role and keep slot overrides local.
- For a new size, inherit a shared role or give it a width rule. Record an intentional
  fixed size in the size test with its group. `npm run lint` runs the token checks.
- Run `npm run test:layout` for Chromium and WebKit. It checks the Settings dialog,
  touch reach, menu bounds and both sides of each breakpoint. Include new phone
  controls in `scripts/check-phones.mjs`. Compare the session list and panel tabs
  with Settings in `scripts/check-sidebars.mjs`. Cover the session header, composer and
  transcript in `scripts/check-session-sizes.mjs`. Resize the same session through
  portrait, landscape, split panes and desktop sizes.

## Shared dimensions and effects

Group values by what should change together. A value of one component stays in its sheet.
Resolve local and density fallbacks at the control. A matching pixel count alone does not
make two roles interchangeable.

- Use the spacing scale for gaps and insets. Keep row heights, minimum widths and touch
  targets independent. Changing `--space-lg` must not resize a field or a settings row.
  Use `--height-lg` for pane headers and `--status-mark-size` for status dots.
- Derive the range thumb offset from the track and thumb sizes.
  For a virtual list or a menu, keep the JavaScript measurement and the CSS
  dimension together before exposing a new setting.
- Set `--float-shadow` once. Use `data-shadow` for a custom layer that needs only the matching shadow.
  Focus, selection, the crop mask and the added-line rail have separate roles.
- Use `--focus-width` and `--focus-thin-width` for keyboard focus. The two-tone
  inset uses twice the focus width for its outer edge. Keep focus indicators separate from structural borders.
- `--disabled-opacity` sets the shared default for dimmed controls. Keep disabled states with full contrast intact.
- CSS transitions use `--control-duration` by default. Panels, sheets and zoom have
  separate durations. Keep reduced motion. A transition that drives a state change must
  support a zero duration before a theme can own it.

Run `npm run test:layout` to check fallback, override and reset in both engines.
The token tests also cover the minimum heights of shared controls, focus, opacity and shadows.

## Theme icons and colours

Use the five icon roles in `lib/ui/classes.ts`. Action is a toolbar glyph. Row leads an item.
Mark is a small indicator. Chip sits next to a short label. Text follows the local font size.
The icon size and the hit target are independent.

- Set `--icon-action`, `--icon-row`, `--icon-mark`, `--icon-chip` or `--icon-text`
  on the root. The transcript and live status inherit the width scale once.
- Use shared palette roles for slot colours. Icon buttons keep their bare faces.
  The host translates palette names at the gateway boundary.
- Run `npm run test:layout` for component isolation, nested icons, hit targets and reset.
  Use the families in `appearance.ts`. Hide Mode for E-Ink. Keep gateway branding bases out of the picker.
  Match the first frame in `index.html` to the catalog.

```css
:root {
  --icon-row: 16px;
  --icon-action: 20px;
}
[data-slot="select-trigger"] {
  color: var(--palette-fg);
}
.search-band {
  background: var(--palette-surface);
}
```

The theme editor format, storage and brand precedence remain open.

## Tests
- Companion tests mock only the edges: browser, Capacitor and network. Never mock our own modules to skip them.
  - Gateway: `mockGateway({ settings: ... })` from `src/test-gateway.ts`. Name routes, never write `/v1/...` in a test.
    A new route goes in `ROUTES`; a test checks it against the contract. Leave old `fetch` stubs until you edit the test.
  - Phone: `vi.mock('@capacitor/core')` with no factory, then set `phone` from `src/test-phone.ts`.
  - Rows: `src/test-wire.ts`. Storage is there for each test. Waits: `skipWaits()` from `src/test-clock.ts`.
  - A mock that a second file needs moves to `__mocks__/` or `src/test-*.ts`.
