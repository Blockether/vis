# Companion and each other UI

## Rules
- Controls: `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Progress or a failure above the composer: add a line in `PhaseAndQueue` of `SessionFooter.tsx`.
  A running turn folds it into the ring beside the queue. Never a new row component.
- Use shared corner roles. Keep square defaults outside Modern. No pills.
- Public style variables: `src/tokens.css` only, named `--vis-<role>`, with a touch and a mouse value.
  Colours: `--vis-color-<role>` in `src/lib/themes.generated.css`. The gateway accepts the same names.
  A theme sets nine main colours. Derive all others from them with `var`, `color-mix` or `oklab(from ...)`, never a plain value.
  Icons take a role (`iconSize`), never a size.
- Keep label weight fixed on hover, focus, press, preview and selection.
- Icon buttons: glyph only. No background, border, box, shadow or padding on icons or toolbars.
  Use ink colour for hover, pressed and selected states. Space icons with row gap.
  Use the shared icon button for an invisible hit area.
  Tab names and their close actions share one background and foreground. Keep the cross visible on touch and keyboard.
- Apply these rules to mockups too. Test rendered controls, including open and active states.
- For every UI change, inspect the rendered result on desktop and mobile in light and dark themes.
  Check alignment, spacing, hierarchy, clipping and interactive states. Fix visible issues and inspect again before pushing.
- Use the generated types of `src/lib/wire.generated.ts`. Never `Record<string, unknown>` or `as unknown as`.
- Companion relay: no device tokens or OAuth callbacks.
- Take the client of a gateway from `clientFor(conn)`: the list and the open session then share their reads.

## Design system

Open [the design system](http://127.0.0.1:15274/) on the dev machine. It uses Companion's
stylesheet and React controls. Search the left navigation by component, slot, variable or screen
state. On a phone the sidebar icon opens navigation. The header shares the Settings pickers.
Mode comes first and the theme family stays on the right.
Use Variables to inspect theme values and copy CSS references. Script shows the highlighted TSX and copies the original source.
Press the same control again to return to the example. Variant tabs keep the current input.
An unset override shows `initial`. The control supplies the fallback.

Each new shared control needs a live example. Add a default export to
`apps/vis-companion/src/design/<name>.example.tsx`. Vite discovers it and the sidebar reads
the section name. Give it a unique id and the stems of its real files in `src/components/ui/`.
Include disabled, active and error states where relevant. Keep state local.

```tsx
import { Button } from '../components/ui/button';
import { Example } from './Example';

export default function Retry() {
  return (
    <Example id="retry" title="Retry" summary="Repeat a failed action." files={['button']}>
      <Button variant="outline">Retry</Button>
      <Button variant="outline" disabled>Retry</Button>
    </Example>
  );
}
```

Use the `variants` prop of `Example` for alternative views of one control. Pass choices, selected and onSelect.
Keep design proposals outside the catalogue. Show controls and states that ship in Companion.
Register current Companion screens and dialogs in `src/look/registry.ts`. Use the real screen or its harness.
Keep isolated layouts for automated measurements in `src/look/layout-fixtures.ts` instead.
Layout checks and fragment exports can load those fixtures. The design check compares shared controls with a production build in memory.
Expand it under Screens to interact inline. Full screen opens that state alone.

Run these in `apps/vis-companion` while the dev web is up.

```sh
npm run test:design
npm run design:shot
npm run design:shot -- button search-input
npm run design:shot -- checkbox --script
npm run design:shot -- button --variables --device phone --theme blockether-dark
npm run design:shot -- --scene Settings --state navigation
npm run design:fragment -- --fixture RunCases --state closed --selector .transcript-column --out design-shots/steps.html
```

The screenshot command reads port 15274. It saves PNGs to `design-shots/` for phone and
desktop in light and dark by default. Inspect all four and test open, hover, focus and pressed
states. The design check verifies coverage of shared controls, clipping, interactions and an
inline screen. For changes to an actual screen, check it in the running app as well.

For Visualize comparisons, export the real control or scene as the unchanged reference.
`design:fragment` reads the same design server. Choose a catalogue selector, a `--scene`
or a layout `--fixture`. Select one complete subtree, including its layout and typography classes.
The static fragment includes real DOM, SVGs, responsive CSS and the local Latin fonts.
Add `--variant "Compact=compact.css"` once per proposal to compare CSS overrides on the same DOM.
The first copy always keeps the original styles.
React handlers, portals and external assets stay in the app. Use compact, self-contained specimens.
For interactive alternatives, use `openDesign` and `designMarkup` from `scripts/design-fragment.mjs`
to capture each state. Share one `designTemplate` with `designStyles`, call `mount` for each copy
and apply only the proposed changes. `test:design` compares the exported transcript pixel for
pixel with Companion in both themes at phone and desktop widths.

The gallery and plugin SDK read public properties from `src/tokens.css` and
`src/lib/themes.generated.css`. After adding or removing a property, run
`npm run gen:plugin-theme`. Typecheck verifies the generated names in `plugins/sdk/`.

## Theme typography

Set public names on `:root` in an unlayered rule or on the root style. Remove an override to restore
the active theme. `src/tokens.css` holds the defaults in `@layer base`, including Modern.
`src/typography.css` maps them to the existing type roles.

- Set `--vis-font-app` and `--vis-font-code` to font stacks. Modern uses the desktop system font.
  Set `--vis-font-size-adjust` to the x-height ratio or `none`. Modern matches JetBrains Mono at 0.55.
- Pair `--vis-text-<step>` with `--vis-leading-<step>`. Use lengths for both. Layout uses the line
  heights in calculations. The steps are chip, meta, ui, body, title, message, subhead, head and display.
- Set `--vis-weight-<role>` for regular, label, heading, strong, brand and display.
- Each of transcript, composer, search, picker and model-picker has a font, text, leading and weight
  override. Use `--vis-picker-selected-weight` for the selected value. A picker includes its menu.
  On phones the small transcript labels still use the ui step. Code keeps its own face.
- Diagrams, visualization frames and image annotations read separate roles in `tokens.css`.
  Visualization frames take their font when the frame opens.

For example, set the body size for the app and use a larger draft. Keep the transcript at the body size.

```css
:root {
  --vis-text-body: 14px;
  --vis-leading-body: 21px;
  --vis-composer-text: 16px;
  --vis-composer-leading: 24px;
}
```

Component overrides start at `initial`. Resolve their fallback locally. Keep the phone input minimum
and touch targets intact.
Run `npm run test:typography` and `npm run test:spacing` in `apps/vis-companion` to check the cascade,
component isolation, reset and layout on phone, tablet and desktop.

## Theme layout

Set lengths on `:root` as for typography. Remove them to restore the current theme and density.
Keep component defaults at `initial` when they inherit a shared value. Resolve fallbacks in
`src/layout.css`. Components use the private `--layout-*` names for spacing.

- `--vis-space-*` sets the shared scale. Use `--vis-edge`, `--vis-row-gap` and `--vis-section-gap`
  for pane insets and gaps. Override one component with names such as `--vis-search-margin`,
  `--vis-transcript-inset` or `--vis-composer-inset`. The queue and draft share the composer inset.
- `--vis-control-height` sizes buttons. `--vis-compact-height` sizes search,
  single-line inputs and standard selects. Override inputs with `--vis-field-height`
  or search with `--vis-search-height`. Use `--vis-choice-height` for checkboxes, segments and ranges.
  Settings, projects, sessions and files share `--vis-navigation-row-height`.
  The default is 44px on touch and 32px with a fine pointer. Use
  `--vis-settings-row-height`, `--vis-project-row-height` or `--vis-session-row-height`
  to override one group. File rows follow sessions.
- `--vis-control-radius` and `--vis-surface-radius` set the two corner defaults. Use a component
  role such as `--vis-button-radius` or `--vis-menu-radius` for exceptions. The composer starts
  square in every theme. Icon buttons and full screens stay flat.
- A fine pointer shortens list rows even in a narrow window. Compact desktop controls need both
  a fine pointer and 640px of width. Section gaps follow width alone. Preserve safe areas and
  touch targets. Keep the offscreen session height in sync with its visible row.

```css
:root {
  --vis-edge: 14px;
  --vis-control-height: 36px;
  --vis-search-radius: 6px;
}
```

Run `npm run test:layout` for the defaults, component overrides and reset in Chromium and WebKit.

## Narrow windows

Set the default scale and both phone widths in `src/tokens.css`. The breakpoint is the
viewport width. A narrow desktop window gets the same visible controls as a phone.
List density follows the pointer. A wide desktop keeps its compact controls even
when the conversation is narrow. Settings, the list, the session and its sidebar
align their headers to the viewport. Set `--vis-session-header-height` to override
the session bars together. On touch tablets the transcript and composer use the
conversation width and the same two phone steps. Below 480px of height a wide
touch conversation also uses the phone step.

| Width | Header | Input, search and picker | Action icon | Row icon | Small mark |
|---|---:|---:|---:|---:|---:|
| Below 360px | 36 | 32 | 16 | 14 | 12 |
| 360 to 639px | 40 | 36 | 18 | 15 | 13 |
| 640px and up, touch | 44 | 44 | 20 | 16 | 14 |
| 640px and up, mouse | 40 | 28 | 16 | 14 | 12 |

Below 640px the chip and small label steps are 10px and the meta step is 11px. Their line heights stay.

These are CSS pixels at the default root size. Keep 44px of vertical reach for touch.
The model picker is the exception: on a phone its rows are 36px and its sliders 28px.
Reserve space between rows for the invisible part. In Application, Theme, Mode and
Diagnostics share `--vis-application-row-height` (28px) at every viewport size.
Search settings shares it when the appearance controls are visible.
An explicit `--vis-picker-height` overrides this height. Use `--vis-diagnostics-row-height`
or `--vis-search-height` to override only the table or search. A diagnostics row has no hit target.
Theme and Mode share `--vis-settings-picker-width` (176px, 160px below 360px).
They stack in one column when their panel is narrower than 32rem.

The composer actions and status line use the conversation's compact height.
Override them separately with `--vis-composer-action-height` and `--vis-footer-height`.
`--vis-composer-model-inset` moves the model label and its divider together.
Expanded queue rows use the navigation height unless `--vis-queue-row-height` is set.
Steer is as tall as a chip (16px) unless `--vis-queue-action-height` is set.
Message headings, answer actions and tool rows share `--vis-transcript-row-height`.
Their default leaves room for the gaps on both sides of the touch target.
Use `--vis-activity-row-height` for tool rows alone. Their icons follow the row centre.
The available width of the activity list determines where step details appear.

- Give each new shared UI file a named slot and a public variable for its role.
  Bind the slot in `component-colors.css`. A wrapper can use its own marker on the
  shared control. Register that marker in `tokens.test.ts`.
- For a new size, inherit a shared role or give it a width rule. Record an intentional
  fixed size in the size test with its group. `npm run lint` runs the token checks.
- Run `npm run test:layout` for Chromium and WebKit. It checks the Settings dialog,
  touch reach, menu bounds and both sides of each breakpoint. Include new phone
  controls in `scripts/check-phones.mjs`. Compare the session list and panel tabs
  with Settings in `scripts/check-sidebars.mjs`. Cover the session header, composer and
  transcript in `scripts/check-session-sizes.mjs`. Resize the same session through
  portrait, landscape, split panes and desktop sizes.

## Shared dimensions and effects

Group values by what should change together. Keep the public defaults in `src/tokens.css`.
Resolve local and density fallbacks at the control. A matching pixel count alone does not
make two roles interchangeable.

- Use the spacing scale for gaps and insets. Keep row heights, minimum widths and touch
  targets independent. Changing `--vis-space-action` must not resize a field or a settings row.
  Use `--vis-pane-header-height` for pane headers and `--vis-status-mark-size` for status dots.
- A range uses `--vis-range-thumb-size` and `--vis-range-track-size`. Derive the offset from
  both dimensions. For a virtual list or a menu, keep the JavaScript measurement and the CSS
  dimension together before exposing a new setting.
- Set `--vis-float-shadow` once. Menus, popovers, dialogs, windows, tooltips and toasts can
  override it. Use `data-shadow` for a custom layer that needs only the matching shadow.
  Focus, selection, the crop mask and the added-line rail have separate roles.
- Use `--vis-focus-width` and `--vis-focus-thin-width` for keyboard focus. The two-tone
  inset uses twice the focus width for its outer edge. Keep focus indicators separate from structural borders.
- `--vis-disabled-opacity` sets the shared default for dimmed controls. A role such as
  `--vis-disabled-choice-opacity` wins over it. Keep disabled states with full contrast intact.
- CSS transitions use `--vis-control-duration` by default. Panels, sheets and zoom have
  separate durations. Keep reduced motion. A transition that drives a state change must
  support a zero duration before a theme can own it.

Run `npm run test:layout` to check fallback, override and reset in both engines.
The token tests also cover the minimum heights of shared controls, focus, opacity and shadows.

## Theme icons and colours

Use the five icon roles in `components/ui/classes.ts`. Action is a toolbar glyph. Row leads an item.
Mark is a small indicator. Chip sits next to a short label. Text follows the local font size.
The icon size and the hit target are independent.

- Set `--vis-icon-action`, `--vis-icon-row`, `--vis-icon-mark`, `--vis-icon-chip` or `--vis-icon-text`
  on the root. The transcript and live status inherit the width scale once.
- Use `--vis-<component>-icon-<role>` for an exact size. A nested control inherits the surrounding
  size by default. Keep the role bindings in `tokens.css`. Check the rendered glyph and its button.
- Every named slot needs a colour control in `component-colors.css`. Use a foreground, background,
  border or accent that the component paints. Leave the default at `initial` in `tokens.css`.
  Use `revert-layer` to restore the palette and state. Icon buttons keep their bare faces.
  Only the shared palette uses the gateway prefix `--vis-color-*`.
- Run `npm run test:layout` for component isolation, nested icons, hit targets and reset.
  Use the families in `appearance.ts`. Hide Mode for E-Ink. Keep gateway branding bases out of the picker.
  Match the first frame in `index.html` to the catalog.

```css
:root {
  --vis-icon-row: 16px;
  --vis-search-icon-row: 18px;
  --vis-composer-icon-action: 20px;
  --vis-select-trigger-foreground: var(--vis-color-fg);
  --vis-search-background: var(--vis-color-surface);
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
