# Companion and each other UI

## Rules
- `apps/vis-companion/src/components/<Name>/<Name>.tsx`: everything that takes its data by props. One folder for each.
  The file exports `<Name>`, alone or with its parts, such as `Tabs` and `TabList`. Any other component gets its own folder.
  `Icons` is the one set of many.
  Its tests and private helpers live beside it. Import `@/components/Button/Button`; there are no index files.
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
- Use shared corner roles. Keep square defaults outside Modern. No pills.
- Public style variables: `--<role>` in `@layer base` on `:root`, with a touch and a mouse value. Each has one home:
  the sheet of its component, or `src/tokens.css` when more than one uses it. A user overrides it with an unlayered `:root` rule.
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
Script shows the source. An unset override shows `initial`: the component supplies the fallback.

The example stands beside the component, in `<Name>.example.tsx`:

```tsx
import { Example, Row } from '@/design/Example';
import { Button } from './Button';

export const group = 'Controls';

export default function ButtonExample() {
  return (
    <Example component="Button" summary="A press does one thing at once.">
      <Row label="outline"><Button variant="outline">Retry</Button></Row>
      <Row label="disabled"><Button variant="outline" disabled>Retry</Button></Row>
    </Example>
  );
}
```

`group` is one of `src/design/groups.ts`. Show the states that ship: disabled, busy, empty, error. Keep state local and
give data by props. Use `variants` of `Example` for alternative views of one control.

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
and `src/lib/themes.generated.css` supply public properties. Component and scene sheets can use
private overrides without adding names to the SDK. Keep the two layers disjoint and the total
between 150 and 200. Run `npm run gen:plugin-theme` after changing the shared sheets.
Run `npm test` in `plugins/` to rebuild and test the distributed Kanban.

## Theme typography

Set public names on `:root` in an unlayered rule or on the root style. Remove an override to restore
the active theme. The defaults stand in `@layer base`: shared ones in `src/tokens.css`, including Modern,
and those of a component in its own sheet.
`src/typography.css` maps them to the existing type roles.

- Set `--font-app` and `--font-code` to font stacks. Modern uses the desktop system font.
  Set `--font-size-adjust` to the x-height ratio or `none`. Modern matches JetBrains Mono at 0.55.
- Pair `--text-<step>` with `--leading-<step>`. Use lengths for both. Layout uses the line
  heights in calculations. The steps are chip, meta, ui, body, title, message, subhead, head and display.
- Set `--weight-<role>` for regular, label, heading, strong, brand and display.
- Each of transcript, composer, search, picker and model-picker has a font, text, leading and weight
  override. Use `--picker-selected-weight` for the selected value. A picker includes its menu.
  On phones the small transcript labels still use the ui step. Code keeps its own face.
- Diagrams, visualization frames and image annotations read separate roles in the sheets of
  `MermaidBlock`, `Visualization` and `AnnotationLayer`.
  Visualization frames take their font when the frame opens.

For example, set the body size for the app and use a larger draft. Keep the transcript at the body size.

```css
:root {
  --text-body: 14px;
  --leading-body: 21px;
  --composer-text: 16px;
  --composer-leading: 24px;
}
```

Component overrides start at `initial`. Resolve their fallback locally. Keep the phone input minimum
and touch targets intact.
Run `npm run test:typography` and `npm run test:spacing` in `apps/vis-companion` to check the cascade,
component isolation, reset and layout on phone, tablet and desktop.

## Theme layout

Set lengths on `:root` as for typography. Remove them to restore the current theme and density.
Keep component defaults at `initial` when they inherit a shared value. Resolve fallbacks in
`src/layout.css` or in the sheet of the component. Components use the private `--layout-*` names for spacing.

- The shared spacing steps are `--space-xs`, `--space-sm`, `--space-md`, `--space-lg`, `--space-xl` and `--space-xxl`.
  Intermediate padding follows the neighbouring steps. Use `--edge`, `--row-gap` and `--section-gap`
  for pane insets and gaps. Override one component with names such as `--search-margin`,
  `--transcript-inset` or `--composer-inset`. The queue and draft share the composer inset.
- Layout has three heights. Use the same names in Companion and the plugin SDK.
  Regenerate the SDK with `node scripts/gen-plugin-theme.mjs` from Companion.
  Replace old component height overrides and rebuild plugins that use them.
- `--control-radius` and `--surface-radius` set the two corner defaults. Use a component
  role such as `--button-radius` or `--menu-radius` for exceptions. The composer starts
  square in every theme. Icon buttons and full screens stay flat.
- The pointer sets control heights. Section gaps follow width. Preserve safe areas and
  touch targets. Keep the offscreen session height in sync with its visible row.

| Token | Mouse | Touch | Use |
|---|---:|---:|---|
| `--height-lg` | 28px | 32px | Headers, tabs and navigation rows |
| `--height-md` | 28px | 32px | Buttons, inputs, pickers and sliders |
| `--height-sm` | 24px | 32px | Small actions and transcript rows |

```css
:root {
  --edge: 14px;
  --height-md: 36px;
  --search-radius: 6px;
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
Their line heights stay. Theme and Mode share `--settings-picker-width` (176px,
160px below 360px). They stack when their panel is narrower than 32rem.
`--composer-model-inset` moves the model label and its divider together.
The available width of the activity list determines where step details appear.

- Give each shared UI file a named slot. Bind it to a shared role and keep slot overrides local.
  Bind the slot in `@layer component-colors` of its own sheet. A wrapper can use its own marker on the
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

Group values by what should change together. A value of one component stays in its sheet.
Resolve local and density fallbacks at the control. A matching pixel count alone does not
make two roles interchangeable.

- Use the spacing scale for gaps and insets. Keep row heights, minimum widths and touch
  targets independent. Changing `--space-lg` must not resize a field or a settings row.
  Use `--height-lg` for pane headers and `--status-mark-size` for status dots.
- A range uses `--range-thumb-size` and `--range-track-size`. Derive the offset from
  both dimensions. For a virtual list or a menu, keep the JavaScript measurement and the CSS
  dimension together before exposing a new setting.
- Set `--float-shadow` once. Menus, popovers, dialogs, windows, tooltips and toasts can
  override it: each sheet binds its own shadow to `--_shadow`. Use `data-shadow` for a custom layer that needs only the matching shadow.
  Focus, selection, the crop mask and the added-line rail have separate roles.
- Use `--focus-width` and `--focus-thin-width` for keyboard focus. The two-tone
  inset uses twice the focus width for its outer edge. Keep focus indicators separate from structural borders.
- `--disabled-opacity` sets the shared default for dimmed controls. A role such as
  `--disabled-choice-opacity` wins over it. Keep disabled states with full contrast intact.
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
- Use `--<component>-icon-<role>` for an exact size. A nested control inherits the surrounding
  size by default. Bind the roles in the sheet of the component. Check the rendered glyph and its button.
- Every named slot needs a colour control in the sheet of its component. Use a foreground, background,
  border or accent that the component paints. Leave the default at `initial`.
  Use `revert-layer` to restore the palette and state. Icon buttons keep their bare faces.
  The host translates palette names at the gateway boundary.
- Run `npm run test:layout` for component isolation, nested icons, hit targets and reset.
  Use the families in `appearance.ts`. Hide Mode for E-Ink. Keep gateway branding bases out of the picker.
  Match the first frame in `index.html` to the catalog.

```css
:root {
  --icon-row: 16px;
  --search-icon-row: 18px;
  --composer-icon-action: 20px;
  --select-trigger-foreground: var(--palette-fg);
  --search-background: var(--palette-surface);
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
