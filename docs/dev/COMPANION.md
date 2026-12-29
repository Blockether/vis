# Companion and each other UI

## Rules
- Controls: `apps/vis-companion/src/components/ui/` (shadcn/ui style, one family per file).
- Square corners everywhere on phone and desktop, including controls, panels, menus and swatches. No pills.
- Public style variables: `src/tokens.css` only, named `--vis-<role>`, with a touch and a mouse value.
  Colours: `--vis-color-<role>` in `src/lib/themes.generated.css`. The gateway accepts the same names.
  A theme sets nine main colours. Derive all others from them with `var`, `color-mix` or `oklab(from ...)`, never a plain value.
  Icons take a role (`iconSize`), never a size.
- Keep label weight fixed on hover, focus, press, preview and selection.
- Icon buttons: glyph only. No background, border, box, shadow or padding on icons or toolbars.
  Use ink colour for hover, pressed and selected states. Space icons with row gap.
  Use the shared icon button for an invisible hit area.
- Apply these rules to mockups too. Test rendered controls, including open and active states.
- Companion relay: no device tokens or OAuth callbacks.
- Take the client of a gateway from `clientFor(conn)`: the list and the open session then share their reads.

## Theme typography

Set public names on `:root` in an unlayered rule or on the root style. Remove an override to restore
the active theme. `src/tokens.css` holds the defaults in `@layer base`, including Modern.
`src/typography.css` maps them to the existing type roles.

- Set `--vis-font-app` and `--vis-font-code` to font stacks.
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

Component overrides start at `initial`. Resolve their fallback locally. Setting a public name on a
descendant hides a root override. Keep the phone input minimum and touch targets intact.
Run `npm run test:typography` and `npm run test:spacing` in `apps/vis-companion` to check the cascade,
component isolation, reset and layout on phone, tablet and desktop.

Future work includes spacing, control heights, icons and corners. The phone transcript currently
sets icon sizes locally. The editor format, storage, density overrides and brand precedence remain open.

## Tests
- Companion tests mock only the edges: browser, Capacitor and network. Never mock our own modules to skip them.
  - Gateway: `mockGateway({ settings: ... })` from `src/test-gateway.ts`. Name routes, never write `/v1/...` in a test.
    A new route goes in `ROUTES`; a test checks it against the contract. Leave old `fetch` stubs until you edit the test.
  - Phone: `vi.mock('@capacitor/core')` with no factory, then set `phone` from `src/test-phone.ts`.
  - Rows: `src/test-wire.ts`. Storage is there for each test. Waits: `skipWaits()` from `src/test-clock.ts`.
  - A mock that a second file needs moves to `__mocks__/` or `src/test-*.ts`.
