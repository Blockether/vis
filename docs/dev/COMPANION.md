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

## User themes (proposal)

1. Start with app and code font families, the text scale, line heights and weights in `tokens.css`.
   Keep the current Theme and Mode defaults, including Modern. Put defaults in `@layer base`.
   Let `typography.css` map the public names to the existing roles. Keep line heights used in layout
   calculations as lengths. Check the font readers in diagrams, visualizations and annotations too.
2. Give components independent overrides where needed. Start with the transcript, composer, search and
   pickers. Then cover spacing, control heights, icons and corners. Name roles by purpose.
   A public name is a commitment to saved themes.
3. Keep public defaults on `:root`. Resolve local defaults where the value is used. A descendant that
   sets the public name hides the user's root override. The phone transcript icons do this today.

Example for an unregistered component property. `initial` lets the local fallback apply until the user
sets a value. The private fallback can vary with the available space.

```css
/* tokens.css */
@layer base {
  :root {
    --vis-text-body: 12px;
    --vis-composer-text: initial;
  }
}

/* typography.css */
.type-composer {
  font-size: var(--vis-composer-text, var(--composer-text, var(--vis-text-body)));
}
```

Verify unchanged defaults with touch and mouse in each theme and mode. Override the base size, then
the composer alone, then remove both. Check that the transcript follows only the base and reset restores
the original layout. Keep touch targets and phone input minimums intact.

Open decisions include the editor format, device or gateway storage, density-specific overrides and
precedence between user and brand settings.

## Tests
- Companion tests mock only the edges: browser, Capacitor and network. Never mock our own modules to skip them.
  - Gateway: `mockGateway({ settings: ... })` from `src/test-gateway.ts`. Name routes, never write `/v1/...` in a test.
    A new route goes in `ROUTES`; a test checks it against the contract. Leave old `fetch` stubs until you edit the test.
  - Phone: `vi.mock('@capacitor/core')` with no factory, then set `phone` from `src/test-phone.ts`.
  - Rows: `src/test-wire.ts`. Storage is there for each test. Waits: `skipWaits()` from `src/test-clock.ts`.
  - A mock that a second file needs moves to `__mocks__/` or `src/test-*.ts`.
