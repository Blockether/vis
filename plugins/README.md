# Vis panel plugins

A plugin is a single JSON file with the extension `.visplugin`. It contains a
manifest, a synchronous backend and a React view with its own React runtime.
The SDK builds the file independently. Installing it needs no Vis rebuild,
Node installation or separate service.

Start with [a working panel and a custom agent tool](PANEL.md).
The example shows how an editor button and `await notice.set(text="Ready")`
change the same state.

## What to import

| Import | Purpose |
| --- | --- |
| `vis/components/Button`, `vis/lib/utils`, `vis/hooks/…` | Companion source and TypeScript types for the app view. |
| `vis/styles.css` | Companion typography, tokens and utility styles. |
| `vis-plugin-sdk/plugin` | `definePlugin` validates calls and runs the app's synchronous worker on the gateway. |
| `vis-plugin-sdk/frame` | The build calls `mount` for you. Views can call `useReviewDraft` to request a user review. |
| `vis-plugin-sdk/theme` | Theme names and the `theme` CSS helper. |
| `vis-plugin-sdk/tsconfig.json` | Base TypeScript configuration for external apps. |

The `vis` and `vis-plugin-sdk` dependencies have separate export maps.
[`sdk/ui.test.ts`](sdk/ui.test.ts) tests both maps. The builder collects
the app's actions from `contract.json`. Adding a tool needs no SDK export.

## Install a plugin

1. Save a package such as [kanban.visplugin](kanban/kanban.visplugin) on a phone or desktop.
2. Open a session as the gateway owner. In the right sidebar choose
   **Group actions → Install plugin…** and select the file.
3. Review the package details and confirm installation. Choose the plugin
   from **Group actions** on other owner devices paired to this gateway.

Only install packages from sources you trust. Installation applies to the
gateway. Uninstall removes the package but keeps the state. A package with
the same id can read that state. Installing over a live package requires the
current digest. The new implementation must read existing state unchanged.

Agent access starts disabled. Press **Agent** in an idle session. In a Python
session with the example open, try `print(await kanban.read())` or
`await kanban.add(title="Review the release")`. Keep the session visible.
Press **Agent** again to revoke access. Switching session, gateway or package
revokes the grant. Browser control shares the client extension slot.

## Build and test

Use Node.js 24.15 or a supported newer release in this directory.

```sh
npm --prefix ../apps/vis-companion ci
npm ci
npm test
```

The test command rebuilds the [Kanban](kanban/) example, checks types
and runs the tests. Run `npm run build` for the example alone.

## Personal plugins

Keep the source, tests, dependencies and generated package together in
`~/.vis/plugins/<id>/` outside this checkout. Give the directory owner-only
permissions. For a checkout at `~/vis`, add these local dependencies to
the app's private `package.json` alongside React and React DOM.

```json
{
  "private": true,
  "type": "module",
  "scripts": { "build": "vis-plugin-build ." },
  "devDependencies": {
    "vis": "file:../../../vis/apps/vis-companion",
    "vis-plugin-sdk": "file:../../../vis/plugins"
  }
}
```

Import `definePlugin` from `vis-plugin-sdk/plugin` and theme helpers from
`vis-plugin-sdk/theme`. Extend `vis-plugin-sdk/tsconfig.json` and set
`include` to your own sources and Companion's `src/*.d.ts`.
Run `npm install` and `npm run build` in the app directory after the
SDK setup above. Install the resulting file through Companion.

The gateway keeps the installed package and its state. Editing local
files does not change the installed app. Owner devices can retrieve the
compiled code. Keep secrets out of the bundle.

## Use Companion components

The local `vis` dependency links to Companion. Import the component by
name in `web.tsx`. Go to definition opens the current TypeScript source.

```tsx
import 'vis/styles.css';
import type { ComponentProps } from 'react';
import { Button } from 'vis/components/Button';
import { cn } from 'vis/lib/utils';

type Props = ComponentProps<typeof Button>;

export function Save({ className, ...props }: Props) {
  return <Button className={cn('shrink-0', className)} {...props} />;
}
```

Use `vis/lib/<name>` and `vis/hooks/<name>` for helpers and hooks.
Only use code that can run in a sandboxed frame. Imports do not grant
access to host services. The build bundles the selected code, styles
and fonts. Rebuild and reinstall the package to pick up source changes.
The host sends theme changes to running plugins.

## Build reference

See [the panel walkthrough](PANEL.md) for a minimal app and
[Kanban](kanban/) for a larger one with separate server and worker files.

- In `contract.json`, change the id constant in `$defs.invocation`, title,
  description and `x-plugin` metadata. The id starts with a lowercase ASCII
  letter and uses lowercase letters and digits. Include the sidebar surface.
  Define the state with an integer revision, a read request and discriminated
  actions. Keep the read variant first in `request.oneOf`. The generator
  supports closed objects with required fields, strings, string enums, safe
  integers, arrays and local references. Tool arguments are required strings.
- In `plugin.ts`, default-export the result of `definePlugin`. Return initial
  state at revision zero. Handle requests in the worker and delegate writes
  to the reducer. Each mutation returns a new state at the next revision.
  Keep the backend synchronous. The gateway runs each
  invocation in fresh QuickJS with no Node APIs or host bindings. Ordinary
  snapshot reads use stored state directly.
- In `web.tsx`, default-export a React view with the generated props
  `state`, `busy` and `dispatch`. It runs in a sandboxed frame. The SDK
  uses a MessageChannel for state, actions and theme changes. Use
  `theme('palette-fg')` from `vis-plugin-sdk/theme` or `var(--palette-fg)` in CSS.
  Vis maintainers refresh the public theme types with
  `npm run gen:plugin-theme` in `apps/vis-companion`.

The build generates `contract.ts` with types, validators and limits, plus
`plugin.json` and the distributable package. Agent tool declarations are
derived from the installed manifest. The gateway limits the backend to
512 KiB, the view to 2 MiB, a request to 64 KiB and state to 1 MiB.
Each invocation has 32 MiB of runtime memory and a 300 ms deadline.

## Theme migration

The SDK exports `globalProperties` and `semanticProperties` from `sdk/theme`. Global properties are
base colours and scales. Semantic properties describe UI roles such as `--palette-dialog-hint`
and `--control-radius`. Use `theme('edge', 'space-md')` for an optional inset. The host omits
unset values such as `edge`, `row-gap`, `section-gap`, `control-min-width` and `disabled-opacity`.

Component and scene overrides stay in Companion. Replace references in both TypeScript and CSS.

| Previous role | Use in a plugin |
| --- | --- |
| `button-radius`, `field-radius` | `control-radius` |
| `menu-radius`, `dialog-radius` | `surface-radius` |
| `menu-shadow`, `dialog-shadow` | `float-shadow` |
| `menu-padding` | Local padding based on `space-xs` and pointer precision |
| Component icon sizes | `icon-action`, `icon-row`, `icon-mark`, `icon-chip` or `icon-text` |
| Slot colours | A shared palette role or a plugin-local CSS rule |

Build the package again and install it over the existing plugin with the same id.
Keep the state shape unchanged. Existing packages still receive the same transport keys for
shared properties. They need a rebuild if they depend on removed overrides without fallbacks.
