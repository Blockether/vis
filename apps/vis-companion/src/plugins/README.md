# Bundled TypeScript apps

A gateway owner installs a bundled app from the Companion on a phone, desktop
or the web. Installation activates the app on that gateway. Its paired owner
devices use the same stored state. Uninstall hides it and keeps its state for
reinstall. Session agent tools require a separate, explicit grant in the app.

Only ship reviewed code. The React view runs in the Companion with its privileges.
A client cannot upload a script or choose a worker path. The gateway needs Node.js
24 or later on its PATH. It runs the embedded module once per request with the Node
permission model and a cleared environment. A worker reads JSON on stdin and
returns validated state on stdout. It keeps no process-local session between calls.
Phones need no Node installation.

## Try Kanban

Open the right sidebar of an owner session. Choose **Group actions → Apps**
and press **Install Kanban**. On a second device paired to the same gateway,
open **Apps** to see the same board. Use a card menu to move it on touch screens.
The visible panel checks for updates every five seconds.

To let the session work with this board, press **Agent** while the session is
idle. In a Python session, try `print(await kanban.read())` or
`await kanban.add(title="Review the release")`. Keep the app visible during
the call. Press **Agent** again to revoke access. Browser control and an app
grant share one client extension slot per session.

## Add a package

1. Copy the shape of `contract/schema/kanban.json` into a new schema. Use a short
   lowercase id matching its file stem. Give the plugin a title, description,
   version, surfaces, a state with an integer revision, a read request and
   discriminated actions. The generator accepts closed objects, required fields,
   bounded strings, string enums, safe integers, arrays and local references.
   Tool parameters are required strings. Keep the read variant first in
   `request.oneOf`. The wire generator discovers plugin schemas automatically.
2. Create `apps/vis-companion/src/plugins/<id>/`. Follow the Kanban example.
   `server.ts` exports the initial state and immutable reducer. Each write advances
   the revision. `worker.ts` handles typed requests and delegates writes to the
   reducer. `plugin.ts` registers the generated validators and exports the
   result of `definePlugin`. Keep backend imports free of React and DOM code.
3. Default-export a React component from `web.tsx` using the generated view props.
   Import shared controls from `../../components/ui`. Use `theme('color-fg')` from
   `../sdk/theme` for a typed CSS variable that tracks the active theme. Update
   shared roles at their source in `tokens.css` or the theme catalog.
4. The generator registers the lazy React view, typed gateway client, id
   allowlist, agent symbols and Node entry point. The catalog picks up all
   bundled apps. Each agent grant covers only the selected app. Test installation,
   stale revisions, agent access and phone layout. A new plugin needs a new build
   of both the gateway and the client.

## Generate and check

From the repository root with Companion dependencies installed, run

```sh
cargo run --bin vis-gen
cd apps/vis-companion
npm run gen:plugin-theme
node scripts/gen-plugins.mjs --bundle
npm run typecheck
npm test -- src/plugins
```

The schema owns the generated `plugin.json`, `contract.ts` and registry entries.
The bundle step compiles the trusted server and worker graph with Rolldown.
Repeat it after backend edits. Typechecking checks generated output for drift.
Commit generated files alongside their inputs. Rebuild the gateway to embed
the updated runner. The integration currently supports bundled plugins only.
