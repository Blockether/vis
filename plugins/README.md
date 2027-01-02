# Vis TypeScript SDK and panel plugins

A panel plugin ships as one `.visplugin` file. It contains a
manifest, a server, an optional session worker and a React view.
The SDK builds the file independently. Install Deno on the gateway host
(`~/.deno/bin` or an absolute directory on its PATH). CI uses Deno 2.9.10.
A phone or desktop only needs Companion.

Start with [a working panel and a custom agent tool](PANEL.md).
The example shows how an editor button and `await notice.set(text="Ready")`
change the same state.

## Explore the SDK

Open [Vis Plugin SDK](http://127.0.0.1:15274/sdk/) on the dev machine.
Refresh to read the current contracts, bindings and package exports.
Follow an action through the session worker, server and permission check.
Switch from Plugin API to HTTP to inspect routes, wire types and client methods.

Run `npm run sdk:map -- --open` at the repository root for an offline copy.
Use `npm run sdk:map -- --out /tmp/vis-sdk.html` to choose a file.
The map reads repository files only. It never opens your installed plugins.

## What to import

| Import | Purpose |
| --- | --- |
| `vis-sdk-ts` | Typed gateway client for host applications. |
| `vis-sdk-ts/contract` | Generated Vis wire types shared by the client and plugin helpers. |
| `vis-sdk-ts/components/Button`, `vis-sdk-ts/lib/utils`, `vis-sdk-ts/hooks/…` | Companion source and TypeScript types for the app view. |
| `vis-sdk-ts/styles.css` | Companion typography, tokens and utility styles. |
| `vis-sdk-ts/plugin` | `defineServer` and `defineWorker` validate synchronous and async handlers. |
| `vis-sdk-ts/frame` | The build calls `mount` for you. Views can call `useReviewDraft` to request a user review. |
| `vis-sdk-ts/theme` | Theme names and the `theme` CSS helper. |
| `vis-sdk-ts/tsconfig.json` | Base TypeScript configuration for external apps. |

One local package exposes [these entry points](../package.json). Go to
Definition opens the source in your Vis checkout. The builder collects
actions from `contract.json`. Adding a tool needs no SDK export.

## One gateway contract

The [gateway schema](../contract/schema/gateway.json) defines each command,
route and reply. `cargo run --bin vis-gen` writes the Rust and SDK types
together. The TypeScript client accepts JSON routes with
one response shape. A separate transport handles streaming and binary data
in Companion. The generated types describe wire values at compile time.

Trusted host applications can connect directly. Keep credentials on the host.
Never put a gateway token in a plugin, frame or public bundle.

```ts
import { createVisClient } from 'vis-sdk-ts';

const vis = createVisClient({ url, token });
const catalog = await vis.plugins();
const item = catalog.plugins.find(item => item.id === 'notice');
if (item && !item.disabled) {
  const snapshot = await vis.plugin({ id: item.id, digest: item.digest, operation: 'read' });
  console.log(snapshot.state);
}
const session = await vis.request('GET /v1/sessions/:sid', { params: { sid } });
```

The Python SDK uses the same endpoints through `client.routes.get_plugins()`
and `client.routes.post_plugins_run(body=command)`. The plugin author declares
each action once. The session receives the plugin tools when the owner enables agent access.
For example, use `await notice.set(text="Ready")` or
`@(notice/set "Ready")` in the corresponding session language. All declared parameters are strings, including ids.
A plugin runs its logic on the gateway regardless of the session language.

## Install a plugin

Review the package. Run these commands as the gateway owner.

```sh
vis-agent plugin install ./notice.visplugin --trust
vis-agent plugin list --panel
```

Use `vis-agent plugin update ./notice.visplugin --trust` to replace it. The CLI
checks the installed digest before updating. Use `vis-agent plugin remove notice --panel`
to remove the package and keep its state. For a tool package or native release,
see [Install a plugin](../resources/vis-docs/plugin-packages.md).

You can also use a direct public HTTPS URL. For a `.json` file, install and update
recognize a panel by its contents. Use `--panel` only with `list` and `remove`.

```sh
vis-agent plugin install https://example.org/notice.json --trust
vis-agent plugin update https://example.org/notice.json --trust
```

To install the same package in Companion, follow these steps.

1. Save a package such as [kanban.visplugin](kanban/kanban.visplugin) on a phone or desktop.
2. As the gateway owner, choose **Settings → Plugins → Install from file**
   or **Group actions → Install plugin…** in a session sidebar.
3. Review the package details and confirm installation. Choose the plugin
   from **Group actions** on other owner devices paired to this gateway.

Only install packages from sources you trust. Installation applies to the
gateway. Uninstall removes the package but keeps the state. A package with
the same id can read that state. Installing over a live package requires the
current digest. The new implementation must read existing state unchanged.

Manage installed packages in **Settings → Plugins** or **Group actions →
Manage plugins…**. Updating a disabled plugin leaves it disabled.

Agent access starts disabled. Open the panel in an active, idle session
and press **Agent**. In the built-in runtime try `print(await kanban.read())`
or `await kanban.add(title="Review the release")`. Keep the session visible.
Press **Agent** again to revoke access. Browser control shares that session slot. Without a session on the selected machine, **Open** in
Settings opens the view alone.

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
permissions. For a checkout at `~/vis`, use this private `package.json`.
The SDK uses the React runtime from the prepared checkout.

```json
{
  "private": true,
  "type": "module",
  "scripts": { "build": "vis-sdk-ts-build ." },
  "devDependencies": {
    "vis-sdk-ts": "file:../../../vis"
  }
}
```

Extend the shared configuration in the app's `tsconfig.json`.

```json
{
  "extends": "vis-sdk-ts/tsconfig.json",
  "include": ["**/*.ts", "**/*.tsx"]
}
```

Keep npm's default link for local directories. The build reads the current
Companion sources and bundles React, the CSS and any required fonts.

Run `npm install` and `npm run build` in the app directory after the
SDK setup above. Install the resulting file through Companion.

The gateway keeps the installed package and its state. Editing local
files does not change the installed app. Owner devices can retrieve the
compiled code. Keep secrets out of the bundle.

## Use Companion components

Import the stylesheet directly from `web.tsx`. This lets Tailwind scan the
plugin's own files for utility classes. A nested CSS import misses this step.

```tsx
import 'vis-sdk-ts/styles.css';
import type { ComponentProps } from 'react';
import { Button } from 'vis-sdk-ts/components/Button';
import { cn } from 'vis-sdk-ts/lib/utils';

type Props = ComponentProps<typeof Button>;

export function Save({ className, ...props }: Props) {
  return <Button className={cn('shrink-0', className)} {...props} />;
}
```

Use `vis-sdk-ts/lib/<name>` and `vis-sdk-ts/hooks/<name>` for helpers and hooks.
Only use code that can run in a sandboxed frame. Imports do not grant
access to host services. Rebuild and reinstall to pick up source changes.
The host sends theme changes to running plugins.

## Build reference

See [the panel walkthrough](PANEL.md) for a minimal app and
[Kanban](kanban/) for a larger one with separate server and worker files.

- In `contract.json`, set the title, description and `x-plugin` metadata.
  `x-plugin.id` names the tool namespace. Start with a lowercase ASCII letter
  and use lowercase letters and digits. Include the sidebar surface.
  `x-plugin.state` names the state object in `$defs`. Give it an integer
  revision. `x-plugin.read` describes what the read tool returns.
  Define writes in `$defs.action.oneOf`. Tool arguments are required strings.
  State objects can have optional fields. The generator supports closed objects, strings,
  string enums, safe integers, arrays and local references.
- The builder generates `request` and `invocation` for you. It specializes
  [the gateway contract](../contract/schema/gateway.json) with your id,
  state and actions. Session tools also receive `sid`. Keep both reserved
  names out of `$defs`. See [the Kanban schema](kanban/contract.json).
- In `server.ts`, default-export `defineServer({ initial, isState, isInvocation, handle })`.
  Start at revision zero. The server receives `handle(state, request, sid, network)`.
  Return the current state on read and a new state at the next revision on
  a write. The gateway checks the revision before storing the change.
- Optionally add `worker.ts`. Default-export
  `defineWorker({ isInvocation, isAction, handle })`. Session tools call
  `handle({ id, state, request, sid })`. Return `{ kind: 'reply', result }` with
  any JSON value to leave state unchanged. To save a change, return
  `{ kind: 'dispatch', action }`. The action must have the same kind as the
  request. A read can only reply. Panel actions go directly to the server.
  Both handlers may return a value or a promise.
- In `web.tsx`, default-export a React view with the generated props
  `state`, `busy` and `dispatch`. It runs in a sandboxed frame. The SDK
  uses a MessageChannel for state, actions and theme changes. Use
  `theme('palette-fg')` from `vis-sdk-ts/theme` or `var(--palette-fg)` in CSS.
  Vis maintainers refresh the public theme types with
  `npm run gen:plugin-theme` in `apps/vis-companion`.

The build generates `contract.ts` with types, validators and limits, plus
`plugin.json` and the distributable package. Agent tool declarations are
derived from the installed manifest. The gateway calls the server with
`invoke(input, network)` and the session worker with `invoke(input)`.
The package stores them in `backend` and `worker`.
Without `worker.ts`, the builder omits `worker`.

The gateway runs the modules in Deno with filesystem, environment, direct network
and subprocess access disabled. Keep durable state in the server result.
The gateway keeps up to four processes warm. It releases them after 60
idle seconds or under pressure. A process call has a 30 second deadline.
Dispatch and worker requests share a 28 second total budget per request,
including the queue and both calls. The gateway limits each module to 512 KiB, the
view to 2 MiB, an action to 64 KiB and the entire response to 1 MiB.

## Network permissions

Add a rule to `x-plugin.network` in the plugin's `contract.json`.
Each rule names an existing write action. An action can have one rule.

```json
[{"action":"submit","method":"POST","url":"https://api.example.org/items","bearer":true}]
```

Install the package. The gateway owner can allow or revoke each rule in
**Settings → Plugins → Network permissions**. An update resets approvals.
Changes stop running workers and invalidate existing agent access. Enable
**Agent** again for the intended session. A grant covers future calls to
that action from panels and authorized agents until revoked or updated.

Only the server handler can use the grant. Validate the record and its
version first. Use `await network()` for GET or send JSON for POST.

```ts
const reply = await network({ text: draft.text });
if (reply.status !== 201) throw new Error('The service did not confirm the write.');
```

Rust constructs the request and checks the public HTTPS address. Use a
lowercase DNS name and a path. Ports, queries, redirects and private
addresses are blocked. The gateway allows one call per action invocation,
up to 64 KiB of input and 15 seconds. An unauthenticated 200 can return up to
256 KiB of JSON. Other responses have a null body.

For `bearer: true`, put a private file at
`$VIS_HOME/plugin-tokens/<plugin-id>/<action>.json` on the gateway.
Use an owner-only directory and file mode 0600 on Unix. Match the method
and URL exactly. Replace the token when it expires.

```json
{"method":"POST","url":"https://api.example.org/items","token":"REPLACE_LOCALLY"}
```

The gateway adds the authorization header and returns only the status.
Keep tokens out of plugin packages, state, arguments and chat. Revoking a
grant leaves the credential file in place. Remove it separately when done.
An interrupted call may already have reached the service. Check the remote
result before retrying a write.

## Theme migration

The SDK exports `globalProperties` and `semanticProperties` from `vis-sdk-ts/theme`. Global properties are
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

## Session tools

Connect once. Select an idle session when you need its tools. Each selection
keeps its own session ID and shares the connection. Calls use the owner's
permissions and the tools available in that session.

```ts
const client = createVisClient({ url, token });
const { tools } = client.session(sid);
await tools.grep({ query: 'marker' });
await tools.show({ path: 'README.md' });
await tools.call('board.read', ['42'], { preview: true });
```

```py
from blockether import vis
with vis.create_client(url=url, token=token) as client:
    client.session(sid).tools.grep(query="marker")
```

For `vis.client`, put `plugins/sdk` and the installed runtime on the classpath.

```clj
(require '[vis.client :as vis] '[vis.tools :as tools])
(def client (vis/create-client {:url url :token token}))
(tools/grep (vis/session client sid) {:query "marker"})
```

Use `shell`, `shell_operation` and `shell_wait` in SDK clients. The gateway
selects the host shell. Omit the wait timeout to poll once.
`doc` and `apropos` use the tools available in the session.

Edit `x-vis-client` and `x-vis-session-tools` in `contract/schema/session-services.json`.
Run `cargo run --bin vis-gen` to update the Rust catalog, constructors and tool
methods. Rust and the SDK tests share `contract/fixtures/session-tools.json`.
The loopback test compares requests, results and errors across all three
SDKs, including both synchronous and asynchronous clients.

For a live check, use a dedicated idle session with no browser running.
Put `Vis SDK parity marker` in `marker.txt` at the session root and leave
`missing-file.txt` absent. Set `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN` and
`VIS_TEST_SESSION_ID`. Run `sdk/tests/session_tool_parity.py` from its runtime
directory with the SDK on the import path. Pass the runtime directory
containing `vis.clj` as the first argument, followed by `--live`.
The check starts WebKit, compares tabs and profiles, then stops it.
Set `VIS_TEST_SECOND_SESSION_ID` to another idle session without a browser
to check that the same client sees the tab only in the first session.

## Background Vis Browser

Use the same session ID in Companion and in a trusted SDK host. A sandboxed
panel dispatches a request to its host. It never needs a gateway token.

```ts
const { browser } = client.session(sid).tools;
await browser.start({ engine: 'webkit' });
const first = await browser.tabs.open();
const tab = await browser.profiles.use({ tab: first.id, profile: 'X' });
try {
  const posts = await browser.scan_x({ tab: tab.id });
  console.log(posts);
} finally {
  await browser.stop();
}
```

Start once on an idle session. An open Companion panel alone does not start
the background browser. SDK calls report `browser_inactive` until it starts.
Other clients use `client.session(sid).tools.browser` directly.
Code running in that session can use `await browser.tabs.list()` and
`await browser.profiles.use(tab, 'X')`. A switch retires the old handle.
Use `browser.profiles.create({ profile: name })` to add profiles. Stop releases all tabs
and the session binding. A foreground client grant prevents background use.

The Rust gateway handles `POST /v1/sessions/:sid/tools` directly.
The separate client call queue serves foreground tools. Background tabs
do not mirror an existing desktop window. The engine adapter needs Node
and Companion's Playwright dependency. Debug builds use the checkout.
Release builds require the driver and its dependencies beside the gateway.
Choose `webkit`, installed `chrome`, or `firefox`. Profile data stays under
the gateway home, separated by session and engine. Safari sessions are
separate. Scan never opens a login window. It samples up to ten public
AI posts per language from X search in Polish and English.
