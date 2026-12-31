# Build a panel and an agent tool

This app shows one shared notice. A person can save it in the right sidebar.
An agent can call `notice.set(text="Ready")` in a connected session. Either
change updates the panel.

Companion creates one sandboxed frame for the app view. The SDK mounts the
default export of `web.tsx` inside it. Put your own components, tabs or
editors there. `sidebar` is required. `fullscreen` expands the same view.
For another independently installed panel, use another plugin id and package.
Each id has its own stored state.

## Set up the app

Complete the [SDK setup](README.md#build-and-test) once. For a checkout at
`~/vis`, create a new directory at `~/.vis/plugins/notice/`. Save the following
five files in that directory. The worker below is optional.

### package.json

```json
{
  "name": "notice",
  "private": true,
  "type": "module",
  "scripts": { "build": "vis-sdk-ts-build ." },
  "devDependencies": {
    "vis-sdk-ts": "file:../../../vis"
  }
}
```

### tsconfig.json

```json
{
  "extends": "vis-sdk-ts/tsconfig.json",
  "include": ["**/*.ts", "**/*.tsx"]
}
```

### contract.json

The title labels the tab. In `x-plugin`, `id` names the tool namespace,
`state` selects a definition in `$defs` and `read` describes the read tool.
The builder creates the request and invocation types from these fields.
Each entry in `$defs.action.oneOf` adds a tool. Its `kind.const` sets the
method name. Its description becomes the agent's help text. The order of
`required` after removing `kind` sets the argument order.

```json
{
  "title": "Notice",
  "description": "Read or replace the shared notice.",
  "x-plugin": {
    "id": "notice",
    "state": "state",
    "read": "Read the saved notice and its revision.",
    "version": "1.0.0",
    "icon": "notes",
    "surfaces": ["sidebar", "fullscreen"]
  },
  "$defs": {
    "state": {
      "type": "object",
      "additionalProperties": false,
      "properties": {
        "revision": { "type": "integer", "minimum": 0 },
        "text": { "type": "string", "maxLength": 200 }
      },
      "required": ["revision", "text"]
    },
    "action": {
      "oneOf": [
        {
          "description": "Replace the shared notice with 1 to 200 characters.",
          "type": "object",
          "additionalProperties": false,
          "properties": {
            "kind": { "const": "set" },
            "text": { "type": "string", "minLength": 1, "maxLength": 200 }
          },
          "required": ["kind", "text"]
        }
      ]
    }
  }
}
```

### server.ts

The server handles both panel actions and writes from agent tools. Return
a new state with exactly one revision increment for each change.

```ts
import { defineServer } from 'vis-sdk-ts/plugin';
import { isInvocation, isState, type NoticeState } from './contract.ts';

export default defineServer({
  isInvocation, isState,
  initial: (): NoticeState => ({ revision: 0, text: '' }),
  async handle(state, request) {
    switch (request.kind) {
      case 'read': return state;
      case 'set': return { revision: state.revision + 1, text: request.text };
    }
  },
});
```

### web.tsx

Keep the saved notice in `state` and the unfinished edit in React.
Dispatch the same action the agent calls. The builder generates the
types in `contract.ts` before bundling this file.

```tsx
import 'vis-sdk-ts/styles.css';
import { useState } from 'react';
import { Button } from 'vis-sdk-ts/components/Button';
import { Input } from 'vis-sdk-ts/components/Input';
import type { NoticeViewProps } from './contract';

export default function Notice({ state, busy, dispatch }: NoticeViewProps) {
  const [text, setText] = useState('');
  const [error, setError] = useState('');
  async function save() {
    setError('');
    try {
      await dispatch({ kind: 'set', text });
      setText('');
    } catch (reason) {
      setError(reason instanceof Error ? reason.message : 'Save failed.');
    }
  }
  return <main className="grid gap-(--space-sm) p-(--space-md) type-body">
    <p className="wrap-anywhere">{state.text || 'No notice yet.'}</p>
    <Input aria-label="New notice" value={text} disabled={busy}
      onChange={event => setText(event.target.value)} />
    <Button disabled={busy || !text || [...text].length > 200} onClick={save}>Save</Button>
    {error && <p role="alert">{error}</p>}
  </main>;
}
```

## Add a session worker

Add `worker.ts` when an agent needs different behavior from the panel.
For example, the worker can return a short summary on read. This example
keeps the full state in the reply and forwards writes to the server.

```ts
import { defineWorker } from 'vis-sdk-ts/plugin';
import { isAction, isInvocation } from './contract.ts';

export default defineWorker({
  isInvocation, isAction,
  async handle({ state, request }) {
    if (request.kind === 'read') return { kind: 'reply', result: state };
    return { kind: 'dispatch', action: request };
  },
});
```

`reply` returns JSON to the agent without saving a change. Use it for
reads and for actions that need no write. A `dispatch` must preserve the
requested kind. A read cannot dispatch. The invocation also carries the
session ID in `sid` for session tools.

## Run both paths

1. In the app directory, run `npm install` and `npm run build`.
   Check the generated `plugin.json` for `read` and `set`.
2. In **Group actions → Install plugin…** or **Settings → Plugins →
   Install from file**, choose `notice.visplugin`.
   Open **Notice**, enter `First` and press **Save**.
3. In an idle session with the built-in runtime press **Agent** and keep the panel visible.
   Ask the agent to execute these calls.

```
print(await notice.read())
print(await notice.set(text="Ready"))
print(await notice.read())
```

The first read should show `First`. Both later calls should show `Ready`
with the same revision. The editor should display the saved change.

## Add another tool

To support `notice.clear()`, append a second object to `$defs.action.oneOf`.
Give it a description, `properties` of `{ "kind": { "const": "clear" } }`,
`required` of `["kind"]`, `type` of `"object"` and `additionalProperties` of
`false`. Add a `case 'clear'` returning the next revision and empty text.
A button can call `dispatch({ kind: 'clear' })`. The button is optional.
Rebuild, replace the package in Companion and enable **Agent** again.

The [builder](sdk/build.mjs) generates the action list. Companion
[registers the tools](../apps/vis-companion/src/plugins/symbols.ts)
as `<id>.<kind>` when the user grants access. All declared writes become
agent tools. Keep view-only interactions in local UI state.

- Use a lowercase ASCII letter followed by lowercase letters or digits
  for the app id, up to 64 characters. Use short ASCII identifiers for
  action and parameter names. All arguments are required strings.
- Check any record version in the server before returning a changed state.
- Both modules run in Deno without filesystem, environment, direct network
  or subprocess permissions. Server actions can use a gateway-approved
  [HTTPS endpoint](README.md#network-permissions).
