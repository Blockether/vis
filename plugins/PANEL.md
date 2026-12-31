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
four files in that directory.

### package.json

```json
{
  "name": "notice",
  "private": true,
  "type": "module",
  "scripts": { "build": "vis-plugin-build ." },
  "dependencies": {
    "react": "19.3.1",
    "react-dom": "19.3.1"
  },
  "devDependencies": {
    "vis": "file:../../../vis/apps/vis-companion",
    "vis-plugin-sdk": "file:../../../vis/plugins"
  }
}
```

### contract.json

The title labels the tab. The invocation id sets the tool namespace.
Each entry in `$defs.action.oneOf` adds a tool. Its `kind.const` sets the
method name. Its description becomes the agent's help text. The order of
`required` after removing `kind` sets the argument order.

```json
{
  "title": "Notice",
  "description": "Read or replace the shared notice.",
  "x-plugin": {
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
    },
    "request": {
      "oneOf": [
        {
          "description": "Read the saved notice and its revision.",
          "type": "object",
          "additionalProperties": false,
          "properties": { "kind": { "const": "read" } },
          "required": ["kind"]
        },
        { "$ref": "#/$defs/action" }
      ]
    },
    "invocation": {
      "type": "object",
      "additionalProperties": false,
      "properties": {
        "id": { "const": "notice" },
        "state": { "anyOf": [{ "$ref": "#/$defs/state" }, { "type": "null" }] },
        "request": { "$ref": "#/$defs/request" }
      },
      "required": ["id", "state", "request"]
    }
  }
}
```

### plugin.ts

The gateway calls the worker for mutations. This worker sends each write
to the reducer. Return a new state with exactly one revision increment.
Gateway reads return the stored state directly.

```ts
import { definePlugin } from 'vis-plugin-sdk/plugin';
import {
  manifest, isAction, isInvocation, isRequest, isState,
  type NoticeState, type NoticeAction, type NoticeRequest,
} from './contract.ts';

function reduce(state: NoticeState, action: NoticeAction): NoticeState {
  switch (action.kind) {
    case 'set': return { revision: state.revision + 1, text: action.text };
    default: throw Error('Unknown action.');
  }
}

export default definePlugin({
  manifest, isAction, isInvocation, isRequest, isState, reduce,
  initial: (): NoticeState => ({ revision: 0, text: '' }),
  worker: (state: NoticeState, request: NoticeRequest) =>
    request.kind === 'read' ? state : reduce(state, request),
});
```

### web.tsx

Keep the saved notice in `state` and the unfinished edit in React.
Dispatch the same action the agent calls. The builder generates the
types in `contract.ts` before bundling this file.

```tsx
import 'vis/styles.css';
import { useState } from 'react';
import { Button } from 'vis/components/Button';
import { Input } from 'vis/components/Input';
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
  return <main className="grid gap-(--layout-sm) p-(--layout-md) type-body">
    <p className="wrap-anywhere">{state.text || 'No notice yet.'}</p>
    <Input aria-label="New notice" value={text} disabled={busy}
      onChange={event => setText(event.target.value)} />
    <Button disabled={busy || !text || [...text].length > 200} onClick={save}>Save</Button>
    {error && <p role="alert">{error}</p>}
  </main>;
}
```

## Run both paths

1. In the app directory, run `npm install` and `npm run build`.
   Check the generated `plugin.json` for `read` and `set`.
2. In **Group actions → Install plugin…**, choose `notice.visplugin`.
   Open **Notice**, enter `First` and press **Save**.
3. In an idle Python session press **Agent** and keep the panel visible.
   Ask the agent to execute these calls.

```python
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
  for the app id, up to 64 characters. Use short Python identifiers for
  action and parameter names. All arguments are required strings.
- Only `read()` observes state without changing it. Other calls must save
  a state and return it. For conflict detection, include a record version
  in the arguments and check it in the reducer.
- The worker runs in isolated QuickJS. It has no filesystem or network.
  An external service call needs a separate host integration.
