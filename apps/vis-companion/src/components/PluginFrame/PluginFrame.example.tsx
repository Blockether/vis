import { useState } from 'react';
import { Switch } from '@/components/Switch/Switch';
import { Example } from '@/design/Example';
import type { PluginManifest } from '@/lib/wire.generated';
import type { PluginAction } from '@/plugins/client';
import { PluginFrame } from './PluginFrame';

export const group = 'Canvas';

const manifest: PluginManifest = {
  id: 'counter', title: 'Counter', description: 'Counts the clicks.', version: '1.0.0', icon: 'app', surfaces: ['panel'],
  actions: [{ kind: 'add', description: 'Adds one.', params: [] }],
};

/** The code of a plugin. It runs in the frame and gets its state and the theme by messages. */
const web = `
const { port1, port2 } = new MessageChannel();
const root = document.getElementById('root');
root.style.cssText = 'display:flex;flex-direction:column;align-items:center;justify-content:center';
const text = root.appendChild(document.createElement('span'));
const button = root.appendChild(document.createElement('button'));
button.textContent = 'Add one';
button.style.cssText = 'font:inherit;border:1px solid var(--palette-field-edge);background:none;color:var(--palette-fg)';
let id = 0;
button.onclick = () => port1.postMessage({ kind: 'dispatch', id: ++id, action: { kind: 'add' } });
port1.onmessage = ({ data }) => {
  if (data.kind !== 'render') return;
  for (const [key, value] of Object.entries(data.theme))
    document.documentElement.style.setProperty(key.replace('--vis-color-', '--palette-').replace('--vis-', '--'), value);
  root.style.gap = data.theme['--vis-space-md'];
  button.style.padding = [data.theme['--vis-space-sm'], data.theme['--vis-space-md']].join(' ');
  text.textContent = 'Count: ' + data.state.count;
  button.disabled = data.busy;
  button.style.opacity = data.busy ? 0.5 : 1;
};
parent.postMessage({ kind: 'ready' }, '*', [port2]);
`;

export default function PluginFrameExample() {
  const [state, setState] = useState({ revision: 0, count: 2 });
  const [busy, setBusy] = useState(false);
  async function dispatch(action: PluginAction) {
    if (action.kind === 'add') setState(held => ({ revision: held.revision + 1, count: held.count + 1 }));
  }
  return (
    <Example component="PluginFrame" summary="Runs the view of a plugin in a closed frame. The plugin sees only its state and the theme.">
      <div className="flex w-full items-center gap-(--layout-md) type-ui text-dialog-hint">
        <Switch className="switch-small" label="Busy" checked={busy} onCheckedChange={setBusy} />
        <span>Busy</span>
        <span role="status" className="ml-auto">Revision {state.revision}</span>
      </div>
      <div className="flex h-40 w-full overflow-hidden border border-edge">
        <PluginFrame manifest={manifest} web={web} state={state} busy={busy} dispatch={dispatch} />
      </div>
    </Example>
  );
}
