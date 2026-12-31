import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Input } from '@/components/Input/Input';
import { manualHref } from './reference';
import { commandId, commandRoute, exportId, heading, jump, overview, readExample, readLabel, routeId, section, title, writeLabel } from './SdkCatalog';
import type { Catalog, Operation } from './SdkCatalog';

const commands: Record<Operation, [string, string, string]> = {
  install: ['Install a plugin', 'Package and id. Include the current digest when replacing a package.', 'Open the existing state unchanged or initialize revision 0. Updates preserve the disabled flag and clear network approvals.'],
  read: ['Read saved state', 'Plugin id. A supplied digest must match.', 'Read the enabled snapshot without invoking the worker or server. A missing installation returns installed=false.'],
  dispatch: ['Submit a panel action', 'Digest and action. Include the current revision for each write.', 'A read returns the current state. Writes go directly to the server and must advance the revision by one.'],
  worker: ['Run a session tool', 'Digest, session id and action. The gateway checks the session and declared arguments.', 'The optional worker can reply without writing. Only a mutation can dispatch the same action kind to the server.'],
  enable: ['Enable a package', 'Current package digest.', 'Rotate the digest, stop the old runtime and check the stored state before publishing.'],
  disable: ['Disable a package', 'Current package digest.', 'Rotate the digest and stop the runtime. Keep the package and its data.'],
  uninstall: ['Remove a package', 'Current package digest.', 'Remove the package and stop the runtime. A future package with this id can read the stored state.'],
  permissions: ['Set network permissions', 'Digest and the full list of approved action names.', 'Changing grants rotates the digest. An empty list revokes all network grants. Updating the package clears previous approvals.'],
};

function CommandRoute({ db }: { db: Catalog }) {
  const route = commandRoute(db);
  return <a className={jump} href={'#' + routeId(route.id)}>View HTTP contract</a>;
}

export function CommandView({ db, operation }: { db: Catalog; operation: Operation }) {
  const [name, fields, result] = commands[operation];
  return <>
    <p className="text-dialog-hint">Plugin command / {operation}</p>
    <h2 className={heading}>{name}</h2>
    <CommandRoute db={db} />
    <p>The gateway owner sends a <code>PluginCommand</code> with <code>operation = "{operation}"</code>.</p>
    <section className={section}><h3 className="emphasis-heading">Input</h3><p>{fields}</p></section>
    <section className={section}><h3 className="emphasis-heading">Effect</h3><p>{result}</p></section>
    {operation === 'install' && <Install db={db} />}
    <div className="flex flex-wrap gap-x-(--layout-lg)">
      <a className={jump} href={'#' + overview}>{writeLabel(db)}</a>
      <a className={jump} href={'#' + readExample}>{readLabel(db)}</a>
      <a className={jump} href="#flows/network">Review permissions</a>
    </div>
  </>;
}

function Install({ db }: { db: Catalog }) {
  const examples = [
    { source: 'Local file', command: 'vis-agent plugin install ./example.visplugin --trust' },
    { source: 'HTTPS', command: 'vis-agent plugin install https://example.org/notice.json --trust' },
  ];
  return <section className={section}>
    <h3 className={heading}>Install a trusted package</h3>
    <p>Review the package first. Replace the example path or URL with the source you trust.{' '}
      <a className={jump} href={manualHref('plugin-packages.html')}>Installation guide</a></p>
    {examples.map(({ source, command }) => <div key={source}
      className="flex items-center justify-between gap-(--layout-md) border border-edge bg-code p-(--layout-md)">
      <code className="min-w-0">{command.split(' ').map(word =>
        <span key={word} className="inline-block max-w-full whitespace-pre-wrap">{word} </span>)}</code>
      <Button size="sm" label={'Copy install command · ' + source} copy={command} />
    </div>)}
    <p>Open the panel in an idle session. Turn on Agent and keep the session visible to allow tool calls.</p>
    <h3 className="pt-(--layout-lg) emphasis-heading">Plugin guides</h3>
    <div className="grid gap-x-(--layout-lg) sm:grid-cols-2 lg:grid-cols-3">
      <a className={jump} href={manualHref('extending.html')}>Create a tool</a>
      <a className={jump} href={manualHref('plugin-design.html')}>Design a plugin</a>
      <a className={jump} href={manualHref('plugin-development.html')}>Use a {title(db.runtime)} project</a>
      <a className={jump} href={manualHref('plugin-api.html')}>{title(db.runtime)} SDK reference</a>
      <a className={jump} href={manualHref('plugin-packages.html') + '#install-a-native-plugin'}>Install a native plugin</a>
      <a className={jump} href={manualHref('plugin-troubleshooting.html')}>Troubleshoot a plugin</a>
    </div>
  </section>;
}

export function Permissions({ db }: { db: Catalog }) {
  const [step, change] = useState(0);
  const steps = [
    ['Declare', 'A manifest can declare one fixed ' + db.network.methods.join(' or ') + ' endpoint for each write action. ' + db.network.url],
    ['Approve', 'Open Settings → Plugins → Permissions. The owner submits the complete set of approved actions for the current package digest. An update clears approvals.'],
    ['Match action', 'The gateway rejects a declared network action without approval. A read or a direct worker reply cannot issue this server request.'],
    ['Call once', 'The server handler receives network(body?). It cannot choose a different endpoint. ' + db.network.bearer],
  ];
  return <>
    <h2 className={heading}>Network permissions</h2>
    <p>Agent access lets the session invoke tools. A separate owner grant allows an action to contact its declared endpoint.</p>
    <section className="border border-edge bg-panel">
      <div className="grid grid-cols-2 sm:grid-cols-4">
        {steps.map(([name], index) => <Button key={name} variant="plain" aria-pressed={index === step}
          className="min-h-(--height-lg) emphasis-heading hover:bg-hover aria-pressed:bg-accent aria-pressed:text-accent-foreground"
          onClick={() => change(index)}>{name}</Button>)}
      </div>
      <p aria-live="polite" className="border-t border-edge p-(--layout-lg)">{steps[step][1]}</p>
    </section>
    <a className={jump} href={'#' + commandId('permissions')}>Set network permissions</a>
    <Install db={db} />
  </>;
}

export function Binding({ language, context, code }: { language: string; context: string; code: string }) {
  return <div className="grid min-w-0 items-center gap-(--layout-xs) p-(--layout-md) sm:grid-cols-[1fr_3fr] sm:gap-(--layout-md)">
    <dt className="flex items-baseline gap-(--layout-sm) sm:flex-col sm:gap-0">
      <span className="type-title emphasis-heading">{language}</span>
      <span className="text-dialog-hint">{context}</span>
    </dt>
    <dd className="min-w-0"><code className="whitespace-pre-wrap type-body">{code}</code></dd>
  </div>;
}

export function ReadExample({ db }: { db: Catalog }) {
  const { id } = db.example;
  return <>
    <h2 className={heading}>{readLabel(db)}</h2>
    <p>Read the saved notice and its revision. The session asks the plugin for its current state.
      Companion gives the panel the same values through its <code>state</code> prop.</p>
    <dl className="divide-y divide-edge border border-edge bg-panel">
      <Binding language={title(db.runtime)} context="Agent" code={`await ${id}.read()`} />
      {db.pins.map(pin => <Binding key={pin.name} language={title(pin.name)}
        context="Agent" code={`@(${id}/read)`} />)}
      <Binding language="TypeScript" context="React panel" code="const { text, revision } = state;" />
    </dl>
    <section className={section}>
      <h3 className={heading}>State after the first write</h3>
      <code className="block border border-edge bg-code p-(--layout-md)">{JSON.stringify({ revision: 1, text: 'Ready' })}</code>
      <p>The notice starts at revision 0. A read leaves the revision unchanged. In this example the worker returns the full state.
        Other workers may return a summary to the agent.</p>
      <div className="flex flex-wrap gap-x-(--layout-lg)">
        <a className={jump} href={'#' + overview}>{writeLabel(db)}</a>
        <a className={jump} href={'#' + commandId('read')}>Read a saved snapshot</a>
        <a className={jump} href={'#' + commandId('worker')}>Run a session tool</a>
      </div>
    </section>
  </>;
}

export function Overview({ db }: { db: Catalog }) {
  const [text, setText] = useState('Ready');
  const { id, kind, param, maxLength } = db.example;
  const value = JSON.stringify(text);
  const action = JSON.stringify({ kind, [param]: text });
  const api = db.exports.find(item => item.name === './plugin')!;
  return <>
    <h2 className={heading}>{writeLabel(db)}</h2>
    <p>Replace the shared notice from an agent or a panel. Both use the same action from <code>contract.json</code>.
      Edit the text to compare the calls locally.</p>
    <div className="border border-edge bg-panel">
      <label className="flex items-center gap-(--layout-md) border-b border-edge p-(--layout-md)">
        <span className="shrink-0 emphasis-heading">Notice text</span>
        <Input aria-label="Notice text" value={text} onChange={event => setText(event.target.value)} maxLength={maxLength} />
      </label>
      <dl className="divide-y divide-edge">
        <Binding language={title(db.runtime)} context="Agent" code={`await ${id}.${kind}(${param}=${value})`} />
        {db.pins.map(pin => <Binding key={pin.name} language={title(pin.name)}
          context="Agent" code={`@(${id}/${kind} ${value})`} />)}
        <Binding language="TypeScript" context="React panel" code={`await dispatch({ kind: "${kind}", ${param}: ${value} })`} />
      </dl>
      <div className="flex flex-wrap items-baseline gap-x-(--layout-md) gap-y-(--layout-xs) border-t border-edge bg-code p-(--layout-md)">
        <span className="text-accent-ink emphasis-heading">↓ Shared action</span><code>{action}</code>
      </div>
      {!text && <p className="px-(--layout-md) pb-(--layout-md) text-error" role="alert">Enter a nonempty notice.</p>}
    </div>
    <section className={section}>
      <h3 className={heading}>How a write reaches the gateway</h3>
      <div className="grid gap-(--layout-md) sm:grid-cols-2">
        <div className="border-l border-edge-strong px-(--layout-md)">
          <a className={jump} href={'#' + commandId('worker')}>Agent → worker</a>
          <p>Companion checks the active grant. The optional session worker can reply immediately or forward the same action kind.</p>
        </div>
        <div className="border-l border-edge-strong px-(--layout-md)">
          <a className={jump} href={'#' + commandId('dispatch')}>Panel → dispatch</a>
          <p>TypeScript adds the React view, shared controls and a typed dispatch function. Companion sends the action with the current revision.</p>
        </div>
      </div>
      <div className="border border-edge bg-panel p-(--layout-md)">
        <a className={jump} href={'#' + exportId(api.id)}>↓ server.ts → saved state</a>
        <p>Both write paths call the same server. The gateway checks the package digest and saves exactly one revision.</p>
      </div>
      <div className="flex flex-wrap gap-x-(--layout-lg)">
        <CommandRoute db={db} />
        <a className={jump} href="#flows/network">Review permissions</a>
        <a className={jump} href={'#' + readExample}>{readLabel(db)}</a>
        <a className={jump} href="#session/index">Project tools</a>
      </div>
    </section>
    <Install db={db} />
  </>;
}
