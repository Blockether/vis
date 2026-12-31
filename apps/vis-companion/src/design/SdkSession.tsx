import { heading, jump, overview, section, title, type Catalog, type SessionCall } from './SdkCatalog';
import { Binding } from './SdkFlow';
import { Fields } from './SdkReference';

export function SessionIndex({ db }: { db: Catalog }) {
  const languages = [title(db.runtime), ...db.pins.map(pin => title(pin.name))].join(' and ');
  return <>
    <h2 className={heading}>Shared project tools</h2>
    <p>{languages} sessions can call the same project tools. Each example targets a TypeScript project through the <code>{db.session.alias}</code> tools.</p>
    <div className="divide-y divide-edge border-y border-edge">
      {db.session.calls.map(call => <div key={call.name} className="flex flex-wrap items-baseline gap-x-(--layout-sm)">
        <a className={jump} href={'#session/' + call.name}>{call.name}</a>
        <code>({call.params.map(param => param.name).join(', ')})</code>
      </div>)}
    </div>
    <p>These are shared parameters. Individual tools can have additional options. The session must have the project tools enabled.</p>
    <p className="text-dialog-hint">crates/sdk/vis-lang/src/lib.rs · vis_lang::CALLS</p>
    <a className={jump} href={'#' + overview}>Compare a plugin action in a TypeScript panel</a>
  </>;
}

export function SessionView({ db, call }: { db: Catalog; call: SessionCall }) {
  const tool = db.session.alias;
  // Use a read-only preview for the formatter. The REPL requires a code argument.
  const args = call.name === 'format' ? ['dry=True, ', ':dry true ']
    : call.name === 'repl_eval' ? ['code="1 + 1", ', ':code "1 + 1" '] : ['', ''];
  return <>
    <a className={jump} href="#session/index">Project tools</a>
    <h2 className={heading}>{call.name}</h2>
    <p>TypeScript is the project being worked on. Both sessions call <code>{tool}</code> tools on that project. A plugin panel has no direct access to them.</p>
    <dl className="divide-y divide-edge border border-edge bg-panel">
      <Binding language={title(db.runtime)} context="Session" code={`await ${tool}.${call.name}(${args[0]}cwd=".")`} />
      {db.pins.map(pin => <Binding key={pin.name} language={title(pin.name)}
        context="Session" code={`@(${tool}/${call.name} {${args[1]}:cwd "."})`} />)}
    </dl>
    <p><span className="emphasis-heading">{tool}.{call.name} · {call.tag}</span> — {call.summary}</p>
    <section className={section}>
      <h3 className="emphasis-heading">Shared parameters</h3>
      <dl className="divide-y divide-edge">
        {call.params.map(param => <div key={param.name} className="grid gap-(--layout-xs) py-(--layout-sm) sm:grid-cols-[1fr_3fr]">
          <dt><code>{param.name}</code>{param.required && ' · required'}</dt>
          <dd><span className="text-dialog-hint">{param.type}</span> · {param.doc}</dd>
        </div>)}
      </dl>
    </section>
    <Fields db={db} id={call.result} label="Result" />
    <p className="text-dialog-hint">crates/lang/vis-lang-javascript/declaration.json</p>
  </>;
}
