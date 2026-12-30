import { Suspense, useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { createPortal } from 'react-dom';
import { AppsIcon, ChevronIcon, FullScreenIcon, LoadingIcon, MoreIcon, RefreshIcon, TrashIcon } from '../components/icons';
import { Alert } from '../components/ui/alert';
import { Button } from '../components/ui/button';
import { iconSize } from '../components/ui/classes';
import { Dialog, DialogContent } from '../components/ui/dialog';
import { DropdownMenu } from '../components/ui/dropdown-menu';
import type { GatewayClient } from '../lib/gateway';
import { PluginAgent } from './PluginAgent';
import { apps, renderApp, type AppDefinition, type PluginId } from './views.generated';

type Props = { client: GatewayClient; sid: string };

export function PluginPanel({ client, sid }: Props) {
  const [expanded, setExpanded] = useState(false);
  // Move one mounted view between surfaces. A fresh mount loses unsent edits.
  const [host] = useState(() => {
    const node = document.createElement('div');
    node.className = 'flex min-h-0 flex-1 flex-col';
    return node;
  });
  const attach = useCallback((slot: HTMLDivElement | null) => {
    if (slot) slot.append(host);
  }, [host]);
  const slot = <div ref={attach} className="flex min-h-0 flex-1 flex-col" />;
  return <>
    {expanded ? <Dialog variant="screen" onOpenChange={setExpanded}>
      <DialogContent title="Apps" onClose={() => setExpanded(false)} closeLabel="Exit full screen" manageFocus>
        {slot}
      </DialogContent>
    </Dialog> : slot}
    {createPortal(<Catalog key={client.base} client={client} sid={sid}
      expand={expanded ? undefined : () => setExpanded(true)} />, host)}
  </>;
}

function Loading() {
  return <p role="status" className="flex items-center gap-(--layout-sm) p-(--layout-gutter) text-dialog-hint">
    <LoadingIcon className={iconSize.row} /> Loading apps…
  </p>;
}

function Catalog({ client, sid, expand }: Props & { expand?: () => void }) {
  const entries = Object.values(apps);
  const [selected, select] = useState<PluginId | undefined>(() =>
    entries.length === 1 ? entries[0].manifest.id : undefined);
  if (!selected) return <section aria-label="Apps" className="flex flex-1 flex-col gap-(--layout-sm) overflow-auto bg-panel p-(--layout-gutter) type-control-detail text-fg">
    {entries.map(({ manifest }) => (
      <Button key={manifest.id} variant="plain" className="flex items-center justify-start gap-(--layout-md) border border-edge bg-panel-2 p-(--layout-gutter) text-left hover:border-edge-strong"
        onClick={() => select(manifest.id)}>
        <AppsIcon className={iconSize.action} />
        <span className="flex min-w-0 flex-1 flex-col gap-(--layout-xs) whitespace-normal">
          <span className="emphasis-heading">{manifest.title}</span>
          <span className="type-control-detail text-dialog-hint">{manifest.description}</span>
        </span>
        <ChevronIcon className={iconSize.row} />
      </Button>
    ))}
  </section>;
  return renderApp(selected, app => <App key={selected} app={app} client={client} sid={sid}
    expand={expand} back={entries.length > 1 ? () => select(undefined) : undefined} />);
}

function App<State extends { revision: number }, Action>({ app, client, sid, expand, back }: Props & {
  app: AppDefinition<State, Action>;
  expand?: () => void;
  back?: () => void;
}) {
  const { manifest, View, pluginClient } = app;
  const api = useMemo(() => pluginClient(client), [client, pluginClient]);
  const [state, setState] = useState<State | null>();
  const [error, setError] = useState('');
  const [busy, setBusy] = useState(false);
  const [confirm, setConfirm] = useState(false);
  const panel = useRef<HTMLElement>(null);
  const reading = useRef<AbortController | null>(null);
  const writing = useRef(false);

  const refresh = useCallback(() => {
    if (writing.current || reading.current) return;
    const controller = new AbortController();
    reading.current = controller;
    void api.read(controller.signal).then(current => {
      if (!controller.signal.aborted) {
        setState(current);
        if (!current) setConfirm(false);
      }
    }, reason => {
      if (!controller.signal.aborted) setError(reason instanceof Error ? reason.message : 'Could not load apps.');
    }).finally(() => {
      if (reading.current === controller) reading.current = null;
    });
  }, [api]);

  useEffect(() => {
    const node = panel.current!;
    const poll = () => {
      if (!document.hidden && node.getClientRects().length) refresh();
    };
    refresh();
    const timer = setInterval(poll, 5000);
    document.addEventListener('visibilitychange', poll);
    return () => {
      clearInterval(timer);
      document.removeEventListener('visibilitychange', poll);
      reading.current?.abort();
      reading.current = null;
    };
  }, [refresh]);

  // A read started before an edit cannot replace the result of that edit.
  async function write(run: () => Promise<State | null>) {
    if (writing.current) throw new Error('A change is already in progress.');
    writing.current = true;
    reading.current?.abort();
    reading.current = null;
    setError('');
    setBusy(true);
    await Promise.resolve().then(run).then(setState, reason => {
      setError(reason instanceof Error ? reason.message : 'Could not save your changes.');
      throw reason;
    }).finally(() => {
      writing.current = false;
      setBusy(false);
    });
  }

  function dispatch(action: Action) {
    if (!state) return Promise.reject(new Error('Install ' + manifest.title + ' first.'));
    return write(() => api.dispatch(state.revision, action)).catch(reason => {
      refresh();
      throw reason;
    });
  }

  return <section aria-label="Apps" ref={panel} className="flex min-h-0 flex-1 flex-col bg-panel type-control-detail text-fg">
    {back && <Button variant="plain" disabled={busy} className="flex min-h-(--layout-control-height) items-center self-start hover:text-accent-ink gap-(--layout-xs) edge-start" onClick={back}>
      <ChevronIcon back className={iconSize.row} /> All apps
    </Button>}
    {error && <Alert role="alert" variant="destructive" dismiss={{ label: 'Dismiss', onClick: () => setError('') }}>
      {error}
    </Alert>}
    {state === undefined ? error ? <Button variant="outline" onClick={() => { setError(''); refresh(); }}>Retry</Button>
      : <Loading /> : state === null ? (
      <div className="flex flex-col gap-(--layout-md) overflow-auto p-(--layout-gutter)">
        <article className="flex min-w-0 flex-col gap-(--layout-md) border border-edge bg-panel-2 p-(--layout-gutter)">
          <h2 className="flex items-center gap-(--layout-sm) type-control-title emphasis-heading">
            <AppsIcon className={iconSize.action} />{manifest.title}
            <span className="ml-auto type-control-caption text-dialog-hint">{manifest.version}</span>
          </h2>
          <p>{manifest.description}</p>
          <div className="flex flex-wrap items-center justify-between gap-(--layout-sm)">
            <span className="type-control-caption text-dialog-hint">Shared on this gateway</span>
            <Button disabled={busy} onClick={() => void write(() => api.install()).catch(refresh)}>
              {busy ? 'Installing…' : 'Install ' + manifest.title}
            </Button>
          </div>
        </article>
      </div>
    ) : <>
      <header className="flex shrink-0 flex-wrap items-center gap-(--layout-icon-gap) border-b border-edge edge-start edge-end py-(--layout-sm)">
        <h2 className="mr-auto flex items-center gap-(--layout-sm) emphasis-heading">
          <AppsIcon className={iconSize.row} />{manifest.title}
        </h2>
        <PluginAgent client={client} sid={sid} id={manifest.id} />
        {expand && manifest.surfaces.includes('fullscreen') && <Button variant="ghost" size="icon"
          aria-label="Full screen" title="Full screen" onClick={expand}><FullScreenIcon /></Button>}
        <DropdownMenu label="App options" icon={<MoreIcon />} align="end" disabled={busy}
          items={[
            { id: 'refresh', label: 'Refresh app', icon: <RefreshIcon className={iconSize.row} /> },
            { id: 'uninstall', label: 'Uninstall ' + manifest.title, icon: <TrashIcon className={iconSize.row} />, variant: 'destructive' },
          ]} onSelect={id => {
            if (id === 'uninstall') setConfirm(true);
            else { setError(''); refresh(); }
          }} />
      </header>
      <Suspense fallback={<Loading />}><View state={state} dispatch={dispatch} busy={busy} /></Suspense>
      {confirm && <Dialog variant="fit" onOpenChange={open => { if (!busy) setConfirm(open); }}>
        <DialogContent title={'Uninstall ' + manifest.title + '?'} onClose={busy ? undefined : () => setConfirm(false)} manageFocus>
          <div className="flex flex-col gap-(--layout-md) p-(--layout-gutter) type-control-detail">
            <p>This removes {manifest.title} from all devices on this gateway. Reinstall it to access your data again.</p>
            <div className="flex flex-wrap justify-end gap-(--layout-sm)">
              <Button variant="cancel" disabled={busy} onClick={() => setConfirm(false)}>Cancel</Button>
              <Button variant="destructive" disabled={busy} onClick={() => {
                setConfirm(false);
                void write(() => api.uninstall()).catch(refresh);
              }}>Uninstall</Button>
            </div>
          </div>
        </DialogContent>
      </Dialog>}
    </>}
  </section>;
}
