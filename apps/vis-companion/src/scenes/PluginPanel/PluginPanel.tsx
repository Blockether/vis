import { scanX } from '@/plugins/x-search';
import { BrowserContext } from '@/lib/browser-control';
import { useCallback, useContext, useEffect, useMemo, useRef, useState } from 'react';
import { ArrowOutIcon, CloseIcon, FullScreenIcon, MoreIcon, RefreshIcon, TrashIcon } from '@/components/Icons';
import { PanelLoading } from '@/components/PanelLoading';
import { Alert } from '@/components/Alert';
import { Button } from '@/components/Button';
import { openExternalUrl } from '@/lib/desktop';
import { iconSize } from '@/lib/ui/classes';
import { Dialog, DialogContent } from '@/components/Dialog';
import { DropdownMenu } from '@/components/DropdownMenu';
import type { GatewayClient } from '@/lib/gateway';
import type { PluginManifest } from '@/lib/wire.generated';
import { pluginClient, type PluginState, type PluginAction, type Review } from '@/plugins/client';
import { PluginAgent } from '@/scenes/PluginAgent/PluginAgent';
import { PluginFrame } from '@/components/PluginFrame';

type Props = {
  client: GatewayClient;
  sid?: string;
  manifest: PluginManifest;
  active: boolean;
  onUninstalled: (id: string) => void;
  returnToPanel?: () => void;
};

export function PluginPanel(props: Props) {
  if (props.manifest.disabled) return null;
  if (!props.manifest.digest) return <PanelLoading label="Refreshing plugin…" />;
  return <EnabledPlugin {...props} />;
}

function EnabledPlugin({ client, sid, manifest, active, onUninstalled, returnToPanel }: Props) {
  const browser = useContext(BrowserContext);
  const [choices, choose] = useState<{ id: string; profile: string }[]>([]);
  const pending = useRef<AbortController | null>(null);
  const restore = useRef(returnToPanel);
  useEffect(() => { restore.current = returnToPanel; }, [returnToPanel]);
  useEffect(() => () => pending.current?.abort(), [sid, browser?.enabled]);
  const api = useMemo(() => pluginClient(client, manifest), [client, manifest]);
  const [state, setState] = useState<PluginState | null>();
  const [web, setWeb] = useState('');
  const [expanded, expand] = useState(false);
  const [attempt, retry] = useState(0);
  const [error, setError] = useState('');
  const [busy, setBusy] = useState(false);
  const [review, setReview] = useState<Review>();
  const [confirm, setConfirm] = useState(false);
  const panel = useRef<HTMLElement>(null);
  const reading = useRef<AbortController | null>(null);
  const writing = useRef(false);

  // Polls and acknowledgments can arrive after a newer write from the other client.
  const accept = useCallback((next: PluginState | null) => {
    setState(current => current && next && current.revision >= next.revision ? current : next);
  }, []);

  const refresh = useCallback(() => {
    if (writing.current || reading.current) return;
    const controller = new AbortController();
    reading.current = controller;
    void api.read(controller.signal).then(current => {
      if (!controller.signal.aborted) {
        accept(current);
        if (!current) onUninstalled(manifest.id);
      }
    }, reason => {
      if (!controller.signal.aborted) setError(reason instanceof Error ? reason.message : 'Could not load apps.');
    }).finally(() => {
      if (reading.current === controller) reading.current = null;
    });
  }, [accept, api, manifest.id, onUninstalled]);

  useEffect(() => {
    if (!active) return;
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
  }, [active, refresh]);

  // A read started before an edit cannot replace the result of that edit.
  async function write(run: () => Promise<PluginState | null>) {
    if (writing.current) throw new Error('A change is already in progress.');
    writing.current = true;
    reading.current?.abort();
    reading.current = null;
    setError('');
    setBusy(true);
    await Promise.resolve().then(run).then(next => {
      if (!next) onUninstalled(manifest.id);
      accept(next);
    }, reason => {
      setError(reason instanceof Error ? reason.message : 'Could not save your changes.');
      throw reason;
    }).finally(() => {
      writing.current = false;
      setBusy(false);
    });
  }

  async function readX(tab: string) {
    choose([]);
    if (!browser?.enabled || pending.current) return;
    const controller = new AbortController();
    const { signal } = controller;
    pending.current = controller;
    try {
      await write(async () => {
        await new Promise(resolve => setTimeout(resolve, 0));
        signal.throwIfAborted();
        const posts = await scanX(browser.tabs, tab, signal);
        signal.throwIfAborted();
        const before = await api.read(signal);
        if (!before) return null;
        let next = await api.dispatch(before.revision, { kind: 'scan' });
        if (!next) return null;
        const run = String(next.revision);
        for (const post of posts) {
          if (!next) return null;
          next = await api.dispatch(next.revision, { kind: 'found', run, ...post });
        }
        const result = !posts.length ? 'empty' : new Set(posts.map(post => post.lang)).size === 2 ? 'complete' : 'partial';
        return next && api.dispatch(next.revision, { kind: 'finish', run, result });
      });
    } catch { refresh(); }
    pending.current = null;
    if (!signal.aborted) restore.current?.();
  }

  function dispatch(action: PluginAction) {
    if (!state) return Promise.reject(new Error('Install ' + manifest.title + ' first.'));
    // Only the active session panel can resolve a session placeholder. This
    // passes an identifier, never a gateway credential or agent permission.
    const bindSession = action.sessionId === '$vis.session';
    if (bindSession && (!active || !sid || document.hidden || !panel.current?.contains(document.activeElement)
        || !(document.activeElement instanceof HTMLIFrameElement))) {
      return Promise.reject(new Error('Open this plugin in an active session.'));
    }
    if (manifest.id === 'marketing' && action.kind === 'scan') {
      if (!active || !sid || document.hidden || !panel.current?.contains(document.activeElement)
          || !(document.activeElement instanceof HTMLIFrameElement) || manifest.network?.length) {
        return Promise.reject(new Error('Open Marketing in an active session.'));
      }
      const tabs = browser?.enabled ? browser.tabs.xTabs() : [];
      if (!tabs.length) return Promise.reject(new Error('Open x.com in Vis Browser on Mac, select a profile and allow Browser control in this session.'));
      choose(tabs);
      return Promise.resolve();
    }
    const request = bindSession && sid ? { ...action, sessionId: sid } : action;
    return write(() => api.dispatch(state.revision, request)).catch(reason => {
      refresh();
      throw reason;
    });
  }

  useEffect(() => {
    const controller = new AbortController();
    void client.pluginPackage(manifest.id, controller.signal).then(pkg => {
      if (controller.signal.aborted) return;
      if (pkg.manifest.id !== manifest.id || pkg.manifest.digest !== manifest.digest) {
        setError('The installed plugin has changed. Reopen this tab.');
        return;
      }
      setWeb(pkg.web);
    }, reason => {
      if (!controller.signal.aborted) setError(reason instanceof Error ? reason.message : 'Could not load plugin.');
    });
    return () => controller.abort();
  }, [client, manifest.id, manifest.digest, attempt]);

  const ownsSidebar = !manifest.surfaces.includes('fullscreen')
    && manifest.actions.some(action => action.params.includes('sessionId'));
  const screen = expanded && active;
  const label = screen ? 'Exit full screen' : 'Full screen';
  return <section aria-label={manifest.title} ref={panel} onKeyDown={event => {
      if (screen && event.key === 'Escape') expand(false);
    }} className={'flex min-h-0 flex-1 flex-col bg-panel type-ui text-fg' + (screen ? ' fixed inset-0 z-30' : '')}>
    {sid && !ownsSidebar && <header className="flex shrink-0 flex-wrap items-center justify-end icon-row gap-y-(--layout-icon-gap) border-b border-edge edge-start edge-end py-(--layout-sm)">
      <span className="mr-auto truncate type-control-caption text-dialog-hint">{manifest.title} · {manifest.version}</span>
      {active && state && web && manifest.actions.length > 0 && <PluginAgent client={client} sid={sid} manifest={manifest} onState={accept} />}
      {manifest.surfaces.includes('fullscreen') && <Button variant="ghost" size="icon"
        aria-label={label} title={label} onClick={() => expand(!screen)}>{screen ? <CloseIcon /> : <FullScreenIcon />}</Button>}
      <DropdownMenu label="Plugin options" icon={<MoreIcon />} align="end" disabled={busy}
        items={[
          { id: 'refresh', label: 'Refresh plugin', icon: <RefreshIcon className={iconSize.row} /> },
          { id: 'uninstall', label: 'Uninstall ' + manifest.title, icon: <TrashIcon className={iconSize.row} />, variant: 'destructive' },
        ]} onSelect={id => {
          if (id === 'uninstall') setConfirm(true);
          else { setError(''); refresh(); if (!web) retry(value => value + 1); }
        }} />
    </header>}
    {error && <Alert role="alert" variant="destructive" dismiss={{ label: 'Dismiss', onClick: () => setError('') }}>
      {error}
    </Alert>}
    {state && web ? <PluginFrame manifest={manifest} state={state} web={web} busy={busy} dispatch={dispatch}
        onReview={draft => { if (active) setReview(current => current ?? draft); }} />
      : error ? <Button variant="outline" onClick={() => { setError(''); refresh(); retry(value => value + 1); }}>Retry</Button>
      : <PanelLoading label={'Loading ' + manifest.title + '…'} />}
    {active && choices.length > 0 && <Dialog variant="fit" onOpenChange={() => choose([])}>
      <DialogContent title="Scan X in Vis Browser" onClose={() => choose([])} manageFocus>
        <div className="flex flex-col gap-(--layout-md) p-(--layout-edge) type-ui">
          <p>Choose an X tab. It will navigate to two public searches. Allow JS on each page to share post previews, links and likes with Marketing.</p>
          {choices.map((item, index) => <Button key={item.id} variant="outline" onClick={() => void readX(item.id)}>
            {item.profile} · X tab {index + 1}
          </Button>)}
        </div>
      </DialogContent>
    </Dialog>}
    {active && review && <Dialog variant="fit" onOpenChange={open => { if (!open) setReview(undefined); }}>
      <DialogContent title="Review draft" onClose={() => setReview(undefined)} manageFocus>
        <div className="flex min-w-0 flex-col gap-(--layout-md) p-(--layout-edge) type-body">
          <p className="max-h-[50dvh] overflow-auto whitespace-pre-wrap wrap-anywhere select-text">{review.text}</p>
          <div className="flex flex-wrap justify-end gap-(--layout-sm)">
            <Button copy={review.text} label="Copy draft">Copy</Button>
            {review.destination === 'x' && <Button trailingIcon={<ArrowOutIcon className={iconSize.row} />} onClick={() => {
              const url = new URL('https://x.com/intent/tweet');
              url.searchParams.set('text', review.text);
              openExternalUrl(url.href);
              setReview(undefined);
            }}>Open in X</Button>}
          </div>
        </div>
      </DialogContent>
    </Dialog>}
    {confirm && <Dialog variant="fit" onOpenChange={open => { if (!busy) setConfirm(open); }}>
      <DialogContent title={'Uninstall ' + manifest.title + '?'} onClose={busy ? undefined : () => setConfirm(false)} manageFocus>
        <div className="flex flex-col gap-(--layout-md) p-(--layout-gutter) type-ui">
          <p>This removes {manifest.title} from all devices on this gateway. Reinstall it to access your data again.</p>
          <div className="flex flex-wrap justify-end gap-(--layout-sm)">
            <Button variant="cancel" disabled={busy} onClick={() => setConfirm(false)}>Cancel</Button>
            <Button variant="danger" disabled={busy} onClick={() => {
              setConfirm(false);
              void write(() => api.uninstall().then(() => null)).catch(refresh);
            }}>Uninstall</Button>
          </div>
        </div>
      </DialogContent>
    </Dialog>}
  </section>;
}
