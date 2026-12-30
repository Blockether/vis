import './browser-print.css';
import { captureBrowserPage } from '../lib/browser-capture';
import { useBrowserPreferences, type BrowserPreferences } from '../lib/browser-preferences';
import { BrowserOptions } from './BrowserOptions';
import { BrowserFind } from './BrowserFind';
import { BrowserData, type BrowserSheet } from './BrowserData';
import { browserError, useProfileAction } from './useProfileAction';
import { BrowserTools } from './BrowserTools';
import { useBrowserPage } from './useBrowserPage';
import { useCallback, useEffect, useRef, useState } from 'react';
import { desktopInvoke, openExternalUrl } from '../lib/desktop';
import { record } from '../lib/unchecked';
import { randomUuid } from '../lib/uuid';
import { userAgentFor } from '../lib/browser-viewport';
import { shellHost } from '../lib/host';
import { isPrivateLink, openPrivateLink } from '../lib/private-links';
import { proxied, proxyVisit, type PageLayout } from '../lib/browser-proxy';
import { useVisitState } from '../lib/review-memory';
import { useBrowserHistory } from '../lib/browser-history';
import { BrowserHistory } from './BrowserHistory';
import { BrowserComments, type BrowserComment } from './BrowserComments';
import { PageSurface, type Viewport } from './BrowserViewport';
import { BrowserRegion } from './BrowserRegion';
import { DesktopPage, type PageEvent, type PageHandle, type Selection } from './DesktopPage';
import { ArrowOutIcon, CodeIcon, CopyIcon, DeviceIcon, KeyArrowIcon, RefreshIcon, SelectIcon, ThinkingIcon, WebLinkIcon } from './icons';
import { Button, CloseButton } from './ui/button';
import { iconSize } from './ui/classes';
import { DropdownMenu } from './ui/dropdown-menu';
import { Input } from './ui/input';

const engines = {
  google: { name: 'Google', url: 'https://www.google.com/search?' },
  bing: { name: 'Bing', url: 'https://www.bing.com/search?' },
  duckduckgo: { name: 'DuckDuckGo', url: 'https://duckduckgo.com/?' },
};

function printPage(page: HTMLIFrameElement) {
  if (!page.isConnected || page.closest('[hidden]')) return;
  page.setAttribute('data-print-browser', '');
  try { window.print(); } finally { page.removeAttribute('data-print-browser'); }
}

function frameStyle(fit: { width: number; height: number; scale: number } | null, zoom: number) {
  if (!fit && zoom === 1) return;
  const scale = (fit?.scale ?? 1) * zoom;
  return {
    width: fit ? Math.round(fit.width / scale) : 100 / zoom + '%',
    height: fit ? Math.round(fit.height / scale) : 100 / zoom + '%',
    transform: 'scale(' + scale + ')',
  };
}

function webAddress(text: string, engine: BrowserPreferences['searchEngine']): string | null {
  const value = text.trim();
  if (!value || /[\r\n\\]/.test(value)) return null;
  const local = /^(localhost|127(?:\.\d+){3}|\[::1\]|0\.0\.0\.0)(?:[:/?#]|$)/i.test(value);
  if (!local && !value.includes(':') && !value.includes('@') && !isPrivateLink('https://' + value)
    && (/\s/.test(value.split('/')[0]) || !/[./?#]/.test(value))) {
    return engines[engine].url + new URLSearchParams({ q: value });
  }
  const scheme = /^[a-z][\w+.-]*:/i.test(value) && !/^[\w.-]+:\d+(?:[/?#]|$)/.test(value);
  try {
    const url = new URL(scheme ? value : (local ? 'http://' : 'https://') + value);
    return /^https?:$/.test(url.protocol) && !url.username && !url.password ? url.href : null;
  } catch {
    return null;
  }
}

type ReadingPosition = { key: number; offset: number; progress: number };
type History = { pages: string[]; index: number };
function visit(history: History, url: string): History {
  if (history.pages[history.index] === url) return history;
  const pages = [...history.pages.slice(0, history.index + 1), url].slice(-100);
  return { pages, index: pages.length - 1 };
}

export function BrowserPanel({ slot, active, session, scope, focused = true }: { slot: string; focused?: boolean; active: boolean; session: string; scope: string }) {
  const invoke = desktopInvoke();
  const [prefs] = useBrowserPreferences();
  const profile = useProfileAction(session, scope, invoke, () => menu('new'));
  const host = !invoke ? 'web' : /Mac/i.test(navigator.platform) ? 'mac' : 'desktop';
  const [privatePage, protect] = useState(false);
  const [sheet, setSheet] = useState<BrowserSheet | null>(null);
  const [downloads, allowDownloads] = useState(false);
  const [revision, refreshDownloads] = useState(0);
  const [finding, find] = useState(false);
  const [notice, notify] = useState('');
  const recent = useBrowserHistory(scope);
  const [showHistory, setShowHistory] = useState(false);
  const [tools, showTools] = useState(false);
  const [inspectorError, reportInspector] = useState('');
  const field = useRef<HTMLInputElement>(null);
  const native = useRef<PageHandle>(null);
  const [last, remember] = useVisitState(session, '');
  const requested = useRef(Boolean(invoke && last));
  const [history, setHistory] = useState<History>(() => ({ pages: last ? [last] : [], index: last ? 0 : -1 }));
  const [draft, setDraft] = useState<string | null>(null);
  const [loading, setLoading] = useState(!!last);
  const [error, setError] = useState('');
  const [picking, setPicking] = useState(false);
  const [comments, setComments] = useState(false);
  const [edit, setEdit] = useState<BrowserComment | null>(null);
  const [notes, setNotes] = useVisitState<BrowserComment[]>(session + ':comments', []);
  const [device, setDevice] = useVisitState<Viewport>(session + ':viewport', null);
  const [devices, showDevices] = useVisitState(session + ':devices', false);
  const agent = userAgentFor(!devices || device === 'width' ? null : device);
  const [override, setZoom] = useState<number>();
  const zoom = override ?? prefs.zoom;
  const [reload, setReload] = useState(0);
  const url = history.pages[history.index] ?? '';
  const privateLink = !invoke && isPrivateLink(url);
  // Keep the frame source stable when the document follows a link or redirects.
  const [{ layout, source: frameSource }, setFrame] = useState<{ layout: PageLayout; source?: string }>({ layout: 'desktop' });
  const reading = useRef<{ url: string; layout: PageLayout; position: ReadingPosition } | null>(null);
  const firstDocument = useRef(true);
  const changeLayout = useCallback((next: PageLayout) => {
    setFrame(previous => previous.layout === next ? previous : { layout: next });
  }, []);
  const proxy = !invoke && url && !privateLink ? proxied(url, layout) : null;
  const ready = !!url && !showHistory && !privateLink && !loading;
  const allowStorage = !!proxy
    || (!!url && shellHost() === 'web' && url.startsWith('https://') && new URL(url).origin !== window.location.origin);

  useEffect(() => {
    if (!loading) return;
    const timeout = setTimeout(() => {
      requested.current = false;
      setLoading(false);
      setError('This page is taking too long. Reload it or open it in your browser.');
    }, 20000);
    return () => clearTimeout(timeout);
  }, [loading, url]);

  useEffect(() => {
    if (!active || !focused) return;
    function shortcut(event: KeyboardEvent) {
      if (!(event.metaKey || event.ctrlKey) || event.key.toLowerCase() !== 'l') return;
      event.preventDefault();
      field.current?.focus();
      field.current?.select();
    }
    window.addEventListener('keydown', shortcut);
    return () => window.removeEventListener('keydown', shortcut);
  }, [active, focused]);

  function annotate(enabled: boolean) {
    setPicking(enabled);
    setShowHistory(false);
    setComments(false);
    setEdit(null);
    native.current?.send({ kind: 'annotate', active: enabled });
  }

  function selected({ label, path, url: page = url }: Selection & { url?: string }) {
    if (!active || !picking) return;
    setPicking(false);
    setEdit({ id: randomUuid(), label, path, url: page, comment: '' });
    setComments(true);
  }

  const { control, frame, searchFrame, inspect, disconnect, javascript, allowJavascript, reply } = useBrowserPage(slot, native, {
    inspecting: tools || finding,
    focused: active && focused, back: history.pages[history.index - 1], forward: history.pages[history.index + 1],
    url, proxy, loading, error, desktop: !!invoke, obstructed: picking || showHistory || comments || !!sheet || privatePage, go,
  });

  useEffect(() => {
    if (invoke || !url || !allowStorage) return;
    const origin = new URL(url).origin;
    function metadata(event: MessageEvent) {
      const target = frame.current?.contentWindow;
      if (!target || event.source !== target) return;
      if (event.data?.kind === 'vis.scroll' && proxy) {
        const { key, offset, progress } = event.data;
        if (event.data.url === proxied(url) && event.origin === new URL(proxy).origin &&
            Number.isInteger(key) && Number.isFinite(offset) && Number.isFinite(progress) && progress >= 0 && progress <= 1) {
          reading.current = { url, layout, position: { key, offset, progress } };
        }
        return;
      }
      if (event.data?.kind !== 'vis.history') return;
      if (!proxy) {
        if (prefs.history && event.origin === origin && event.data.url === url) {
          recent.describe(url, event.data.title, event.data.icon);
        }
        return;
      }
      const page = proxyVisit(event.origin, event.data.url, event.data.icon);
      if (!page || typeof event.data.title !== 'string') return;
      if (typeof event.data.mobile === 'boolean' && event.data.mobile !== (layout === 'mobile')) return;
      const saved = reading.current;
      const position = saved?.url === page.url && saved.layout !== layout ? saved.position : undefined;
      reading.current = position ? { url: page.url, layout, position } : null;
      target.postMessage({ kind: 'vis.scroll.init', url: event.data.url, position }, event.origin);
      const replace = firstDocument.current;
      firstDocument.current = false;
      setFrame(previous => previous.source || previous.layout !== layout ? previous : { layout, source: proxy });
      setLoading(false);
      remember(page.url);
      setHistory(previous => replace
        ? { ...previous, pages: previous.pages.map((item, index) => index === previous.index ? page.url : item) }
        : visit(previous, page.url));
      if (prefs.history) recent.visit(page.url, event.data.title, page.icon);
    }
    window.addEventListener('message', metadata);
    return () => window.removeEventListener('message', metadata);
  }, [invoke, prefs.history, url, allowStorage, frame, recent, proxy, remember, layout]);

  // Some engines report the title before the navigation finishes.
  const committedPage = useRef('');
  const pendingTitle = useRef<{ url: string; title: string } | null>(null);
  function pageChanged(page: PageEvent) {
    if (page.kind === 'title') {
      if (!prefs.history || privatePage) return;
      if (page.url !== committedPage.current) pendingTitle.current = page;
      else recent.describe(page.url, page.title);
      return;
    }
    if (page.kind === 'download') {
      if (page.ok) {
        refreshDownloads(value => value + 1);
        notify('File saved to Downloads.');
      } else reportInspector('This file could not be downloaded.');
      return;
    }
    if (page.kind === 'browser') return reply(page);
    if (page.kind === 'selection') return selected(page);
    if (page.kind === 'cancel') return setPicking(false);
    disconnect();
    setPicking(false);
    setLoading(page.loading);
    if (!page.loading) {
      setError('');
      if (!privatePage) remember(page.url);
      committedPage.current = page.url;
      const pending = pendingTitle.current;
      pendingTitle.current = null;
      if (!privatePage && prefs.history) recent.visit(page.url, pending?.url === page.url ? pending.title : undefined);
      const replace = requested.current;
      requested.current = false;
      setHistory((previous) => replace
        ? { ...previous, pages: previous.pages.map((item, index) => index === previous.index ? page.url : item) }
        : visit(previous, page.url));
    }
  }

  function go(destination: string, delta = 0, navigate = false) {
    if (picking) annotate(false);
    find(false);
    notify('');
    reportInspector('');
    setDraft(null);
    setError('');
    setShowHistory(false);
    if (!invoke && prefs.history && !isPrivateLink(destination) && !proxied(destination)) recent.visit(destination);
    if (!invoke && isPrivateLink(destination)) {
      void openPrivateLink(destination).catch(() => setError('Could not open this private link.'));
      return;
    }
    reading.current = null;
    firstDocument.current = true;
    if (frameSource && frameSource === proxied(destination, layout) && url !== destination) setReload(value => value + 1);
    setFrame({ layout });
    requested.current = !!invoke;
    setLoading(true);
    if (!privatePage) remember(destination);
    if (delta) {
      setHistory({ ...history, index: history.index + delta });
      native.current?.send({ kind: delta < 0 ? 'back' : 'forward' });
    } else if (url === destination) {
      if (invoke && !error) {
        // pushState may have moved the native view since the last load event.
        native.current?.send(navigate ? { kind: 'navigate', url: destination } : { kind: 'reload' });
      } else setReload((value) => value + 1);
    } else {
      setHistory(visit(history, destination));
      native.current?.send({ kind: 'navigate', url: destination });
    }
  }

  function chooseDevice(next: Viewport) {
    if (picking) annotate(false);
    if (invoke && url && userAgentFor(next === 'width' ? null : next) !== agent) {
      // Changing identity creates a fresh native view with the same profile.
      requested.current = true;
      setHistory({ pages: [url], index: 0 });
      setLoading(true);
    }
    setZoom(undefined);
    setDevice(next);
  }

  const canFill = !!invoke && ready && active && focused && url.startsWith('https://') && !error
    && !control?.enabled && !javascript && !tools && !finding && !picking && !comments;

  function menu(id: string) {
    reportInspector('');
    if (id === 'autofill' && canFill) {
      // Protect the native page before asking for a login.
      protect(true);
      void native.current?.perform({ kind: 'autofill' }).then(filled => {
        if (filled === null) return protect(privatePage);
        remember('');
        const result = record<{ error: string | null }>(filled);
        if (typeof result?.error === 'string') reportInspector(result.error);
      }).catch(reason => {
        protect(privatePage);
        reportInspector(browserError(reason));
      });
    }
    if (id === 'diagnostics') {
      if (picking) annotate(false);
      setComments(false);
      setShowHistory(false);
      showTools(!tools);
    }
    if (id === 'find') {
      if (picking) annotate(false);
      setComments(false);
      find(true);
    }
    if (id === 'downloads' || id === 'clear' || id === 'import') setSheet(id);
    if (id === 'passwords' || id === 'autofillSettings') {
      if (host === 'mac') void profile({ kind: id }).catch(reason => reportInspector(browserError(reason)));
      if (host === 'web') setSheet(id);
    }
    if (id === 'devtools' || id === 'capture' || id === 'print') {
      const page = frame.current;
      if (invoke) {
        void native.current?.perform({ kind: id === 'capture' ? 'saveScreenshot' : id }).then(() => {
          if (id === 'capture') {
            refreshDownloads(value => value + 1);
            notify('Screenshot saved to Downloads.');
          }
        }).catch(reason => reportInspector(browserError(reason)));
      } else if (page && id === 'capture') {
        void captureBrowserPage(page).catch(reason => {
          if (!(reason instanceof DOMException && reason.name === 'AbortError')) reportInspector(browserError(reason));
        });
      } else if (page && id === 'print') {
        setTimeout(() => printPage(page), 0);
      }
    }
    if (id === 'agent-control') control?.toggle();
    if (id === 'history') {
      find(false);
      if (picking) annotate(false);
      setComments(false);
      setShowHistory(true);
    }
    if (id === 'open') openExternalUrl(url);
    if (id === 'copy') {
      const failed = () => setError('Could not copy the address.');
      if (navigator.clipboard) void navigator.clipboard.writeText(url).catch(failed);
      else failed();
    }
    if (id === 'new') {
      protect(false);
      find(false);
      notify('');
      allowDownloads(false);
      showTools(false);
      setShowHistory(false);
      setFrame({ layout });
      remember('');
      setHistory({ pages: [], index: -1 });
      setDraft(null);
      setError('');
      setLoading(false);
      setPicking(false);
      setComments(false);
      setZoom(undefined);
      field.current?.focus();
    }
  }

  if (!active && !url) return null;
  return (
    <section aria-label="Browser" hidden={!active} className="@container flex min-h-0 flex-1 flex-col hidden:hidden">
      <form className="flex @max-sm:flex-wrap @max-sm:justify-between shrink-0 items-center gap-(--layout-icon-gap) border-b border-edge edge-start edge-end py-(--layout-sm)"
        onSubmit={(event) => {
          event.preventDefault();
          const destination = webAddress(draft ?? url, prefs.searchEngine);
          if (!destination) {
            setError('Enter an HTTP or HTTPS address.');
            return;
          }
          field.current?.blur();
          go(destination, 0, true);
        }}>
        <Button size="icon" variant="ghost" aria-label="Back" title="Back" disabled={history.index <= 0}
          onClick={() => go(history.pages[history.index - 1], -1)}><KeyArrowIcon direction="left" /></Button>
        <Button size="icon" variant="ghost" aria-label="Forward" title="Forward" disabled={history.index + 1 >= history.pages.length}
          onClick={() => go(history.pages[history.index + 1], 1)}><KeyArrowIcon direction="right" /></Button>
        <Button size="icon" variant="ghost" aria-label="Reload" title="Reload" disabled={!url}
          onClick={() => go(url)}><RefreshIcon isBusy={loading} /></Button>
        <Input ref={field} className="flex-1 @max-sm:order-first @max-sm:basis-full" htmlSize={1} aria-label="Address" placeholder="URL or query"
          value={draft ?? url} spellCheck={false} autoCorrect="off" autoCapitalize="none" inputMode="url" autoComplete="off"
          onFocus={(event) => event.target.select()} onChange={(event) => { setError(''); setDraft(event.target.value); }}
          onKeyDown={(event) => {
            if (event.key === 'Escape') {
              event.stopPropagation();
              setDraft(null);
              setError('');
              field.current?.blur();
            }
          }} />
        <Button size="icon" variant="ghost" aria-label="Annotate" title={invoke ? 'Annotate an element or area' : 'Annotate an area'}
          aria-pressed={picking} className="aria-pressed:text-accent-ink" disabled={!url || privatePage} onClick={() => annotate(!picking)}>
          <SelectIcon />
        </Button>
        <Button size="icon" variant="ghost" aria-label="Comments" title="Comments" aria-expanded={comments}
          className="aria-expanded:text-accent-ink" onClick={() => {
            if (picking) annotate(false);
            setShowHistory(false);
            setEdit(null);
            setComments(!comments);
          }}>
          <ThinkingIcon />
          {notes.length > 0 && <span className="type-control-caption text-accent-ink">{notes.length}</span>}
        </Button>
        <Button size="icon" variant="ghost" aria-label="Toggle device toolbar" title="Toggle device toolbar"
          aria-pressed={devices} className="aria-pressed:text-accent-ink" onClick={() => {
            if (devices) chooseDevice(null);
            showDevices(!devices);
          }}><DeviceIcon /></Button>
        <DropdownMenu label="Page tools" icon={<CodeIcon />} align="end" onSelect={menu} items={[
          { id: 'new', label: 'New page' },
          ...(invoke ? [{ id: 'devtools', label: 'Open DevTools', disabled: !url || !focused || showHistory || privatePage }] : []),
          { id: 'diagnostics', label: tools ? 'Close page diagnostics' : 'Page diagnostics', disabled: !url || privatePage },
          ...(control ? [{ id: 'agent-control', label: control.enabled ? 'Stop agent control' : 'Allow agent control', disabled: privatePage && !control.enabled }] : []),
          { id: 'open', label: 'Open in browser', icon: <ArrowOutIcon />, disabled: !url },
          { id: 'copy', label: 'Copy URL', icon: <CopyIcon />, disabled: !url },
        ]} />
        <BrowserOptions session={session} focused={active && focused && (control?.visible ?? true)}
          host={host} autofill={canFill} ready={ready} zoom={zoom} changeZoom={setZoom} devices={devices} device={device}
          choose={(next, enabled) => { chooseDevice(next); showDevices(enabled); }} onSelect={menu} />
      </form>
      {finding && ready && active && focused && <BrowserFind native={native} searchFrame={searchFrame} close={() => find(false)} />}
      {sheet && <BrowserData key={scope} sheet={sheet} host={host} call={profile} canDownload={ready}
        downloads={downloads} revision={revision} toggleDownloads={() => {
          setSheet(null);
          allowDownloads(!downloads);
          setLoading(true);
          setReload(value => value + 1);
        }} clearHistory={() => recent.remove(recent.pages)} close={() => setSheet(null)} />}
      {notice && <div role="status" className="flex items-center justify-between edge-start edge-end type-control-detail text-fg">
        <Button variant="ghost" onClick={() => { notify(''); setSheet('downloads'); }}>{notice}</Button>
        <CloseButton aria-label="Dismiss download" onClick={() => notify('')} />
      </div>}
      {privatePage && <div role="status" className="edge-start edge-end type-control-detail text-fg">
        AutoFill protects this tab from agent control. Choose New page to resume.
      </div>}
      {control?.enabled && focused && !privatePage && <div className="flex flex-wrap items-center justify-between edge-start edge-end type-control-detail text-fg">
        <span role="status">{control.status}</span>
        {url && !loading && !error && !showHistory && <Button variant="ghost" aria-pressed={javascript}
          title="Let the agent run JavaScript that can read and change data on this page until you leave or reload it."
          onClick={() => allowJavascript(!javascript)}>{javascript ? 'Stop JS' : 'Allow JS'}</Button>}
        <Button variant="ghost" onClick={control.toggle}>Stop agent control</Button>
      </div>}
      {inspectorError && <div role="alert" className="edge-start edge-end type-control-detail text-fg">{inspectorError}</div>}
      {control?.error && focused && <div role="alert" className="edge-start edge-end type-control-detail text-fg">{control.error}</div>}
      {comments && <BrowserComments key={edit ? 'edit' : 'list'} notes={notes} edit={edit} onEdit={setEdit}
        onChange={setNotes} onClose={() => { setEdit(null); setComments(false); }} />}
      {error && <div role="alert" className="edge-start edge-end py-(--layout-sm) type-control-detail text-fg">{error}</div>}
      {showHistory && <BrowserHistory recent={recent} open={go} close={() => setShowHistory(false)} />}
      <div className={showHistory ? 'hidden' : 'contents'}>
      <PageSurface enabled={devices} device={device} choose={chooseDevice} native={!!invoke} onLayout={changeLayout} zoom={zoom}>{fit =>
        !url || privateLink ? !showHistory && (
          <div className="flex h-full w-full flex-col">
            {!privateLink && recent.pages.length > 0 ? <BrowserHistory recent={recent} open={go} /> : (
              <div className="flex flex-1 flex-col items-center justify-center gap-(--layout-md) text-dialog-hint">
                <WebLinkIcon className={iconSize.mark} />
                <span className="type-control-detail">{privateLink ? 'Open this private link in the app.' : 'Search ' + engines[prefs.searchEngine].name + ' or enter a URL'}</span>
              </div>
            )}
          </div>
        ) : invoke ? (
          <DesktopPage session={session} scope={scope} key={reload} ref={native} invoke={invoke} active={active && !showHistory && !sheet} url={url} onPage={pageChanged}
            userAgent={agent} scale={(fit?.scale ?? 1) * zoom}
            onError={() => { setLoading(false); setError('Could not open this page. Try opening it in your browser.'); }} />
        ) : (
          <>
            <iframe ref={frame} key={String(allowStorage) + reload} title="Browser page" src={proxy ? frameSource ?? proxy : url} referrerPolicy="no-referrer"
              sandbox={'allow-forms allow-scripts' + (allowStorage ? ' allow-same-origin' : '') + (downloads ? ' allow-downloads' : '')}
              hidden={showHistory} className="absolute left-0 top-0 h-full w-full max-w-none origin-top-left border-0"
              style={frameStyle(fit, zoom)}
              onLoad={event => {
                disconnect();
                setLoading(false);
                if (proxy) {
                  // Firefox does not always expose the parent origin to the document.
                  event.currentTarget.contentWindow?.postMessage({ kind: 'vis.history.request' }, '*');
                  return;
                }
                if (!prefs.history || !allowStorage || new URL(event.currentTarget.src).origin !== location.origin) return;
                try {
                  const doc = event.currentTarget.contentDocument;
                  if (doc) recent.describe(url, doc.title, doc.querySelector<HTMLLinkElement>('link[rel~="icon" i]')?.href);
                } catch (reason) {
                  // WebKit can deny access to a sandboxed document.
                  if (!(reason instanceof DOMException && reason.name === 'SecurityError')) throw reason;
                }
              }} />
            {picking && <BrowserRegion scale={(fit?.scale ?? 1) * zoom} select={selected} />}
          </>
        )}
      </PageSurface>
      </div>
      {tools && url && active && focused && !showHistory && !comments && !picking && !loading &&
        <BrowserTools key={url} inspect={inspect} onClose={() => showTools(false)} />}
    </section>
  );
}
