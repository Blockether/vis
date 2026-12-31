import { AnnotationDock } from './AnnotationDock';
import { readSelection } from '@/lib/browser-annotations';
import { useAnnotations } from './useAnnotations';
import { captureBrowserPage } from '@/lib/browser-capture';
import { useBrowserPreferences, type BrowserPreferences } from '@/lib/browser-preferences';
import { BrowserOptions } from '@/components/BrowserOptions/BrowserOptions';
import { BrowserFind } from '@/components/BrowserFind/BrowserFind';
import { BrowserData, type BrowserSheet } from '@/components/BrowserData/BrowserData';
import { ClearBrowsingData } from '@/components/ClearBrowsingData/ClearBrowsingData';
import { browserError, useProfileAction } from '@/lib/useProfileAction';
import { BrowserTools } from '@/components/BrowserTools/BrowserTools';
import { useBrowserPage } from '@/lib/useBrowserPage';
import { useCallback, useEffect, useRef, useState } from 'react';
import { desktopInvoke, openExternalUrl } from '@/lib/desktop';
import { record } from '@/lib/unchecked';
import { randomUuid } from '@/lib/uuid';
import { userAgentFor } from '@/lib/browser-viewport';
import { shellHost } from '@/lib/host';
import { isPrivateLink, openPrivateLink } from '@/lib/private-links';
import { proxied, proxyVisit, type PageLayout } from '@/lib/browser-proxy';
import { useVisitState } from '@/lib/review-memory';
import { useBrowserHistory } from '@/lib/browser-history';
import { BrowserHistory } from '@/components/BrowserHistory/BrowserHistory';
import { BrowserComments, type BrowserComment } from '@/components/BrowserComments/BrowserComments';
import { PageSurface, type Viewport } from '@/components/PageSurface/PageSurface';
import { BrowserRegion } from '@/components/BrowserRegion/BrowserRegion';
import { DesktopPage, type PageEvent, type PageHandle, type Selection } from '@/components/DesktopPage/DesktopPage';
import {
  AgentIcon, AppIcon, ArrowOutIcon, CodeIcon, CopyIcon, DeviceIcon, KeyArrowIcon, PlusIcon, RefreshIcon,
  SelectIcon, ThinkingIcon, WebLinkIcon,
} from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { DropdownMenu } from '@/components/DropdownMenu/DropdownMenu';
import { Input } from '@/components/Input/Input';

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
  const [sheet, setSheet] = useState<BrowserSheet | 'clear' | null>(null);
  const clearing = sheet === 'clear';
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
  const [barHidden, hideBar] = useState(false);
  const [reviewRequested, setReviewRequested] = useVisitState(session + ':review-comments', false);
  const [markersHidden, hideMarkers] = useState(false);
  const [listOpen, setListOpen] = useState(false);
  const comments = listOpen || reviewRequested;
  const [edit, setEdit] = useState<BrowserComment | null>(null);
  const [preview, setPreview] = useState<BrowserComment['changes']>();
  const [notes, setNotes] = useVisitState<BrowserComment[]>(session + ':comments', []);
  const [device, setDevice] = useVisitState<Viewport>(session + ':viewport', null);
  const [devices, showDevices] = useVisitState(session + ':devices', false);
  const agent = userAgentFor(!devices || device === 'width' ? null : device);
  const [override, setZoom] = useState<number>();
  const zoom = override ?? prefs.zoom;
  const [reload, setReload] = useState(0);
  const url = history.pages[history.index] ?? '';
  const privateLink = !invoke && isPrivateLink(url);
  // A new src destroys the live document. Use the viewport only for the next navigation.
  const [layout, setLayout] = useState<PageLayout>('desktop');
  const [frameSource, setFrameSource] = useState<string | null>(null);
  const firstDocument = useRef(true);
  const proxy = !invoke && url && !privateLink ? proxied(url) : null;
  const changeLayout = useCallback((next: PageLayout) => {
    setLayout(next);
    if (proxy) setFrameSource(previous => previous ?? proxied(url, next));
  }, [proxy, url]);
  const ready = !!url && !clearing && !showHistory && !privateLink && !loading;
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
    if (!active || !focused || clearing) return;
    function shortcut(event: KeyboardEvent) {
      if (event.key === 'Escape' && picking && !event.defaultPrevented) {
        setPicking(false);
        hideMarkers(false);
        return;
      }
      if (!(event.metaKey || event.ctrlKey) || event.key.toLowerCase() !== 'l') return;
      event.preventDefault();
      field.current?.focus();
      field.current?.select();
    }
    window.addEventListener('keydown', shortcut);
    return () => window.removeEventListener('keydown', shortcut);
  }, [active, focused, clearing, picking]);

  function setComments(open: boolean) {
    setReviewRequested(false);
    setListOpen(open);
  }

  function annotate(enabled: boolean) {
    hideBar(false);
    setPicking(enabled);
    setPreview(undefined);
    setShowHistory(false);
    setComments(false);
    setEdit(null);
    if (!enabled) hideMarkers(false);
  }

  function selected({ label, path, rect, styles, pin, url: page = url }: Selection & { url?: string }) {
    if (!active || !focused || (!picking && !edit && !reviewRequested) || privatePage) return;
    // The native page may have changed its route through pushState since its last load.
    if (page !== url) {
      if (!invoke || !URL.canParse(page) || new URL(page).origin !== new URL(url).origin) return;
      setHistory(previous => visit(previous, page));
    }
    if (edit && edit.url === page) {
      // Keep draft text and style edits while the page picker re-arms.
      const extra = edit.extra ?? [];
      const duplicate = pin !== undefined || [edit, ...extra].some(item => item.path === path);
      setEdit({ ...edit, extra: duplicate ? extra : [...extra, { label, path, rect, styles }] });
      return;
    }
    const saved = pin === undefined ? undefined : notes[pin - 1];
    if (pin !== undefined && (!saved || saved.url !== page || markersHidden)) return;
    hideBar(false);
    setPicking(false);
    setEdit(saved ?? { id: randomUuid(), label, path, rect, styles, url: page, comment: '' });
    setComments(true);
  }

  const { control, frame, searchFrame, inspect, disconnect, javascript, allowJavascript, reply } = useBrowserPage(slot, native, {
    inspecting: tools || finding,
    focused: active && focused, back: history.pages[history.index - 1], forward: history.pages[history.index + 1],
    url, proxy, loading, error, desktop: !!invoke, obstructed: picking || showHistory || comments || !!sheet || privatePage, go,
  });

  const annotating = active && focused && ready && !sheet && !privatePage && (picking || reviewRequested || edit?.url === url);
  const { pins, connected } = useAnnotations({
    enabled: annotating, native, frame, url, proxy, notes, edit, preview, hidden: markersHidden,
    select: selected, cancel: () => annotate(false),
  });

  useEffect(() => {
    if (invoke || !url || !allowStorage) return;
    const origin = new URL(url).origin;
    function metadata(event: MessageEvent) {
      const target = frame.current?.contentWindow;
      if (!target || event.source !== target) return;
      if (event.data?.kind !== 'vis.history') return;
      if (!proxy) {
        if (prefs.history && event.origin === origin && event.data.url === url) {
          recent.describe(url, event.data.title, event.data.icon);
        }
        return;
      }
      const page = proxyVisit(event.origin, event.data.url, event.data.icon);
      if (!page || typeof event.data.title !== 'string') return;
      target.postMessage({ kind: 'vis.layout', mobile: layout === 'mobile' }, event.origin);
      const replace = firstDocument.current;
      firstDocument.current = false;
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

  useEffect(() => {
    if (proxy) frame.current?.contentWindow?.postMessage({ kind: 'vis.layout', mobile: layout === 'mobile' }, new URL(proxy).origin);
  }, [frame, proxy, layout]);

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
    if (page.kind === 'selection') {
      const area = readSelection(page);
      if (area) selected({ ...area, url: page.url });
      return;
    }
    if (page.kind === 'cancel') return annotate(false);
    disconnect();
    if (picking || edit) annotate(false);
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
    if (clearing) setSheet(null);
    if (picking || comments) annotate(false);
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
    firstDocument.current = true;
    if (frameSource && frameSource === proxied(destination, layout) && url !== destination) setReload(value => value + 1);
    setFrameSource(invoke ? null : proxied(destination, layout));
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
    if (picking || edit) annotate(false);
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
    if (id === 'annotate') annotate(!picking);
    if (id === 'comments') {
      if (picking) annotate(false);
      setShowHistory(false);
      setEdit(null);
      setPreview(undefined);
      setComments(!comments);
    }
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
      if (picking || comments) annotate(false);
      setShowHistory(false);
      showTools(!tools);
    }
    if (id === 'find') {
      if (picking || comments) annotate(false);
      find(true);
    }
    if (id === 'clear') {
      find(false);
      if (picking || comments) annotate(false);
      showTools(false);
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
      if (picking || comments) annotate(false);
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
      setFrameSource(null);
      remember('');
      setHistory({ pages: [], index: -1 });
      setDraft(null);
      setError('');
      setLoading(false);
      annotate(false);
      setZoom(undefined);
      field.current?.focus();
    }
  }

  if (!active && !url) return null;
  const floating = !invoke && !!url && !privateLink && (picking || !!edit);
  const annotationUI = (comments || (picking && !barHidden)) && (
    <BrowserComments key={edit?.id ?? (picking ? 'pick' : 'list')} notes={notes} edit={edit} onEdit={setEdit} onPreview={setPreview}
          floating={floating} compact={picking && !comments} markersHidden={markersHidden} onToggleMarkers={() => hideMarkers(!markersHidden)}
          onReview={() => menu('comments')} onResume={ready && !privatePage ? () => annotate(true) : undefined}
          onChange={setNotes} onClose={() => annotate(false)} />
  );
  return (
    <section data-browser-panel aria-label="Browser" hidden={!active} className="@container flex min-h-0 flex-1 flex-col hidden:hidden">
      <form inert={clearing} className="flex min-h-[calc(var(--layout-touch-target)+var(--layout-pixel))] shrink-0 items-center icon-row border-b border-edge edge-start edge-end"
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
        <Input ref={field} className="flex-1" htmlSize={1} aria-label="Address" placeholder="URL or query"
          inputClassName="focus:ring-(length:--focus-width) focus:ring-inset focus:ring-accent-edge"
          value={draft ?? url} spellCheck={false} autoCorrect="off" autoCapitalize="none" inputMode="url" autoComplete="off"
          onMouseDown={event => {
            // WebKit places the caret after focus, clearing the first selection.
            if (event.button !== 0 || event.currentTarget === document.activeElement) return;
            event.preventDefault();
            event.currentTarget.focus();
          }}
          onFocus={event => {
            event.currentTarget.select();
            event.currentTarget.scrollLeft = 0;
          }}
          onChange={(event) => { setError(''); setDraft(event.target.value); }}
          onKeyDown={(event) => {
            if (event.key === 'Escape' && !event.nativeEvent.isComposing) {
              event.preventDefault();
              event.stopPropagation();
              setDraft(null);
              setError('');
              field.current?.blur();
            }
          }} />
        <Button size="icon" variant="ghost" aria-label="Annotate" title="Annotate an element or area"
          aria-pressed={picking} className="@max-sm:hidden aria-pressed:text-accent-ink" disabled={!url || privatePage} onClick={() => menu('annotate')}>
          <SelectIcon />
        </Button>
        <Button size="icon" variant="ghost" aria-label="Comments" title="Comments" aria-expanded={comments}
          className="@max-sm:hidden aria-expanded:text-accent-ink" onClick={() => menu('comments')}>
          <ThinkingIcon />
          {notes.length > 0 && !comments && !picking && (
            <span className="absolute -end-(--layout-sm) -top-(--layout-xs) bg-panel-2 type-control-caption text-accent-ink">{notes.length}</span>
          )}
        </Button>
        <Button size="icon" variant="ghost" aria-label="Toggle device toolbar" title="Toggle device toolbar"
          aria-pressed={devices} className="@max-sm:hidden aria-pressed:text-accent-ink" onClick={() => {
            if (devices) chooseDevice(null);
            showDevices(!devices);
          }}><DeviceIcon /></Button>
        <DropdownMenu label="Page tools" icon={<CodeIcon />} align="end" onSelect={menu} items={[
          { id: 'new', icon: <PlusIcon />, label: 'New page' },
          { id: 'annotate', label: picking ? 'Stop annotating' : 'Annotate', icon: <SelectIcon />, disabled: !url || privatePage },
          { id: 'comments', label: comments ? 'Hide comments' : notes.length ? `Comments (${notes.length})` : 'Comments', icon: <ThinkingIcon /> },
          ...(invoke ? [{ id: 'devtools', icon: <CodeIcon />, label: 'Open DevTools', disabled: !url || !focused || showHistory || privatePage }] : []),
          { id: 'diagnostics', icon: <AppIcon name="activity" />, label: tools ? 'Close page diagnostics' : 'Page diagnostics', disabled: !url || privatePage },
          ...(control ? [{ id: 'agent-control', icon: <AgentIcon />, label: control.enabled ? 'Stop agent control' : 'Allow agent control', disabled: privatePage && !control.enabled }] : []),
          { id: 'open', label: 'Open in browser', icon: <ArrowOutIcon />, disabled: !url },
          { id: 'copy', label: 'Copy URL', icon: <CopyIcon />, disabled: !url },
        ]} />
        <BrowserOptions annotationBar={picking && !comments ? { hidden: barHidden, toggle: () => hideBar(value => !value) } : undefined}
          host={host} autofill={canFill} ready={ready} zoom={zoom} changeZoom={setZoom} devices={devices} device={device}
          choose={(next, enabled) => { chooseDevice(next); showDevices(enabled); }} onSelect={menu} />
      </form>
      {finding && ready && active && focused && <BrowserFind native={native} searchFrame={searchFrame} close={() => find(false)} />}
      {clearing && <ClearBrowsingData key={scope} host={host} call={profile} recent={recent}
        close={() => { setSheet(null); field.current?.focus(); }} />}
      {sheet && !clearing && <BrowserData key={scope} sheet={sheet} host={host} call={profile} canDownload={ready}
        downloads={downloads} revision={revision} toggleDownloads={() => {
          setSheet(null);
          allowDownloads(!downloads);
          setLoading(true);
          setReload(value => value + 1);
        }} close={() => setSheet(null)} />}
      <div hidden={clearing} className="contents hidden:hidden">
      {notice && <div role="status" className="flex items-center justify-between edge-start edge-end type-ui text-fg">
        <Button variant="ghost" onClick={() => { notify(''); setSheet('downloads'); }}>{notice}</Button>
        <Button variant="close" aria-label="Dismiss download" onClick={() => notify('')} />
      </div>}
      {privatePage && <div role="status" className="edge-start edge-end type-ui text-fg">
        AutoFill protects this tab from agent control. Choose New page to resume.
      </div>}
      {control?.enabled && focused && !privatePage && <div className="flex flex-wrap items-center justify-between edge-start edge-end type-ui text-fg">
        <span role="status">{control.status}</span>
        {url && !loading && !error && !showHistory && <Button variant="ghost" aria-pressed={javascript}
          title="Let the agent run JavaScript that can read and change data on this page until you leave or reload it."
          onClick={() => allowJavascript(!javascript)}>{javascript ? 'Stop JS' : 'Allow JS'}</Button>}
        <Button variant="ghost" onClick={control.toggle}>Stop agent control</Button>
      </div>}
      {inspectorError && <div role="alert" className="edge-start edge-end type-ui text-fg">{inspectorError}</div>}
      {control?.error && focused && <div role="alert" className="edge-start edge-end type-ui text-fg">{control.error}</div>}
      {error && <div role="alert" className="edge-start edge-end py-(--layout-sm) type-ui text-fg">{error}</div>}
      {showHistory && <BrowserHistory recent={recent} open={go} close={() => setShowHistory(false)} />}
      <div className={showHistory ? 'hidden' : 'contents'}>
      <PageSurface enabled={devices} device={device} choose={chooseDevice} native={!!invoke} onLayout={changeLayout} zoom={zoom}>{fit =>
        !url || privateLink ? !showHistory && (
          <div className="flex h-full w-full flex-col">
            {!privateLink && recent.pages.length > 0 ? <BrowserHistory recent={recent} open={go} /> : (
              <div className="flex flex-1 flex-col items-center justify-center gap-(--layout-md) text-dialog-hint">
                <WebLinkIcon className={iconSize.mark} />
                <span className="type-ui">{privateLink ? 'Open this private link in the app.' : 'Search ' + engines[prefs.searchEngine].name + ' or enter a URL'}</span>
              </div>
            )}
          </div>
        ) : invoke ? (
          <DesktopPage menuPreview={!privatePage && focused} session={session} scope={scope} key={reload} ref={native} invoke={invoke} active={active && !showHistory && !sheet} url={url} onPage={pageChanged}
            userAgent={agent} scale={(fit?.scale ?? 1) * zoom}
            onError={() => { setLoading(false); setError('Could not open this page. Try opening it in your browser.'); }} />
        ) : (
          <>
            <iframe ref={frame} key={String(allowStorage) + reload} title="Browser page" src={proxy ? frameSource ?? undefined : url} referrerPolicy="no-referrer"
              sandbox={'allow-forms allow-scripts' + (allowStorage ? ' allow-same-origin' : '') + (downloads ? ' allow-downloads' : '')}
              hidden={showHistory} className="absolute left-0 top-0 h-full w-full max-w-none origin-top-left border-0"
              style={frameStyle(fit, zoom)}
              onLoad={event => {
                disconnect();
                if (picking || edit) annotate(false);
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
            {annotating && !connected && <BrowserRegion scale={(fit?.scale ?? 1) * zoom} select={selected}
              pins={pins} />}
            {floating && annotationUI && (
              <AnnotationDock key={edit?.id ?? 'toolbar'} target={edit?.rect} scale={(fit?.scale ?? 1) * zoom}>
                {annotationUI}
              </AnnotationDock>
            )}
          </>
        )}
      </PageSurface>
      </div>
      {!floating && annotationUI}
      {tools && url && active && focused && !showHistory && !comments && !picking && !loading &&
        <BrowserTools key={url} inspect={inspect} onClose={() => showTools(false)} />}
      </div>
    </section>
  );
}
