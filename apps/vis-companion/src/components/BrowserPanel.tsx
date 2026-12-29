import { useEffect, useRef, useState } from 'react';
import { desktopInvoke, openExternalUrl } from '../lib/desktop';
import { randomUuid } from '../lib/uuid';
import { isPrivateLink } from '../lib/private-links';
import { useVisitState } from '../lib/review-memory';
import { BrowserComments, type BrowserComment } from './BrowserComments';
import { BrowserRegion } from './BrowserRegion';
import { DesktopPage, type PageEvent, type PageHandle, type Selection } from './DesktopPage';
import { ArrowOutIcon, CopyIcon, KeyArrowIcon, MoreIcon, RefreshIcon, SelectIcon, ThinkingIcon, WebLinkIcon } from './icons';
import { Button } from './ui/button';
import { iconSize } from './ui/classes';
import { DropdownMenu } from './ui/dropdown-menu';
import { Input } from './ui/input';

function webAddress(text: string): string | null {
  const value = text.trim();
  if (!value || /[\r\n\\]/.test(value)) return null;
  if (/^[^.:/?#@]+$/.test(value) && /\s/.test(value)) {
    return 'https://www.google.com/search?' + new URLSearchParams({ q: value });
  }
  const local = /^(localhost|127(?:\.\d+){3}|\[::1\]|0\.0\.0\.0)(?:[:/?#]|$)/i.test(value);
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

export function BrowserPanel({ active, session }: { active: boolean; session: string }) {
  const invoke = desktopInvoke();
  const field = useRef<HTMLInputElement>(null);
  const native = useRef<PageHandle>(null);
  const [last, remember] = useVisitState(session, '');
  const [history, setHistory] = useState<History>(() => ({ pages: last ? [last] : [], index: last ? 0 : -1 }));
  const [draft, setDraft] = useState<string | null>(null);
  const [loading, setLoading] = useState(false);
  const [error, setError] = useState('');
  const [picking, setPicking] = useState(false);
  const [comments, setComments] = useState(false);
  const [edit, setEdit] = useState<BrowserComment | null>(null);
  const [notes, setNotes] = useVisitState<BrowserComment[]>(session + ':comments', []);
  const [zoom, setZoom] = useState(1);
  const [reload, setReload] = useState(0);
  const url = history.pages[history.index] ?? '';
  const privateLink = !invoke && isPrivateLink(url);

  useEffect(() => {
    if (!active) return;
    function shortcut(event: KeyboardEvent) {
      if (!(event.metaKey || event.ctrlKey) || event.key.toLowerCase() !== 'l') return;
      event.preventDefault();
      field.current?.focus();
      field.current?.select();
    }
    window.addEventListener('keydown', shortcut);
    return () => window.removeEventListener('keydown', shortcut);
  }, [active]);

  function annotate(enabled: boolean) {
    setPicking(enabled);
    setComments(false);
    setEdit(null);
    native.current?.send({ kind: 'annotate', active: enabled });
  }

  function selected({ label, path }: Selection) {
    if (!active || !picking) return;
    setPicking(false);
    setEdit({ id: randomUuid(), label, path, url, comment: '' });
    setComments(true);
  }

  function pageChanged(page: PageEvent) {
    if (page.kind === 'selection') return selected(page);
    if (page.kind === 'cancel') return setPicking(false);
    if (page.loading) setPicking(false);
    setLoading(page.loading);
    if (!page.loading) {
      remember(page.url);
      setHistory((previous) => visit(previous, page.url));
    }
  }

  function go(destination: string, delta = 0) {
    if (picking) annotate(false);
    setDraft(null);
    setError('');
    if (!invoke && isPrivateLink(destination)) {
      openExternalUrl(destination);
      return;
    }
    setLoading(true);
    remember(destination);
    if (delta) {
      setHistory({ ...history, index: history.index + delta });
      native.current?.send({ kind: delta < 0 ? 'back' : 'forward' });
    } else if (url === destination) {
      if (invoke) native.current?.send({ kind: 'reload' });
      else setReload((value) => value + 1);
    } else {
      setHistory(visit(history, destination));
      native.current?.send({ kind: 'navigate', url: destination });
    }
  }

  function menu(id: string) {
    if (id === 'open') openExternalUrl(url);
    if (id === 'copy') void navigator.clipboard.writeText(url).catch(() => setError('Could not copy the address.'));
    if (id === 'new') {
      remember('');
      setHistory({ pages: [], index: -1 });
      setDraft(null);
      setError('');
      setLoading(false);
      setPicking(false);
      setComments(false);
      setZoom(1);
      field.current?.focus();
    }
    if (id === 'in' || id === 'out' || id === 'reset') {
      const factor = id === 'reset' ? 1 : zoom + (id === 'in' ? 0.25 : -0.25);
      setZoom(factor);
      native.current?.send({ kind: 'zoom', factor });
    }
  }

  if (!active && !url) return null;
  return (
    <section aria-label="Browser" hidden={!active} className="flex min-h-0 flex-1 flex-col hidden:hidden">
      <form className="flex shrink-0 items-center gap-(--layout-icon-gap) border-b border-edge edge-start edge-end py-(--layout-sm)"
        onSubmit={(event) => {
          event.preventDefault();
          const destination = webAddress(draft ?? url);
          if (!destination) {
            setError('Enter an HTTP or HTTPS address.');
            return;
          }
          field.current?.blur();
          go(destination);
        }}>
        <Button size="icon" variant="ghost" aria-label="Back" title="Back" disabled={history.index <= 0}
          onClick={() => go(history.pages[history.index - 1], -1)}><KeyArrowIcon direction="left" /></Button>
        <Button size="icon" variant="ghost" aria-label="Forward" title="Forward" disabled={history.index + 1 >= history.pages.length}
          onClick={() => go(history.pages[history.index + 1], 1)}><KeyArrowIcon direction="right" /></Button>
        <Button size="icon" variant="ghost" aria-label="Reload" title="Reload" disabled={!url}
          onClick={() => go(url)}><RefreshIcon isBusy={loading} /></Button>
        <Button size="icon" variant="ghost" aria-label="Annotate" title={invoke ? 'Annotate an element or area' : 'Annotate an area'}
          aria-pressed={picking} className="aria-pressed:text-accent-ink" disabled={!url} onClick={() => annotate(!picking)}>
          <SelectIcon />
        </Button>
        <Input ref={field} className="flex-1" htmlSize={1} aria-label="Address" placeholder="Enter URL"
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
        <Button size="icon" variant="ghost" aria-label="Comments" title="Comments" aria-expanded={comments}
          className="aria-expanded:text-accent-ink" onClick={() => {
            if (picking) annotate(false);
            setEdit(null);
            setComments(!comments);
          }}>
          <ThinkingIcon />
          {notes.length > 0 && <span className="type-control-caption text-accent-ink">{notes.length}</span>}
        </Button>
        <DropdownMenu label="Browser options" icon={<MoreIcon />} align="end" onSelect={menu} items={[
          { id: 'new', label: 'New page' },
          { id: 'open', label: 'Open in browser', icon: <ArrowOutIcon />, disabled: !url },
          { id: 'copy', label: 'Copy URL', icon: <CopyIcon />, disabled: !url },
          ...(invoke ? [
            { id: 'in', label: 'Zoom in', disabled: !url || zoom >= 2 },
            { id: 'out', label: 'Zoom out', disabled: !url || zoom <= 0.5 },
            { id: 'reset', label: 'Reset zoom (' + zoom * 100 + '%)', disabled: zoom === 1 },
          ] : []),
        ]} />
      </form>
      {comments && <BrowserComments key={edit ? 'edit' : 'list'} notes={notes} edit={edit} onEdit={setEdit}
        onChange={setNotes} onClose={() => { setEdit(null); setComments(false); }} />}
      {error && <div role="alert" className="edge-start edge-end py-(--layout-sm) type-control-detail text-fg">{error}</div>}
      {!url || privateLink ? (
        <div className="flex flex-1 flex-col items-center justify-center gap-(--layout-md) text-dialog-hint">
          <WebLinkIcon className={iconSize.mark} />
          <span className="type-control-detail">{privateLink ? 'Open this private link in the app.' : 'Enter a URL to start browsing'}</span>
        </div>
      ) : invoke ? (
        <DesktopPage ref={native} invoke={invoke} active={active} url={url} onPage={pageChanged}
          onError={() => { setLoading(false); setError('Could not open this page. Try opening it in your browser.'); }} />
      ) : (
        <div className="relative flex min-h-0 flex-1">
          <iframe key={reload} title="Browser page" src={url} referrerPolicy="no-referrer"
            sandbox="allow-forms allow-scripts" className="min-h-0 w-full flex-1 border-0"
            onLoad={() => setLoading(false)} />
          {picking && <BrowserRegion select={selected} />}
        </div>
      )}
    </section>
  );
}
