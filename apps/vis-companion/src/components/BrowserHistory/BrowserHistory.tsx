import { useState } from 'react';
import { proxied } from '@/lib/browser-proxy';
import { isPrivateLink } from '@/lib/private-links';
import type { BrowserVisit, useBrowserHistory } from '@/lib/browser-history';
import { DropdownChevronIcon, MoreIcon, SearchIcon, TrashIcon, WebLinkIcon } from '@/components/Icons/Icons';
import { Button, ButtonBase } from '@/components/Button/Button';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import { iconSize } from '@/lib/ui/classes';
import { DropdownMenu } from '@/components/DropdownMenu/DropdownMenu';
import { SearchInput } from '@/components/SearchInput/SearchInput';

const date = new Intl.DateTimeFormat('en-GB', { day: 'numeric', month: 'short', year: 'numeric' });
const time = new Intl.DateTimeFormat('en-GB', { timeStyle: 'short' });
const views = ['By date', 'By site'] as const;
type View = typeof views[number];

function groups(pages: BrowserVisit[], view: View, query: string) {
  const result = new Map<string, BrowserVisit[]>();
  const today = date.format(new Date());
  const yesterday = new Date();
  yesterday.setDate(yesterday.getDate() - 1);
  const filter = query.trim().toLowerCase();
  for (const page of pages) {
    const host = new URL(page.url).host;
    if (filter.startsWith('site:') ? host !== filter.slice(5) :
      ![page.url, page.title].some(value => value?.toLowerCase().includes(filter))) continue;
    let heading = host;
    if (view === 'By date') {
      heading = page.visitedAt === null ? 'Earlier' : date.format(page.visitedAt);
      if (heading === today) heading = 'Today · ' + heading;
      else if (heading === date.format(yesterday)) heading = 'Yesterday · ' + heading;
    }
    const group = result.get(heading) ?? [];
    group.push(page);
    result.set(heading, group);
  }
  return [...result];
}

function SiteIcon({ page }: { page: BrowserVisit }) {
  const [failed, setFailed] = useState<string[]>([]);
  const root = new URL('/favicon.ico', page.url).href;
  const src = [page.icon, root].find(value => value && !failed.includes(value));
  if (!src || isPrivateLink(page.url)) return <WebLinkIcon className={iconSize.row + ' shrink-0 text-dialog-hint'} />;
  const image = proxied(src) ?? src;
  return <img key={src} className={iconSize.row + ' shrink-0 object-contain'} src={image} alt="" loading="lazy"
    referrerPolicy="no-referrer" onError={() => setFailed(previous => [...previous, src])} />;
}

export function BrowserHistory({ recent, open, close }: {
  recent: ReturnType<typeof useBrowserHistory>;
  open: (url: string) => void;
  close?: () => void;
}) {
  const [view, setView] = useState<View>('By date');
  const [search, setSearch] = useState<string | null>(null);
  const [selection, select] = useState<BrowserVisit[]>([]);
  const [confirm, setConfirm] = useState(false);
  const matches = groups(recent.pages, view, search ?? '');
  const selected = selection.filter(page => recent.pages.includes(page));
  function cancel() {
    select([]);
    setConfirm(false);
  }
  return (
    <section aria-label="Browser history" className="@container/history flex min-h-0 flex-1 flex-col bg-panel type-ui text-fg"
      onKeyDown={event => {
        if (event.key !== 'Escape') return;
        event.stopPropagation();
        if (selected.length) cancel();
        else if (search !== null) setSearch(null);
        else close?.();
      }}>
      <header className="flex min-h-[calc(var(--layout-touch-target)+var(--layout-pixel))] shrink-0 items-center icon-row border-b border-edge edge-start edge-end">
        {selected.length ? <>
          <span className="min-w-0 flex-1 emphasis-heading" role="status">{confirm ? 'Delete ' + selected.length + ' from history?' : selected.length + ' selected'}</span>
          <Button size="inline" variant="cancel" onClick={cancel}>Cancel</Button>
          <Button size="inline" variant="danger" onClick={() => {
            if (!confirm) return setConfirm(true);
            recent.remove(selected);
            cancel();
          }}>Delete</Button>
        </> : search !== null ? (
          <SearchInput autoFocus className="browser-field m-0 flex-1" aria-label="Search history" placeholder="Search history"
            value={search} onChange={event => setSearch(event.target.value)} onClear={() => setSearch('')} onCloseSearch={() => setSearch(null)} />
        ) : <>
          <h1 className="min-w-0 flex-1 truncate emphasis-heading">History</h1>
          <DropdownMenu label={view} className="w-auto! [&>span]:w-auto!" variant="band" align="end"
            icon={<span className="flex items-center gap-(--layout-xs)">{view}<DropdownChevronIcon className={iconSize.mark} /></span>}
            items={views.map(label => ({ id: label, label, checked: label === view, indicator: 'radio' }))}
            onSelect={id => setView(id === 'By site' ? 'By site' : 'By date')} />
          <Button variant="plain" size="icon" aria-label="Search history" title="Search history" onClick={() => setSearch('')}><SearchIcon /></Button>
          <DropdownMenu label="History menu" icon={<MoreIcon />} align="end" items={[
            { id: 'clear', label: 'Clear history', disabled: !recent.pages.length },
          ]} onSelect={() => { select(recent.pages); setConfirm(true); }} />
          {close && <Button variant="close" aria-label="Close history" onClick={close} />}
        </>}
      </header>
      <div className="min-h-0 flex-1 overflow-y-auto">
        {!matches.length && <p className="edge-start edge-end py-(--layout-md) text-dialog-hint">{search ? 'No search results' : 'No history yet'}</p>}
        {matches.map(([heading, pages]) => (
          <section key={heading}>
            <h2 aria-label={heading} className="flex items-center gap-(--layout-compact) bg-panel-2 edge-start edge-end py-(--layout-compact) type-control-caption text-dialog-hint">
              <span className="truncate emphasis-heading">{heading}</span>
              <span>({pages.length})</span>
            </h2>
            {pages.map(page => {
              const host = new URL(page.url).host;
              const checked = selected.includes(page);
              return (
                <div key={page.visitedAt + ':' + page.url} data-selected={checked}
                  className="flex min-h-(--layout-action-row) items-center gap-(--layout-sm) edge-start edge-end hover:bg-hover data-[selected=true]:bg-hover">
                  <Checkbox className="-mx-(--layout-sm) mouse:-mx-(--layout-compact)" aria-label={'Select ' + page.url} checked={checked}
                    onCheckedChange={on => { setConfirm(false); select(on ? [...selected, page] : selected.filter(item => item !== page)); }} />
                  <span className="min-w-[5ch] shrink-0 type-control-caption text-dialog-hint tabular-nums"
                    title={page.visitedAt === null ? undefined : date.format(page.visitedAt)}>
                    {page.visitedAt === null ? '—' : time.format(page.visitedAt)}
                  </span>
                  <ButtonBase type="button" className="flex min-w-0 flex-1 items-center gap-(--layout-sm) self-stretch text-left hover:text-accent-ink"
                    title={page.url} onClick={() => open(page.url)}>
                    <SiteIcon page={page} />
                    <span className="flex min-w-0 flex-1 items-baseline gap-(--layout-compact)">
                      <span className="truncate">{page.title || page.url}</span>
                      {page.title && <span className="hidden max-w-[40%] shrink-0 text-dialog-hint @min-[360px]/history:flex">
                        {' ('}<span className="truncate">{host}</span>)
                      </span>}
                    </span>
                  </ButtonBase>
                  <DropdownMenu label={'More actions for ' + page.url} hint="More actions" icon={<MoreIcon />} align="end"
                    items={[
                      { id: 'site', icon: <WebLinkIcon />, label: 'More from this site' },
                      { id: 'remove', icon: <TrashIcon />, label: 'Remove from history' },
                    ]}
                    onSelect={id => {
                      if (id === 'remove') recent.remove([page]);
                      else { cancel(); setSearch('site:' + host); }
                    }} />
                </div>
              );
            })}
          </section>
        ))}
      </div>
    </section>
  );
}
