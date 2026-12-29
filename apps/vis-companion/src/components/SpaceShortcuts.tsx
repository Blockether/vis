import { useEffect, useRef, useState } from 'react';
import type { AgentDirectory, AgentRoster, AgentSession } from '../lib/space-agent-directory';
import { DropdownChevronIcon } from './icons';
import { Button } from './ui/button';

function unconfirmed(): never { throw new Error('Unconfirmed agent change'); }

type Row = { id: string; title?: string | null };
export type Shortcuts = { load: (signal: AbortSignal) => Promise<Row[]>; open: (id: string) => void };

type Panel = { rows: Row[]; roster?: AgentRoster; listings: readonly AgentSession[] };

export function SpaceShortcuts({ source, directory, roster, name, reviewing }: {
  source: Shortcuts;
  directory?: AgentDirectory;
  roster?: AgentRoster;
  name?: string;
  reviewing: boolean;
}) {
  const review = useRef<((value: AgentRoster | undefined) => void) | null>(null);
  useEffect(() => {
    if (!reviewing) {
      review.current?.(roster);
      review.current = null;
    }
  }, [reviewing, roster]);
  const [panel, setPanel] = useState<Panel>();
  const [failed, setFailed] = useState(false);
  const [pending, setPending] = useState(false);
  const request = useRef<AbortController | null>(null);
  useEffect(() => () => {
    request.current?.abort();
    review.current?.(undefined);
    review.current = null;
  }, []);

  async function refresh(change?: AgentSession) {
    if (request.current) return;
    const controller = new AbortController();
    const { signal } = controller;
    request.current = controller;
    setPending(true);
    setFailed(false);
    try {
      let confirmed = reviewing ? await new Promise<AgentRoster | undefined>(resolve => { review.current = resolve; }) : roster;
      signal.throwIfAborted();
      if (change) {
        if (!roster || roster !== panel?.roster || directory?.current() !== roster) unconfirmed();
        try {
          await change.change(signal);
        } catch {
          // A successful change can itself retire the one-use exchange.
          if (directory?.current() === roster) unconfirmed();
        }
        signal.throwIfAborted();
        const latest = directory?.current();
        if (!latest || latest.space !== roster.space || latest.audience !== roster.audience) unconfirmed();
        confirmed = latest;
      }
      const rows = change && panel && confirmed === panel.roster ? panel.rows : await source.load(signal);
      signal.throwIfAborted();
      const listings = await confirmed?.list(signal) ?? [];
      signal.throwIfAborted();
      if (confirmed && directory?.current() !== confirmed) unconfirmed();
      if (change && !listings.some(item => item.session === change.session && item.alias === change.alias && item.attached !== change.attached)) {
        unconfirmed();
      }
      setPanel({ rows, listings, roster: confirmed });
    } catch {
      if (!signal.aborted) {
        setPanel(undefined);
        setFailed(true);
      }
    }
    request.current = null;
    if (!signal.aborted) setPending(false);
  }

  const available = roster && panel?.roster === roster && name;
  const listings = new Map(available ? panel?.listings.map(item => [item.session, item]) : []);
  return <>
    <Button variant="outline" aria-expanded={!!panel} disabled={pending}
      onClick={() => panel ? setPanel(undefined) : void refresh()}>
      <span className="flex items-center gap-(--layout-xs)">My sessions<DropdownChevronIcon className={panel ? 'size-(--vis-icon-mark)! rotate-180' : 'size-(--vis-icon-mark)!'} /></span>
    </Button>
    {failed && <p className="order-last w-full" role="alert">Could not confirm agent access. Reopen My sessions to check.</p>}
    {panel && <section aria-label="Session agents" className="order-last max-h-[35dvh] w-full overflow-y-auto border-t border-edge pt-(--layout-sm)">
      <p className="type-label-compact text-dialog-hint pb-(--layout-xs)">{listings.size
        ? 'Attach an agent for people with Send access. Session history stays private.'
        : 'No agents available. Only you can open these sessions.'}</p>
      {!panel.rows.length && <p>No sessions yet.</p>}
      {panel.rows.map(({ id, title }) => {
        const label = title || `Untitled · ${id.slice(0, 8)}`;
        const item = listings.get(id);
        const action = item?.attached ? 'Detach' : 'Attach';
        return <div key={id} className="flex flex-wrap items-center gap-(--layout-sm) border-b border-edge py-(--layout-sm) last:border-0">
          <div className="min-w-0 grow basis-1/2 max-sm:basis-full narrow-pane:basis-full">
            <bdi className="block truncate" title={label}>{label}</bdi>
            {item && <div className="type-label-compact flex flex-wrap items-baseline gap-x-(--layout-sm)">
              <bdi className={item.attached ? 'text-accent-ink' : 'text-dialog-hint'}>@{name}/{item.alias}</bdi>
              {item.attached && <span className="type-navigation-section text-dialog-hint">Attached</span>}
            </div>}
          </div>
          <div className="ml-auto flex items-center gap-(--layout-sm)">
            <Button variant="ghost" aria-label={`Open ${label}`} onClick={() => source.open(id)}>Open</Button>
            {item && <Button variant={item.attached ? 'ghost' : 'outline'} aria-label={`${action} ${label}`} disabled={pending}
              onClick={() => void refresh(item)}>{action}</Button>}
          </div>
        </div>;
      })}
    </section>}
  </>;
}
