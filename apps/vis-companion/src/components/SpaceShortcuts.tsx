import { useEffect, useRef, useState } from 'react';
import { sessionPins } from '../lib/identity-chat';
import { Button } from './ui/button';

type Row = { id: string; title?: string | null };
export type Shortcuts = { load: (signal: AbortSignal) => Promise<Row[]>; open: (id: string) => void };

export function SpaceShortcuts({ space, source }: { space: string; source: Shortcuts }) {
  const [rows, setRows] = useState<Row[]>();
  const [pins, setPins] = useState<string[]>([]);
  const [failed, setFailed] = useState(false);
  const [pending, setPending] = useState(false);
  const request = useRef<AbortController | null>(null);
  useEffect(() => () => request.current?.abort(), []);

  async function refresh(change?: { session: string; attached: boolean }) {
    if (request.current) return;
    const controller = new AbortController();
    const { signal } = controller;
    request.current = controller;
    setPending(true);
    setFailed(false);
    try {
      const [sessions, ids] = await Promise.all([
        change && rows ? rows : source.load(signal), sessionPins(space, signal, change),
      ]);
      signal.throwIfAborted();
      setRows(sessions);
      setPins(ids);
    } catch {
      if (!signal.aborted) {
        setRows(undefined);
        setFailed(true);
      }
    }
    request.current = null;
    if (!signal.aborted) setPending(false);
  }

  const attached = new Set(pins);
  return <>
    <Button variant="ghost" aria-expanded={!!rows} disabled={pending}
      onClick={() => rows ? setRows(undefined) : void refresh()}>My sessions</Button>
    {failed && <p role="alert">Could not confirm your shortcuts. Reopen My sessions to retry.</p>}
    {rows && <section aria-label="Private shortcuts" className="order-last max-h-64 w-full overflow-y-auto">
      <p>Only you see these shortcuts. Attaching a session does not share its history.</p>
      {!rows.length && <p>No sessions yet.</p>}
      {[...rows].sort((a, b) => Number(attached.has(b.id)) - Number(attached.has(a.id))).map(({ id, title }) => {
        const name = title || `Untitled · ${id.slice(0, 8)}`;
        const pinned = attached.has(id);
        const action = pinned ? 'Detach' : 'Attach';
        return <div key={id} className="flex items-center justify-between gap-(--layout-sm)">
          {pinned ? <Button variant="ghost" aria-label={`Open ${name}`} onClick={() => source.open(id)}>
            <bdi className="truncate">{name}</bdi>
          </Button> : <bdi className="truncate">{name}</bdi>}
          <Button variant="ghost" aria-label={`${action} ${name}`} disabled={pending}
            onClick={() => void refresh({ session: id, attached: !pinned })}>{action}</Button>
        </div>;
      })}
    </section>}
  </>;
}
