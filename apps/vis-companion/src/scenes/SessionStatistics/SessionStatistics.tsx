import { useEffect, useState } from 'react';
import { sessionTitle } from '@/lib/draft-messages';
import type { GatewayClient } from '@/lib/gateway';
import type { Session } from '@/lib/wire.generated';
import type { SessionUsageTotals } from '@/lib/wire.generated';
import { AppIcon } from '@/components/Icons/Icons';
import { SessionStatsPanel } from '@/components/SessionStatsPanel/SessionStatsPanel';
import { Button, ButtonBase } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import { SearchInput } from '@/components/SearchInput/SearchInput';

type Props = { client: GatewayClient; sessionId?: string };

export function SessionStatistics({ client, sessionId }: Props) {
  const [open, setOpen] = useState(false);
  return <>
    <Button size="icon" variant="ghost" title="Session statistics" aria-label="Session statistics" aria-haspopup="dialog" aria-expanded={open}
      className="text-dialog-hint hover:text-white aria-expanded:text-white"
      onClick={() => setOpen(true)}>
      <AppIcon name="chart" className="size-(--icon-action)" />
    </Button>
    <Dialog open={open} onOpenChange={setOpen}>
      <DialogContent title="Session statistics" subtitle={client.base} manageFocus onClose={() => setOpen(false)}>
        <Statistics key={client.base} client={client} sessionId={sessionId} />
      </DialogContent>
    </Dialog>
  </>;
}

const count = new Intl.NumberFormat('en', { notation: 'compact', maximumFractionDigits: 1 });
const usd = new Intl.NumberFormat('en', { style: 'currency', currency: 'USD' });

function Metrics({ values }: { values: Record<string, number | string> }) {
  return <dl className="grid grid-cols-3 gap-(--layout-md) px-(--layout-lg) py-(--layout-md)">
    {Object.entries(values).map(([label, value]) => <div key={label}>
      <dt className="type-detail text-dialog-hint">{label}</dt>
      <dd className="type-navigation-title emphasis-label figures-table text-white">{value}</dd>
    </div>)}
  </dl>;
}

function Statistics({ client, sessionId }: Props) {
  const [sessions, setSessions] = useState<Session[]>();
  const [failed, setFailed] = useState(false);
  const [query, setQuery] = useState('');
  const [selected, setSelected] = useState<Session>();
  const [totals, setTotals] = useState(false);
  useEffect(() => {
    const controller = new AbortController();
    const read = async () => {
      const rows = new Map<string, Session>();
      let after: string | undefined;
      do {
        const page = await client.searchSessions('', controller.signal, { after });
        if (controller.signal.aborted) return;
        for (const row of page.sessions) rows.set(row.id, row);
        after = page.nextCursor ?? undefined;
      } while (after);
      const current = sessionId && rows.get(sessionId);
      if (current) rows.delete(current.id);
      setSessions(current ? [current, ...rows.values()] : [...rows.values()]);
    };
    void read().catch(() => { if (!controller.signal.aborted) setFailed(true); });
    return () => controller.abort();
  }, [client, sessionId]);
  if (failed) return <p role="alert" className="p-(--layout-lg) text-warn">Could not load sessions.</p>;
  if (!sessions) return <p role="status" className="p-(--layout-lg) text-muted">Loading sessions…</p>;
  const needle = query.trim().toLowerCase();
  const shown = sessions.filter(row => sessionTitle(row.title).toLowerCase().includes(needle));
  return <>
    <div hidden={!!selected} className={selected ? 'hidden' : 'flex min-h-0 flex-1 flex-col'}>
      <Metrics values={{
        Sessions: sessions.length,
        Turns: sessions.reduce((sum, row) => sum + row.turn_count, 0),
        Live: sessions.filter(row => row.live).length,
      }} />
      {sessions.length > 0 && (totals
        ? <UsageTotals client={client} sessions={sessions} />
        : <ButtonBase type="button" className="app-focus-ring min-h-10 shrink-0 px-(--layout-lg) text-left type-detail text-accent-ink"
            onClick={() => setTotals(true)}>Load token and cost totals</ButtonBase>)}
      <SearchInput value={query} onClear={() => setQuery('')} onChange={event => setQuery(event.target.value)}
        aria-label="Filter sessions" placeholder="Filter sessions" />
      <div className="min-h-0 flex-1 overflow-y-auto overscroll-contain">
        {!shown.length && <p className="p-(--layout-lg) type-detail text-muted">No sessions</p>}
        {shown.map(row => <ButtonBase key={row.id} type="button" onClick={() => setSelected(row)}
          className="app-focus-ring flex min-h-11 w-full items-center gap-(--layout-md) px-(--layout-lg) text-left type-navigation-detail hover:bg-hover active:bg-hover">
          <span className="min-w-0 flex-1 truncate">{sessionTitle(row.title)}</span>
          {row.id === sessionId && <span className="type-caption text-accent-ink">Current</span>}
          <span className="type-detail text-dialog-hint figures-table">{row.turn_count} {row.turn_count === 1 ? 'turn' : 'turns'}</span>
        </ButtonBase>)}
      </div>
    </div>
    {selected && <SessionDetail client={client} session={selected} back={() => setSelected(undefined)} />}
  </>;
}

function SessionDetail({ client, session, back }: { client: GatewayClient; session: Session; back: () => void }) {
  const [usage, setUsage] = useState<SessionUsageTotals | null>();
  const [failed, setFailed] = useState(false);
  useEffect(() => {
    const controller = new AbortController();
    void client.sessionUsage(session.id, controller.signal).then(setUsage).catch(() => {
      if (!controller.signal.aborted) setFailed(true);
    });
    return () => controller.abort();
  }, [client, session.id]);
  return <>
    <ButtonBase type="button" className="app-focus-ring min-h-11 shrink-0 px-(--layout-lg) text-left type-detail text-accent-ink"
      onClick={back}>All sessions</ButtonBase>
    <h3 className="px-(--layout-lg) pb-(--layout-md) type-navigation-title wrap-anywhere">{sessionTitle(session.title)}</h3>
    <SessionStatsPanel wide session={session} usage={usage ?? null}
      phase={failed ? 'error' : usage === undefined ? 'loading' : 'ready'} />
  </>;
}

// Whole-life usage is a separate read per session. Bound concurrent reads and
// cancel the queue when the dialog closes.
function UsageTotals({ client, sessions }: { client: GatewayClient; sessions: Session[] }) {
  const [progress, setProgress] = useState({ done: 0, missing: 0, input: 0, output: 0, cost: 0 });
  useEffect(() => {
    const controller = new AbortController();
    const queue = sessions.values();
    const worker = async () => {
      const session = queue.next().value;
      if (!session || controller.signal.aborted) return;
      const usage = await client.sessionUsage(session.id, controller.signal).catch(() => undefined);
      if (controller.signal.aborted) return;
      const children = [usage?.subagents, usage?.extensions];
      setProgress(prev => ({
        done: prev.done + 1,
        missing: prev.missing + Number(usage === undefined),
        input: prev.input + children.reduce((sum, child) => sum + (child?.input_tokens ?? 0), usage?.input_tokens ?? 0),
        output: prev.output + children.reduce((sum, child) => sum + (child?.output_tokens ?? 0), usage?.output_tokens ?? 0),
        cost: prev.cost + (usage?.total_cost_usd ?? children.reduce((sum, child) => sum + (child?.cost_usd ?? 0), usage?.cost_usd ?? 0)),
      }));
      await worker();
    };
    for (let n = 0; n < 3; n++) void worker();
    return () => controller.abort();
  }, [client, sessions]);
  const { done, missing, input, output, cost } = progress;
  if (done < sessions.length) return <p role="status" className="px-(--layout-lg) py-(--layout-sm) type-detail text-muted">
    Reading usage · {done} of {sessions.length}
  </p>;
  return <>
    <Metrics values={{ Input: count.format(input), Output: count.format(output), Cost: cost > 0 && cost < 0.01 ? '<$0.01' : usd.format(cost) }} />
    {missing > 0 && <p role="alert" className="px-(--layout-lg) type-detail text-warn">Partial totals · {missing} unavailable</p>}
  </>;
}
