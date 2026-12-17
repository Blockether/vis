import { useEffect, useRef, useState } from 'react';
import type { GatewayClient, ResourceSnapshot, RunningProcess } from '../lib/gateway';
import { onAway, onWake } from '../lib/wake';
import { AppIcon, ChevronIcon, RefreshIcon } from './icons';
import { ButtonBase } from './ui/button';
import { useDialogFocus } from './ui/dialog';
import { Popover, PopoverContent } from './ui/popover';

type Metric = 'cpu_percent' | 'rss_bytes';
const columns = 'grid grid-cols-[minmax(0,1fr)_4rem_5.5rem] items-center gap-1 px-3 text-right';

function total(rows: ResourceSnapshot['other'][], key: Metric) {
  let sum = 0;
  for (const row of rows) {
    const value = row[key];
    if (value === null) return null;
    sum += value;
  }
  return sum;
}

function memory(bytes: number | null) {
  if (bytes === null) return '—';
  const mb = bytes / 1024 ** 2;
  if (mb >= 1024) return `${(mb / 1024).toFixed(1)} GB`;
  return mb > 0 && mb < 1 ? '<1 MB' : `${Math.round(mb)} MB`;
}

function cpu(value: number | null) {
  if (value === null) return '—';
  return value > 0 && value < 1 ? '<1%' : `${Math.round(value)}%`;
}

// Vis holds the gateway, its workers, agents and terminals. Other is what the rest of the system uses.
function MemoryBar({ snapshot }: { snapshot: ResourceSnapshot }) {
  const { gateway, other, processes, host_memory_bytes: host, host_used_bytes: used } = snapshot;
  const vis = total([gateway, other, ...processes], 'rss_bytes');
  const rest = vis === null || used === null ? null : Math.max(0, used - vis);
  const free = used === null || host === null ? null : Math.max(0, host - used);
  const parts = [
    { name: 'Vis', color: 'bg-accent-ink', bytes: vis },
    { name: 'Other', color: 'bg-muted', bytes: rest },
    { name: 'Free', color: 'bg-edge', bytes: free },
  ];
  return <>
    <div className="flex justify-between gap-2 font-medium">
      <span>Memory</span>
      <span>Vis {memory(vis)}{rest !== null && ` · Other ${memory(rest)}`} / {memory(host)}</span>
    </div>
    {host !== null && host > 0 && vis !== null && (
      <div aria-hidden className="flex h-1.5 overflow-hidden rounded-full bg-edge">
        {parts.slice(0, 2).map(({ name, color, bytes }) => (
          <span key={name} className={color} style={{ width: `${100 * (bytes ?? 0) / host}%` }} />
        ))}
      </div>
    )}
    <div className="flex flex-wrap justify-between gap-1 text-meta text-muted">
      {parts.map(({ name, color, bytes }) => (
        <span key={name} className="flex items-center gap-1">
          <span aria-hidden className={`size-1.5 rounded-full ${color}`} />
          {name} {memory(bytes)}
        </span>
      ))}
    </div>
  </>;
}

type RowProps = { name: string; title?: string; pid: number | null; tty?: boolean } & Record<Metric, number | null>;

function ProcessRow({ name, title, pid, tty, cpu_percent, rss_bytes }: RowProps) {
  return (
    <div className={`${columns} min-h-7 text-muted`}>
      <span title={title ?? name} className="flex min-w-0 items-center gap-1.5 pl-4 text-left">
        {tty && <AppIcon name="terminal" className="size-3 shrink-0" />}
        <span className="truncate text-fg">{name}</span>
        {pid !== null && <span className="ml-auto shrink-0 pl-2 text-meta">{pid}</span>}
      </span>
      <span>{cpu(cpu_percent)}</span><span>{memory(rss_bytes)}</span>
    </div>
  );
}

function VisGroup({ snapshot: { gateway, other } }: { snapshot: ResourceSnapshot }) {
  const [open, setOpen] = useState(false);
  const rows = [
    { name: 'Gateway', ...gateway },
    { name: 'Other workers', pid: null, ...other },
  ];
  return <>
    <ButtonBase type="button" aria-expanded={open} onClick={() => setOpen(!open)}
      className={`${columns} app-focus-ring min-h-7 w-full font-medium hover:bg-hover`}>
      <span className="flex items-center gap-1"><ChevronIcon open={open} className="size-3 text-muted" />Vis</span>
      <span>{cpu(total(rows, 'cpu_percent'))}</span><span>{memory(total(rows, 'rss_bytes'))}</span>
    </ButtonBase>
    {open && rows.map((row) => (
      <ProcessRow key={row.name} name={row.name} pid={row.pid} cpu_percent={row.cpu_percent} rss_bytes={row.rss_bytes} />
    ))}
  </>;
}

// Drop a leading `cd dir &&` and `VAR=value` words so the row names the program that runs.
export function commandName(label: string) {
  let rest = label.trim();
  for (;;) {
    const next = rest.replace(/^cd\s+\S+\s*(&&|;)\s*/, '').replace(/^[A-Za-z_][A-Za-z0-9_]*=\S*\s+/, '');
    if (next === rest) return rest || label;
    rest = next;
  }
}

function groupSessions(client: GatewayClient, rows: RunningProcess[], sort: Metric) {
  const bySession = new Map<string, RunningProcess[]>();
  for (const row of rows) {
    const group = bySession.get(row.session_id) ?? [];
    group.push(row);
    bySession.set(row.session_id, group);
  }
  const compare = (a: Record<Metric, number | null>, b: Record<Metric, number | null>) =>
    (b[sort] ?? -1) - (a[sort] ?? -1);
  const titles = new Map(client.cachedSessions()?.map((s) => [s.id, s.title]));
  return Array.from(bySession, ([sid, children]) => ({
    sid, children: children.sort(compare),
    title: client.cachedSession(sid)?.title || titles.get(sid) || '',
    cpu_percent: total(children, 'cpu_percent'), rss_bytes: total(children, 'rss_bytes'),
  })).sort(compare);
}

type ResourceView = { snapshot: ResourceSnapshot; terminals: RunningProcess[]; onlyTerminals: boolean };

function ResourceSummary({ snapshot, terminals, onlyTerminals, sessions }: ResourceView & { sessions: number }) {
  const { gateway, other, processes, partial } = snapshot;
  const rows = onlyTerminals ? terminals : processes;
  const unavailable = partial && !rows.length;
  const usage = onlyTerminals ? rows : [gateway, other, ...rows];
  return (
    <div className="space-y-2 border-b border-edge px-3 py-3">
      {!onlyTerminals && <MemoryBar snapshot={snapshot} />}
      {partial && <p role="status" className="text-warn">Partial reading. Some processes or metrics may be missing.</p>}
      <div className="flex justify-between text-muted">
        <span>{unavailable ? '—' : sessions} {sessions === 1 ? 'session' : 'sessions'}</span>
        <span>{unavailable ? '—' : rows.length} {rows.length === 1 ? 'process' : 'processes'}</span>
        <span>CPU {cpu(onlyTerminals && unavailable ? null : total(usage, 'cpu_percent'))}</span>
      </div>
    </div>
  );
}

function ProcessList({ client, ...view }: ResourceView & { client: GatewayClient }) {
  const { snapshot, terminals, onlyTerminals } = view;
  const { processes, partial } = snapshot;
  const rows = onlyTerminals ? terminals : processes;
  const [sort, setSort] = useState<Metric>('rss_bytes');
  const [closed, setClosed] = useState<Set<string>>(new Set());
  const groups = groupSessions(client, rows, sort);
  return <>
    <ResourceSummary {...view} sessions={groups.length} />
    <div className={`${columns} min-h-7 border-b border-edge text-muted`}>
      <span className="text-left">Name</span>
      {(['cpu_percent', 'rss_bytes'] as const).map((key) => (
        <ButtonBase key={key} type="button" aria-pressed={sort === key} onClick={() => setSort(key)}
          className="app-focus-ring text-right hover:text-fg aria-pressed:text-fg">
          {sort === key && '↓ '}{key === 'rss_bytes' ? 'Mem' : 'CPU'}
        </ButtonBase>
      ))}
    </div>
    <div className="min-h-0 overflow-y-auto overscroll-contain py-1">
      {!onlyTerminals && <div className="border-b border-edge"><VisGroup snapshot={snapshot} /></div>}
      {!rows.length && !partial && <p className="px-3 py-4 text-muted">{onlyTerminals ? 'No running terminals.' : 'No running shells.'}</p>}
      {groups.map(({ sid, title, children, cpu_percent, rss_bytes }) => (
        <div key={sid} className="border-t border-edge first:border-t-0">
          <ButtonBase type="button" aria-expanded={!closed.has(sid)} title={title ? `${title} · ${sid}` : sid}
            className={`${columns} app-focus-ring min-h-7 w-full font-medium hover:bg-hover`}
            onClick={() => {
              const next = new Set(closed);
              if (next.has(sid)) next.delete(sid);
              else next.add(sid);
              setClosed(next);
            }}>
            <span className="flex items-center gap-1 text-left">
              <ChevronIcon open={!closed.has(sid)} className="size-3 shrink-0 text-muted" />
              {title ? <span className="truncate">{title}</span>
                : <span className="truncate"><span className="text-muted">Session</span> {sid.slice(0, 8)}</span>}
            </span>
            <span>{cpu(cpu_percent)}</span><span>{memory(rss_bytes)}</span>
          </ButtonBase>
          {!closed.has(sid) && children.map((row) => (
            <ProcessRow key={`${row.id}:${row.pid}`} name={commandName(row.label)} title={`${row.label} · PID ${row.pid}`}
              pid={row.pid} tty={row.is_tty} cpu_percent={row.cpu_percent} rss_bytes={row.rss_bytes} />
          ))}
        </div>
      ))}
    </div>
  </>;
}

function pollResources(
  client: GatewayClient,
  setBusy: (busy: boolean) => void,
  report: (snapshot: ResourceSnapshot | null) => void,
) {
  let active: AbortController | undefined;
  let timer: number;
  async function read(signal: AbortSignal) {
    setBusy(true);
    const result = await client.runningProcesses(signal).catch(() => null);
    if (signal.aborted) return;
    report(result);
    setBusy(false);
    timer = window.setTimeout(() => read(signal), 5000);
  }
  function pause() {
    active?.abort();
    active = undefined;
    window.clearTimeout(timer);
  }
  function resume() {
    if (active) return;
    active = new AbortController();
    void read(active.signal);
  }
  // The wake bus covers native resume; a panel mounted hidden can miss the initial away event.
  function visibility() {
    if (document.visibilityState === 'visible') resume();
    else pause();
  }
  const offAway = onAway(pause);
  const offWake = onWake(resume);
  document.addEventListener('visibilitychange', visibility);
  visibility();
  return () => {
    offAway();
    offWake();
    document.removeEventListener('visibilitychange', visibility);
    pause();
  };
}

export function ResourcePanel({ client }: { client: GatewayClient }) {
  const [open, setOpen] = useState(false);
  const [terminals, setTerminals] = useState(false);
  const [snapshot, setSnapshot] = useState<ResourceSnapshot>();
  const [failed, setFailed] = useState(false);
  const [busy, setBusy] = useState(false);
  const [refresh, setRefresh] = useState(0);
  const panel = useRef<HTMLDivElement>(null);
  const keyDown = useDialogFocus(panel, () => setOpen(false), undefined, open);
  useEffect(() => {
    if (!open) return;
    return pollResources(client, setBusy, (result) => {
      if (result) setSnapshot(result);
      setFailed(!result);
    });
  }, [client, open, refresh]);
  const ptys = snapshot?.processes.filter((row) => row.is_tty) ?? [];
  return <>
    <ButtonBase type="button" aria-label="Resources" title="Resources" aria-haspopup="dialog" aria-expanded={open}
      className="app-focus-ring ml-auto flex h-full shrink-0 items-center px-2 hover:bg-hover aria-expanded:bg-hover"
      onClick={() => { setSnapshot(undefined); setFailed(false); setOpen(true); }}>
      <AppIcon name="activity" className="size-4" />
    </ButtonBase>
    <Popover open={open} onOpenChange={setOpen}>
      <PopoverContent ref={panel} tabIndex={-1} onKeyDown={keyDown} label="Resources" size="browse"
        at={{ left: 0, bottom: 32 }} className="left-auto right-2 h-[min(40rem,70vh)] w-[min(26rem,calc(100vw-16px))] text-ui text-fg tabular-nums outline-none">
        <div className="flex min-h-10 items-stretch gap-4 border-b border-edge px-3">
          {['Resources', 'Terminals'].map((name, i) => (
            <ButtonBase key={name} type="button" aria-pressed={terminals === (i === 1)} onClick={() => setTerminals(i === 1)}
              className="app-focus-ring flex items-center gap-1 border-b border-transparent text-muted hover:text-fg aria-pressed:border-fg aria-pressed:text-fg">
              <AppIcon name={i ? 'terminal' : 'activity'} className="size-3.5" />{name}{i === 1 && snapshot && !snapshot.partial && ` ${ptys.length}`}
            </ButtonBase>
          ))}
          <ButtonBase type="button" aria-label="Refresh resources" disabled={busy} onClick={() => setRefresh(refresh + 1)}
            className="app-focus-ring ml-auto px-1 text-muted hover:text-fg"><RefreshIcon isBusy={busy} className="size-3.5" /></ButtonBase>
        </div>
        {failed && <p role="alert" className="px-3 py-2 text-warn">{snapshot ? 'Refresh failed. Showing the last reading.' : 'Resources unavailable.'}</p>}
        {snapshot ? <ProcessList client={client} snapshot={snapshot} terminals={ptys} onlyTerminals={terminals} /> : !failed && <p className="p-3 text-muted">Loading resources…</p>}
      </PopoverContent>
    </Popover>
  </>;
}
