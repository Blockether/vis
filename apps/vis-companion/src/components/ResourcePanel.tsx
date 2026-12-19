import { useEffect, useRef, useState } from 'react';
import type { GatewayClient, ResourceSnapshot, RunningProcess } from '../lib/gateway';
import { onAway, onWake } from '../lib/wake';
import { AppIcon, ChevronIcon, RefreshIcon } from './icons';
import { ButtonBase } from './ui/button';
import { useDialogFocus } from './ui/dialog';
import { Popover, PopoverContent } from './ui/popover';

type Metric = 'cpu_percent' | 'rss_bytes';
const columns = 'grid grid-cols-[minmax(0,1fr)_4rem_5.5rem] items-center gap-(--layout-xs) px-(--layout-md) text-right';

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

type Part = { name: string; color: string; value: number | null };

// One meter against host capacity. A missing value shows a dash, never NaN.
function Meter({ label, summary, capacity, parts, show }: {
  label: string; summary: string; capacity: number | null; parts: Part[]; show: (value: number | null) => string;
}) {
  const drawn = parts.slice(0, -1);
  return <div className="space-y-(--layout-compact) border-b border-edge px-(--layout-md) py-(--layout-md) last:border-b-0">
    <div className="flex justify-between gap-(--layout-gap) emphasis-label"><span>{label}</span><span>{summary}</span></div>
    {capacity != null && capacity > 0 && drawn.some((part) => part.value != null) && (
      <div aria-hidden className="flex h-1.5 overflow-hidden rounded-full bg-edge">
        {drawn.map(({ name, color, value }) => (
          <span key={name} className={color} style={{ width: `${Math.min(100, 100 * (value ?? 0) / capacity)}%` }} />
        ))}
      </div>
    )}
    <div className="grid grid-cols-3 gap-(--layout-xs) type-caption text-muted">
      {parts.map(({ name, color, value }, i) => (
        <span key={name} className={`flex min-w-0 items-center gap-(--layout-xs) ${
          i === parts.length - 1 ? 'col-start-3 justify-end' : i === 1 ? 'justify-center' : ''}`}>
          <span aria-hidden className={`size-1.5 rounded-full ${color}`} />
          {name} {show(value)}
        </span>
      ))}
    </div>
  </div>;
}

const rest = (all: number | null | undefined, own: number | null) =>
  all == null || own === null ? null : Math.max(0, all - own);
const left = (capacity: number | null | undefined, used: number | null | undefined) =>
  capacity == null || used == null ? null : Math.max(0, capacity - used);

// Vis is the gateway, its workers and every session's processes. Other is the rest of the system.
// Older gateways omit the host_* keys, so every check accepts undefined too.
function HostMeters({ snapshot }: { snapshot: ResourceSnapshot }) {
  const { gateway, other, processes, host_memory_bytes: host, host_used_bytes: used } = snapshot;
  const all = [gateway, other, ...processes];
  const ownMem = total(all, 'rss_bytes');
  const otherMem = rest(used, ownMem);
  const cores = snapshot.host_cpu_count;
  const ownCpu = cores ? total(all, 'cpu_percent') : null;
  const hostCpu = cores ? snapshot.host_cpu_percent ?? null : null;
  const otherCpu = rest(hostCpu, ownCpu);
  const swap = snapshot.host_swap_bytes;
  const swapUsed = snapshot.host_swap_used_bytes;
  return <>
    <Meter label="Memory" capacity={host} show={memory}
      summary={`Vis ${memory(ownMem)}${otherMem !== null ? ` · Other ${memory(otherMem)}` : ''} / ${memory(host)}`}
      parts={[
        { name: 'Vis', color: 'bg-accent-ink', value: ownMem },
        { name: 'Other', color: 'bg-muted', value: otherMem },
        { name: 'Free', color: 'bg-edge', value: left(host, used) },
      ]} />
    <Meter label="CPU" capacity={cores ? 100 : null} show={cpu}
      summary={`Vis ${cpu(ownCpu)}${otherCpu !== null ? ` · Other ${cpu(otherCpu)}` : ''}${cores ? ` / ${cores} cores` : ''}`}
      parts={[
        { name: 'Vis', color: 'bg-accent-ink', value: ownCpu },
        { name: 'Other', color: 'bg-muted', value: otherCpu },
        { name: 'Idle', color: 'bg-edge', value: left(100, hostCpu) },
      ]} />
    {swap === 0 ? <div className="flex justify-between px-(--layout-md) py-(--layout-md) emphasis-label"><span>Swap</span><span className="text-muted">Off</span></div>
      : <Meter label="Swap" capacity={swap ?? null} show={memory}
        summary={`${memory(swapUsed ?? null)} / ${memory(swap ?? null)}`}
        parts={[
          { name: 'Used', color: 'bg-muted', value: swapUsed ?? null },
          { name: 'Free', color: 'bg-edge', value: left(swap, swapUsed) },
        ]} />}
  </>;
}

type RowProps = { name: string; title?: string; pid: number | null; tty?: boolean; depth?: 1 | 2 | 3 } & Record<Metric, number | null>;

function ProcessRow({ name, title, pid, tty, depth = 1, cpu_percent, rss_bytes }: RowProps) {
  return (
    <div className={`${columns} min-h-7 text-muted`}>
      <span title={title ?? name} className={`flex min-w-0 items-center gap-(--layout-compact) text-left ${({ 1: 'pl-(--layout-lg)', 2: 'pl-(--layout-action)', 3: 'pl-(--layout-touch)' } as const)[depth]}`}>
        {tty && <AppIcon name="terminal" className="size-3 shrink-0" />}
        <span className="truncate text-fg">{name}</span>
        {pid !== null && <span className="ml-auto shrink-0 pl-(--layout-sm) type-caption">{pid}</span>}
      </span>
      <span>{cpu(cpu_percent)}</span><span>{memory(rss_bytes)}</span>
    </div>
  );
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

// ps counts 100% per busy core. Show every CPU value as a share of all cores, so rows and meters agree.
export function shareOfCores(snapshot: ResourceSnapshot): ResourceSnapshot {
  const cores = snapshot.host_cpu_count;
  if (!cores) return snapshot;
  const share = (value: number | null) => (value === null ? null : value / cores);
  return {
    ...snapshot,
    host_cpu_percent: snapshot.host_cpu_percent == null ? snapshot.host_cpu_percent : snapshot.host_cpu_percent / cores,
    gateway: { ...snapshot.gateway, cpu_percent: share(snapshot.gateway.cpu_percent) },
    other: { ...snapshot.other, cpu_percent: share(snapshot.other.cpu_percent) },
    processes: snapshot.processes.map((row) => ({ ...row, cpu_percent: share(row.cpu_percent) })),
  };
}

function ProcessList({ client, snapshot }: { client: GatewayClient; snapshot: ResourceSnapshot }) {
  const { gateway, other, processes: rows, partial } = snapshot;
  const [sort, setSort] = useState<Metric>('rss_bytes');
  const [isOpen, setOpen] = useState(true);
  const [isSessionsOpen, setSessionsOpen] = useState(true);
  const [closed, setClosed] = useState<Set<string>>(new Set());
  const groups = groupSessions(client, rows, sort);
  const all = [gateway, other, ...rows];
  const work = [other, ...rows];
  return <>
    <div className="border-b border-edge">
      <HostMeters snapshot={snapshot} />
      {partial && <p role="status" className="border-t border-edge px-(--layout-md) py-(--layout-sm) text-warn">Partial reading. Some processes or metrics may be missing.</p>}
    </div>
    <div className={`${columns} min-h-7 border-b border-edge emphasis-label text-fg`}>
      <span className="text-left">Name</span>
      {(['cpu_percent', 'rss_bytes'] as const).map((key) => (
        <ButtonBase key={key} type="button" aria-pressed={sort === key} onClick={() => setSort(key)}
          className="app-focus-ring text-right emphasis-label text-fg hover:text-accent-ink">
          {key === 'rss_bytes' ? 'Mem' : 'CPU'}
        </ButtonBase>
      ))}
    </div>
    <div className="min-h-0 flex-1 overflow-y-auto overscroll-contain py-(--layout-xs)">
      <ButtonBase type="button" aria-expanded={isOpen} onClick={() => setOpen(!isOpen)}
        className={`${columns} app-focus-ring min-h-7 w-full emphasis-label hover:bg-hover`}>
        <span className="flex items-center gap-(--layout-xs)"><ChevronIcon open={isOpen} className="size-3 text-muted" />Vis</span>
        <span>{cpu(total(all, 'cpu_percent'))}</span><span>{memory(total(all, 'rss_bytes'))}</span>
      </ButtonBase>
      {isOpen && <>
        <ProcessRow name="Gateway" pid={gateway.pid} cpu_percent={gateway.cpu_percent} rss_bytes={gateway.rss_bytes} />
        <ButtonBase type="button" aria-expanded={isSessionsOpen} onClick={() => setSessionsOpen(!isSessionsOpen)}
          className={`${columns} app-focus-ring min-h-7 w-full hover:bg-hover`}>
          <span className="flex min-w-0 items-center gap-(--layout-xs) pl-(--layout-lg) text-left">
            <ChevronIcon open={isSessionsOpen} className="size-3 shrink-0 text-muted" />Sessions
          </span>
          <span>{cpu(total(work, 'cpu_percent'))}</span><span>{memory(total(work, 'rss_bytes'))}</span>
        </ButtonBase>
        {isSessionsOpen && <>
          <ProcessRow name="Workers" pid={null} depth={2} cpu_percent={other.cpu_percent} rss_bytes={other.rss_bytes} />
          {!rows.length && !partial && <p className="py-(--layout-sm) pl-(--layout-touch) text-muted">No running shells.</p>}
          {groups.map(({ sid, title, children, cpu_percent, rss_bytes }) => (
            <div key={sid}>
              <ButtonBase type="button" aria-expanded={!closed.has(sid)} title={title ? `${title} · ${sid}` : sid}
                className={`${columns} app-focus-ring min-h-7 w-full hover:bg-hover`}
                onClick={() => {
                  const next = new Set(closed);
                  if (next.has(sid)) next.delete(sid);
                  else next.add(sid);
                  setClosed(next);
                }}>
                <span className="flex min-w-0 items-center gap-(--layout-xs) pl-(--layout-action) text-left">
                  <ChevronIcon open={!closed.has(sid)} className="size-3 shrink-0 text-muted" />
                  {title ? <span className="truncate">{title}</span>
                    : <span className="truncate"><span className="text-muted">Session</span> {sid.slice(0, 8)}</span>}
                </span>
                <span>{cpu(cpu_percent)}</span><span>{memory(rss_bytes)}</span>
              </ButtonBase>
              {!closed.has(sid) && children.map((row) => (
                <ProcessRow key={`${row.id}:${row.pid}`} name={commandName(row.label)} title={`${row.label} · PID ${row.pid}`}
                  pid={row.pid} tty={row.is_tty} depth={3} cpu_percent={row.cpu_percent} rss_bytes={row.rss_bytes} />
              ))}
            </div>
          ))}
        </>}
      </>}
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
  return <>
    <ButtonBase type="button" aria-label="Memory and CPU utilization" title="Memory and CPU utilization" aria-haspopup="dialog" aria-expanded={open}
      className="app-focus-ring ml-auto flex h-full shrink-0 items-center text-dialog-hint transition-colors hover:text-white aria-expanded:text-white"
      onClick={() => { setSnapshot(undefined); setFailed(false); setOpen(true); }}>
      <AppIcon name="activity" className="size-4" />
    </ButtonBase>
    <Popover open={open} onOpenChange={setOpen}>
      <PopoverContent ref={panel} tabIndex={-1} onKeyDown={keyDown} label="Memory and CPU utilization" size="browse"
        at={{ left: 0, bottom: 32 }} className="left-auto right-2 h-[min(40rem,70vh)] w-[min(26rem,calc(100vw-16px))] select-none type-detail text-fg figures-table outline-none">
        <div className="flex min-h-10 items-center gap-(--layout-gap) border-b border-edge px-(--layout-md)">
          <span className="emphasis-label">Memory and CPU utilization</span>
          <ButtonBase type="button" aria-label="Refresh resources" disabled={busy} onClick={() => setRefresh(refresh + 1)}
            className="app-focus-ring ml-auto grid size-8 place-items-center text-muted hover:text-fg"><RefreshIcon isBusy={busy} className="size-3.5" /></ButtonBase>
        </div>
        {failed && <p role="alert" className="px-(--layout-md) py-(--layout-sm) text-warn">{snapshot ? 'Refresh failed. Showing the last reading.' : 'Resources unavailable.'}</p>}
        {snapshot ? <ProcessList client={client} snapshot={shareOfCores(snapshot)} /> : !failed && <p className="p-(--layout-md) text-muted">Loading resources…</p>}
      </PopoverContent>
    </Popover>
  </>;
}
