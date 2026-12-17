import { useEffect, useRef, useState } from 'react';
import type { GatewayClient, RunningProcess } from '../lib/gateway';
import { AppIcon, ChevronIcon, RefreshIcon } from './icons';
import { ButtonBase } from './ui/button';
import { useDialogFocus } from './ui/dialog';
import { Popover, PopoverContent } from './ui/popover';

type Metric = 'cpu_percent' | 'rss_bytes';
const columns = 'grid grid-cols-[minmax(0,1fr)_4rem_5.5rem] items-center gap-1 px-3 text-right';

function total(rows: RunningProcess[], key: Metric) {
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

function ProcessList({ client, rows }: { client: GatewayClient; rows: RunningProcess[] }) {
  const [sort, setSort] = useState<Metric>('rss_bytes');
  const [closed, setClosed] = useState<Set<string>>(new Set());
  const bySession = new Map<string, RunningProcess[]>();
  for (const row of rows) {
    const group = bySession.get(row.session_id) ?? [];
    group.push(row);
    bySession.set(row.session_id, group);
  }
  const compare = (a: Record<Metric, number | null>, b: Record<Metric, number | null>) =>
    (b[sort] ?? -1) - (a[sort] ?? -1);
  const sessions = client.cachedSessions();
  const rss = total(rows, 'rss_bytes');
  const tty = total(rows.filter((row) => row.is_tty), 'rss_bytes');
  const groups = Array.from(bySession, ([sid, children]) => ({
    sid, children: children.sort(compare),
    title: client.cachedSession(sid)?.title || sessions?.find((s) => s.id === sid)?.title || sid,
    cpu_percent: total(children, 'cpu_percent'), rss_bytes: total(children, 'rss_bytes'),
  })).sort(compare);
  return <>
    <div className="space-y-2 border-b border-edge px-3 py-3">
      <div className="flex justify-between font-medium"><span>Memory</span>{memory(rss)}</div>
      {rss !== null && rss > 0 && tty !== null && tty > 0 && tty < rss && (
        <div className="space-y-1">
          <div className="flex justify-between text-meta text-muted">
            <span>PTYs {memory(tty)}</span><span>Other shells {memory(rss - tty)}</span>
          </div>
          <progress aria-label="PTY share of memory" value={tty} max={rss}
            className="block h-1 w-full border-0 bg-edge accent-accent-ink [&::-webkit-progress-bar]:bg-edge [&::-webkit-progress-value]:bg-accent-ink [&::-moz-progress-bar]:bg-accent-ink" />
        </div>
      )}
      <div className="flex justify-between text-muted">
        <span>{groups.length} {groups.length === 1 ? 'session' : 'sessions'}</span>
        <span>{rows.length} {rows.length === 1 ? 'process' : 'processes'}</span>
        <span>CPU {cpu(total(rows, 'cpu_percent'))}</span>
      </div>
    </div>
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
      {!rows.length && <p className="px-3 py-4 text-muted">No running processes.</p>}
      {groups.map(({ sid, title, children, cpu_percent, rss_bytes }) => (
        <div key={sid}>
          <ButtonBase type="button" aria-expanded={!closed.has(sid)} title={sid}
            className={`${columns} app-focus-ring min-h-7 w-full font-medium hover:bg-hover`}
            onClick={() => {
              const next = new Set(closed);
              if (next.has(sid)) next.delete(sid);
              else next.add(sid);
              setClosed(next);
            }}>
            <span className="flex items-center gap-1 text-left">
              <ChevronIcon open={!closed.has(sid)} className="size-3 shrink-0 text-muted" />
              <span className="truncate">{title}</span>
            </span>
            <span>{cpu(cpu_percent)}</span><span>{memory(rss_bytes)}</span>
          </ButtonBase>
          {!closed.has(sid) && children.map((row) => (
            <div key={`${row.id}:${row.pid}`} className={`${columns} min-h-7 text-muted`}>
              <span title={`${row.label} · PID ${row.pid}`} className="flex items-center gap-1 pl-4 text-left text-fg">
                {row.is_tty && <AppIcon name="terminal" className="size-3 shrink-0" />}
                <span className="truncate">{row.label}</span>
                <span className="text-muted">{row.pid}</span>
              </span>
              <span>{cpu(row.cpu_percent)}</span><span>{memory(row.rss_bytes)}</span>
            </div>
          ))}
        </div>
      ))}
    </div>
  </>;
}

export function ResourcePanel({ client }: { client: GatewayClient }) {
  const [open, setOpen] = useState(false);
  const [terminals, setTerminals] = useState(false);
  const [rows, setRows] = useState<RunningProcess[]>();
  const [failed, setFailed] = useState(false);
  const [busy, setBusy] = useState(false);
  const [refresh, setRefresh] = useState(0);
  const panel = useRef<HTMLDivElement>(null);
  const keyDown = useDialogFocus(panel, () => setOpen(false), undefined, open);
  useEffect(() => {
    if (!open) return;
    const controller = new AbortController();
    let timer: number;
    async function read() {
      setBusy(true);
      try {
        const result = await client.runningProcesses(controller.signal);
        if (!controller.signal.aborted) {
          setRows(result);
          setFailed(false);
        }
      } catch {
        if (!controller.signal.aborted) setFailed(true);
      } finally {
        if (!controller.signal.aborted) {
          setBusy(false);
          timer = window.setTimeout(read, 5000);
        }
      }
    }
    void read();
    return () => {
      controller.abort();
      window.clearTimeout(timer);
    };
  }, [client, open, refresh]);
  const ptys = rows?.filter((row) => row.is_tty) ?? [];
  return <>
    <ButtonBase type="button" aria-label="Resources" title="Resources" aria-haspopup="dialog" aria-expanded={open}
      className="app-focus-ring ml-auto flex h-full shrink-0 items-center px-2 hover:bg-hover aria-expanded:bg-hover"
      onClick={() => { setRows(undefined); setFailed(false); setOpen(true); }}>
      <AppIcon name="activity" className="size-4" />
    </ButtonBase>
    <Popover open={open} onOpenChange={setOpen}>
      <PopoverContent ref={panel} tabIndex={-1} onKeyDown={keyDown} label="Resources" size="browse"
        at={{ left: 0, bottom: 32 }} className="left-auto right-2 h-[min(40rem,70vh)] w-[min(26rem,calc(100vw-16px))] text-ui text-fg tabular-nums outline-none">
        <div className="flex min-h-10 items-stretch gap-4 border-b border-edge px-3">
          {['Resources', 'PTYs'].map((name, i) => (
            <ButtonBase key={name} type="button" aria-pressed={terminals === (i === 1)} onClick={() => setTerminals(i === 1)}
              className="app-focus-ring flex items-center gap-1 border-b-2 border-transparent text-muted hover:text-fg aria-pressed:border-fg aria-pressed:text-fg">
              <AppIcon name={i ? 'terminal' : 'activity'} className="size-3.5" />{name}{i === 1 && rows && ` ${ptys.length}`}
            </ButtonBase>
          ))}
          <ButtonBase type="button" aria-label="Refresh resources" disabled={busy} onClick={() => setRefresh(refresh + 1)}
            className="app-focus-ring ml-auto px-1 text-muted hover:text-fg"><RefreshIcon isBusy={busy} className="size-3.5" /></ButtonBase>
        </div>
        {failed && <p role="alert" className="px-3 py-2 text-warn">{rows ? 'Refresh failed. Showing the last reading.' : 'Resources unavailable.'}</p>}
        {rows ? <ProcessList client={client} rows={terminals ? ptys : rows} /> : !failed && <p className="p-3 text-muted">Loading resources…</p>}
      </PopoverContent>
    </Popover>
  </>;
}
