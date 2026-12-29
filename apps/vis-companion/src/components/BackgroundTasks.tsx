import { iconSize } from '@/components/ui/classes';
import { Component, type RefObject, type ReactNode, useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState, useSyncExternalStore } from 'react';
import { holdRows } from '../lib/background-rows';
import { useClock } from '../lib/clock';
import type { BackgroundTask, GatewayClient } from '../lib/gateway';
import type { LiveView } from '../lib/live-view';
import type { SessionSubscriptionHub } from '../lib/subscriptions';
import { useCommands } from '../lib/command-registry';
import { chordLabel, KEYMAP_VERBS } from '../lib/keymap';
import { DropdownMenuNote } from '@/components/ui/dropdown-menu';
import { Button } from '@/components/ui/button';
import { Kbd } from '@/components/ui/kbd';
import { CopyButton } from '@/components/ui/copy-button';
import { Dialog, DialogContent } from '@/components/ui/dialog';
import { ChevronIcon, FullScreenIcon, StopIcon } from './icons';

const TOGGLE = 'background-tasks';
const STOP_ALL = 'background-stop-all';
const stopAllChord = chordLabel(KEYMAP_VERBS.find((verb) => verb.id === STOP_ALL)!);

// Read the output of an open Task this often.
const OUTPUT_POLL_MS = 1000;

const count = (n: number, word: string) => `${n} ${word}${n === 1 ? '' : 's'}`;

function elapsed(start: number | undefined, now: number): string | undefined {
  if (start === undefined) return undefined;
  const s = Math.max(0, Math.floor((now - start) / 1000));
  return s < 60 ? `${s}s` : `${Math.floor(s / 60)}m ${String(s % 60).padStart(2, '0')}s`;
}

// Show a call the block waits for only after three seconds.
const SETTLE_MS = 3000;

// A Council task has no label. Remove the Task ID from its name.
function label(task: BackgroundTask): string {
  return task.label ?? task.name.replace(/^t\d+\s+/, '');
}

type BackgroundProps = {
  client: GatewayClient;
  subscriptions: SessionSubscriptionHub;
  sid: string;
  views: readonly LiveView[];
  enabled: boolean;
  open: boolean;
  onOpen: () => void;
  onClose: () => void;
  onOpenView: (view: LiveView) => void;
};

export function BackgroundTasks(props: BackgroundProps & { children: (panel: ReactNode) => ReactNode }) {
  const { sid, enabled, open, onOpen, onClose } = props;
  const [detail, setDetail] = useState<Detail>('list');
  if ((!open || !enabled) && detail !== 'list') setDetail('list');
  const { tasks, agents, showInternal, all, setInternalSid, now, setNow } = useTaskRows(props);

  const { visible, setHolding } = useTaskTab(enabled, open, tasks.length);
  useCommands({
    'toggle-internal-tasks': enabled && (showInternal || !!all?.some((task) => task.origin?.extension)) && (() => {
      setInternalSid(showInternal ? undefined : sid);
      setNow(Date.now());
      setDetail('list');
      setHolding(false);
    }),
    [TOGGLE]: visible && (open ? onClose : onOpen),
    [STOP_ALL]: visible && (tasks.length > 0 || (open && agents.length > 0)) && (() => {
      setDetail('confirm');
      onOpen();
    }),
  });

  return props.children(visible ? (
    <ProcessPanel key={String(showInternal)} {...props} tasks={tasks} agents={agents} now={now} detail={detail} setDetail={setDetail} />
  ) : null);
}

function useTaskRows({ subscriptions, sid, enabled }: BackgroundProps) {
  const [now, setNow] = useState(() => Date.now());
  const subscribe = useCallback((notify: () => void) => {
    if (!enabled) return () => {};
    let previous = subscriptions.tasks(sid);
    return subscriptions.subscribeSession(sid, () => {
      const rows = subscriptions.tasks(sid);
      if (rows === previous) return;
      previous = rows;
      setNow(Date.now());
      notify();
    });
  }, [enabled, subscriptions, sid]);
  const snapshot = useCallback(() => enabled ? subscriptions.tasks(sid) : undefined, [enabled, subscriptions, sid]);
  const all = useSyncExternalStore(subscribe, snapshot);
  const [internalSid, setInternalSid] = useState<string>();
  const showInternal = internalSid === sid;
  const { tasks, agents, next } = useMemo(() => {
    const tasks: BackgroundTask[] = [];
    const agents: BackgroundTask[] = [];
    let next = Infinity;
    for (const task of all ?? []) {
      if (!showInternal && task.origin?.extension) continue;
      if (task.kind === 'subagent') {
        if (task.state === 'running') agents.push(task);
      } else if (task.detached) {
        tasks.push(task);
      } else if (task.started_at !== undefined) {
        const ready = task.started_at + SETTLE_MS;
        if (ready <= now) tasks.push(task);
        else next = Math.min(ready, next);
      }
    }
    return { tasks, agents, next };
  }, [all, now, showInternal]);
  useEffect(() => {
    if (!Number.isFinite(next)) return;
    const timer = window.setTimeout(() => setNow(Date.now()), Math.max(0, next - Date.now()));
    return () => window.clearTimeout(timer);
  }, [next]);

  return { tasks, agents, showInternal, all, setInternalSid, now, setNow };
}

type Detail = 'list' | 'confirm' | 'output';

// Only React's pre-mutation snapshot can read the old height before new rows land.
class TaskScrollAnchor extends Component<{
  content: RefObject<HTMLDivElement | null>;
  choosing: boolean;
  children: ReactNode;
}> {
  getSnapshotBeforeUpdate() {
    const node = this.props.content.current;
    return node && this.props.choosing ? node.scrollHeight - node.clientHeight - node.scrollTop : null;
  }

  componentDidUpdate(_props: unknown, _state: unknown, offset: number | null) {
    const node = this.props.content.current;
    if (node && offset !== null) node.scrollTo?.({ top: node.scrollHeight - node.clientHeight - offset });
  }

  render() {
    return this.props.children;
  }
}

function ProcessPanel({ client, subscriptions, sid, views, onOpenView, tasks, agents, now, detail, setDetail, onClose }: BackgroundProps & {
  tasks: readonly BackgroundTask[];
  agents: readonly BackgroundTask[];
  now: number;
  detail: Detail;
  setDetail: (value: Detail) => void;
}) {
  const confirming = detail === 'confirm';
  const choosing = detail === 'list';
  const [pending, setPending] = useState<ReadonlySet<string>>(() => new Set());
  const [error, setError] = useState<string | null>(null);
  const { held } = useTaskHistory({ tasks, now });
  const [selectedId, setSelectedId] = useState(held[0]?.task.id);
  const content = useRef<HTMLDivElement>(null);
  const current = held.find(({ task }) => task.id === selectedId) ?? held[0];
  const currentId = current?.task.id;
  const clock = useClock(true);
  const running = held.flatMap(({ task, endedAt }) => endedAt === undefined ? [task] : []);
  const canStopAll = running.length + agents.length > 0;
  // A row has its own stop: stop all is for more than one row, or for its question.
  const showStopAll = confirming || running.length > 1;

  useEffect(() => {
    content.current?.focus({ preventScroll: true });
  }, [detail]);

  async function cancel(task: BackgroundTask) {
    if (pending.has(task.id) || task.cancel_reason) return;
    setError(null);
    setPending((current) => new Set(current).add(task.id));
    try {
      const outcome = await client.cancelTask(sid, task.id);
      // The stream keeps the row if this read fails.
      if (!outcome.requested) await subscriptions.refreshTask(sid, task.id).catch(() => undefined);
    } catch {
      setError(`Could not cancel ${label(task)}.`);
    }
    setPending((current) => { const next = new Set(current); next.delete(task.id); return next; });
  }

  function stopAll() {
    if (!canStopAll) return;
    setDetail('list');
    for (const task of [...running, ...agents]) void cancel(task);
  }

  useEffect(() => {
    if (choosing) {
      content.current?.querySelector('[aria-current="true"]')?.scrollIntoView?.({ block: 'nearest' });
    }
  }, [choosing, currentId]);

  function openView(task: BackgroundTask) {
    const ids = new Set(task.view_ids);
    const view = views.find((item) => ids.has(item.id));
    if (!view) return;
    onClose();
    onOpenView(view);
  }

  const viewIds = new Set(views.map((item) => item.id));
  const hasView = (task: BackgroundTask) => task.view_ids.some((id) => viewIds.has(id));
  const scope = `Stop ${count(running.length, 'task')}${agents.length ? ` and ${count(agents.length, 'agent')}` : ''}?`;

  useEffect(() => {
    const onKey = (event: KeyboardEvent) => {
      if (event.defaultPrevented || event.isComposing || event.ctrlKey || event.metaKey || event.altKey) return;
      const target = event.target instanceof Element ? event.target : null;
      if (!content.current?.contains(target)) return;
      // Enter on a button activates that button, including the No button.
      if (event.key === 'Enter' && target?.closest('button') && content.current?.contains(target)) return;
      if (confirming) {
        if (event.key === 'Enter') {
          if (!event.repeat) stopAll();
        } else if (event.key === 'Escape') setDetail('list');
        else return;
      } else if (event.key === 'ArrowDown' || event.key === 'ArrowUp') {
        const step = event.key === 'ArrowDown' ? 1 : -1;
        const index = held.findIndex(({ task }) => task.id === currentId);
        if (index >= 0) setSelectedId(held[(index + step + held.length) % held.length].task.id);
      } else if (event.key === 'x' || event.key === 'Enter') {
        const row = current;
        if (row && event.key === 'Enter') {
          if (row.endedAt === undefined && hasView(row.task)) openView(row.task);
          else setDetail(choosing ? 'output' : 'list');
        } else if (row && row.endedAt === undefined && !event.repeat) void cancel(row.task);
      } else if (event.key === 'Escape') {
        if (!choosing) setDetail('list');
        else onClose();
      } else return;
      event.preventDefault();
      event.stopPropagation();
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  });

  const rows = choosing ? held : current ? [current] : [];
  return (
    <TaskScrollAnchor content={content} choosing={choosing}>
      <div ref={content} role="region" aria-label="Tasks" tabIndex={-1}
        className="sidebar-scroll flex min-h-0 flex-1 flex-col face-app type-trace-detail outline-none [overflow-anchor:none]">
        {!confirming && rows.map(({ task, endedAt }) => {
          const name = label(task);
          const ended = endedAt !== undefined;
          const stopping = pending.has(task.id) || !!task.cancel_reason;
          const selected = task.id === currentId;
          return (
            <div key={task.id} aria-current={selected || undefined}
              className={`relative flex session-row-height shrink-0 items-center gap-(--layout-gap) px-(--layout-gutter) after:pointer-events-none after:absolute after:inset-x-0 after:bottom-0 after:border-b after:border-edge ${choosing && selected ? 'bg-hover' : ''}`}>
              <Button variant="plain" nativeClick title={name} aria-expanded={!choosing}
                className="flex min-w-0 flex-1 items-center gap-(--layout-gap) self-stretch text-left type-navigation-copy emphasis-strong hover:text-accent-ink"
                onClick={() => {
                  setSelectedId(task.id);
                  setDetail(choosing ? 'output' : 'list');
                }}>
                <ChevronIcon open={!choosing} className="size-(--vis-icon-row) shrink-0" />
                <span className="truncate">{name}</span>
              </Button>
              <span className="inline-flex shrink-0 items-center gap-(--layout-compact) whitespace-nowrap type-trace-caption figures-table text-dialog-hint">
                <span aria-hidden className={`size-(--vis-status-mark-size) shrink-0 ${ended ? 'bg-muted' : stopping ? 'bg-warn' : 'bg-ok'}`} />
                {elapsed(task.started_at, endedAt ?? clock)}
              </span>
              {ended ? <span className="text-dialog-hint">ended</span> : (
                <Button variant="outline" size="sm" className="inline-flex shrink-0 items-center gap-(--layout-compact) border-err-ink/40 text-err-ink enabled:hover:bg-err-surface"
                  aria-label={`Stop ${name}`} aria-keyshortcuts={selected ? 'x' : undefined} disabled={stopping} onClick={() => void cancel(task)}>
                  <StopIcon className={iconSize.mark} />{stopping ? 'Stopping…' : 'Stop'}
                </Button>
              )}
            </div>
          );
        })}
        {error && <DropdownMenuNote><span role="alert">{error}</span></DropdownMenuNote>}
        {(choosing || confirming) && showStopAll && (
          <ListFooter confirming={confirming} canStopAll={canStopAll} scope={scope}
            onAsk={() => setDetail('confirm')} onYes={stopAll} onNo={() => setDetail('list')} />
        )}
        {detail === 'output' && current && (
          <TaskOutput key={current.task.id} client={client} sid={sid} task={current.task} ended={current.endedAt !== undefined}
            onOpenView={current.endedAt === undefined && hasView(current.task) ? () => openView(current.task) : undefined} />
        )}
      </div>
    </TaskScrollAnchor>
  );
}

type FooterProps = {
  confirming: boolean; canStopAll: boolean; scope: string;
  onAsk: () => void; onYes: () => void; onNo: () => void;
};

function ListFooter({ confirming, canStopAll, scope, onAsk, onYes, onNo }: FooterProps) {
  return (
    <>
      <div className="-mt-(--layout-pixel) flex justify-center border-t border-edge-strong px-(--layout-gutter) py-(--layout-sm) face-app type-trace-caption">
        {confirming
          ? <span role="alert" className="emphasis-strong text-err-ink">{scope}</span>
          : (
            <Button variant="ghost" size="inline" className="gap-(--layout-compact)" disabled={!canStopAll} onClick={onAsk}>
              <span className={canStopAll ? 'emphasis-strong text-err-ink underline underline-offset-2' : 'emphasis-strong text-dialog-hint'}>stop all</span>
              <span className="hidden emphasis-regular text-dialog-hint mouse:inline">({stopAllChord})</span>
            </Button>
          )}
      </div>
      {confirming && (
        <div className="flex items-center justify-center gap-(--layout-lg) border-t border-edge-strong px-(--layout-gutter) py-(--layout-sm) face-app type-trace-caption">
          <Button variant="ghost" size="inline" className="gap-(--layout-compact) emphasis-regular" disabled={!canStopAll} onClick={onYes}>
            <Kbd keyName="Enter" pointerOnly size="text" /><span className="text-err-ink underline underline-offset-2">yes</span>
          </Button>
          <span aria-hidden="true" className="hidden text-dialog-hint mouse:inline">·</span>
          <Button variant="ghost" size="inline" className="gap-(--layout-compact) emphasis-regular" onClick={onNo}>
            <Kbd keyName="Escape" pointerOnly size="text" /><span className="underline underline-offset-2">no</span>
          </Button>
        </div>
      )}
    </>
  );
}

function pollTaskOutput(read: (signal: AbortSignal) => Promise<readonly string[] | null>, ended: boolean,
  show: (lines: readonly string[] | null) => void, showFailure: (failed: boolean) => void) {
  let live = true;
  let timer: number | undefined;
  let previous: readonly string[] | null | undefined;
  let delay = OUTPUT_POLL_MS;
  const schedule = () => {
    if (!ended) timer = window.setTimeout(ask, delay);
  };
  const backOff = () => { delay = Math.min(delay * 2, 5_000); };
  let controller: AbortController | undefined;
  const ask = () => {
    controller = new AbortController();
    timer = window.setTimeout(() => controller?.abort(), 10_000);
    void read(controller.signal).then((next) => {
      window.clearTimeout(timer);
      if (!live) return;
      const unchanged = next === null ? previous === null :
        previous?.length === next.length && previous.every((line, at) => line === next[at]);
      if (unchanged) backOff();
      else {
        delay = OUTPUT_POLL_MS;
        show(next);
      }
      previous = next;
      showFailure(false);
      schedule();
    }, () => {
      window.clearTimeout(timer);
      if (!live) return;
      backOff();
      showFailure(true);
      schedule();
    });
  };
  ask();
  return () => { live = false; window.clearTimeout(timer); controller?.abort(); };
}

type OutputProps = {
  client: GatewayClient;
  sid: string;
  task: BackgroundTask;
  ended: boolean;
  onOpenView?: () => void;
};

function TaskOutput({ client, sid, task, ended, onOpenView }: OutputProps) {
  const [lines, setLines] = useState<readonly string[] | null>();
  const [failed, setFailed] = useState(false);
  const [expanded, setExpanded] = useState(false);
  const viewport = useRef<HTMLDivElement>(null);
  const follow = useRef(true);
  useEffect(() => pollTaskOutput((signal) => client.taskLog(sid, task.id, signal), ended, setLines, setFailed),
    [client, sid, task.id, ended]);
  useLayoutEffect(() => {
    const node = viewport.current;
    if (node && follow.current) node.scrollTop = node.scrollHeight;
  }, [lines, expanded]);

  const name = label(task);
  const repl = task.kind === 'shell' && name.endsWith(' REPL');
  const text = lines?.join('\n') ?? '';
  const output = (
    <div data-theme="blockether-dark" className="flex min-h-0 flex-1 flex-col bg-code face-app type-trace-detail text-code-foreground">
      <div ref={viewport} className="min-h-0 flex-1 overflow-auto overscroll-contain px-(--layout-gutter) pt-(--layout-lg) rhythm-note"
        onScroll={({ currentTarget: node }) => {
          follow.current = node.scrollHeight - node.clientHeight - node.scrollTop < 4;
        }}>
        <div className="mb-(--layout-lg) break-all emphasis-strong"><span aria-hidden className="text-accent">{task.kind === 'shell' && !repl ? '$' : '›'} </span>{name}</div>
        {failed && <p role="alert" className="text-code-error">Could not read the output.</p>}
        <div className="text-code-duration">{outputHint(lines, failed, ended, repl)}</div>
        {text && <pre aria-label={`Output of ${name}`} className="m-0 whitespace-pre-wrap break-all face-app">{text}</pre>}
      </div>
      <div className="flex shrink-0 items-center justify-end gap-(--layout-gap) px-(--layout-gutter) py-(--layout-sm) type-trace-caption text-dialog-hint">
        {onOpenView && <Button variant="ghost" size="sm" onClick={onOpenView}>Open view</Button>}
        <CopyButton label="Copy output" value={text} disabled={!text} size="sm" />
        {!expanded && (
          <Button variant="ghost" size="icon" aria-label="Expand output" title="Expand output" onClick={() => setExpanded(true)}>
            <FullScreenIcon className="size-(--vis-icon-action)" />
          </Button>
        )}
      </div>
    </div>
  );
  if (!expanded) return output;
  return (
    <Dialog className="sm:p-0" paneClassName="sm:h-full sm:max-w-none" onOpenChange={setExpanded}>
      <DialogContent title={name} manageFocus closeLabel="Collapse output" onClose={() => setExpanded(false)}>
        {output}
      </DialogContent>
    </Dialog>
  );
}

function outputHint(lines: readonly string[] | null | undefined, failed: boolean, ended: boolean, repl: boolean) {
  if (lines === undefined) return failed ? null : 'Reading the output…';
  if (lines === null) return 'This task keeps no output.';
  if (lines.length) return null;
  if (ended) return 'No output.';
  return repl ? 'Evaluation results appear in the conversation.' : 'No output yet.';
}

function useTaskTab(enabled: boolean, open: boolean, count: number) {
  // Keep the tab while the open panel still shows finished rows.
  const [holding, setHolding] = useState(false);
  const keepRows = enabled && open && (count > 0 || holding);
  if (holding !== keepRows) setHolding(keepRows);
  return { visible: enabled && (count > 0 || keepRows), setHolding };
}

function useTaskHistory({ tasks, now }: {
  tasks: readonly BackgroundTask[];
  now: number;
}) {
  const [history, setHistory] = useState(() => ({ tasks, rows: holdRows([], tasks, now) }));
  const held = history.tasks === tasks ? history.rows : holdRows(history.rows, tasks, now);
  if (history.tasks !== tasks) setHistory({ tasks, rows: held });
  return { held };
}
