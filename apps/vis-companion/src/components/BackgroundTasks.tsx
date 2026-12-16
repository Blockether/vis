import { Fragment, type ReactNode, useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState, useSyncExternalStore } from 'react';
import { holdRows, type HeldRow } from '../lib/background-rows';
import { useClock } from '../lib/clock';
import type { BackgroundTask, GatewayClient } from '../lib/gateway';
import type { LiveView } from '../lib/live-view';
import type { SessionSubscriptionHub } from '../lib/subscriptions';
import { useCommands } from '../lib/commands';
import { chordLabel, KEYMAP_VERBS } from '../lib/keymap';
import { DropdownMenuNote } from '@/components/ui/dropdown-menu';
import { Button } from '@/components/ui/button';
import { Kbd } from '@/components/ui/kbd';
import { cn } from '@/lib/utils';

// The task name opens output and truncates inside its column.
const BACKGROUND_TASK_NAME_CLASS =
  'block w-full truncate text-left font-bold focus-visible:outline-none';

const TOGGLE = 'background-tasks';
const STOP_ALL = 'background-stop-all';
const stopAllChord = chordLabel(KEYMAP_VERBS.find((verb) => verb.id === STOP_ALL)!);

const keys = (enter: string): readonly [string, string][] => [['ArrowDown', 'select'], ['x', 'stop'], ['Enter', enter], ['Escape', 'hide']];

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

// Older gateways have no label. Remove the Task ID from the name.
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
  const { subscriptions, sid, enabled, open, onOpen, onClose } = props;
  const [now, setNow] = useState(() => Date.now());
  const [detail, setDetail] = useState<Detail>(null);
  if ((!open || !enabled) && detail !== null) setDetail(null);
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
  const { tasks, agents, next } = useMemo(() => {
    const tasks: BackgroundTask[] = [];
    const agents: BackgroundTask[] = [];
    let next = Infinity;
    for (const task of all ?? []) {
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
  }, [all, now]);
  useEffect(() => {
    if (!Number.isFinite(next)) return;
    const timer = window.setTimeout(() => setNow(Date.now()), Math.max(0, next - Date.now()));
    return () => window.clearTimeout(timer);
  }, [next]);

  useCommands({
    [TOGGLE]: enabled && (open || tasks.length > 0) && (open ? onClose : onOpen),
    [STOP_ALL]: enabled && (tasks.length > 0 || (open && agents.length > 0)) && (() => {
      setDetail('confirm');
      onOpen();
    }),
  });

  return props.children(enabled ? (
    <ProcessPanel {...props} tasks={tasks} agents={agents} now={now} detail={detail} setDetail={setDetail} />
  ) : null);
}

type Detail = BackgroundTask | 'confirm' | null;

function ProcessPanel({ client, subscriptions, sid, views, onOpenView, tasks, agents, now, detail, setDetail, onClose }: BackgroundProps & {
  tasks: readonly BackgroundTask[];
  agents: readonly BackgroundTask[];
  now: number;
  detail: Detail;
  setDetail: (value: Detail) => void;
}) {
  const confirming = detail === 'confirm';
  const output = confirming ? null : detail;
  const [pending, setPending] = useState<ReadonlySet<string>>(() => new Set());
  const [error, setError] = useState<string | null>(null);
  const [held, setHeld] = useState(() => holdRows([], tasks, now));
  const [selectedId, setSelectedId] = useState(held[0]?.task.id);
  const content = useRef<HTMLDivElement>(null);
  const scrollFromBottom = useRef<number | null>(null);
  const currentId = selectedId ?? held[0]?.task.id;
  const clock = useClock(true);
  const running = held.flatMap(({ task, endedAt }) => endedAt === undefined ? [task] : []);
  const canStopAll = running.length + agents.length > 0;
  // A row has its own stop: stop all is for more than one row, or for its question.
  const showStopAll = confirming || running.length > 1;

  useLayoutEffect(() => {
    const scroller = content.current;
    // When the panel reaches its height limit, keep the old rows in view.
    if (scroller) {
      scrollFromBottom.current = scroller.scrollHeight - scroller.clientHeight - scroller.scrollTop;
    }
    setHeld((rows) => holdRows(rows, tasks, now));
  }, [tasks, now]);

  useLayoutEffect(() => {
    const scroller = content.current;
    const offset = scrollFromBottom.current;
    if (offset !== null && scroller) scroller.scrollTo?.({ top: scroller.scrollHeight - scroller.clientHeight - offset });
    scrollFromBottom.current = null;
  }, [held]);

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
    setDetail(null);
    for (const task of [...running, ...agents]) void cancel(task);
  }

  useEffect(() => {
    if (!confirming) {
      content.current?.querySelector('[aria-current="true"]')?.scrollIntoView?.({ block: 'nearest' });
    }
  }, [confirming, currentId]);

  function openView(task: BackgroundTask) {
    const view = views.find((item) => task.view_ids.includes(item.id));
    if (!view) return;
    onClose();
    onOpenView(view);
  }

  const viewIds = new Set(views.map((item) => item.id));
  const hasView = (task: BackgroundTask) => task.view_ids.some((id) => viewIds.has(id));
  const outputEnded = output ? held.find(({ task }) => task.id === output.id)?.endedAt !== undefined : false;

  const scope = `Stop ${count(running.length, 'task')}${agents.length ? ` and ${count(agents.length, 'agent')}` : ''}?`;

  useEffect(() => {
    const onKey = (event: KeyboardEvent) => {
      if (event.defaultPrevented || event.isComposing || event.ctrlKey || event.metaKey || event.altKey) return;
      const target = event.target instanceof Element ? event.target : null;
      if (!content.current?.contains(target)) return;
      // Enter on a button activates that button, including the No button.
      if (event.key === 'Enter' && target?.closest('button') && content.current?.contains(target)) return;
      if (output) {
        if (event.key === 'Escape') setDetail(null);
        else return;
      } else if (confirming) {
        if (event.key === 'Enter') {
          if (!event.repeat) stopAll();
        } else if (event.key === 'Escape') setDetail(null);
        else return;
      } else if (event.key === 'ArrowDown' || event.key === 'ArrowUp') {
        const step = event.key === 'ArrowDown' ? 1 : -1;
        const current = held.findIndex(({ task }) => task.id === currentId);
        if (current >= 0) setSelectedId(held[(current + step + held.length) % held.length].task.id);
      } else if (event.key === 'x' || event.key === 'Enter') {
        const row = held.find(({ task }) => task.id === currentId);
        if (row && event.key === 'Enter') {
          if (row.endedAt === undefined && hasView(row.task)) openView(row.task);
          else setDetail(row.task);
        } else if (row && row.endedAt === undefined && !event.repeat) void cancel(row.task);
      } else if (event.key === 'Escape') onClose();
      else return;
      event.preventDefault();
      event.stopPropagation();
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  });

  const current = held.find(({ task }) => task.id === currentId);
  return (
    <div ref={content} role="region" aria-label="Processes" tabIndex={-1}
      className="min-h-0 flex-1 overflow-y-auto outline-none [overflow-anchor:none]">
      {output ? <TaskOutput client={client} sid={sid} task={output} ended={outputEnded} onBack={() => setDetail(null)} /> : (
        <>
          {!held.length && <DropdownMenuNote>No running processes.</DropdownMenuNote>}
          {held.map(({ task, endedAt }) => (
            <BackgroundRow key={task.id} task={task} time={elapsed(task.started_at, endedAt ?? clock)} isEnded={endedAt !== undefined}
              isCurrent={!confirming && task.id === currentId} isCancelling={pending.has(task.id) || !!task.cancel_reason}
              onSelect={() => {
                setSelectedId(task.id);
                if (endedAt === undefined && hasView(task)) openView(task);
                else setDetail(task);
              }}
              onStop={() => void cancel(task)} />
          ))}
          {error && <DropdownMenuNote><span role="alert">{error}</span></DropdownMenuNote>}
          {(held.length > 0 || confirming) && (
            <ListFooter showStopAll={showStopAll} confirming={confirming} canStopAll={canStopAll} scope={scope}
              enter={enterAction(current, hasView)} onAsk={() => setDetail('confirm')} onYes={stopAll} onNo={() => setDetail(null)} />
          )}
        </>
      )}
    </div>
  );
}

// The rows of the list are a table, as the team table: KIND, COMMAND, TIME and the stop action,
// with a hairline after each cell but the last.
const ROW = 'grid grid-cols-[4ch_minmax(0,1fr)_8ch_9ch] items-baseline gap-x-3 border-b border-edge px-3 py-1 font-mono text-meta';
const CELL_RULE = 'relative self-stretch after:absolute after:-inset-y-1 after:-right-1.5 after:w-px after:bg-edge';

type RowProps = {
  task: BackgroundTask; time?: string; isEnded: boolean; isCurrent: boolean; isCancelling: boolean;
  onSelect: () => void; onStop: () => void;
};

function BackgroundRow({ task, time, isEnded, isCurrent, isCancelling, onSelect, onStop }: RowProps) {
  const name = label(task);
  return (
    <div aria-current={isCurrent || undefined} className={`${ROW} ${isCurrent ? 'bg-hover' : ''}`}>
      <span className={`uppercase text-dialog-hint ${CELL_RULE}`}>{task.kind}</span>
      <span className={`min-w-0 ${CELL_RULE}`}>
        <Button variant="plain" nativeClick title={name} onClick={onSelect}
          className={cn(BACKGROUND_TASK_NAME_CLASS, isEnded ? 'text-dialog-hint' : 'text-white mouse:hover:text-accent-ink')}>
          {name}
        </Button>
      </span>
      <span className={`whitespace-nowrap text-right tabular-nums text-dialog-hint ${CELL_RULE}`}>{time}</span>
      <span className="flex justify-end">
        {isEnded
          ? <span className="text-dialog-hint">ended</span>
          : (
            <Button variant="ghost" size="inline" className="-my-0.5" aria-label={`Stop ${name}`}
              aria-keyshortcuts={isCurrent ? 'x' : undefined} disabled={isCancelling} onClick={onStop}>
              <span className={`underline underline-offset-2 ${isCurrent ? 'text-err-ink' : 'text-dialog-foreground'}`}>
                {isCancelling ? 'stopping…' : 'stop'}
              </span>
            </Button>
          )}
      </span>
    </div>
  );
}

type FooterProps = {
  showStopAll: boolean; confirming: boolean; canStopAll: boolean; scope: string; enter: string;
  onAsk: () => void; onYes: () => void; onNo: () => void;
};

// Stop all, its question and the key line under the rows.
function ListFooter({ showStopAll, confirming, canStopAll, scope, enter, onAsk, onYes, onNo }: FooterProps) {
  return (
    <>
      {showStopAll && <div className="-mt-px flex justify-center border-t border-edge-strong px-3 py-2 font-mono text-meta">
        {confirming
          ? <span role="alert" className="font-bold text-err-ink">{scope}</span>
          : (
            <Button variant="ghost" size="inline" className="gap-1.5" disabled={!canStopAll} onClick={onAsk}>
              <span className={canStopAll ? 'font-bold text-err-ink underline underline-offset-2' : 'font-bold text-dialog-hint'}>stop all</span>
              <span className="hidden font-normal text-dialog-hint mouse:inline">({stopAllChord})</span>
            </Button>
          )}
      </div>}
      {confirming && (
        <div className="flex items-center justify-center gap-4 border-t border-edge-strong px-3 py-2 font-mono text-meta">
          <Button variant="ghost" size="inline" className="gap-1.5 font-normal" disabled={!canStopAll} onClick={onYes}>
            <Kbd keyName="Enter" pointerOnly size="text" /><span className="text-err-ink underline underline-offset-2">yes</span>
          </Button>
          <span aria-hidden="true" className="hidden text-dialog-hint mouse:inline">·</span>
          <Button variant="ghost" size="inline" className="gap-1.5 font-normal" onClick={onNo}>
            <Kbd keyName="Escape" pointerOnly size="text" /><span className="underline underline-offset-2">no</span>
          </Button>
        </div>
      )}
      {!confirming && <p className={`${showStopAll ? '' : '-mt-px'} hidden flex-wrap items-baseline justify-center gap-x-2.5 gap-y-1 border-t border-edge-strong px-3 py-2 font-mono text-meta text-dialog-hint mouse:flex`}>
        {keys(enter).map(([key, action], index) => (
          <Fragment key={key}>
            {index > 0 && <span aria-hidden="true">·</span>}
            <span className="inline-flex items-baseline gap-1.5 whitespace-nowrap">
              {key === 'ArrowDown' ? <span><Kbd keyName="ArrowUp" size="text" /><Kbd keyName="ArrowDown" size="text" /></span> : <Kbd keyName={key} size="text" />}
              <span className="italic">{action}</span>
            </span>
          </Fragment>
        ))}
      </p>}
    </>
  );
}

// Enter opens the view of a running row, else the output of its Task.
function enterAction(row: HeldRow | undefined, hasView: (task: BackgroundTask) => boolean): string {
  return row && row.endedAt === undefined && hasView(row.task) ? 'open' : 'output';
}

function pollTaskOutput(read: () => Promise<readonly string[] | null>, ended: boolean,
  show: (lines: readonly string[] | null) => void, showFailure: (failed: boolean) => void) {
  let live = true;
  let timer: number | undefined;
  let previous: readonly string[] | null | undefined;
  let delay = OUTPUT_POLL_MS;
  const schedule = () => {
    if (!ended) timer = window.setTimeout(ask, delay);
  };
  const backOff = () => { delay = Math.min(delay * 2, 5_000); };
  const ask = () => void read().then((next) => {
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
    if (!live) return;
    backOff();
    showFailure(true);
    schedule();
  });
  ask();
  return () => { live = false; window.clearTimeout(timer); };
}

// Read output only while it is open. Quiet output gets a slower poll.
function TaskOutput({ client, sid, task, ended, onBack }: { onBack: () => void; client: GatewayClient; sid: string; task: BackgroundTask; ended: boolean }) {
  const [lines, setLines] = useState<readonly string[] | null>();
  const [failed, setFailed] = useState(false);
  const end = useRef<HTMLSpanElement>(null);
  useEffect(() => pollTaskOutput(() => client.taskLog(sid, task.id), ended, setLines, setFailed),
    [client, sid, task.id, ended]);
  useLayoutEffect(() => {
    end.current?.scrollIntoView?.({ block: 'end' });
  }, [lines]);
  const name = label(task);
  return (
    <>
      <div className="sticky top-0 flex items-center gap-2 border-b border-edge-strong bg-panel px-3 py-2 font-mono text-ui font-bold text-white">
        <Button variant="ghost" size="inline" onClick={onBack}>Back</Button>
        <span className="block truncate" title={name}>{name}</span>
      </div>
      {failed && <DropdownMenuNote><span role="alert">Could not read the output.</span></DropdownMenuNote>}
      {lines === undefined && !failed && <DropdownMenuNote>Reading the output…</DropdownMenuNote>}
      {lines === null && <DropdownMenuNote>This task keeps no output.</DropdownMenuNote>}
      {lines?.length === 0 && <DropdownMenuNote>No output yet.</DropdownMenuNote>}
      {!!lines?.length && (
        <pre aria-label={`Output of ${name}`} className="m-0 whitespace-pre-wrap break-all px-3 py-2 font-mono text-meta text-dialog-foreground">
          {lines.join('\n')}
          <span ref={end} />
        </pre>
      )}
      <p className="hidden flex-wrap items-baseline justify-center gap-x-2.5 gap-y-1 border-t border-edge-strong px-3 py-2 font-mono text-meta text-dialog-hint mouse:flex">
        <span className="inline-flex items-baseline gap-1.5 whitespace-nowrap">
          <Kbd keyName="Escape" size="text" /><span className="italic">back</span>
        </span>
      </p>
    </>
  );
}
