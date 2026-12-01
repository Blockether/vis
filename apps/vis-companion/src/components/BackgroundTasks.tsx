import { Fragment, useCallback, useEffect, useId, useRef, useState, useSyncExternalStore } from 'react';
import type { BackgroundTask, GatewayClient } from '../lib/gateway';
import type { LiveView } from '../lib/live-view';
import type { SessionSubscriptionHub } from '../lib/subscriptions';
import { menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { useCommands } from '../lib/commands';
import { chordLabel, KEYMAP_VERBS } from '../lib/keymap';
import { keepKeyboard } from '../lib/keyboard';
import { Menu, MENU_WIDTH, MenuHeading, MenuItem, MenuNote } from './Menu';
import { Button, KeyCap, MetaButton } from './ui';

// Align the panel with the right edge of the composer.
function place(chip: Element): MenuPosition | null {
  const box = chip.getBoundingClientRect();
  const right = chip.closest('[data-composer-controls]')?.getBoundingClientRect().right ?? box.right;
  return menuPosition({ top: box.top, bottom: box.bottom, right }, MENU_WIDTH);
}

const TOGGLE = 'background-tasks';
const STOP_ALL = 'background-stop-all';
const toggleChord = chordLabel(KEYMAP_VERBS.find((verb) => verb.id === TOGGLE)!);
const stopAllChord = chordLabel(KEYMAP_VERBS.find((verb) => verb.id === STOP_ALL)!);

const KEYS: readonly [string, string][] = [['ArrowDown', 'select'], ['x', 'stop'], ['Enter', 'open'], ['Escape', 'hide']];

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
  onOpenView: (view: LiveView) => void;
};

export function BackgroundTasks(props: BackgroundProps) {
  const { subscriptions, sid } = props;
  const [now, setNow] = useState(() => Date.now());
  const subscribe = useCallback((notify: () => void) => {
    let previous = subscriptions.tasks(sid);
    return subscriptions.subscribeSession(sid, () => {
      const rows = subscriptions.tasks(sid);
      if (rows === previous) return;
      previous = rows;
      setNow(Date.now());
      notify();
    }, { replay: false });
  }, [subscriptions, sid]);
  const snapshot = useCallback(() => subscriptions.tasks(sid), [subscriptions, sid]);
  const all = useSyncExternalStore(subscribe, snapshot);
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
  useEffect(() => {
    if (!Number.isFinite(next)) return;
    const timer = window.setTimeout(() => setNow(Date.now()), Math.max(0, next - Date.now()));
    return () => window.clearTimeout(timer);
  }, [next]);

  if (!tasks.length) return null;
  return <BackgroundPopover {...props} tasks={tasks} agents={agents} />;
}

function BackgroundPopover({ client, subscriptions, sid, views, onOpenView, tasks, agents }: BackgroundProps & {
  tasks: readonly BackgroundTask[];
  agents: readonly BackgroundTask[];
}) {
  const [pending, setPending] = useState<ReadonlySet<string>>(() => new Set());
  const [error, setError] = useState<string | null>(null);
  const [menu, setMenu] = useState<MenuPosition | null>(null);
  const [clock, setClock] = useState(() => Date.now());
  const [index, setCurrent] = useState(0);
  const [confirming, setConfirming] = useState(false);
  const chipId = useId();
  const content = useRef<HTMLDivElement>(null);
  const returnFocus = useRef<HTMLElement | null>(null);
  const current = Math.min(index, tasks.length - 1);
  const isOpen = menu !== null;

  function open(confirm: boolean) {
    const chip = document.getElementById(chipId);
    if (!chip) return;
    if (!isOpen) {
      const focused = document.activeElement;
      returnFocus.current = focused instanceof HTMLElement && focused !== document.body ? focused : chip;
      setCurrent(0);
    }
    setClock(Date.now());
    setConfirming(confirm);
    setMenu(place(chip));
  }

  function dismiss() {
    if (content.current?.contains(document.activeElement)) {
      const target = returnFocus.current?.isConnected ? returnFocus.current : document.getElementById(chipId);
      target?.focus({ preventScroll: true });
    }
    setMenu(null);
  }

  useCommands({
    [TOGGLE]: () => isOpen ? dismiss() : open(false),
    [STOP_ALL]: () => open(true),
  });

  useEffect(() => {
    if (!isOpen) return;
    const timer = window.setInterval(() => setClock(Date.now()), 1000);
    return () => window.clearInterval(timer);
  }, [isOpen]);

  useEffect(() => {
    if (isOpen) content.current?.focus({ preventScroll: true });
  }, [isOpen, confirming]);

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
    setConfirming(false);
    for (const task of [...tasks, ...agents]) void cancel(task);
  }

  useEffect(() => {
    if (isOpen && !confirming) {
      content.current?.querySelector('[aria-current="true"]')?.scrollIntoView?.({ block: 'nearest' });
    }
  }, [isOpen, confirming, current, tasks[current].id]);

  function openView(task: BackgroundTask) {
    const view = views.find((item) => task.view_ids.includes(item.id));
    if (!view) return;
    dismiss();
    onOpenView(view);
  }

  const scope = `Stop ${count(tasks.length, 'task')}${agents.length ? ` and ${count(agents.length, 'agent')}` : ''}?`;

  useEffect(() => {
    if (!isOpen) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.defaultPrevented || event.isComposing || event.ctrlKey || event.metaKey || event.altKey) return;
      const target = event.target instanceof Element ? event.target : null;
      if (target?.closest('[role="dialog"]') && !content.current?.contains(target)) return;
      // Enter on a button activates that button, including the No button.
      if (event.key === 'Enter' && target?.closest('button') && content.current?.contains(target)) return;
      if (confirming) {
        if (event.key === 'Enter') {
          if (!event.repeat) stopAll();
        } else if (event.key === 'Escape') setConfirming(false);
        else return;
      } else if (event.key === 'ArrowDown' || event.key === 'ArrowUp') {
        const step = event.key === 'ArrowDown' ? 1 : -1;
        setCurrent((current + step + tasks.length) % tasks.length);
      } else if (event.key === 'x') {
        if (!event.repeat) void cancel(tasks[current]);
      } else if (event.key === 'Enter') openView(tasks[current]);
      else if (event.key === 'Escape') dismiss();
      else return;
      event.preventDefault();
      event.stopPropagation();
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  });

  const total = tasks.length;
  return (
    <>
      <MetaButton
        density="compact"
        className="shrink-0"
        id={chipId}
        onMouseDown={keepKeyboard}
        onClick={() => isOpen ? dismiss() : open(false)}
        aria-haspopup="dialog"
        aria-expanded={isOpen}
        aria-label={`${count(total, 'background task')} — ${isOpen ? 'hide' : 'show'} (${toggleChord})`}
        title={`Background tasks — ${toggleChord}`}
      >
        <span aria-hidden="true" className="size-1.5 shrink-0 animate-pulse bg-accent motion-reduce:animate-none" />
        {total} in background
      </MetaButton>
      {menu && (
        <Menu label="Background tasks" at={menu} onDismiss={dismiss}>
          <div ref={content} tabIndex={-1} data-command-popover className="outline-none">
            <MenuHeading tone="accent">
              <span className="flex justify-between gap-3"><span>Background · {total}</span><span>{toggleChord}</span></span>
            </MenuHeading>
            {tasks.map((task, index) => {
              const cancelling = pending.has(task.id) || !!task.cancel_reason;
              const view = views.find((item) => task.view_ids.includes(item.id));
              return (
                <MenuItem
                  key={task.id}
                  title={label(task)}
                  isCurrent={!confirming && index === current}
                  meta={elapsed(task.started_at, clock)}
                  onSelect={view ? () => openView(task) : undefined}
                  action={
                    <span className="flex shrink-0 items-center gap-2">
                      <span aria-hidden="true" className="h-2.5 w-px shrink-0 bg-edge-strong mouse:h-2" />
                      <Button variant="quiet" density="inline" className="px-0" aria-label={`Stop ${label(task)}`}
                        aria-keyshortcuts={!confirming && index === current ? 'x' : undefined} disabled={cancelling} onClick={() => void cancel(task)}>
                        <span className={`underline underline-offset-2 ${!confirming && index === current ? 'text-err-ink' : 'text-dialog-foreground'}`}>
                          {cancelling ? 'stopping…' : 'stop'}
                        </span>
                      </Button>
                    </span>
                  }
                />
              );
            })}
            {error && <MenuNote><span role="alert">{error}</span></MenuNote>}
            <div className="flex justify-center border-t border-edge-strong px-3 py-2 font-mono text-meta">
              {confirming
                ? <span role="alert" className="font-bold text-err-ink">{scope}</span>
                : (
                  <Button variant="quiet" density="inline" className="gap-1.5 px-0" onClick={() => setConfirming(true)}>
                    <span className="font-bold text-err-ink underline underline-offset-2">stop all</span>
                    <span className="hidden font-normal text-dialog-hint mouse:inline">({stopAllChord})</span>
                  </Button>
                )}
            </div>
            {confirming && (
              <div className="flex items-center justify-center gap-4 border-t border-edge-strong px-3 py-2 font-mono text-meta">
                <Button variant="quiet" density="inline" className="gap-1.5 px-0 font-normal" onClick={stopAll}>
                  <KeyCap keyName="Enter" isPointerOnly size="text" /><span className="text-err-ink underline underline-offset-2">yes</span>
                </Button>
                <span aria-hidden="true" className="hidden text-dialog-hint mouse:inline">·</span>
                <Button variant="quiet" density="inline" className="gap-1.5 px-0 font-normal" onClick={() => setConfirming(false)}>
                  <KeyCap keyName="Escape" isPointerOnly size="text" /><span className="underline underline-offset-2">no</span>
                </Button>
              </div>
            )}
            {!confirming && <p className="hidden flex-wrap items-baseline justify-center gap-x-2.5 gap-y-1 border-t border-edge-strong px-3 py-2 font-mono text-meta text-dialog-hint mouse:flex">
              {KEYS.map(([key, action], index) => (
                <Fragment key={key}>
                  {index > 0 && <span aria-hidden="true">·</span>}
                  <span className="inline-flex items-baseline gap-1.5 whitespace-nowrap">
                    {key === 'ArrowDown' ? <span><KeyCap keyName="ArrowUp" size="text" /><KeyCap keyName="ArrowDown" size="text" /></span> : <KeyCap keyName={key} size="text" />}
                    <span className="italic">{action}</span>
                  </span>
                </Fragment>
              ))}
            </p>}
          </div>
        </Menu>
      )}
    </>
  );
}
