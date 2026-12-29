/** @vitest-environment jsdom */
import { attached, attachTransport } from '../lib/attach-test-fixture';
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import fixture from '../../../../contract/fixtures/task.json';
import { CommandProvider } from '../lib/commands';
import { CommandRegistry } from '../lib/command-registry';
import type { GatewayClient } from '../lib/gateway';
import type { Task } from '../lib/wire.generated';
import type { LiveView } from '../lib/live-view';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import type { SseEvent } from '../lib/types';
import { holdRows } from '../lib/background-rows';
import { useState } from 'react';
import { BackgroundTasks } from './BackgroundTasks';
import { CommandSurface } from './CommandSurface';
import { sseEvent } from '../test-events';

const sid = fixture.session_id;
const row = (id: string, label: string, fields: Partial<Task> = {}): Task => ({
  ...fixture, kind: 'tool', id, label, name: `${id} tool`, state: 'running', started_at: Date.now(), ...fields,
});
const openPanel = () => fireEvent.click(screen.getByRole('button', { name: 'Tasks' }));
const chooseProcess = () => fireEvent.click(within(panel()).getByRole('button', { expanded: true }));
const panel = () => screen.getByRole('region', { name: 'Tasks' });
const key = (key: string, modifiers: KeyboardEventInit = {}) =>
  fireEvent.keyDown(document.activeElement ?? document.body, { key, ...modifiers });
const chord = (last: string) => { key('x', { ctrlKey: true }); key('b'); key(last); };
const stop = (label: string) => within(panel()).getByRole('button', { name: `Stop ${label}` });

const cleanups: (() => void)[] = [];
afterEach(() => {
  for (const cleanup of cleanups.splice(0)) cleanup();
  vi.useRealTimers();
});

async function mount(tasks: readonly Task[], options: {
  cancelTask?: GatewayClient['cancelTask'];
  readTask?: GatewayClient['readTask'];
  taskLog?: GatewayClient['taskLog'];
  views?: readonly LiveView[];
} = {}) {
  const cancelTask = options.cancelTask ?? vi.fn(async () => ({ requested: true as const }));
  const { client, streams } = attachTransport({
    cancelTask,
    readTask: options.readTask,
    taskLog: options.taskLog ?? vi.fn(async () => null),
  });
  const subscriptions = new SessionSubscriptionHub(client);
  const registry = new CommandRegistry();
  const onOpenView = vi.fn();
  function Sidebar() {
    const [open, setOpen] = useState(false);
    return <BackgroundTasks client={client} subscriptions={subscriptions} sid={sid} enabled open={open}
      views={options.views ?? []} onOpenView={onOpenView} onOpen={() => setOpen(true)} onClose={() => setOpen(false)}>
      {(processes) => <>{processes && <button onClick={() => setOpen(true)}>Tasks</button>}{open && processes}</>}
    </BackgroundTasks>;
  }
  const ui = render(
    <CommandProvider registry={registry}>
      <CommandSurface />
      <Sidebar />
    </CommandProvider>,
  );
  cleanups.push(() => { ui.unmount(); subscriptions.dispose(); });
  await act(async () => {});
  const push = (event: SseEvent) => act(() => streams[0].emit({ ...event, session_id: sid }));
  push(attached(sid));
  push(sseEvent('session.detail', { attach_id: 1, tasks_seq: 0, tasks: [...tasks] }));
  return { cancelTask, onOpenView, push, registry };
}

it('hides an extension shell even after the settle delay', async () => {
  await mount([{ ...row('t1', 'cargo', { kind: 'shell', started_at: 1 }), origin: { extension: 'vis-lang-rust' } }]);
  expect(screen.queryByRole('button', { name: 'Tasks' })).toBeNull();
  chord('i');
  openPanel();
  expect(panel()).toHaveTextContent('cargo');
  chord('i');
  expect(screen.queryByRole('button', { name: 'Tasks' })).toBeNull();
});

it('streams only the selected process and ignores late output after switching', async () => {
  let finish!: (lines: string[]) => void;
  const taskLog = vi.fn(async (_sid: string, id: string) => id === 't1'
    ? new Promise<string[]>((resolve) => { finish = resolve; }) : ['ready']);
  await mount([row('t1', 'Watch', { started_at: 20 }), row('t2', 'Build', { started_at: 10 })], { taskLog });
  expect(taskLog).not.toHaveBeenCalled();
  openPanel();
  expect(panel()).toHaveClass('sidebar-scroll');
  expect(taskLog).not.toHaveBeenCalled();
  fireEvent.click(within(panel()).getByRole('button', { name: 'Watch' }));
  expect(taskLog.mock.calls).toEqual([[sid, 't1', expect.any(AbortSignal)]]);
  key('ArrowDown');
  expect(await screen.findByLabelText('Output of Build')).toHaveTextContent('ready');
  await act(async () => finish(['old log']));
  expect(panel()).not.toHaveTextContent('old log');
  expect(screen.getByRole('button', { name: 'Copy output' })).toBeEnabled();
  fireEvent.click(screen.getByRole('button', { name: 'Expand output' }));
  const dialog = screen.getByRole('dialog');
  expect(dialog).toHaveTextContent('ready');
  expect(dialog.parentElement).toHaveClass('sm:h-full', 'sm:max-w-none');
  expect(dialog.closest('[data-slot="dialog"]')).toHaveClass('sm:p-0');
  fireEvent.click(within(dialog).getByRole('button', { name: 'Collapse output' }));
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(panel()).toHaveTextContent('ready');
  expect(taskLog).toHaveBeenCalledTimes(2);
});

it('prepends new Tasks newest first and holds ended rows at their first end time', async () => {
  const older = row('t1', 'Older', { started_at: 20 });
  const newer = row('t2', 'Newer', { started_at: 30 });
  const latest = row('t3', 'Latest', { started_at: 40 });
  const last = row('t4', 'Last', { started_at: 50 });
  const first = holdRows([], [older, newer], 50);
  expect(first).toEqual([{ task: newer }, { task: older }]);
  const updated = { ...older, label: 'Updated' };
  const next = holdRows(first, [latest, updated, last], 60);
  expect(next).toEqual([{ task: last }, { task: latest }, { task: newer, endedAt: 60 }, { task: updated }]);
  expect(holdRows(next, [updated], 70)).toEqual([
    { task: last, endedAt: 70 }, { task: latest, endedAt: 70 }, { task: newer, endedAt: 60 }, { task: updated },
  ]);
  expect(holdRows(next, [last, latest, newer, updated], 70)[2]).toEqual({ task: newer });
});

it('hides waited-for calls until they reach three seconds, including calls that end sooner', async () => {
  vi.useFakeTimers();
  // The shared clock moves on whole seconds: start on one, so the call shows 3s at three seconds.
  vi.setSystemTime(Math.floor(Date.now() / 1_000) * 1_000);
  const quick = row('t1', 'ls', { detached: false });
  const long = row('t2', 'cargo test --workspace', { detached: false });
  const { push, registry } = await mount([quick, long]);
  expect(registry.isAvailable('background-tasks')).toBe(false);
  expect(registry.isAvailable('background-stop-all')).toBe(false);
  expect(screen.queryByText(/in background/)).toBeNull();
  act(() => vi.advanceTimersByTime(2999));
  push(sseEvent('task.ended', { seq: 1, task: { ...quick, state: 'done' } }));
  expect(screen.queryByText(/in background/)).toBeNull();
  act(() => vi.advanceTimersByTime(1));
  openPanel();
  expect(panel()).toHaveTextContent('cargo test --workspace');
  expect(panel()).toHaveTextContent('3s');
  expect(panel()).not.toHaveTextContent('ls');
});

it('shows a detached Task immediately and leaves subagents in the agent dock', async () => {
  await mount([row('t1', 'linear.list_issues'), row('t2', 'Review', { kind: 'subagent' })]);
  chord('b');
  expect(panel()).toHaveTextContent('linear.list_issues');
  expect(panel()).not.toHaveTextContent('t1 tool');
  expect(panel()).not.toHaveTextContent('Review');
  chord('b');
  expect(screen.queryByRole('region', { name: 'Tasks' })).toBeNull();
});

it('does not bind process commands for subagents alone', async () => {
  const { registry } = await mount([row('t1', 'Review', { kind: 'subagent' })]);
  expect(screen.queryByText(/in background/)).toBeNull();
  expect(registry.isAvailable('background-tasks')).toBe(false);
  expect(registry.isAvailable('background-stop-all')).toBe(false);
});

it('hides Tasks until the first task and leaves composer keystrokes alone', async () => {
  const { push, cancelTask } = await mount([]);
  expect(screen.queryByRole('button', { name: 'Tasks' })).toBeNull();
  push(sseEvent('task.started', { seq: 1, task: row('t1', 'Tests') }));
  openPanel();
  expect(stop('Tests')).toBeEnabled();
  fireEvent.keyDown(document.body, { key: 'x' });
  expect(cancelTask).not.toHaveBeenCalled();
});

it('stops only the selected Task with x and keeps it disabled until it ends', async () => {
  const first = row('t1', 'Watch files', { started_at: 20 });
  const second = row('t2', 'List files', { started_at: 10 });
  let finish!: (outcome: { requested: true }) => void;
  const cancelTask = vi.fn(() => new Promise<{ requested: true }>((resolve) => { finish = resolve; }));
  const { push } = await mount([first, second], { cancelTask });
  openPanel();
  key('ArrowDown');
  key('x');
  expect(cancelTask.mock.calls).toEqual([[sid, 't2']]);
  expect(stop('List files')).toBeDisabled();
  push(sseEvent('task.updated', { seq: 1, task: { ...second, cancel_reason: 'person' } }));
  await act(async () => finish({ requested: true }));
  expect(stop('List files')).toBeDisabled();
  push(sseEvent('task.ended', { seq: 2, task: { ...second, state: 'cancelled' } }));
  expect(within(panel()).queryByRole('button', { name: 'Stop List files' })).toBeNull();
  const selected = panel().querySelector('[aria-current="true"]');
  expect(selected).toHaveTextContent('List files');
  expect(selected).toHaveTextContent('ended');
  expect(stop('Watch files')).toBeEnabled();
});

it('keeps ended rows in place and retains the selected Task across arrivals and endings', async () => {
  vi.useFakeTimers();
  const now = Date.now();
  const view = { id: 'output', title: 'Output', nodes: [], seq: 0 };
  const first = row('t1', 'First', { started_at: now - 2000, view_ids: [view.id] });
  const second = row('t2', 'Second', { started_at: now - 4000 });
  const third = row('t3', 'Third', { started_at: now });
  const { cancelTask, onOpenView, push } = await mount([first, second], { views: [view] });
  openPanel();
  const rows = () => within(panel()).getAllByText(/^(First|Second|Third)$/);
  const selected = () => panel().querySelector('[aria-current="true"]');
  const [, secondLabel] = rows();
  key('ArrowDown');
  expect(selected()).toContainElement(secondLabel);
  push(sseEvent('task.ended', { seq: 1, task: { ...first, state: 'done' } }));
  expect(rows().map((node) => node.textContent)).toEqual(['First', 'Second']);
  expect(selected()).toContainElement(secondLabel);
  expect(stop('Second')).toBeEnabled();
  expect(panel()).toHaveTextContent('First2sended');
  act(() => vi.advanceTimersByTime(2000));
  expect(panel()).toHaveTextContent('First2sended');
  push(sseEvent('task.started', { seq: 2, task: third }));
  expect(rows().map((node) => node.textContent)).toEqual(['Third', 'First', 'Second']);
  expect(selected()).toContainElement(secondLabel);
  key('ArrowUp');
  expect(selected()).toContainElement(screen.getByText('First'));
  key('x');
  await act(async () => key('Enter'));
  expect(cancelTask).not.toHaveBeenCalled();
  expect(onOpenView).not.toHaveBeenCalled();
  expect(panel()).toHaveTextContent('This task keeps no output.');
  push(sseEvent('task.started', { seq: 3, task: row('t4', 'Internal', {
    kind: 'shell', detached: true, origin: { extension: 'vis-lang-rust' },
  }) }));
  chord('s');
  expect(within(panel()).getByRole('alert')).toHaveTextContent('Stop 2 tasks?');
  await act(async () => key('Enter'));
  expect(cancelTask).toHaveBeenCalledTimes(2);
  expect(cancelTask).toHaveBeenNthCalledWith(1, sid, 't3');
  expect(cancelTask).toHaveBeenNthCalledWith(2, sid, 't2');
  key('Escape');
  openPanel();
  expect(rows().map((node) => node.textContent)).toEqual(['Third', 'Second']);
});

it('keeps the scroll offset from the bottom when a new Task makes the list taller than its panel', async () => {
  const { push } = await mount([row('t1', 'Watch files')]);
  openPanel();
  const scroller = panel();
  Object.defineProperties(scroller, {
    clientHeight: { get: () => 100 },
    scrollHeight: { get: () => within(scroller).queryByText('List files') ? 140 : 100 },
    // jsdom has no scrollTo.
    scrollTo: { value: ({ top }: ScrollToOptions) => { scroller.scrollTop = top ?? 0; } },
  });
  push(sseEvent('task.started', { seq: 1, task: row('t2', 'List files') }));
  expect(scroller.scrollTop).toBe(40);
});

it('opens output on click and returns to the selected row', async () => {
  await mount([row('t1', 'Watch files', { started_at: 20 }), row('t2', 'Tests', { started_at: 10 })]);
  openPanel();
  fireEvent.click(within(panel()).getByRole('button', { name: 'Tests' }));
  expect(await screen.findByText('This task keeps no output.')).toBeInTheDocument();
  chooseProcess();
  expect(panel().querySelector('[aria-current="true"]')).toHaveTextContent('Tests');
});

it('opens the selected Task view with Enter', async () => {
  const view = { id: 'output', title: 'Output', nodes: [], seq: 0 };
  const { onOpenView } = await mount([row('t1', 'Watch files', { started_at: 20 }), row('t2', 'Tests', { started_at: 10, view_ids: [view.id] })], { views: [view] });
  openPanel();
  key('ArrowDown');
  key('Enter');
  expect(onOpenView).toHaveBeenCalledWith(view);
  expect(screen.queryByRole('region', { name: 'Tasks' })).toBeNull();
});

it('opens the confirmation with C-x b s and stops listed Tasks and running subagents with Enter', async () => {
  const { cancelTask } = await mount([
    row('t1', 'Watch files'), row('t2', 'List files'), row('t3', 'Review', { kind: 'subagent' }),
    row('t4', 'Done', { kind: 'subagent', state: 'done' }), row('t5', 'Quick', { detached: false }),
    row('t6', 'Other session', { session_id: 'other', kind: 'subagent' }),
  ]);
  chord('s');
  expect(within(panel()).getByRole('alert')).toHaveTextContent('Stop 2 tasks and 1 agent?');
  expect(cancelTask).not.toHaveBeenCalled();
  await act(async () => key('Enter'));
  expect(cancelTask).toHaveBeenCalledTimes(3);
  for (const id of ['t1', 't2', 't3']) expect(cancelTask).toHaveBeenCalledWith(sid, id);
});

it('uses Escape to leave the confirmation first and the panel second', async () => {
  const { cancelTask } = await mount([row('t1', 'Watch files'), row('t2', 'Review', { kind: 'subagent' })]);
  chord('b');
  chord('s');
  expect(within(panel()).getByRole('alert')).toHaveTextContent('Stop 1 task and 1 agent?');
  const below = vi.fn();
  window.addEventListener('keydown', below);
  try {
    key('Escape');
    expect(within(panel()).queryByRole('alert')).toBeNull();
    expect(cancelTask).not.toHaveBeenCalled();
    key('Escape');
    expect(screen.queryByRole('region', { name: 'Tasks' })).toBeNull();
    expect(below).not.toHaveBeenCalled();
  } finally {
    window.removeEventListener('keydown', below);
  }
});

it('shows stop all only for more than one row, also when subagents run', async () => {
  await mount([row('t1', 'Watch files')]);
  openPanel();
  expect(within(panel()).queryByRole('button', { name: /stop all/ })).toBeNull();
  key('Escape');
  cleanups.splice(0).forEach((cleanup) => cleanup());
  await mount([row('t1', 'Watch files'), row('t2', 'Review', { kind: 'subagent' })]);
  openPanel();
  expect(within(panel()).queryByRole('button', { name: /stop all/ })).toBeNull();
  key('Escape');
  cleanups.splice(0).forEach((cleanup) => cleanup());
  await mount([row('t1', 'Watch files'), row('t3', 'Build')]);
  openPanel();
  expect(within(panel()).getByRole('button', { name: /stop all/ })).toBeEnabled();
});

it('shows neither a terminal cursor nor a process counter for a silent shell', async () => {
  await mount([row('t1', 'exec', { kind: 'shell' })], { taskLog: async () => [] });
  openPanel();
  await act(async () => key('Enter'));
  expect(panel()).not.toHaveTextContent('1 of 1');
  expect(panel().querySelector('[aria-hidden].bg-accent')).toBeNull();
});

it('explains why a background REPL has no terminal output', async () => {
  await mount([row('t1', 'Node.js REPL', { kind: 'shell' })], { taskLog: async () => [] });
  openPanel();
  await act(async () => key('Enter'));
  expect(panel()).toHaveTextContent('Evaluation results appear in the conversation.');
  expect(panel()).not.toHaveTextContent('No output yet.');
});

it('keeps a leading chevron on every process and groups status with elapsed time', async () => {
  await mount([row('t1', 'First'), row('t2', 'Second')]);
  openPanel();
  await act(async () => key('Enter'));
  const expanded = within(panel()).getByRole('button', { expanded: true });
  expect(expanded.firstElementChild?.tagName).toBe('svg');
  fireEvent.click(expanded);
  expect(screen.queryByText('Back to output')).toBeNull();
  const rows = within(panel()).getAllByRole('button', { expanded: false });
  expect(rows).toHaveLength(2);
  for (const button of rows) {
    expect(button.firstElementChild?.tagName).toBe('svg');
    expect(button.nextElementSibling?.firstElementChild).toHaveClass('bg-ok');
  }
});

it('waits for Enter even for one process and returns to the list with Escape', async () => {
  const taskLog = vi.fn(async () => ['building', 'done']);
  await mount([row('t1', 'make', { kind: 'shell' })], { taskLog });
  openPanel();
  expect(taskLog).not.toHaveBeenCalled();
  await act(async () => key('Enter'));
  expect(taskLog).toHaveBeenCalledWith(sid, 't1', expect.any(AbortSignal));
  expect(within(panel()).getByLabelText('Output of make')).toHaveTextContent('building done');
  key('Escape');
  expect(within(panel()).queryByLabelText('Output of make')).toBeNull();
  expect(stop('make')).toBeInTheDocument();
  key('Escape');
  expect(screen.queryByRole('region', { name: 'Tasks' })).toBeNull();
});

it('does not stop work when Enter activates the No button', async () => {
  const { cancelTask } = await mount([row('t1', 'Watch files'), row('t2', 'List files')]);
  openPanel();
  fireEvent.click(within(panel()).getByRole('button', { name: /stop all/ }));
  within(panel()).getByRole('button', { name: /no$/ }).focus();
  await userEvent.keyboard('{Enter}');
  expect(within(panel()).queryByRole('alert')).toBeNull();
  expect(cancelTask).not.toHaveBeenCalled();
});

it.each(['already_ended', 'already_requested', 'request failure'] as const)(
  'refreshes a benign Task refusal and reports only a failed request (%s)', async (reason) => {
    const task = row('t1', 'Watch files');
    const readTask = vi.fn(async (): Promise<Task> => reason === 'already_ended'
      ? { ...task, state: 'done' }
      : { ...task, cancel_reason: 'person' });
    const cancelTask = vi.fn(async () => {
      if (reason === 'request failure') throw new Error('offline');
      return { requested: false as const, reason };
    });
    const { registry } = await mount([task], { cancelTask, readTask });
    openPanel();
    await act(async () => fireEvent.click(stop('Watch files')));
    if (reason === 'request failure') {
      expect(within(panel()).getByRole('alert')).toHaveTextContent('Could not cancel Watch files.');
      expect(readTask).not.toHaveBeenCalled();
    } else {
      expect(screen.queryByRole('alert')).toBeNull();
      expect(readTask).toHaveBeenCalledWith(sid, 't1');
      if (reason === 'already_ended') {
        expect(panel()).toHaveTextContent('ended');
        expect(registry.isAvailable('background-tasks')).toBe(true);
        key('Escape');
        expect(screen.queryByRole('region', { name: 'Tasks' })).toBeNull();
        expect(registry.isAvailable('background-tasks')).toBe(false);
      } else {
        expect(stop('Watch files')).toBeDisabled();
      }
    }
  },
);

it('does not bring back a Task that ends while a refusal refresh is in flight', async () => {
  const task = row('t1', 'Watch files');
  let finish!: (task: Task) => void;
  const readTask = vi.fn(() => new Promise<Task>((resolve) => { finish = resolve; }));
  const cancelTask = vi.fn(async () => ({ requested: false as const, reason: 'already_requested' as const }));
  const { push } = await mount([task], { cancelTask, readTask });
  openPanel();
  await act(async () => fireEvent.click(stop('Watch files')));
  expect(readTask).toHaveBeenCalledWith(sid, task.id);
  push(sseEvent('task.ended', { seq: 1, task: { ...task, state: 'cancelled' } }));
  await act(async () => finish(task));
  expect(panel()).toHaveTextContent('ended');
  expect(within(panel()).queryByRole('button', { name: /stop all/ })).toBeNull();
  key('Escape');
  expect(screen.queryByRole('region', { name: 'Tasks' })).toBeNull();
  expect(screen.queryByText(/in background/)).toBeNull();
});

it('reports a stalled log read and recovers on retry', async () => {
  vi.useFakeTimers();
  const taskLog = vi.fn<GatewayClient['taskLog']>().mockResolvedValue(['ready'])
    .mockImplementationOnce((_sid: string, _id: string, signal?: AbortSignal) => new Promise<never>((_, reject) => {
      signal?.addEventListener('abort', () => reject(signal.reason));
    }));
  await mount([row('t1', 'make', { kind: 'shell' })], { taskLog });
  openPanel();
  await act(async () => key('Enter'));
  await act(() => vi.advanceTimersByTimeAsync(10_000));
  expect(panel()).toHaveTextContent('Could not read the output.');
  await act(() => vi.advanceTimersByTimeAsync(2_000));
  expect(panel()).toHaveTextContent('ready');
  expect(screen.queryByRole('alert')).toBeNull();
});

it('backs off unchanged output and stops polling after Escape', async () => {
  vi.useFakeTimers();
  const taskLog = vi.fn(async () => ['still building']);
  await mount([row('t1', 'make', { kind: 'shell' })], { taskLog });
  openPanel();
  await act(async () => key('Enter'));
  expect(taskLog).toHaveBeenCalledOnce();
  await act(() => vi.advanceTimersByTimeAsync(7_000));
  expect(taskLog).toHaveBeenCalledTimes(4);
  await act(() => vi.advanceTimersByTimeAsync(4_999));
  expect(taskLog).toHaveBeenCalledTimes(4);
  await act(() => vi.advanceTimersByTimeAsync(1));
  expect(taskLog).toHaveBeenCalledTimes(5);
  key('Escape');
  await act(() => vi.advanceTimersByTimeAsync(10_000));
  expect(taskLog).toHaveBeenCalledTimes(5);
});
