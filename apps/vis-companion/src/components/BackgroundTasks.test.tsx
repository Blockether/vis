/** @vitest-environment jsdom */
import { attached, attachTransport } from '../lib/attach-test-fixture';
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import fixture from '../../../../contract/fixtures/task.json';
import { CommandProvider, CommandRegistry } from '../lib/commands';
import type { BackgroundTask, GatewayClient } from '../lib/gateway';
import type { LiveView } from '../lib/live-view';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import type { SseEvent } from '../lib/types';
import { holdRows } from '../lib/background-rows';
import { BackgroundTasks } from './BackgroundTasks';
import { CommandSurface } from './CommandSurface';

const sid = fixture.session_id;
const row = (id: string, label: string, fields: Partial<BackgroundTask> = {}) => ({
  ...fixture, id, label, name: `${id} tool`, state: 'running', started_at: Date.now(), ...fields,
});
const chip = () => screen.getByRole('button', { name: /background tasks? —/ });
const dialog = () => screen.getByRole('dialog', { name: 'Background tasks' });
const key = (key: string, modifiers: KeyboardEventInit = {}) =>
  fireEvent.keyDown(document.activeElement ?? document.body, { key, ...modifiers });
const chord = (last: string) => { key('x', { ctrlKey: true }); key('b'); key(last); };
const stop = (label: string) => within(dialog()).getByRole('button', { name: `Stop ${label}` });

const cleanups: (() => void)[] = [];
afterEach(() => {
  for (const cleanup of cleanups.splice(0)) cleanup();
  vi.useRealTimers();
});

async function mount(tasks: readonly BackgroundTask[], options: {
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
  const ui = render(
    <CommandProvider registry={registry}>
      <CommandSurface />
      <BackgroundTasks client={client} subscriptions={subscriptions} sid={sid}
        views={options.views ?? []} onOpenView={onOpenView} />
    </CommandProvider>,
  );
  cleanups.push(() => { ui.unmount(); subscriptions.dispose(); });
  await act(async () => {});
  const push = (event: SseEvent) => act(() => streams[0].emit({ session_id: sid, ...event }));
  push(attached(sid));
  push({ type: 'session.detail', attach_id: 1, tasks_seq: 0, tasks: [...tasks] });
  return { cancelTask, onOpenView, push, registry };
}

it('prepends new Tasks newest first and holds ended rows at their first end time', async () => {
  const older = row('t1', 'Older', { started_at: 20 });
  const newer = row('t2', 'Newer', { started_at: 30 });
  const latest = row('t3', 'Latest', { started_at: 40 });
  const unknown = row('t4', 'Unknown start', { started_at: undefined });
  const first = holdRows([], [older, newer], 50);
  expect(first).toEqual([{ task: newer }, { task: older }]);
  const updated = { ...older, label: 'Updated' };
  const next = holdRows(first, [latest, updated, unknown], 60);
  expect(next).toEqual([{ task: unknown }, { task: latest }, { task: newer, endedAt: 60 }, { task: updated }]);
  expect(holdRows(next, [updated], 70)).toEqual([
    { task: unknown, endedAt: 70 }, { task: latest, endedAt: 70 }, { task: newer, endedAt: 60 }, { task: updated },
  ]);
  expect(holdRows(next, [unknown, latest, newer, updated], 70)[2]).toEqual({ task: newer });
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
  push({ type: 'task.ended', seq: 1, task: { ...quick, state: 'done' } });
  expect(screen.queryByText(/in background/)).toBeNull();
  act(() => vi.advanceTimersByTime(1));
  fireEvent.click(chip());
  expect(dialog()).toHaveTextContent('cargo test --workspace');
  expect(dialog()).toHaveTextContent('3s');
  expect(dialog()).not.toHaveTextContent('ls');
});

it('shows a detached Task immediately and leaves subagents in the agent dock', async () => {
  await mount([row('t1', 'linear.list_issues'), row('t2', 'Review', { kind: 'subagent' })]);
  expect(chip()).toHaveTextContent('1 in background');
  chord('b');
  expect(dialog()).toHaveTextContent('Background · 1');
  expect(dialog()).toHaveTextContent('linear.list_issues');
  expect(dialog()).not.toHaveTextContent('t1 tool');
  expect(dialog()).not.toHaveTextContent('Review');
  chord('b');
  expect(screen.queryByRole('dialog')).toBeNull();
});

it('does not show the chip or bind its commands for subagents alone', async () => {
  const { registry } = await mount([row('t1', 'Review', { kind: 'subagent' })]);
  expect(screen.queryByText(/in background/)).toBeNull();
  expect(registry.isAvailable('background-tasks')).toBe(false);
  expect(registry.isAvailable('background-stop-all')).toBe(false);
});

it('stops only the selected Task with x and keeps it disabled until it ends', async () => {
  const first = row('t1', 'Watch files', { started_at: 20 });
  const second = row('t2', 'List files', { started_at: 10 });
  let finish!: (outcome: { requested: true }) => void;
  const cancelTask = vi.fn(() => new Promise<{ requested: true }>((resolve) => { finish = resolve; }));
  const { push } = await mount([first, second], { cancelTask });
  fireEvent.click(chip());
  key('ArrowDown');
  key('x');
  expect(cancelTask.mock.calls).toEqual([[sid, 't2']]);
  expect(stop('List files')).toBeDisabled();
  push({ type: 'task.updated', seq: 1, task: { ...second, cancel_reason: 'person' } });
  await act(async () => finish({ requested: true }));
  expect(stop('List files')).toBeDisabled();
  push({ type: 'task.ended', seq: 2, task: { ...second, state: 'cancelled' } });
  expect(within(dialog()).queryByRole('button', { name: 'Stop List files' })).toBeNull();
  const selected = dialog().querySelector('[aria-current="true"]');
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
  fireEvent.click(chip());
  const rows = () => within(dialog()).getAllByText(/^(First|Second|Third)$/);
  const selected = () => dialog().querySelector('[aria-current="true"]');
  const [, secondLabel] = rows();
  key('ArrowDown');
  expect(selected()).toContainElement(secondLabel);
  push({ type: 'task.ended', seq: 1, task: { ...first, state: 'done' } });
  expect(rows().map((node) => node.textContent)).toEqual(['First', 'Second']);
  expect(selected()).toContainElement(secondLabel);
  expect(stop('Second')).toBeEnabled();
  expect(dialog()).toHaveTextContent('First2sended');
  act(() => vi.advanceTimersByTime(2000));
  expect(dialog()).toHaveTextContent('First2sended');
  push({ type: 'task.started', seq: 2, task: third });
  expect(rows().map((node) => node.textContent)).toEqual(['Third', 'First', 'Second']);
  expect(selected()).toContainElement(secondLabel);
  key('ArrowUp');
  expect(selected()).toContainElement(screen.getByText('First'));
  key('x');
  await act(async () => key('Enter'));
  expect(cancelTask).not.toHaveBeenCalled();
  expect(onOpenView).not.toHaveBeenCalled();
  expect(dialog()).toHaveTextContent('This task keeps no output.');
  chord('s');
  expect(within(dialog()).getByRole('alert')).toHaveTextContent('Stop 2 tasks?');
  await act(async () => key('Enter'));
  expect(cancelTask).toHaveBeenCalledTimes(2);
  expect(cancelTask).toHaveBeenNthCalledWith(1, sid, 't3');
  expect(cancelTask).toHaveBeenNthCalledWith(2, sid, 't2');
  key('Escape');
  fireEvent.click(chip());
  expect(rows().map((node) => node.textContent)).toEqual(['Third', 'Second']);
});

it('keeps the scroll offset from the bottom when a new Task makes the list taller than its panel', async () => {
  const { push } = await mount([row('t1', 'Watch files')]);
  vi.spyOn(chip(), 'getBoundingClientRect').mockReturnValue(DOMRect.fromRect({ y: window.innerHeight - 80 }));
  fireEvent.click(chip());
  const panel = dialog();
  expect(panel.style.getPropertyValue('--menu-bottom')).not.toBe('');
  const scroller = panel.firstElementChild!;
  Object.defineProperties(scroller, {
    clientHeight: { get: () => 100 },
    scrollHeight: { get: () => within(panel).queryByText('List files') ? 140 : 100 },
    // jsdom has no scrollTo.
    scrollTo: { value: ({ top }: ScrollToOptions) => { scroller.scrollTop = top ?? 0; } },
  });
  push({ type: 'task.started', seq: 1, task: row('t2', 'List files') });
  expect(scroller.scrollTop).toBe(40);
});

it('selects a clicked row that has no view', async () => {
  await mount([row('t1', 'Watch files', { started_at: 20 }), row('t2', 'Tests', { started_at: 10 })]);
  fireEvent.click(chip());
  fireEvent.click(within(dialog()).getByRole('button', { name: 'Tests' }));
  expect(dialog().querySelector('[aria-current="true"]')).toHaveTextContent('Tests');
});

it('opens the selected Task view with Enter', async () => {
  const view = { id: 'output', title: 'Output', nodes: [], seq: 0 };
  const { onOpenView } = await mount([row('t1', 'Watch files', { started_at: 20 }), row('t2', 'Tests', { started_at: 10, view_ids: [view.id] })], { views: [view] });
  fireEvent.click(chip());
  key('ArrowDown');
  key('Enter');
  expect(onOpenView).toHaveBeenCalledWith(view);
  expect(screen.queryByRole('dialog')).toBeNull();
});

it('opens the confirmation with C-x b s and stops listed Tasks and running subagents with Enter', async () => {
  const { cancelTask } = await mount([
    row('t1', 'Watch files'), row('t2', 'List files'), row('t3', 'Review', { kind: 'subagent' }),
    row('t4', 'Done', { kind: 'subagent', state: 'done' }), row('t5', 'Quick', { detached: false }),
    row('t6', 'Other session', { session_id: 'other', kind: 'subagent' }),
  ]);
  chord('s');
  expect(within(dialog()).getByRole('alert')).toHaveTextContent('Stop 2 tasks and 1 agent?');
  expect(cancelTask).not.toHaveBeenCalled();
  await act(async () => key('Enter'));
  expect(cancelTask).toHaveBeenCalledTimes(3);
  for (const id of ['t1', 't2', 't3']) expect(cancelTask).toHaveBeenCalledWith(sid, id);
});

it('uses Escape to leave the confirmation first and the popover second', async () => {
  const { cancelTask } = await mount([row('t1', 'Watch files'), row('t2', 'Review', { kind: 'subagent' })]);
  chord('b');
  chord('s');
  expect(within(dialog()).getByRole('alert')).toHaveTextContent('Stop 1 task and 1 agent?');
  const below = vi.fn();
  window.addEventListener('keydown', below);
  try {
    key('Escape');
    expect(within(dialog()).queryByRole('alert')).toBeNull();
    expect(cancelTask).not.toHaveBeenCalled();
    key('Escape');
    expect(screen.queryByRole('dialog')).toBeNull();
    expect(chip()).toHaveFocus();
    expect(below).not.toHaveBeenCalled();
  } finally {
    window.removeEventListener('keydown', below);
  }
});

it('shows stop all only for more than one row, also when subagents run', async () => {
  await mount([row('t1', 'Watch files')]);
  fireEvent.click(chip());
  expect(within(dialog()).queryByRole('button', { name: /stop all/ })).toBeNull();
  key('Escape');
  cleanups.splice(0).forEach((cleanup) => cleanup());
  await mount([row('t1', 'Watch files'), row('t2', 'Review', { kind: 'subagent' })]);
  fireEvent.click(chip());
  expect(within(dialog()).queryByRole('button', { name: /stop all/ })).toBeNull();
  key('Escape');
  cleanups.splice(0).forEach((cleanup) => cleanup());
  await mount([row('t1', 'Watch files'), row('t3', 'Build')]);
  fireEvent.click(chip());
  expect(within(dialog()).getByRole('button', { name: /stop all/ })).toBeEnabled();
});

it('shows the output of a Task without a view with Enter, and Escape goes back to the list', async () => {
  const taskLog = vi.fn(async () => ['building', 'done']);
  await mount([row('t1', 'make', { kind: 'shell' })], { taskLog });
  fireEvent.click(chip());
  await act(async () => key('Enter'));
  expect(taskLog).toHaveBeenCalledWith(sid, 't1');
  expect(within(dialog()).getByLabelText('Output of make')).toHaveTextContent('building done');
  key('Escape');
  expect(within(dialog()).queryByLabelText('Output of make')).toBeNull();
  expect(stop('make')).toBeInTheDocument();
  key('Escape');
  expect(screen.queryByRole('dialog')).toBeNull();
});

it('does not stop work when Enter activates the No button', async () => {
  const { cancelTask } = await mount([row('t1', 'Watch files'), row('t2', 'List files')]);
  fireEvent.click(chip());
  fireEvent.click(within(dialog()).getByRole('button', { name: /stop all/ }));
  within(dialog()).getByRole('button', { name: /no$/ }).focus();
  await userEvent.keyboard('{Enter}');
  expect(within(dialog()).queryByRole('alert')).toBeNull();
  expect(cancelTask).not.toHaveBeenCalled();
});

it.each(['already_ended', 'already_requested', 'request failure'] as const)(
  'refreshes a benign Task refusal and reports only a failed request (%s)', async (reason) => {
    const task = row('t1', 'Watch files');
    const readTask = vi.fn(async () => reason === 'already_ended'
      ? { ...task, state: 'done' }
      : { ...task, cancel_reason: 'person' });
    const cancelTask = vi.fn(async () => {
      if (reason === 'request failure') throw new Error('offline');
      return { requested: false as const, reason };
    });
    const { registry } = await mount([task], { cancelTask, readTask });
    fireEvent.click(chip());
    await act(async () => fireEvent.click(stop('Watch files')));
    if (reason === 'request failure') {
      expect(within(dialog()).getByRole('alert')).toHaveTextContent('Could not cancel Watch files.');
      expect(readTask).not.toHaveBeenCalled();
    } else {
      expect(screen.queryByRole('alert')).toBeNull();
      expect(readTask).toHaveBeenCalledWith(sid, 't1');
      if (reason === 'already_ended') {
        expect(dialog()).toHaveTextContent('ended');
        expect(registry.isAvailable('background-tasks')).toBe(true);
        key('Escape');
        expect(screen.queryByRole('dialog')).toBeNull();
        expect(registry.isAvailable('background-tasks')).toBe(false);
      } else {
        expect(stop('Watch files')).toBeDisabled();
      }
    }
  },
);

it('does not bring back a Task that ends while a refusal refresh is in flight', async () => {
  const task = row('t1', 'Watch files');
  let finish!: (task: BackgroundTask) => void;
  const readTask = vi.fn(() => new Promise<BackgroundTask>((resolve) => { finish = resolve; }));
  const cancelTask = vi.fn(async () => ({ requested: false as const, reason: 'already_requested' as const }));
  const { push } = await mount([task], { cancelTask, readTask });
  fireEvent.click(chip());
  await act(async () => fireEvent.click(stop('Watch files')));
  expect(readTask).toHaveBeenCalledWith(sid, task.id);
  push({ type: 'task.ended', seq: 1, task: { ...task, state: 'cancelled' } });
  await act(async () => finish(task));
  expect(dialog()).toHaveTextContent('ended');
  expect(chip()).toHaveTextContent('0 in background');
  expect(within(dialog()).queryByRole('button', { name: /stop all/ })).toBeNull();
  key('Escape');
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(screen.queryByText(/in background/)).toBeNull();
});

it('backs off unchanged output and stops polling after Escape', async () => {
  vi.useFakeTimers();
  const taskLog = vi.fn(async () => ['still building']);
  await mount([row('t1', 'make', { kind: 'shell' })], { taskLog });
  fireEvent.click(chip());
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
