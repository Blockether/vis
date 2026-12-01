/** @vitest-environment jsdom */
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import fixture from '../../../../packages/vis-contract/resources/vis-contract/fixtures/task.json';
import { CommandProvider, CommandRegistry } from '../lib/commands';
import type { BackgroundTask, GatewayClient } from '../lib/gateway';
import type { LiveView } from '../lib/live-view';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import type { SseEvent } from '../lib/types';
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

function mount(tasks: readonly BackgroundTask[], options: {
  cancelTask?: GatewayClient['cancelTask'];
  readTask?: GatewayClient['readTask'];
  views?: readonly LiveView[];
} = {}) {
  let receive: (event: SseEvent) => void = () => {};
  const cancelTask = options.cancelTask ?? vi.fn(async () => ({ requested: true }));
  const client = {
    cancelTask,
    readTask: options.readTask,
    streamSessionEvents: (_: Map<string, number>, next: typeof receive) => {
      receive = next;
      return vi.fn();
    },
  } as unknown as GatewayClient;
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
  const push = (event: SseEvent) => act(() => receive({ session_id: sid, ...event }));
  push({ type: 'subscription.ready', cursor: 0, tasks: [...tasks] });
  return { cancelTask, onOpenView, push, registry };
}

it('hides waited-for calls until they reach three seconds, including calls that end sooner', () => {
  vi.useFakeTimers();
  const quick = row('t1', 'ls', { detached: false });
  const long = row('t2', 'clojure -M:test', { detached: false });
  const { push, registry } = mount([quick, long]);
  expect(registry.isAvailable('background-tasks')).toBe(false);
  expect(registry.isAvailable('background-stop-all')).toBe(false);
  expect(screen.queryByText(/in background/)).toBeNull();
  act(() => vi.advanceTimersByTime(2999));
  push({ type: 'task.ended', seq: 1, task: { ...quick, state: 'done' } });
  expect(screen.queryByText(/in background/)).toBeNull();
  act(() => vi.advanceTimersByTime(1));
  fireEvent.click(chip());
  expect(dialog()).toHaveTextContent('clojure -M:test');
  expect(dialog()).toHaveTextContent('3s');
  expect(dialog()).not.toHaveTextContent('ls');
});

it('shows a detached Task immediately and leaves subagents in the agent dock', () => {
  mount([row('t1', 'linear.list_issues'), row('t2', 'Review', { kind: 'subagent' })]);
  expect(chip()).toHaveTextContent('1 in background');
  chord('b');
  expect(dialog()).toHaveTextContent('Background · 1');
  expect(dialog()).toHaveTextContent('linear.list_issues');
  expect(dialog()).not.toHaveTextContent('t1 tool');
  expect(dialog()).not.toHaveTextContent('Review');
  chord('b');
  expect(screen.queryByRole('dialog')).toBeNull();
});

it('does not show the chip or bind its commands for subagents alone', () => {
  const { registry } = mount([row('t1', 'Review', { kind: 'subagent' })]);
  expect(screen.queryByText(/in background/)).toBeNull();
  expect(registry.isAvailable('background-tasks')).toBe(false);
  expect(registry.isAvailable('background-stop-all')).toBe(false);
});

it('stops only the selected Task with x and keeps it disabled until the stream removes it', async () => {
  const first = row('t1', 'Watch files');
  const second = row('t2', 'List files');
  let finish!: (outcome: { requested: true }) => void;
  const cancelTask = vi.fn(() => new Promise<{ requested: true }>((resolve) => { finish = resolve; }));
  const { push } = mount([first, second], { cancelTask });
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
  expect(stop('Watch files')).toBeEnabled();
});

it('opens the selected Task view with Enter', () => {
  const view = { id: 'output', title: 'Output', nodes: [], seq: 0 };
  const { onOpenView } = mount([row('t1', 'Watch files'), row('t2', 'Tests', { view_ids: [view.id] })], { views: [view] });
  fireEvent.click(chip());
  key('ArrowDown');
  key('Enter');
  expect(onOpenView).toHaveBeenCalledWith(view);
  expect(screen.queryByRole('dialog')).toBeNull();
});

it('opens the confirmation with C-x b s and stops listed Tasks and running subagents with Enter', async () => {
  const { cancelTask } = mount([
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

it('uses Escape to leave the confirmation first and the popover second', () => {
  const { cancelTask } = mount([row('t1', 'Watch files'), row('t2', 'Review', { kind: 'subagent' })]);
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

it('does not stop work when Enter activates the No button', async () => {
  const { cancelTask } = mount([row('t1', 'Watch files')]);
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
    const { registry } = mount([task], { cancelTask, readTask });
    fireEvent.click(chip());
    await act(async () => fireEvent.click(stop('Watch files')));
    if (reason === 'request failure') {
      expect(within(dialog()).getByRole('alert')).toHaveTextContent('Could not cancel Watch files.');
      expect(readTask).not.toHaveBeenCalled();
    } else {
      expect(screen.queryByRole('alert')).toBeNull();
      expect(readTask).toHaveBeenCalledWith(sid, 't1');
      if (reason === 'already_ended') {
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
  const { push } = mount([task], { cancelTask, readTask });
  fireEvent.click(chip());
  await act(async () => fireEvent.click(stop('Watch files')));
  expect(readTask).toHaveBeenCalledWith(sid, task.id);
  push({ type: 'task.ended', seq: 1, task: { ...task, state: 'cancelled' } });
  await act(async () => finish(task));
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(screen.queryByText(/in background/)).toBeNull();
});
