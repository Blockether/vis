// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient, type ResourceSnapshot } from '../lib/gateway';
import { commandName, ResourcePanel } from './ResourcePanel';

const mb = 1024 ** 2;
const row = { id: 't1', session_id: 'beta', label: 'build', pid: 10, is_tty: false, cpu_percent: 5, rss_bytes: mb };
const snapshot: ResourceSnapshot = {
  host_memory_bytes: 16 * mb, host_used_bytes: 12 * mb, partial: false,
  host_cpu_count: 4, host_cpu_percent: 50, host_swap_bytes: 8 * mb, host_swap_used_bytes: 2 * mb,
  gateway: { pid: 1, cpu_percent: 2, rss_bytes: 4 * mb },
  other: { cpu_percent: 1, rss_bytes: mb },
  processes: [
    row,
    { ...row, session_id: 'alpha', label: 'repl', pid: 11, is_tty: true, cpu_percent: 0.2 },
    { ...row, session_id: 'alpha', label: 'server', id: 't2', pid: 12, cpu_percent: 1.8 },
  ],
};

afterEach(() => {
  cleanup();
  vi.useRealTimers();
  vi.restoreAllMocks();
});

function setup() {
  const client = new GatewayClient({ url: 'http://resources.example.com' });
  const read = vi.spyOn(client, 'runningProcesses').mockResolvedValue(snapshot);
  render(<ResourcePanel client={client} />);
  expect(read).not.toHaveBeenCalled();
  return read;
}

function openPanel() {
  fireEvent.click(screen.getByRole('button', { name: 'Memory and CPU utilization' }));
  return within(screen.getByRole('dialog', { name: 'Memory and CPU utilization' }));
}

it('splits host memory into Vis, other programs and free, with the gateway and sessions under Vis', async () => {
  setup();
  const panel = openPanel();
  expect(await panel.findByText('Vis 8 MB · Other 4 MB / 16 MB')).toBeTruthy();
  expect(panel.getByText('Vis 8 MB')).toBeTruthy();
  expect(panel.getByText('Other 4 MB')).toBeTruthy();
  expect(panel.getByText('Free 4 MB')).toBeTruthy();
  const footer = panel.getByText('CPU 3%').parentElement!;
  expect(footer.compareDocumentPosition(panel.getByText('Name')) & Node.DOCUMENT_POSITION_PRECEDING).toBeTruthy();
  expect(within(footer).getByText('2 sessions')).toBeTruthy();
  const vis = panel.getByRole('button', { name: /Vis.*3%.*8 MB/ });
  expect(panel.getByText('Gateway')).toBeTruthy();
  const sessions = panel.getByRole('button', { name: /Sessions.*2%.*4 MB/ });
  expect(panel.getByText('Workers')).toBeTruthy();
  expect(panel.getByRole('button', { name: /alpha/ })).toBeTruthy();
  fireEvent.click(sessions);
  expect(panel.getByText('Gateway')).toBeTruthy();
  expect(panel.queryByText('Workers')).toBeNull();
  expect(panel.queryByRole('button', { name: /alpha/ })).toBeNull();
  fireEvent.click(sessions);
  fireEvent.click(vis);
  expect(panel.queryByText('Gateway')).toBeNull();
  expect(panel.queryByRole('button', { name: /Sessions/ })).toBeNull();
});

it('groups identical task IDs across sessions and totals usage', async () => {
  const read = setup();
  const panel = openPanel();
  const alpha = await panel.findByRole('button', { name: /alpha/ });
  expect(within(alpha).getByText('2 MB')).toBeTruthy();
  expect(within(alpha).getByText('<1%')).toBeTruthy();
  fireEvent.click(alpha);
  expect(panel.queryByText('server')).toBeNull();
  fireEvent.click(alpha);
  expect(panel.getByText('repl')).toBeTruthy();
  expect(panel.queryByRole('button', { name: /Terminals/ })).toBeNull();
  expect(read).toHaveBeenCalledTimes(1);
  cleanup();
  expect(read.mock.calls[0][0].aborted).toBe(true);
});

it('marks incomplete results without treating missing metrics as zero', async () => {
  setup().mockResolvedValue({ ...snapshot, partial: true, host_memory_bytes: null,
    other: { cpu_percent: null, rss_bytes: null } });
  const panel = openPanel();
  expect(await panel.findByText(/Partial/)).toBeTruthy();
  expect(panel.getByText('CPU —')).toBeTruthy();
  // Memory and CPU legends both lack a gateway total.
  expect(panel.getAllByText('Vis —')).toHaveLength(2);
  expect(panel.getAllByText('Other —')).toHaveLength(2);
  expect(panel.getByText('Free —')).toBeTruthy();
});

it('does not present a timed out gateway as idle', async () => {
  const unknown = { cpu_percent: null, rss_bytes: null };
  setup().mockResolvedValue({ partial: true, processes: [], gateway: { ...unknown, pid: null },
    other: unknown, host_memory_bytes: null, host_used_bytes: null,
    host_cpu_count: null, host_cpu_percent: null, host_swap_bytes: null, host_swap_used_bytes: null });
  const panel = openPanel();
  expect(await panel.findByRole('status')).toBeTruthy();
  expect(panel.queryByText(/0 sessions|0 processes|No running|0 MB|0%/)).toBeNull();
});

it('shows CPU as a share of all cores and swap use', async () => {
  setup();
  const panel = openPanel();
  // Rows add up to 10% of one core; 10 / 4 cores = 2.5%. The host uses 50 / 4 = 12.5%.
  expect(await panel.findByText('Vis 3% · Other 10% / 4 cores')).toBeTruthy();
  // The table uses the same unit: the footer and the Vis row show 3%, not 10%.
  expect(panel.getByText('CPU 3%')).toBeTruthy();
  expect(panel.getByRole('button', { name: /^Vis\s*3%/ })).toBeTruthy();
  expect(panel.getByText('Idle 88%')).toBeTruthy();
  expect(panel.getByText('2 MB / 8 MB')).toBeTruthy();
  expect(panel.getByText('Used 2 MB')).toBeTruthy();
});

it('says swap is off when the host has none', async () => {
  setup().mockResolvedValue({ ...snapshot, host_swap_bytes: 0, host_swap_used_bytes: 0 });
  const panel = openPanel();
  expect(await panel.findByText('Off')).toBeTruthy();
});

it('shows a dash, never NaN, when the gateway omits used host memory', async () => {
  const { host_used_bytes: _, ...old } = snapshot;
  setup().mockResolvedValue(old as ResourceSnapshot);
  const panel = openPanel();
  expect(await panel.findByText('Vis 8 MB / 16 MB')).toBeTruthy();
  expect(panel.getByText('Other —')).toBeTruthy();
  expect(panel.queryByText(/NaN/)).toBeNull();
});

it('names the program a command runs and a session without a title', async () => {
  setup().mockResolvedValue({ ...snapshot, processes: [{ ...row, label: 'cd ~/vis && TMPDIR=/tmp A=1 cargo test -p x' }] });
  const panel = openPanel();
  expect(await panel.findByText('cargo test -p x')).toBeTruthy();
  expect(panel.getByTitle('cd ~/vis && TMPDIR=/tmp A=1 cargo test -p x · PID 10')).toBeTruthy();
  expect(panel.getByText('beta', { exact: false })).toBeTruthy();
  expect(commandName('A=1')).toBe('A=1');
});

it('distinguishes a failed read from an empty gateway and allows a retry', async () => {
  setup().mockRejectedValueOnce(new Error()).mockResolvedValue({ ...snapshot, processes: [] });
  const panel = openPanel();
  expect(await panel.findByRole('alert')).toBeTruthy();
  fireEvent.click(panel.getByRole('button', { name: 'Refresh resources' }));
  expect(await panel.findByText('No running shells.')).toBeTruthy();
  expect(panel.getByText('Vis 5 MB')).toBeTruthy();
  expect(panel.getByText('Other 7 MB')).toBeTruthy();
});

function pendingRead() {
  let resolve!: (value: ResourceSnapshot) => void;
  const promise = new Promise<ResourceSnapshot>((done) => { resolve = done; });
  return { promise, resolve };
}

async function advance(ms: number) {
  await act(async () => { await vi.advanceTimersByTimeAsync(ms); });
}

it('never overlaps a slow poll, waits after completion and aborts on close', async () => {
  vi.useFakeTimers();
  const pending = pendingRead();
  const read = setup().mockReturnValueOnce(pending.promise).mockReturnValue(new Promise(() => {}));
  const panel = openPanel();
  fireEvent.click(panel.getByRole('button', { name: 'Refresh resources' }));
  await advance(60_000);
  expect(read).toHaveBeenCalledTimes(1);
  pending.resolve(snapshot);
  await advance(4999);
  expect(read).toHaveBeenCalledTimes(1);
  await advance(1);
  expect(read).toHaveBeenCalledTimes(2);
  fireEvent.keyDown(screen.getByRole('dialog'), { key: 'Escape' });
  expect(read.mock.calls[1][0].aborted).toBe(true);
  await advance(60_000);
  expect(read).toHaveBeenCalledTimes(2);
});

it('skips hidden reads, cancels on hide and ignores stale responses after resume', async () => {
  vi.useFakeTimers();
  const state = vi.spyOn(document, 'visibilityState', 'get').mockReturnValue('hidden');
  function visibility(value: DocumentVisibilityState) {
    state.mockReturnValue(value);
    fireEvent(document, new Event('visibilitychange'));
  }
  const pending = pendingRead();
  const read = setup().mockReturnValueOnce(pending.promise);
  const panel = openPanel();
  await advance(60_000);
  expect(read).not.toHaveBeenCalled();
  visibility('visible');
  await advance(500);
  expect(read).toHaveBeenCalledTimes(1);
  visibility('hidden');
  expect(read.mock.calls[0][0].aborted).toBe(true);
  await advance(60_000);
  expect(read).toHaveBeenCalledTimes(1);
  visibility('visible');
  visibility('visible');
  await advance(500);
  pending.resolve({ ...snapshot, processes: [] });
  await advance(0);
  expect(read).toHaveBeenCalledTimes(2);
  expect(panel.getByText('build')).toBeTruthy();
  visibility('hidden');
  await advance(60_000);
  expect(read).toHaveBeenCalledTimes(2);
});
