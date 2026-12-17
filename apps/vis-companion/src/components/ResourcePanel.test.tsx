// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '../lib/gateway';
import { ResourcePanel } from './ResourcePanel';

afterEach(cleanup);

function setup() {
  const client = new GatewayClient({ url: 'http://resources.example.com' });
  const read = vi.spyOn(client, 'runningProcesses');
  render(<ResourcePanel client={client} />);
  expect(read).not.toHaveBeenCalled();
  return read;
}

it('groups identical task IDs across sessions, totals usage and filters terminals', async () => {
  const row = { id: 't1', session_id: 'beta', label: 'build', pid: 10, is_tty: false, cpu_percent: 5, rss_bytes: 1048576 };
  const read = setup().mockResolvedValue([
    row,
    { ...row, session_id: 'alpha', label: 'repl', pid: 11, is_tty: true, cpu_percent: 0.2 },
    { ...row, session_id: 'alpha', label: 'server', id: 't2', pid: 12, cpu_percent: 1.8 },
  ]);
  fireEvent.click(screen.getByRole('button', { name: 'Resources' }));
  const panel = within(screen.getByRole('dialog', { name: 'Resources' }));
  expect(await panel.findByText('3 MB')).toBeTruthy();
  expect(panel.getByText('CPU 7%')).toBeTruthy();
  const alpha = panel.getByRole('button', { name: /alpha/ });
  expect(within(alpha).getByText('2 MB')).toBeTruthy();
  expect(panel.getByText('<1%')).toBeTruthy();
  fireEvent.click(alpha);
  expect(panel.queryByText('server')).toBeNull();
  fireEvent.click(alpha);
  fireEvent.click(panel.getByRole('button', { name: /PTYs 1/ }));
  expect(panel.queryByText('beta')).toBeNull();
  expect(panel.queryByText('server')).toBeNull();
  expect(panel.getByText('repl')).toBeTruthy();
  expect(read).toHaveBeenCalledTimes(1);
  cleanup();
  expect(read.mock.calls[0][0].aborted).toBe(true);
});

it('distinguishes a failed read from an empty gateway and allows a retry', async () => {
  setup().mockRejectedValueOnce(new Error()).mockResolvedValue([]);
  fireEvent.click(screen.getByRole('button', { name: 'Resources' }));
  expect(await screen.findByRole('alert')).toBeTruthy();
  fireEvent.click(screen.getByRole('button', { name: 'Refresh resources' }));
  expect(await screen.findByText('No running processes.')).toBeTruthy();
});
