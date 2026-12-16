// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '../lib/gateway';
import type { RouterProvider } from '../lib/types';
import { UsageBar } from './UsageBar';

afterEach(cleanup);

function setup() {
  const client = new GatewayClient({ url: 'http://usage.example.com' });
  const provider: RouterProvider = {
    id: 'codex', label: 'Codex', is_managed: false, models: [],
    is_default: true, default_model: null, is_fallback: false, fallback_model: null,
    limits: { dynamic: { limits: [80, 40].map((left, index) => ({
      window: { resets_at_ms: Date.now() + (index ? 121 : 1) * 3_600_000 },
      presentation: {
        rank: index, label: index ? 'Weekly' : 'Session', value: `${left}% left`,
        summary_text: '', percent_left: left, is_exhausted: false,
      },
    })) } },
  };
  const router = vi.spyOn(client, 'router').mockResolvedValue([provider]);
  const manage = vi.fn();
  render(<UsageBar client={client} sessionId="test" onManage={manage} />);
  return { router, manage };
}

it('pairs the most used window with its reset, then shows every limit in detail', async () => {
  const { manage } = setup();
  fireEvent.click(await screen.findByText('60%'));
  const panel = within(screen.getByRole('dialog', { name: 'Usage' }));
  expect(panel.getByText('5d 1h')).toBeTruthy();
  fireEvent.click(panel.getByRole('tab', { name: 'Detailed' }));
  expect(panel.getAllByRole('meter')).toHaveLength(2);
  fireEvent.click(panel.getByText('Codex'));
  expect(manage).toHaveBeenCalledWith('codex');
  expect(screen.queryByRole('dialog')).toBeNull();
});

it('refreshes in session context and keeps account management available without limits', async () => {
  const { router, manage } = setup();
  await screen.findByText('60%');
  router.mockResolvedValue([]);
  fireEvent.click(screen.getByRole('button', { name: 'Refresh usage' }));
  await screen.findByText('—');
  expect(router).toHaveBeenCalledWith(undefined, { force: true, contextSessionId: 'test' });
  fireEvent.click(screen.getByRole('button', { name: 'Usage' }));
  expect(screen.getByText('No usage limits reported.')).toBeTruthy();
  fireEvent.click(screen.getByText('Manage Accounts…'));
  expect(manage).toHaveBeenCalledWith(undefined);
});
