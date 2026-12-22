// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '../lib/gateway';
import type { RouterProvider } from '../lib/types';
import { UsageBar } from './UsageBar';

afterEach(() => { cleanup(); vi.useRealTimers(); vi.unstubAllGlobals(); });

function setup(supported = true, note?: string, compact = false) {
  const client = new GatewayClient({ url: 'http://usage.example.com' });
  const provider: RouterProvider = {
    id: 'openai-codex', label: 'Codex', is_managed: false, models: [],
    is_default: true, default_model: null, is_fallback: false, fallback_model: null,
    limits: { fetched_at: Math.floor(Date.now() / 60_000) * 60_000 - 300_000, dynamic: { note, limits: [80, 40].map((left, index) => ({
      window: { resets_at: Date.now() + (index ? 121 : 1) * 3_600_000 },
      presentation: {
        rank: index, label: index ? 'Weekly' : 'Session', value: `${left}% left`,
        summary_text: '', percent_left: left, is_exhausted: false,
      },
    })) } },
  };
  const router = vi.spyOn(client, 'router').mockResolvedValue([provider, {
    ...provider, id: 'anthropic', label: 'Anthropic',
    limits: { dynamic: { limits: [{ presentation: {
      rank: 0, label: 'Weekly', value: '99% left',
      summary_text: '', percent_left: 99, is_exhausted: false,
    } }] } },
  }, {
    ...provider, id: 'openrouter', label: 'OpenRouter',
    limits: { dynamic: { limits: [{ label: 'Credits', is_unlimited: true }] } },
  }]);
  const status = vi.spyOn(client, 'status').mockResolvedValue(supported ? { keep_awake: 'inactive' } : {});
  const setting = vi.spyOn(client, 'setting').mockResolvedValue({ id: 'keep_awake', type: 'enum', label: 'Keep computer awake', description: 'On prevents idle sleep while the gateway runs. Agent does so only during turns and automations. Off allows normal sleep. The screen can still turn off.', value: 'off' });
  const save = vi.spyOn(client, 'setSetting').mockImplementation(async (id, _, value) => {
    const row = { id, type: 'enum' as const, label: 'Keep computer awake', value };
    setting.mockResolvedValue(row);
    return row;
  });
  const manage = vi.fn();
  render(<UsageBar client={client} sessionId="test" onManage={manage} compact={compact} />);
  return { router, manage, status, save, provider };
}

it('keeps the bar free of alerts and dates the last known reading in the panel', async () => {
  setup(true, 'Showing the last known usage; the refresh failed.');
  await screen.findByText('40%');
  const usage = screen.getByRole('button', { name: 'Usage' });
  expect(usage.querySelector('svg')).toBeNull();
  fireEvent.click(usage);
  expect(screen.getByText(/5m ago/)).toBeTruthy();
  expect(screen.getAllByText('40%')).toHaveLength(2);
});

it('keeps a visible phone reading current after the panel closes', async () => {
  vi.useFakeTimers();
  const { router } = setup(true, undefined, true);
  const usage = screen.getByRole('button', { name: 'Usage' });
  expect(router).not.toHaveBeenCalled();
  fireEvent.click(usage);
  await act(async () => vi.advanceTimersByTimeAsync(1));
  fireEvent.keyDown(screen.getByRole('dialog'), { key: 'Escape' });
  expect(screen.getByText('40%')).toBeTruthy();
  router.mockResolvedValue([]);
  await act(async () => vi.advanceTimersByTimeAsync(179_999));
  expect(router).toHaveBeenCalledTimes(2);
  expect(usage.textContent).toBe('Usage');
});

it('refreshes a cached Claude reading on its original deadline after switching back', async () => {
  vi.useFakeTimers();
  const client = new GatewayClient({ url: 'http://usage-return.example.com' });
  vi.spyOn(client, 'status').mockResolvedValue({});
  const reading = (percent: number, note?: string) => new Response(JSON.stringify({ providers: [{
    id: 'anthropic-coding-plan', label: 'Claude',
    limits: { fetched_at: Date.now(), dynamic: {
      note, limits: [{ presentation: { percent_left: percent } }],
    } },
  }] }));
  const fetch = vi.fn()
    .mockResolvedValueOnce(reading(69, 'Showing the last known usage; the refresh failed.'))
    .mockResolvedValueOnce(reading(68));
  vi.stubGlobal('fetch', fetch);
  await client.router(undefined, { contextSessionId: 'return' });
  vi.advanceTimersByTime(120_000);
  render(<UsageBar client={client} sessionId="return" compact onManage={vi.fn()} />);
  await act(async () => vi.advanceTimersByTimeAsync(59_999));
  expect(fetch).toHaveBeenCalledTimes(1);
  expect(screen.getByText('69%')).toBeTruthy();
  await act(async () => vi.advanceTimersByTimeAsync(1));
  expect(fetch).toHaveBeenCalledTimes(2);
  expect(screen.getByText('68%')).toBeTruthy();
  fireEvent.click(screen.getByRole('button', { name: 'Usage' }));
  expect(screen.queryByText(/Last known/)).toBeNull();
});

it('catches up once on wake and starts the next three minutes there', async () => {
  vi.useFakeTimers();
  const { router } = setup();
  await act(async () => vi.advanceTimersByTimeAsync(1));
  window.dispatchEvent(new Event('pagehide'));
  await act(async () => vi.advanceTimersByTimeAsync(600_000));
  expect(router).toHaveBeenCalledTimes(1);
  window.dispatchEvent(new Event('pageshow'));
  window.dispatchEvent(new Event('online'));
  await act(async () => vi.advanceTimersByTimeAsync(250));
  expect(router).toHaveBeenCalledTimes(2);
  await act(async () => vi.advanceTimersByTimeAsync(179_999));
  expect(router).toHaveBeenCalledTimes(2);
  await act(async () => vi.advanceTimersByTimeAsync(1));
  expect(router).toHaveBeenCalledTimes(3);
});

it('only reports a failed provider inside the panel', async () => {
  vi.useFakeTimers();
  const { router, provider } = setup();
  await act(async () => vi.advanceTimersByTimeAsync(1));
  router.mockResolvedValue([{ ...provider, limits: { status: 'error' } }]);
  await act(async () => vi.advanceTimersByTimeAsync(180_000));
  const usage = screen.getByRole('button', { name: 'Usage' });
  expect(usage.querySelector('svg')).toBeNull();
  fireEvent.click(usage);
  expect(screen.getByText('Codex: usage unavailable')).toBeTruthy();
});

it('keeps the sleep control while a new screen mounts it', async () => {
  const { status } = setup();
  await screen.findByRole('button', { name: 'Keep computer awake' });
  cleanup();
  status.mockReturnValue(new Promise(() => {}));
  render(<UsageBar client={new GatewayClient({ url: 'http://usage.example.com' })} sessionId="other" onManage={vi.fn()} />);
  expect(screen.getByRole('button', { name: 'Keep computer awake' })).toBeTruthy();
});

it('omits the sleep control when the gateway has no sleep support', async () => {
  setup(false);
  await screen.findByText('40%');
  expect(screen.queryByLabelText('Keep computer awake')).toBeNull();
});

it('controls sleep from the footer and distinguishes mode from the system hold', async () => {
  const { status, save } = setup();
  const coffee = await screen.findByRole('button', { name: 'Keep computer awake' });
  fireEvent.click(coffee);
  expect(await screen.findByRole('button', { name: /Off Allow normal system sleep behavior/, pressed: true })).toBeTruthy();
  expect(coffee.title).toContain('Inactive');
  fireEvent.click(screen.getByText('Agent'));
  expect(save).toHaveBeenCalledWith('keep_awake', 'value', 'agent');
  expect(await screen.findByRole('button', { name: /Agent Stay awake/, pressed: true })).toBeTruthy();
  fireEvent.keyDown(screen.getByRole('dialog'), { key: 'Escape' });
  status.mockResolvedValue({ keep_awake: 'active' });
  fireEvent.click(coffee);
  // Reopening keeps the known mode while it reads again, so the menu never flashes Loading.
  expect(screen.queryByText('Loading…')).toBeNull();
  expect(screen.getByRole('button', { name: /Agent Stay awake/, pressed: true })).toBeTruthy();
  await waitFor(() => expect(coffee.title).toContain('Active.'));
  expect(await screen.findByRole('button', { name: /Agent Stay awake/, pressed: true })).toBeTruthy();
});

it('explains the sleep modes behind a help button', async () => {
  setup();
  fireEvent.click(await screen.findByRole('button', { name: 'Keep computer awake' }));
  const help = await screen.findByRole('button', { name: 'What is this?' });
  expect(screen.queryByText(/prevents idle sleep/)).toBeNull();
  fireEvent.click(help);
  expect(help.getAttribute('aria-expanded')).toBe('true');
  expect(screen.getByText(/The screen can still turn off/)).toBeTruthy();
  fireEvent.click(help);
  expect(screen.queryByText(/prevents idle sleep/)).toBeNull();
});

it('shows one compact row per provider with the reset for the lowest limit', async () => {
  const { manage } = setup();
  const left = await screen.findByText('40%');
  expect(screen.queryByText('Used')).toBeNull();
  expect(screen.queryByLabelText('Refresh usage')).toBeNull();
  expect(screen.getByTitle('Codex: 40% left')).toBeTruthy();
  fireEvent.click(left);
  const panel = within(screen.getByRole('dialog', { name: 'Usage' }));
  expect(panel.getByText('40%').classList.contains('text-right')).toBe(false);
  expect(panel.queryByLabelText('Refresh usage')).toBeNull();
  expect(panel.getByText('40%').nextElementSibling).toBe(panel.getByText('5d 1h'));
  expect(panel.getByText('5d 1h').classList.contains('justify-between')).toBe(false);
  expect(panel.getByText('5d 1h').querySelector('svg')).toBeTruthy();
  expect(panel.getByText('99%').nextElementSibling?.childNodes.length).toBe(0);
  expect(panel.queryByRole('tablist')).toBeNull();
  expect(panel.queryByText('Usage')).toBeNull();
  expect(panel.queryByText('Credits')).toBeNull();
  expect(panel.getByRole('button', { name: 'OpenRouter (unlimited)' })).toBeTruthy();
  fireEvent.click(panel.getByText('Codex'));
  expect(manage).toHaveBeenCalledWith('openai-codex');
  expect(screen.queryByRole('dialog')).toBeNull();
});

it('keeps the previous percentage when the router fails', async () => {
  vi.useFakeTimers();
  const { router } = setup();
  await act(async () => vi.advanceTimersByTimeAsync(1));
  router.mockRejectedValueOnce(new Error('Offline'));
  await act(async () => vi.advanceTimersByTimeAsync(180_000));
  expect(screen.getByText('40%')).toBeTruthy();
  expect(screen.getByRole('button', { name: 'Usage' }).querySelector('svg')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Usage' }));
  expect(screen.getByText('Offline')).toBeTruthy();
  expect(screen.getAllByText('40%')).toHaveLength(2);
});

it('refreshes in session context and keeps account management available without limits', async () => {
  vi.useFakeTimers();
  const { router, manage } = setup();
  await act(async () => vi.advanceTimersByTimeAsync(179_999));
  expect(router).toHaveBeenCalledTimes(1);
  router.mockResolvedValue([]);
  await act(async () => vi.advanceTimersByTimeAsync(1));
  expect(screen.getByText('—')).toBeTruthy();
  expect(router).toHaveBeenCalledWith(expect.any(AbortSignal), { force: true, contextSessionId: 'test' });
  fireEvent.click(screen.getByRole('button', { name: 'Usage' }));
  expect(screen.getByText('No usage limits reported.')).toBeTruthy();
  fireEvent.click(screen.getByText('Manage Accounts…'));
  expect(manage).toHaveBeenCalledWith(undefined);
});

it('paints the OpenAI mark in the current ink without a shadow', async () => {
  setup();
  const logo = (await screen.findByText('40%')).firstElementChild as HTMLElement;
  expect(logo.style.maskImage).toMatch(/openai/i);
  expect(logo.style.filter).toBe('');
});

it('keeps statistics as an icon at the right edge', async () => {
  setup();
  await screen.findByRole('button', { name: 'Keep computer awake' });
  const button = screen.getByRole('button', { name: 'Session statistics' });
  expect(button).toHaveClass('icon-control');
  expect(button.textContent).toBe('');
  expect(button.closest('footer')?.lastElementChild).toBe(button);
});

it('shows the first subscription as soon as another client finishes sign-in', async () => {
  const conn = { url: 'http://first-login.example.com' };
  const client = new GatewayClient(conn);
  vi.spyOn(client, 'status').mockResolvedValue({});
  const router = vi.spyOn(client, 'router').mockResolvedValueOnce([]).mockResolvedValue([{
    id: 'anthropic', label: 'Claude', models: [], is_managed: false,
    is_default: true, default_model: null, is_fallback: false, fallback_model: null,
    limits: { dynamic: { limits: [{ presentation: {
      rank: 0, label: 'Weekly', value: '81% left',
      summary_text: '', percent_left: 81, is_exhausted: false,
    } }] } },
  }]);
  render(<UsageBar client={client} onManage={vi.fn()} />);
  await screen.findByText('—');
  vi.stubGlobal('fetch', vi.fn(async () => Response.json({ status: 'ok' })));
  await act(async () => {
    await new GatewayClient(conn).pollProviderAuth('anthropic', 'flow');
  });
  expect(router).toHaveBeenCalledTimes(2);
  expect(screen.getByText('81%')).toBeTruthy();
});
