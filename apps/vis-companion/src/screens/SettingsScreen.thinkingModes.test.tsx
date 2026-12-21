// @vitest-environment jsdom
// Simplified thinking modes decide how the reasoning chip works, so the switch sits
// in the Application column with the other ways that this app shows a session.
import { cleanup, render, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { GatewayClient } from '../lib/gateway';
import type { GatewayConn, Toggle } from '../lib/types';
import { SettingsDialog } from './SettingsScreen';

const MACHINE: GatewayConn = {
  url: 'http://10.0.0.5:7890',
  token: 't',
  label: 'tower',
};

const thinkingModes = (enabled: boolean): Toggle => ({
  id: 'simplified_thinking_modes',
  label: 'Simplified thinking modes',
  type: 'boolean',
  description: 'Step through quick, balanced and deep.',
  enabled,
});

let previousFetch: typeof fetch;

beforeEach(() => {
  previousFetch = globalThis.fetch;
  globalThis.fetch = vi.fn(() =>
    Promise.resolve(
      new Response('{}', {
        status: 200,
        headers: { 'Content-Type': 'application/json' },
      }),
    ),
  ) as unknown as typeof fetch;
});

afterEach(() => {
  cleanup();
  globalThis.fetch = previousFetch;
  globalThis.localStorage?.clear();
  vi.restoreAllMocks();
});

async function openApplication() {
  render(
    <SettingsDialog
      gateways={[MACHINE]}
      primaryUrl={MACHINE.url}
      onAddMachine={async () => {}}
      onClose={() => {}}
    />,
  );
  await userEvent.click(within(screen.getByRole('group', { name: 'Application' })).getByRole('button', { name: 'General' }));
}

describe('simplified thinking modes in the Application column', () => {
  it('keeps thinking modes outside the expanded appearance group', async () => {
    vi.spyOn(GatewayClient.prototype, 'setting').mockResolvedValue(thinkingModes(false));
    await openApplication();
    await userEvent.click(screen.getByRole('button', { name: 'Appearance' }));
    const group = screen.getByRole('combobox', { name: 'Fonts' }).closest('.settings-expanded');
    expect(group).toBeInTheDocument();
    expect(group).not.toContainElement(screen.getByText('Simplified thinking modes'));
  });

  it('reserves the row before the first read without guessing the switch state', async () => {
    vi.spyOn(GatewayClient.prototype, 'setting').mockReturnValue(new Promise(() => {}));
    await openApplication();
    expect(screen.getByText('Simplified thinking modes')).toBeVisible();
    expect(screen.queryByText(/Offer quick, balanced and deep/)).toBeNull();
    const info = screen.getByRole('button', { name: 'About Simplified thinking modes' });
    await userEvent.click(info);
    expect(screen.getByRole('note', { name: 'About Simplified thinking modes' })).toHaveClass('border', 'border-edge-strong', 'text-white');
    expect(screen.getByText(/Offer quick, balanced and deep/)).toBeVisible();
    expect(screen.getByText(/Offer quick, balanced and deep/)).toHaveClass('text-inherit');
    await userEvent.keyboard('{Escape}');
    expect(screen.queryByText(/Offer quick, balanced and deep/)).toBeNull();
    expect(screen.queryByRole('switch', { name: /Simplified thinking modes/ })).toBeNull();
  });

  it('keeps the saved switch active on reopen while the next read is pending', async () => {
    const client = new GatewayClient(MACHINE);
    vi.spyOn(globalThis, 'fetch').mockResolvedValueOnce(Response.json(thinkingModes(false)));
    await client.setSetting('simplified_thinking_modes', 'value', false);
    const read = vi.spyOn(GatewayClient.prototype, 'setting').mockReturnValue(new Promise(() => {}));
    const write = vi.spyOn(GatewayClient.prototype, 'setSetting').mockResolvedValue(thinkingModes(true));
    await openApplication();
    const control = screen.getByRole('switch', { name: 'Simplified thinking modes: off' });
    expect(control).toBeEnabled();
    await userEvent.click(control);
    expect(write).toHaveBeenCalledWith('simplified_thinking_modes', 'value', true);
    expect(read.mock.calls[0][1]?.aborted).toBe(true);
    expect(control).toBeChecked();
  });

  it("shows the primary machine's value and flips it with one tap", async () => {
    const read = vi
      .spyOn(GatewayClient.prototype, 'setting')
      .mockResolvedValue(thinkingModes(true));
    const write = vi
      .spyOn(GatewayClient.prototype, 'setSetting')
      .mockResolvedValue(thinkingModes(false));

    await openApplication();

    const on = await screen.findByRole('switch', {
      name: 'Simplified thinking modes: on',
    });
    expect(read).toHaveBeenCalledWith('simplified_thinking_modes', expect.any(AbortSignal));
    await userEvent.click(screen.getByRole('button', { name: 'About Simplified thinking modes' }));
    expect(screen.getByText('Step through quick, balanced and deep.')).toBeVisible();

    await userEvent.click(on);

    expect(write).toHaveBeenCalledWith('simplified_thinking_modes', 'value', false);
    expect(
      await screen.findByRole('switch', {
        name: 'Simplified thinking modes: off',
      }),
    ).toBeVisible();
  });

  it('hides the switch when the machine cannot answer', async () => {
    const read = vi
      .spyOn(GatewayClient.prototype, 'setting')
      .mockRejectedValue(new Error('offline'));

    await openApplication();

    await waitFor(() => expect(read).toHaveBeenCalled());
    expect(screen.getByRole('searchbox', { name: 'Search settings' })).toBeVisible();
    expect(screen.queryByRole('switch', { name: /Simplified thinking modes/ })).toBeNull();
  });
});
