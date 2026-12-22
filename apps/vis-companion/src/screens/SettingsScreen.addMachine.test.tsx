// @vitest-environment jsdom
// Regression, user report (a screenshot over the settings dialog): the machines
// band's ＋ opened `Add machine` as its own modal ON TOP of Settings — a dialog
// inside a dialog, with two close marks, two Escape targets and the fleet greyed
// out behind the form that joins it. Pairing is a band in the machines column.
import { cleanup, screen } from '@testing-library/react';
import { renderOpenBands } from '../test-settings';
import userEvent from '@testing-library/user-event';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { SettingsDialog } from './SettingsScreen';
import type { GatewayConn } from '../lib/types';

const MACHINE: GatewayConn = { url: 'http://10.0.0.5:7890', token: 't', label: 'tower' };

/** A machine that answers every read with an empty body, so the bands can paint. */
const quiet = () =>
  Promise.resolve(
    new Response(JSON.stringify({}), {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    }),
  );

let previousFetch: typeof fetch;

beforeEach(() => {
  previousFetch = globalThis.fetch;
  globalThis.fetch = vi.fn(quiet) as unknown as typeof fetch;
});

afterEach(() => {
  cleanup();
  globalThis.fetch = previousFetch;
  globalThis.localStorage?.clear();
  vi.restoreAllMocks();
});

const open = (onClose: () => void = () => {}) =>
  renderOpenBands(<SettingsDialog gateways={[MACHINE]} onAddMachine={async () => {}} onClose={onClose} />);

/** The one field every way of pairing ends in. */
const field = () => screen.queryByRole('textbox', { name: 'Pairing link or machine address' });

describe('adding a machine from the settings dialog', () => {
  it.each([[], [MACHINE]].map(gateways => ({ gateways })))('reviews an invitation with or without saved machines %#', async ({ gateways }) => {
    const onAddMachine = vi.fn();
    const onInvite = vi.fn(async () => ({
      mode: 'person' as const, inviter: 'Alice', machine: 'Studio', expiresAt: Date.now() + 30000,
      dismiss: vi.fn(), pendingQr: () => null, join: vi.fn(),
    }));
    renderOpenBands(<SettingsDialog gateways={gateways} startOnMachines onAddMachine={onAddMachine} onInvite={onInvite} />);
    if (gateways.length) await userEvent.click(screen.getByRole('button', { name: 'Add machine' }));
    const user = userEvent.setup();
    await user.click(field()!);
    await user.paste('vis://invite/person/' + 'a'.repeat(64) + '#' + 'b'.repeat(64));
    await user.click(screen.getByRole('button', { name: 'Review invitation' }));
    expect(await screen.findByText('Alice')).toBeVisible();
    await user.click(screen.getByRole('button', { name: 'Not now' }));
    expect(field()).toHaveValue('');
    expect(onAddMachine).not.toHaveBeenCalled();
    expect(onInvite).toHaveBeenCalledOnce();
  });

  it('accepts a replacement token or pairing link at the rejected machine', async () => {
    globalThis.fetch = vi.fn(async (input: RequestInfo | URL) => String(input).includes('/v1/settings')
      ? Response.json({ error: { type: 'unauthorized', message: 'Token refused' } }, { status: 401 })
      : quiet());
    renderOpenBands(<SettingsDialog gateways={[MACHINE]} machineUrl={MACHINE.url} onAddMachine={async () => {}} />);
    await screen.findByText('Token missing or invalid.');
    expect(field()).toHaveValue(MACHINE.url);
    const token = screen.getByLabelText('Bearer token');
    expect(token).toHaveValue('');
    await userEvent.type(token, 'new-token');
    await userEvent.clear(field()!);
    await userEvent.type(field()!, 'http://10.0.0.6:7890');
    expect(screen.getByLabelText('Bearer token')).toHaveValue('');
    await userEvent.clear(field()!);
    await userEvent.type(field()!, 'vis://gateway?url=http%3A%2F%2F10.0.0.5%3A7890&token=other');
    expect(screen.queryByLabelText('Bearer token')).toBeNull();
    globalThis.fetch = vi.fn(quiet);
    await userEvent.click(screen.getByRole('button', { name: 'Pair' }));
    expect(await screen.findByText(/Connected to/)).toBeVisible();
  });

  it('gives Escape to the form first and to Settings after it', async () => {
    const onClose = vi.fn();
    open(onClose);
    await userEvent.click(screen.getByRole('button', { name: 'Add machine' }));

    expect(field()).toBeVisible();
    expect(screen.getByRole('navigation')).toContainElement(field());
    expect(screen.queryByRole('main', { name: 'Machines' })).toBeNull();
    await userEvent.keyboard('{Escape}');
    expect(field()).toBeNull();
    expect(onClose).not.toHaveBeenCalled();

    await userEvent.keyboard('{Escape}');
    expect(onClose).toHaveBeenCalledTimes(1);
  });
});
