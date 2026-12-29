// @vitest-environment jsdom
// Regression, user report (a screenshot over the settings dialog): the machines
// band's ＋ opened `Add machine` as its own modal ON TOP of Settings — a dialog
// inside a dialog, with two close marks, two Escape targets and the fleet greyed
// out behind the form that joins it. Pairing uses the settings content pane.
import { cleanup, screen } from '@testing-library/react';
import { renderOpenBands } from '../test-settings';
import userEvent from '@testing-library/user-event';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { mockGateway, reply } from '../test-gateway';
import { SettingsDialog } from './SettingsScreen';
import type { GatewayConn } from '../lib/types';

const MACHINE: GatewayConn = { url: 'http://10.0.0.5:7890', token: 't', label: 'tower' };

let gateway: ReturnType<typeof mockGateway>;

/** A machine that answers each read with an empty body, so the bands can paint. */
beforeEach(() => {
  gateway = mockGateway({ health: {}, capabilities: {}, settings: {} });
});

afterEach(() => {
  cleanup();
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

  it('opens the token form from Application without expanding the machine', async () => {
    gateway.answer({ settings: reply(401, { error: { type: 'unauthorized', message: 'Token refused' } }) });
    renderOpenBands(<SettingsDialog gateways={[MACHINE]} machineUrl={MACHINE.url} onAddMachine={async () => {}} />);
    await screen.findByText('Connect to tower');
    await userEvent.click(screen.getByRole('button', { name: 'Application' }));
    expect(field()).toBeNull();
    const machine = screen.getByRole('button', { name: 'tower' });
    expect(machine).not.toHaveAttribute('aria-expanded');
    await userEvent.click(machine);
    expect(await screen.findByLabelText('Bearer token')).toBeVisible();
    expect(machine).toHaveAttribute('aria-current', 'page');
    const application = screen.getByRole('button', { name: 'Application' });
    expect(application).not.toHaveAttribute('aria-current');
    for (const item of [machine, application]) {
      expect(item).toHaveClass('aria-[current=page]:emphasis-strong');
      expect(item.className).not.toMatch(/(?:current=page\]|hover):bg-/);
    }
    expect(screen.queryByText('Loading settings…')).toBeNull();
    expect(screen.getByRole('button', { name: 'Retry connection to tower' })).toBeVisible();
  });

  it('accepts a replacement token or pairing link at the rejected machine', async () => {
    gateway.answer({ settings: reply(401, { error: { type: 'unauthorized', message: 'Token refused' } }) });
    renderOpenBands(<SettingsDialog gateways={[MACHINE]} machineUrl={MACHINE.url} onAddMachine={async () => {}} />);
    await screen.findByText('This machine rejected the saved bearer token.');
    expect(screen.getByText('Connect to tower')).toBeVisible();
    expect(screen.queryByRole('button', { name: 'Retry' })).toBeNull();
    expect(field()).toHaveValue(MACHINE.url);
    const token = screen.getByLabelText('Bearer token');
    expect(token).toHaveValue('');
    for (const input of [field()!, token]) {
      expect(input.closest('[data-slot="input-wrapper"]')).toHaveClass('flex');
      expect(input.parentElement?.querySelector('button')?.parentElement).not.toHaveClass('absolute');
    }
    await userEvent.type(token, 'new-token');
    await userEvent.clear(field()!);
    await userEvent.type(field()!, 'http://10.0.0.6:7890');
    expect(screen.getByLabelText('Bearer token')).toHaveValue('');
    await userEvent.clear(field()!);
    await userEvent.type(field()!, 'vis://gateway?url=http%3A%2F%2F10.0.0.5%3A7890&token=other');
    expect(screen.queryByLabelText('Bearer token')).toBeNull();
    gateway.answer({ settings: {} });
    await userEvent.click(screen.getByRole('button', { name: 'Connect' }));
    expect(await screen.findByText(/Connected to/)).toBeVisible();
  });

  it('returns to the previous settings page when adding is cancelled', async () => {
    open();
    const application = screen.getByRole('button', { name: 'Application' });
    await userEvent.click(application);
    await userEvent.click(screen.getByRole('button', { name: 'Add machine' }));
    expect(screen.getByRole('main', { name: 'Add machine' })).toContainElement(field());
    expect(application).not.toHaveAttribute('aria-current');
    expect(screen.getByRole('button', { name: 'Cancel adding a machine' })).toHaveClass('text-cancel');
    await userEvent.click(screen.getByRole('button', { name: 'Cancel adding a machine' }));
    expect(screen.getByRole('main', { name: 'Application' })).toBeVisible();
  });

  it('gives Escape to the form first and to Settings after it', async () => {
    const onClose = vi.fn();
    open(onClose);
    await userEvent.click(screen.getByRole('button', { name: 'Add machine' }));

    expect(field()).toBeVisible();
    expect(screen.getByRole('heading', { name: 'Connect to a machine' })).toBeVisible();
    expect(screen.getByRole('navigation')).not.toContainElement(field());
    expect(screen.getByRole('main', { name: 'Add machine' })).toContainElement(field());
    expect(screen.queryByRole('main', { name: 'Machines' })).toBeNull();
    await userEvent.keyboard('{Escape}');
    expect(field()).toBeNull();
    expect(onClose).not.toHaveBeenCalled();

    await userEvent.keyboard('{Escape}');
    expect(onClose).toHaveBeenCalledTimes(1);
  });
});
