// @vitest-environment jsdom
// Regression, TestFlight feedback (build 2823, 2026-07-31): "Screen keeps
// blinking when cannot connect to gateway, no way to manage connections".
// A gateway that answered nothing left the shell flickering on a session list
// that never arrived, with no screen to pair or repair a machine from.
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { describe, expect, it } from 'vitest';

import { renderApp } from './app-harness';
import { GatewayClient } from './lib/gateway';
import { PIN, READER, ROLE } from './lib/identity-transport';
import { reply } from './test-gateway';

it('offers the serving gateway token field immediately on first refusal', async () => {
  const view = renderApp({ machines: [{ url: location.origin, requireFirstToken: true }] });
  try {
    const note = await screen.findByText('No bearer token is saved for this machine.');
    expect(note).toHaveClass('type-caption', 'italic', 'mt-(--layout-md)');
    expect(screen.getByRole('button', { name: 'Connect' })).toAppearBefore(note);
    expect(note).toAppearBefore(screen.getByRole('button', { name: 'Scan QR Code' }));
    expect(screen.getByText(/paste a pairing link in the address field/)).toHaveTextContent(/field\.\s*\*/);
    expect(screen.getByLabelText('Bearer token')).toHaveAccessibleDescription('No bearer token is saved for this machine.');
    expect(screen.getByLabelText('Pairing link or machine address')).toHaveValue(location.origin);
    expect(screen.getByLabelText('Bearer token')).toHaveValue('');
  } finally {
    view.unmount();
    view.restore();
  }
});

it('does not open owner token pairing when a saved member is refused during startup', async () => {
  localStorage.setItem(PIN, 'a'.repeat(64));
  localStorage.setItem(READER, 'b'.repeat(64));
  localStorage.setItem(ROLE, 'member');
  const view = renderApp({ machines: [{ url: location.origin, requireFirstToken: true }] });
  const fetchGateway = globalThis.fetch;
  globalThis.fetch = (input, init) =>
    // The local identity signer is not ready yet.
    typeof input === 'string' && input.startsWith('/') ? Promise.resolve(reply(503)) : fetchGateway(input, init);
  try {
    await waitFor(() => expect(view.requests).toContainEqual(expect.objectContaining({ route: 'listSessions' })));
    await act(async () => {
      await expect(new GatewayClient(view.conns[0]!).capabilities(undefined, { force: true }))
        .rejects.toMatchObject({ status: 401 });
    });
    expect(screen.queryByRole('dialog', { name: 'Settings' })).toBeNull();
    expect(screen.queryByLabelText('Bearer token')).toBeNull();
  } finally {
    view.unmount();
    view.restore();
  }
});

it('opens the verified person invitation from the unpaired app', async () => {
  const view = renderApp({
    initiallyPaired: false,
    onInvite: async () => ({
      mode: 'person', inviter: 'Alice', machine: 'Studio', expiresAt: Date.now() + 30000,
      dismiss() {}, pendingQr: () => null, join: async () => false,
    }),
  });
  try {
    const field = await screen.findByLabelText('Pairing link or machine address');
    fireEvent.change(field, { target: { value: 'vis://invite/person/' + 'a'.repeat(64) + '#' + 'b'.repeat(64) } });
    fireEvent.click(screen.getByRole('button', { name: 'Review invitation' }));
    expect(await screen.findByText('Alice')).toBeVisible();
    expect(screen.getByRole('button', { name: 'Join' })).toBeDisabled();
    expect(screen.queryByLabelText('Bearer token')).toBeNull();
  } finally {
    view.unmount();
    view.restore();
  }
});

const DEAD = 'http://192.168.0.241:7890';

describe('the app against a gateway that answers nothing', () => {
  it('opens machine settings for an unreachable gateway', async () => {
    const view = renderApp({
      machines: [{ label: 'tower', url: DEAD }],
      unreachable: [DEAD],
    });
    try {
      await waitFor(() => expect(screen.getByRole('dialog', { name: 'Settings' })).toBeVisible());
      expect(screen.getByRole('button', { name: 'Add machine' })).toBeInTheDocument();
      expect(screen.getAllByText('tower').length).toBeGreaterThan(0);
    } finally {
      view.unmount();
      view.restore();
    }
  });
});

it('opens sessions for a saved machine even when the previous URL was #/connect', async () => {
  window.history.replaceState(null, '', '#/connect');
  const view = renderApp({ machines: [{ label: 'tower' }] });
  try {
    expect(await screen.findByRole('button', { name: 'New project on tower' })).toBeVisible();
    await waitFor(() => expect(window.location.hash).toBe('#/'));
    expect(screen.queryByRole('dialog')).toBeNull();
  } finally {
    view.unmount();
    view.restore();
    window.history.replaceState(null, '', '#/');
  }
});

it('offers pairing inside Settings on a fresh install', async () => {
  const view = renderApp({ machines: [{ label: 'tower' }], initiallyPaired: false });
  try {
    expect(await screen.findByRole('dialog', { name: 'Settings' })).toBeVisible();
    expect(screen.getByRole('textbox', { name: 'Pairing link or machine address' })).toBeVisible();
    expect(screen.queryByRole('button', { name: 'Close Settings' })).toBeNull();
  } finally {
    view.unmount();
    view.restore();
  }
});
