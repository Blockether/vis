// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import userEvent from '@testing-library/user-event';
import { pointing } from '../test-pointer';
import { AddMachine } from './Machines';
import type { GatewayConn } from '../lib/types';

// Regression, user report (paraphrased: pairing was two cards, "Pairing link" and
// "URL + token", each with its own button, stretched across the desktop, and neither
// said what to run on the other machine): one handshake was asked for through two
// forms, and the reader had to work out which was theirs before knowing that the
// only difference was a token. Now ONE field takes whatever the terminal printed —
// the `vis://` link or a bare address — and the token is asked for only when the
// address does not carry one. The page itself is the instructions.

const LINK = 'vis://gateway?url=http%3A%2F%2F192.168.1.24%3A7890&token=secret-token';

/** Every address answers at once; only the payload is under test here. */
beforeEach(() => {
  pointing('fine');
  vi.stubGlobal(
    'fetch',
    vi.fn(() => Promise.resolve(new Response(JSON.stringify({ status: 'ok' }), { status: 200 }))),
  );
});

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
});

const field = () => screen.getByRole('textbox', { name: 'Pairing link or machine address' });
const tokenField = () => screen.queryByLabelText('Bearer token');

function type(value: string) {
  fireEvent.change(field(), { target: { value } });
}

async function pair() {
  await act(async () => {
    fireEvent.click(screen.getByRole('button', { name: /^Connect$/ }));
  });
}

describe('one field takes whatever the terminal printed', () => {
  it('pairs from a pasted link without asking for a token', async () => {
    const onAdd = vi.fn(async (_conn: GatewayConn) => {});
    render(<AddMachine onAdd={onAdd} />);
    type(LINK);
    expect(tokenField()).toBeNull();
    await pair();
    expect(onAdd).toHaveBeenCalledTimes(1);
    expect(onAdd.mock.calls[0][0]).toMatchObject({
      url: 'http://192.168.1.24:7890',
      token: 'secret-token',
    });
  });

  it('shows the token before typing and accepts it with a bare address', async () => {
    const onAdd = vi.fn(async (_conn: GatewayConn) => {});
    render(<AddMachine onAdd={onAdd} />);
    expect(tokenField()).toBeVisible();
    type('10.0.0.5:7890');
    const token = tokenField();
    expect(token).toBeVisible();
    expect(token).toHaveAttribute('type', 'password');
    fireEvent.change(token!, { target: { value: 'tok' } });
    await pair();
    expect(onAdd.mock.calls[0][0]).toMatchObject({ url: 'http://10.0.0.5:7890', token: 'tok' });
  });

  it('keeps a token entered before typing the address', async () => {
    render(<AddMachine onAdd={vi.fn()} />);
    fireEvent.change(tokenField()!, { target: { value: 'manual' } });
    await userEvent.type(field(), 'localhost:7890');
    expect(tokenField()).toHaveValue('manual');
  });

  it('restores a blank token field when a pairing link is cleared', () => {
    render(<AddMachine onAdd={vi.fn()} />);
    fireEvent.change(tokenField()!, { target: { value: 'manual' } });
    type(LINK);
    expect(tokenField()).toBeNull();
    type('');
    expect(tokenField()).toHaveValue('');
  });

  it('does not echo rejected pairing secrets in an error', async () => {
    const onAdd = vi.fn(async (_conn: GatewayConn) => {});
    render(<AddMachine onAdd={onAdd} />);
    type('not an address token=secret');
    await pair();
    expect(onAdd).not.toHaveBeenCalled();
    expect(document.body.textContent).not.toContain('secret');
    expect(document.body.textContent).toContain('Enter a valid pairing link or machine address.');
  });
});

const invite = 'vis://invite/person/' + 'a'.repeat(64) + '#' + 'b'.repeat(64);

it('checks a person invitation without probing, saving or pairing a gateway', async () => {
  const onAdd = vi.fn();
  const join = vi.fn();
  const onInvite = vi.fn(async () => ({
    mode: 'person' as const, inviter: 'Alice', machine: 'Studio', expiresAt: Date.now() + 30000,
    dismiss: vi.fn(), pendingQr: () => null, join,
  }));
  render(<AddMachine onAdd={onAdd} onInvite={onInvite} />);
  type(invite);
  expect(tokenField()).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Review invitation' }));
  await screen.findByText('Alice');
  expect(onInvite).toHaveBeenCalledWith(invite, expect.any(AbortSignal));
  expect(screen.getByRole('button', { name: 'Join' })).toBeDisabled();
  fireEvent.click(screen.getByRole('button', { name: 'Not now' }));
  expect(field()).toHaveValue('');
  expect(join).not.toHaveBeenCalled();
  expect(onAdd).not.toHaveBeenCalled();
  expect(fetch).not.toHaveBeenCalled();
});

it('drops a late verification when the connection form closes', async () => {
  const onAdd = vi.fn();
  const dismiss = vi.fn();
  let finish!: () => void;
  const wait = new Promise<void>(resolve => { finish = resolve; });
  const onInvite = vi.fn(async (_scan: string, _signal: AbortSignal) => {
    await wait;
    return {
      mode: 'person' as const, inviter: 'Alice', machine: 'Studio', expiresAt: Date.now() + 30000,
      dismiss, pendingQr: () => null, join: vi.fn(),
    };
  });
  const view = render(<AddMachine onAdd={onAdd} onInvite={onInvite} />);
  type(invite);
  field().focus();
  await userEvent.keyboard('{Enter}');
  view.unmount();
  expect(onInvite.mock.calls[0][1].aborted).toBe(true);
  await act(async () => finish());
  expect(dismiss).toHaveBeenCalledOnce();
  expect(onAdd).not.toHaveBeenCalled();
});

it('never treats an unverified invitation as a machine address', async () => {
  const onAdd = vi.fn();
  const onInvite = vi.fn(async () => null);
  render(<AddMachine onAdd={onAdd} onInvite={onInvite} />);
  type(invite);
  field().focus();
  await userEvent.keyboard('{Enter}');
  await screen.findByText(/Could not verify/);
  expect(onInvite).toHaveBeenCalledOnce();
  expect(onAdd).not.toHaveBeenCalled();
  expect(fetch).not.toHaveBeenCalled();
  expect(document.body.textContent).not.toContain(invite);
});

it('keeps pairing available while the terminal instructions are folded', () => {
  render(<AddMachine onAdd={vi.fn()} />);
  expect(field()).toBeVisible();
  const help = screen.getByRole('button', { name: 'How to get a pairing link' });
  expect(help).toHaveAttribute('aria-expanded', 'false');
  expect(screen.queryByRole('button', { name: 'Copy command' })).toBeNull();
  fireEvent.click(help);
  expect(screen.getAllByRole('button', { name: 'Copy command' })).toHaveLength(2);
  expect(field()).toBeVisible();
});

it.each(['fine', 'coarse'] as const)('shows Connect and QR with a %s pointer', (pointer) => {
  pointing(pointer);
  render(<AddMachine onAdd={vi.fn()} />);
  const connect = screen.getByRole('button', { name: 'Connect' });
  expect(connect).toHaveTextContent('Connect');
  expect(connect).toBeEnabled();
  expect(connect).toHaveAttribute('type', 'submit');
  expect(field()).toBeRequired();
  fireEvent.click(connect);
  expect(fetch).not.toHaveBeenCalled();
  const scan = screen.getByRole('button', { name: 'Scan QR Code' });
  expect(scan).toHaveTextContent('Scan QR Code');
  expect(scan.querySelector('svg')).not.toBeNull();
  expect(scan.closest('form')).toBeNull();
  expect(scan).toHaveClass('bg-accent');
  expect(scan).toHaveAccessibleDescription('Use your camera to scan the pairing code on another device.');
  const image = screen.getByRole('button', { name: 'Paste or Drop Image' });
  expect(image).toHaveClass('bg-accent');
  expect(image).toHaveAccessibleDescription('Vis checks your clipboard for a QR screenshot. You can also drop or choose an image.');
  expect(image.closest('form')).toBeNull();
  const separators = screen.getAllByText('or');
  expect(separators).toHaveLength(2);
  expect(connect).toAppearBefore(separators[0]);
  expect(separators[0]).toAppearBefore(scan);
  expect(scan).toAppearBefore(separators[1]);
  expect(separators[1]).toAppearBefore(image);
  const help = screen.getByRole('button', { name: 'How to get a pairing link' });
  expect(help.querySelector('svg')).not.toBeNull();
  expect(help.textContent).toBe('');
});

it('opens the image picker separately from the camera', async () => {
  render(<AddMachine onAdd={vi.fn()} />);
  fireEvent.click(screen.getByRole('button', { name: 'Paste or Drop Image' }));
  expect(await screen.findByRole('button', { name: 'Choose image' })).toBeVisible();
  expect(document.querySelector('video')).toBeNull();
  const cancel = screen.getByRole('button', { name: 'Cancel' });
  expect(cancel).toHaveClass('text-cancel');
  fireEvent.click(cancel);
  expect(field()).toBeVisible();
});

it('replaces the manual form while scanning and restores the address on cancel', async () => {
  render(<AddMachine onAdd={vi.fn()} />);
  type('localhost:7890');
  fireEvent.click(screen.getByRole('button', { name: 'Scan QR Code' }));
  expect(screen.queryByRole('button', { name: 'Connect' })).toBeNull();
  const cancel = await screen.findByRole('button', { name: 'Cancel' });
  expect(cancel).toHaveClass('text-cancel');
  fireEvent.click(cancel);
  expect(field()).toHaveValue('localhost:7890');
});

it.each(['paste', 'drop'])('accepts a QR image by %s directly on the connection form', async method => {
  vi.stubGlobal('createImageBitmap', vi.fn().mockRejectedValue(new Error('Invalid image')));
  render(<AddMachine onAdd={vi.fn()} />);
  expect(field()).toHaveFocus();
  const files = [new File(['broken'], 'bad.png', { type: 'image/png' })];
  if (method === 'paste') fireEvent.paste(field(), { clipboardData: { files } });
  else fireEvent.drop(field(), { dataTransfer: { files } });
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not read');
  expect(fetch).not.toHaveBeenCalled();
});

it('reads only the clipboard image immediately on click', async () => {
  const blob = new Blob(['image'], { type: 'image/png' });
  const getType = vi.fn().mockResolvedValue(blob);
  const read = vi.fn().mockResolvedValue([{ types: ['text/plain', 'image/png'], getType }]);
  vi.stubGlobal('navigator', { clipboard: { read } });
  const bitmap = vi.fn().mockRejectedValue(new Error('Invalid image'));
  vi.stubGlobal('createImageBitmap', bitmap);
  render(<AddMachine onAdd={vi.fn()} />);
  expect(read).not.toHaveBeenCalled();
  fireEvent.click(screen.getByRole('button', { name: 'Paste or Drop Image' }));
  expect(read).toHaveBeenCalledOnce();
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not read');
  expect(getType).toHaveBeenCalledWith('image/png');
  expect(bitmap).toHaveBeenCalledWith(blob);
});

it('allows manual input when clipboard access is denied', async () => {
  const read = vi.fn().mockRejectedValue(new Error('Denied'));
  vi.stubGlobal('navigator', { clipboard: { read } });
  render(<AddMachine onAdd={vi.fn()} />);
  fireEvent.click(screen.getByRole('button', { name: 'Paste or Drop Image' }));
  expect(await screen.findByRole('button', { name: 'Choose image' })).toBeEnabled();
  expect(read).toHaveBeenCalledOnce();
});
