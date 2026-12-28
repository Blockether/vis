// @vitest-environment jsdom
import { act, fireEvent, render, screen } from '@testing-library/react';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import { mockGateway, reply } from '../test-gateway';
import { AddMachine } from './Machines';

// Regression: refreshing an open session showed only "missing or invalid bearer
// token". A gateway that binds a non-loopback host demands the token, but it
// answers `/healthz` without one. Pairing probed `/healthz` alone, so a bare
// address, or a wrong token, was saved as "Connected". After that, every request
// of the saved machine was refused.

const URL_ONLY = 'http://10.0.0.5:7890';

beforeEach(() => {
  mockGateway({
    health: { status: 'ok' },
    capabilities: ({ headers }) =>
      headers.get('authorization') === 'Bearer right-token'
        ? { version: 1, addresses: [URL_ONLY] }
        : reply(401, { error: { type: 'unauthorized', message: 'missing or invalid bearer token' } }),
  });
});

async function pair(payload: string, onAdd = vi.fn(async () => {})) {
  render(<AddMachine onAdd={onAdd} />);
  fireEvent.change(screen.getByRole('textbox', { name: 'Pairing link or machine address' }), { target: { value: payload } });
  await act(async () => {
    fireEvent.click(screen.getByRole('button', { name: /^Connect$/ }));
  });
  return onAdd;
}

describe('pairing a gateway that demands its token', () => {
  it('refuses a bare address instead of saving a machine without a token', async () => {
    const onAdd = await pair(URL_ONLY);
    await vi.waitFor(() => expect(screen.getByRole('status')).toHaveTextContent('requires a bearer token'));
    expect(onAdd).not.toHaveBeenCalled();
  });

  it('reports a rejected token only when one was sent', async () => {
    const onAdd = await pair(`vis://gateway?url=${encodeURIComponent(URL_ONLY)}&token=wrong-token`);
    await vi.waitFor(() => expect(screen.getByRole('status').textContent).toMatch(/rejected the token/));
    expect(onAdd).not.toHaveBeenCalled();
  });

  it('saves the machine when the token is accepted', async () => {
    const onAdd = await pair(`vis://gateway?url=${encodeURIComponent(URL_ONLY)}&token=right-token`);
    await vi.waitFor(() => expect(onAdd).toHaveBeenCalledTimes(1));
    expect(onAdd).toHaveBeenCalledWith(expect.objectContaining({ url: URL_ONLY, token: 'right-token' }));
  });
});
