// @vitest-environment jsdom
import '@testing-library/jest-dom/vitest';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';

const client = vi.hoisted(() => ({
  addDevice: vi.fn(),
  claimGateway: vi.fn(), joinGateway: vi.fn(), pinnedGateway: vi.fn(), saveRole: vi.fn(), signIn: vi.fn(),
  Refused: class Refused extends Error {},
}));
vi.mock('@/lib/identity-client', () => client);
const openPeopleSettings = vi.hoisted(() => vi.fn(async (_signal: AbortSignal) => {}));
vi.mock('@/lib/identity-attach', () => ({ openPeopleSettings }));
vi.mock('@/scenes/MemberHome/MemberHome', () => ({ MemberHome: ({ guest }: { guest: boolean }) => <p>{guest ? 'Guest' : 'Member'} page</p> }));
import { IdentityHome } from './IdentityHome';

const signer = vi.fn(async () => ({}) as WebAssembly.Module);
const call = vi.fn(async (operation: string, _body: object): Promise<unknown> =>
  operation === 'people' ? { people: [] } : {});
const show = () => render(<IdentityHome signer={signer} />);
const link = `vis://owner/${'ab'.repeat(32)}#${'cd'.repeat(32)}`;

beforeEach(() => {
  client.pinnedGateway.mockReturnValue(new Uint8Array(32));
  client.signIn.mockResolvedValue(call);
});
afterEach(() => { cleanup(); vi.resetAllMocks(); call.mockImplementation(async operation => operation === 'people' ? { people: [] } : {}); });

it('hands off to People Settings only when the gateway lists people', async () => {
  show();
  expect(await screen.findByText('Opening People settings…')).toBeVisible();
  // The call starts in an effect, and a busy machine can run that effect after the text shows.
  await waitFor(() => expect(openPeopleSettings).toHaveBeenCalledOnce());
  expect(screen.queryByText('Member page')).toBeNull();
  expect(client.saveRole.mock.calls).toEqual([['owner']]);
});

it('opens the member page after a refusal with a live login', async () => {
  call.mockImplementation(async operation => {
    if (operation === 'people') throw new client.Refused();
    return { role: 'Member' };
  });
  show();
  expect(await screen.findByText('Member page')).toBeVisible();
  expect(call).toHaveBeenCalledWith('session', {});
  expect(client.saveRole.mock.calls).toEqual([['member']]);
});

it('opens the guest workspace only for a live guest', async () => {
  call.mockImplementation(async operation => {
    if (operation === 'people') throw new client.Refused();
    return { role: 'Guest' };
  });
  show();
  expect(await screen.findByText('Guest page')).toBeVisible();
});

it('does not infer membership from a missing role', async () => {
  call.mockImplementation(async operation => {
    if (operation === 'people') throw new client.Refused();
    return {};
  });
  show();
  expect(await screen.findByRole('button', { name: 'Try again' })).toBeVisible();
  expect(client.saveRole).not.toHaveBeenCalled();
});

it.each([
  ['a lost connection', () => new TypeError('offline')],
  ['a dead login', () => new client.Refused()],
])('opens no page after %s and signs in again on request', async (_name, error) => {
  call.mockImplementation(async () => { throw error(); });
  show();
  const retry = await screen.findByRole('button', { name: 'Try again' });
  expect(screen.queryByText('Member page')).toBeNull();
  call.mockImplementation(async () => ({ people: [] }));
  fireEvent.click(retry);
  await waitFor(() => expect(client.signIn.mock.calls.at(-1)?.[3]).toBe('interactive'));
  expect(await screen.findByText('Opening People settings…')).toBeVisible();
});

it('claims with a pasted link and clears it from the page', async () => {
  client.pinnedGateway.mockReturnValueOnce(null);
  show();
  const field = await screen.findByLabelText('Owner link or invitation');
  expect(field).toHaveAttribute('type', 'password');
  expect(client.signIn).not.toHaveBeenCalled();
  fireEvent.change(field, { target: { value: ` ${link} ` } });
  fireEvent.click(screen.getByRole('button', { name: 'Continue' }));
  expect(await screen.findByText('Opening People settings…')).toBeVisible();
  expect(client.claimGateway.mock.calls[0][1]).toBe(link);
  expect(client.joinGateway).not.toHaveBeenCalled();
});

it('keeps the cause of a failed link private', async () => {
  client.pinnedGateway.mockReturnValue(null);
  client.claimGateway.mockRejectedValue(new Error('/private/path'));
  show();
  const field = await screen.findByLabelText('Owner link or invitation');
  fireEvent.change(field, { target: { value: link } });
  fireEvent.click(screen.getByRole('button', { name: 'Continue' }));
  expect(await screen.findByText('Could not use this link. Ask for a new one.')).toBeVisible();
  expect(screen.queryByText(/private/)).toBeNull();
  expect(screen.getByLabelText('Owner link or invitation')).toHaveValue('');
});

it('follows an invitation from the address once, also for a browser that is signed in', async () => {
  client.joinGateway.mockResolvedValue(null);
  const invitation = `vis://invite/person/${'ab'.repeat(32)}#${'cd'.repeat(32)}`;
  render(<IdentityHome signer={signer} invite={invitation} />);
  expect(await screen.findByText('Could not use this link. Ask for a new one.')).toBeVisible();
  expect(client.joinGateway.mock.calls.map(args => args[1])).toEqual([invitation]);
  expect(client.signIn).not.toHaveBeenCalled();
});

it('claims with an owner link from the address only after Continue', async () => {
  client.pinnedGateway.mockReturnValueOnce(null);
  render(<IdentityHome signer={signer} invite={link} />);
  expect(await screen.findByLabelText('Owner link or invitation')).toHaveValue(link);
  expect(client.claimGateway).not.toHaveBeenCalled();
  fireEvent.click(screen.getByRole('button', { name: 'Continue' }));
  expect(await screen.findByText('Opening People settings…')).toBeVisible();
  expect(client.claimGateway.mock.calls.map(args => args[1])).toEqual([link]);
});

const deviceLink = `https://gateway.example/#/identity?device=${'ab'.repeat(32)}`;

it('adds this device only after a click and shows the number until the approval', async () => {
  client.pinnedGateway.mockReturnValue(null);
  let approve = () => {};
  const approved = () => new Promise<void>(resolve => { approve = resolve; });
  client.addDevice.mockImplementation(async () => {
    // The real client pins the gateway before it asks.
    client.pinnedGateway.mockReturnValue(new Uint8Array(32));
    return { number: '042137', endsAt: 0, approved };
  });
  render(<IdentityHome signer={signer} invite={deviceLink} />);
  const add = await screen.findByRole('button', { name: 'Add this device' });
  expect(screen.getByText('Add this device to your gateway? You’ll need to confirm the pairing.')).toBeVisible();
  expect(client.addDevice).not.toHaveBeenCalled();
  expect(client.signIn).not.toHaveBeenCalled();
  fireEvent.click(add);
  expect(await screen.findByLabelText('Number')).toHaveTextContent('042137');
  expect(screen.getByText('Type these six digits in the terminal that displayed the pairing link.')).toBeVisible();
  expect(screen.getByText('If the link came from another browser, compare the numbers there and approve only if they match.')).toBeVisible();
  expect(client.addDevice.mock.calls[0][1]).toBe('ab'.repeat(32));
  expect(screen.queryByText('Opening People settings…')).toBeNull();
  approve();
  expect(await screen.findByText('Opening People settings…')).toBeVisible();
});

it('keeps pairing explicit after logout', async () => {
  localStorage.setItem('vis.identity.boundary', 'out:test');
  try {
    render(<IdentityHome signer={signer} invite={deviceLink} />);
    expect(await screen.findByRole('button', { name: 'Add this device' })).toBeVisible();
    expect(client.addDevice).not.toHaveBeenCalled();
    expect(client.signIn).not.toHaveBeenCalled();
  } finally {
    localStorage.removeItem('vis.identity.boundary');
  }
});

it('returns to signed out when declining an invitation', async () => {
  localStorage.setItem('vis.identity.boundary', 'out:test');
  try {
    client.joinGateway.mockResolvedValue({ mode: 'person', existingIdentity: true, machine: 'Test', inviter: 'Ada',
      expiresAt: Date.now() + 60_000, dismiss: vi.fn() });
    const invite = `vis://invite/person/${'ab'.repeat(32)}#${'cd'.repeat(32)}`;
    render(<IdentityHome signer={signer} invite={invite} />);
    fireEvent.click(await screen.findByRole('button', { name: 'Not now' }));
    expect(await screen.findByRole('button', { name: 'Sign in' })).toBeVisible();
    expect(client.signIn).not.toHaveBeenCalled();
  } finally {
    localStorage.removeItem('vis.identity.boundary');
  }
});

it('opens nothing when the owner does not approve the device', async () => {
  client.pinnedGateway.mockReturnValue(null);
  client.addDevice.mockResolvedValue({ number: '042137', endsAt: 0, approved: async () => { throw new client.Refused(); } });
  render(<IdentityHome signer={signer} invite={deviceLink} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Add this device' }));
  expect(await screen.findByText('Could not use this link. Ask for a new one.')).toBeVisible();
  expect(client.signIn).not.toHaveBeenCalled();
  expect(screen.queryByText('Opening People settings…')).toBeNull();
});

it('sends no code of another address to this gateway', async () => {
  client.pinnedGateway.mockReturnValue(null);
  render(<IdentityHome signer={signer} />);
  const field = await screen.findByLabelText('Owner link or invitation');
  fireEvent.change(field, { target: { value: deviceLink } });
  fireEvent.submit(field);
  expect(await screen.findByText(/opens another address/)).toBeVisible();
  expect(client.addDevice).not.toHaveBeenCalled();
});
