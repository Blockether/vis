// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { CouncilNote } from './CouncilNote';

afterEach(cleanup);

const invitation = { from: 'Bob', ticket: 'private-ticket' };
function login() {
  return {
    check: vi.fn(async (): Promise<typeof invitation | null> => invitation),
    decide: vi.fn(async (_ticket: string, _accept: boolean): Promise<void> => {}),
    open: vi.fn(async () => 'Shared text'),
  };
}

function click(name: string) {
  fireEvent.click(screen.getByRole('button', { name }));
}

async function check() {
  click('Check invitations');
  await screen.findByRole('button', { name: 'Join Council' });
}

async function join() {
  await check();
  click('Join Council');
  await screen.findByRole('button', { name: 'Open shared note' });
}

it('shows who invited this session and waits for both consent and a read request', async () => {
  const access = login();
  render(<CouncilNote access={access} />);
  expect(access.check).not.toHaveBeenCalled();
  await check();
  expect(screen.getByText(/Bob/)).toBeTruthy();
  expect(screen.getByText(/current session/)).toBeTruthy();
  expect(screen.getByText(/prior history/)).toBeTruthy();
  expect(screen.queryByText(/private-ticket/)).toBeNull();
  expect(access.decide).not.toHaveBeenCalled();
  click('Decline');
  await screen.findByText('Invitation declined');
  expect(access.decide).toHaveBeenCalledWith(invitation.ticket, false);
  expect(screen.queryByText(/Bob/)).toBeNull();
  await join();
  expect(access.decide).toHaveBeenLastCalledWith(invitation.ticket, true);
  expect(access.open).not.toHaveBeenCalled();
  click('Open shared note');
  await screen.findByText('Shared text');
  expect(access.open).toHaveBeenCalledTimes(1);
});

it('resets consent and ignores late replies after login changes', async () => {
  let resolve!: (text: string) => void;
  const first = login();
  first.open.mockImplementation(() => new Promise<string>(done => { resolve = done; }));
  const view = render(<CouncilNote access={first} />);
  await join();
  click('Open shared note');
  click('Open shared note');
  expect(first.open).toHaveBeenCalledTimes(1);
  const next = login();
  view.rerender(<CouncilNote access={next} />);
  await act(async () => resolve('Old note'));
  expect(screen.queryByText('Old note')).toBeNull();
  expect(screen.queryByText('Open shared note')).toBeNull();
  await join();
  click('Open shared note');
  await screen.findByText('Shared text');
  view.rerender(<CouncilNote access={login()} />);
  expect(screen.queryByText('Shared text')).toBeNull();
});

it('blocks duplicate decisions and ignores a late acceptance after login changes', async () => {
  const access = login();
  let resolve!: () => void;
  access.decide.mockImplementation(() => new Promise<void>(done => { resolve = done; }));
  const view = render(<CouncilNote access={access} />);
  await check();
  click('Join Council');
  click('Decline');
  expect(access.decide).toHaveBeenCalledTimes(1);
  view.rerender(<CouncilNote access={login()} />);
  await act(async () => resolve());
  expect(screen.queryByText('Open shared note')).toBeNull();
  expect(screen.queryByText(/Bob/)).toBeNull();
  expect(access.open).not.toHaveBeenCalled();
});

it('allows rechecking after empty or failed checks and never exposes error details', async () => {
  const access = login();
  const error = new Error('/private/path');
  access.check.mockResolvedValueOnce(null).mockRejectedValueOnce(error);
  access.decide.mockRejectedValueOnce(error);
  access.open.mockRejectedValueOnce(error);
  render(<CouncilNote access={access} />);
  click('Check invitations');
  await screen.findByText('No pending invitations');
  click('Check invitations');
  await screen.findByText('Could not check invitations');
  await check();
  click('Join Council');
  await screen.findByText('Could not confirm your choice');
  expect(access.open).not.toHaveBeenCalled();
  expect(screen.queryByText('Open shared note')).toBeNull();
  await join();
  click('Open shared note');
  await screen.findByText('Note unavailable');
  expect(screen.queryByText('/private/path')).toBeNull();
});

it('drops invitations fetched under an earlier login', async () => {
  const access = login();
  let resolve!: (value: typeof invitation) => void;
  access.check.mockImplementation(() => new Promise<typeof invitation>(done => { resolve = done; }));
  const view = render(<CouncilNote access={access} />);
  click('Check invitations');
  click('Check invitations');
  expect(access.check).toHaveBeenCalledTimes(1);
  view.rerender(<CouncilNote access={login()} />);
  await act(async () => resolve(invitation));
  expect(screen.queryByText(/Bob/)).toBeNull();
  expect(screen.queryByText('Join Council')).toBeNull();
  expect(access.decide).not.toHaveBeenCalled();
});
