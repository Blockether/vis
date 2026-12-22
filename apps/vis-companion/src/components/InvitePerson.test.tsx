// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { InvitePerson } from './InvitePerson';
import { scanWithNativeScanner } from '../lib/scan';

vi.mock('../lib/scan', async original => ({
  ...await original<typeof import('../lib/scan')>(),
  scanWithNativeScanner: vi.fn(),
}));

afterEach(() => {
  cleanup();
  vi.useRealTimers();
  vi.resetAllMocks();
});

const code = 'vis://applicant#' + 'ab'.repeat(32);
const review = {
  human: '11'.repeat(32), client: '22'.repeat(32), request: '33'.repeat(32),
  name: 'Bob', role: 'Member', surface: 'Browser',
};
function owner() {
  return {
    machine: 'Studio',
    issue: vi.fn(async () => ({ expiresAt: Date.now() + 30000, modules: Array<boolean>(441).fill(true) })),
    scan: vi.fn(async (_code: string) => review),
    decide: vi.fn(async (_request: string, _allow: boolean) => true),
  };
}
async function scan() {
  fireEvent.click(screen.getByRole('button', { name: 'Invite person' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Scan return QR' }));
}

it.each(['Approve', 'Decline'])('requires an explicit %s for the scanned applicant', async action => {
  const access = owner();
  vi.mocked(scanWithNativeScanner).mockResolvedValue(code);
  render(<InvitePerson access={access} />);
  await scan();
  const button = await screen.findByRole('button', { name: action });
  expect(access.scan).toHaveBeenCalledWith(code);
  expect(access.decide).not.toHaveBeenCalled();
  expect(screen.getByText(review.request)).toBeTruthy();
  fireEvent.click(button);
  fireEvent.click(button);
  expect(access.decide).toHaveBeenCalledExactlyOnceWith(review.request, action === 'Approve');
  await screen.findByText(action === 'Approve' ? 'Member added' : 'Request declined');
});

it.each(['vis://gateway?url=http://localhost', code + ' ', 'vis://invite/person/anything'])('rejects a different QR %#', async raw => {
  const access = owner();
  vi.mocked(scanWithNativeScanner).mockResolvedValue(raw);
  render(<InvitePerson access={access} />);
  await scan();
  await screen.findByRole('alert');
  expect(access.scan).not.toHaveBeenCalled();
  expect(access.decide).not.toHaveBeenCalled();
});

it('drops an old review after switching owners', async () => {
  const access = owner();
  let resolve!: (value: typeof review) => void;
  access.scan.mockImplementation(() => new Promise(done => { resolve = done; }));
  vi.mocked(scanWithNativeScanner).mockResolvedValue(code);
  const view = render(<InvitePerson access={access} />);
  await scan();
  await vi.waitFor(() => expect(access.scan).toHaveBeenCalled());
  view.rerender(<InvitePerson access={owner()} />);
  await act(async () => resolve(review));
  expect(screen.queryByText('Approve')).toBeNull();
});

it('does not offer approval for an unexpected role', async () => {
  const access = owner();
  access.scan.mockResolvedValue({ ...review, role: 'Owner' });
  vi.mocked(scanWithNativeScanner).mockResolvedValue(code);
  render(<InvitePerson access={access} />);
  await scan();
  await screen.findByRole('alert');
  expect(screen.queryByText('Approve')).toBeNull();
});
