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
  name: 'Bob' as string | null, role: 'Member', surface: 'Browser',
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
  const members = screen.queryByRole('list', { name: 'Members' });
  if (action === 'Approve') {
    expect(members).toContainElement(screen.getByRole('listitem'));
    expect(members).toHaveTextContent('Bob');
    expect(members).toHaveTextContent('Member · Browser');
  } else {
    expect(members).toBeNull();
  }
  expect(screen.queryByText(review.request)).toBeNull();
});

it('identifies an unnamed member by the verified person ID', async () => {
  const access = owner();
  access.scan.mockResolvedValue({ ...review, name: null });
  vi.mocked(scanWithNativeScanner).mockResolvedValue(code);
  render(<InvitePerson access={access} />);
  await scan();
  fireEvent.click(await screen.findByRole('button', { name: 'Approve' }));
  expect(await screen.findByRole('listitem')).toHaveTextContent(review.human);
});

it('rejects a stale click before the expiration timer runs', async () => {
  const access = owner();
  vi.mocked(scanWithNativeScanner).mockResolvedValue(code);
  render(<InvitePerson access={access} />);
  await scan();
  const approve = await screen.findByRole('button', { name: 'Approve' });
  vi.useFakeTimers({ toFake: ['Date'] });
  vi.setSystemTime(Date.now() + 31000);
  fireEvent.click(approve);
  expect(await screen.findByRole('alert')).toHaveTextContent('Invitation expired');
  expect(access.decide).not.toHaveBeenCalled();
  expect(screen.queryByRole('listitem')).toBeNull();
});

it('never shows the member when the gateway refuses approval', async () => {
  const access = owner();
  access.decide.mockResolvedValue(false);
  vi.mocked(scanWithNativeScanner).mockResolvedValue(code);
  render(<InvitePerson access={access} />);
  await scan();
  fireEvent.click(await screen.findByRole('button', { name: 'Approve' }));
  await screen.findByRole('alert');
  expect(screen.queryByRole('listitem')).toBeNull();
  expect(screen.queryByText('Member added')).toBeNull();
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

it('blocks leaving while an approval is pending', async () => {
  const access = owner();
  const onBack = vi.fn();
  let finish!: (value: boolean) => void;
  access.decide.mockImplementation(() => new Promise<boolean>(resolve => { finish = resolve; }));
  vi.mocked(scanWithNativeScanner).mockResolvedValue(code);
  render(<InvitePerson access={access} onBack={onBack} />);
  await scan();
  fireEvent.click(await screen.findByRole('button', { name: 'Approve' }));
  const back = screen.getByRole('button', { name: 'Back to machine' });
  expect(back).toBeDisabled();
  fireEvent.click(back);
  expect(onBack).not.toHaveBeenCalled();
  await act(async () => finish(true));
  expect(screen.getByText('Member added')).toBeVisible();
  fireEvent.click(back);
  expect(onBack).toHaveBeenCalledOnce();
});
