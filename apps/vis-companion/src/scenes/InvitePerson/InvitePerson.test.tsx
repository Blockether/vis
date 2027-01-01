// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import { InvitePerson } from './InvitePerson';
import { scanWithNativeScanner } from '@/lib/scan';
import { captureGatewayTime, gatewayWindow } from '@/lib/identity-client-clock';
import { invitations } from '@/lib/identity-people';
import type { Call } from '@/lib/identity-client';

vi.mock('@/lib/scan', async original => ({
  ...await original<typeof import('@/lib/scan')>(),
  scanWithNativeScanner: vi.fn(),
}));

afterEach(() => {
  cleanup();
  vi.useRealTimers();
  vi.resetAllMocks();
});

const code = 'vis://applicant#' + 'ab'.repeat(32);
const at = (address: string) => ({
  address, modules: Array<boolean>(441).fill(true),
  link: `${address}/#/identity?invite=${encodeURIComponent('vis://invite/person/' + 'cd'.repeat(32) + '#' + 'ef'.repeat(32))}` as string | null,
});
const link = at('https://vis.example.com').link!;
const review = {
  human: '11'.repeat(32), client: '22'.repeat(32), request: '33'.repeat(32),
  name: 'Bob' as string | null, role: 'Member', surface: 'Browser',
};
function offer(pages = [at('https://vis.example.com')]) {
  const now = Date.now();
  return { pages, remainingMs: gatewayWindow(captureGatewayTime()(String(now)), now + 30_000)! };
}
function owner() {
  return {
    machine: 'Studio',
    issue: vi.fn(async () => offer()),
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
  const details = screen.getByRole('button', { name: 'Technical details', expanded: false });
  expect(details).toHaveAttribute('data-slot', 'collapsible-trigger');
  fireEvent.click(details);
  expect(details).toHaveAttribute('aria-expanded', 'true');
  expect(screen.getByText(review.request)).toBeVisible();
  expect(access.decide).not.toHaveBeenCalled();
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

it.each([0, 5_000])('shows a fresh invitation with %i ms browser clock lag', async lag => {
  vi.useFakeTimers({ toFake: ['Date'] });
  const issued = Date.now();
  vi.setSystemTime(issued - lag);
  const call: Call = async (_operation, _body, receiveTime) => {
    receiveTime?.(captureGatewayTime()(String(issued)));
    return { expires_at: issued + 60_000, pages: [at('https://vis.example.com')] };
  };
  render(<InvitePerson access={invitations(call, 'gateway')} />);
  await act(async () => { fireEvent.click(screen.getByRole('button', { name: 'Invite person' })); });
  expect(screen.queryByRole('button', { name: 'Scan return QR' })).not.toBeNull();
});

it('charges invitation issue latency to the approval deadline when the wall clock stands still', async () => {
  vi.useFakeTimers({ toFake: ['Date'] });
  const issued = Date.now();
  vi.setSystemTime(issued - 5_000);
  const mono = vi.spyOn(performance, 'now').mockReturnValue(100);
  try {
    const answer: Call = async (operation, _body, receiveTime) => {
      switch (operation) {
        case 'invite': {
          const sample = captureGatewayTime();
          mono.mockReturnValue(110);
          receiveTime?.(sample(String(issued)));
          return { expires_at: issued + 60_000, pages: [at('https://vis.example.com')] };
        }
        case 'invite/scan': return review;
        default: throw new Error('Unexpected identity operation');
      }
    };
    const call = vi.fn(answer);
    vi.mocked(scanWithNativeScanner).mockResolvedValue(code);
    render(<InvitePerson access={invitations(call, 'gateway')} />);
    await scan();
    const approve = await screen.findByRole('button', { name: 'Approve' });
    mono.mockReturnValue(60_100);
    fireEvent.click(approve);
    expect(await screen.findByRole('alert')).toHaveTextContent('Invitation expired');
    expect(call.mock.calls.map(([operation]) => operation)).toEqual(['invite', 'invite/scan']);
  } finally {
    mono.mockRestore();
  }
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
  const back = screen.getByRole('button', { name: 'Back to People' });
  expect(back).toBeDisabled();
  fireEvent.click(back);
  expect(onBack).not.toHaveBeenCalled();
  await act(async () => finish(true));
  expect(screen.getByText('Member added')).toBeVisible();
  fireEvent.click(back);
  expect(onBack).toHaveBeenCalledOnce();
});

it('copies the invitation link and takes a pasted return code', async () => {
  const access = owner();
  const user = userEvent.setup();
  render(<InvitePerson access={access} />);
  await user.click(screen.getByRole('button', { name: 'Invite person' }));
  await user.click(await screen.findByRole('button', { name: 'Copy invitation link' }));
  await screen.findByText('Copied');
  expect(await navigator.clipboard.readText()).toBe(link);
  expect(document.body.innerHTML).not.toContain(link);
  expect(screen.getByRole('button', { name: 'Check code' })).toBeDisabled();
  await user.type(screen.getByLabelText('Return code'), ` ${code} `);
  await user.click(screen.getByRole('button', { name: 'Check code' }));
  await screen.findByRole('button', { name: 'Approve' });
  expect(access.scan).toHaveBeenCalledExactlyOnceWith(code);
  expect(access.decide).not.toHaveBeenCalled();
});

it('refuses a pasted text that is not a return code', async () => {
  const access = owner();
  const user = userEvent.setup();
  render(<InvitePerson access={access} />);
  await user.click(screen.getByRole('button', { name: 'Invite person' }));
  await user.type(await screen.findByLabelText('Return code'), link);
  await user.click(screen.getByRole('button', { name: 'Check code' }));
  await screen.findByRole('alert');
  expect(access.scan).not.toHaveBeenCalled();
});

it('prefers an address that others can reach and explains the rest', async () => {
  const access = owner();
  const plain = { address: 'http://100.64.0.10:7890', link: null, modules: [] };
  const pages = [at('http://127.0.0.1:5373'), at('https://vis.example.com'), plain];
  access.issue.mockResolvedValue(offer(pages));
  render(<InvitePerson access={access} />);
  fireEvent.click(screen.getByRole('button', { name: 'Invite person' }));
  expect(await screen.findByRole('radio', { name: 'https://vis.example.com', checked: true })).toBeTruthy();
  expect(screen.queryByText('This link works only on this computer.')).toBeNull();
  expect(screen.queryByRole('radio', { name: plain.address })).toBeNull();
  expect(screen.getByText(plain.address)).toBeTruthy();
  fireEvent.click(screen.getByRole('radio', { name: 'http://127.0.0.1:5373' }));
  expect(screen.getByText('This link works only on this computer.')).toBeTruthy();
});

it('shows no invitation when no address can open it', async () => {
  const access = owner();
  access.issue.mockResolvedValue(offer([{ ...at('http://10.0.0.2:7890'), link: null }]));
  render(<InvitePerson access={access} />);
  fireEvent.click(screen.getByRole('button', { name: 'Invite person' }));
  expect(await screen.findByRole('alert')).toBeTruthy();
});

it.each([
  ['another address', { ...at('https://vis.example.com'), link: at('https://evil.example').link }],
  ['no HTTPS', at('http://192.168.1.5:7890')],
  ['a path in the address', at('https://vis.example.com/other')],
])('refuses an invitation link with %s', async (_name, page) => {
  const access = owner();
  access.issue.mockResolvedValue(offer([page]));
  render(<InvitePerson access={access} />);
  fireEvent.click(screen.getByRole('button', { name: 'Invite person' }));
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not confirm the request.');
  expect(access.issue).toHaveBeenCalledOnce();
  expect(screen.queryByRole('img', { name: 'Invitation QR code' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Copy invitation link' })).toBeNull();
});
