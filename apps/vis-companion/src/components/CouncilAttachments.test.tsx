// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { CouncilAttachments } from './CouncilAttachments';

afterEach(cleanup);

function file(label: string) {
  return { filename: label + '.txt', media_type: 'text/plain', version: 1, size: label.length, base64: btoa(label) };
}

const invitation = {
  from: 'Bob',
  space: 'Report',
  ticket: 'private-ticket',
  sessions: [{ id: 'first', name: 'First session' }, { id: 'second', name: 'Second session' }],
};
function login() {
  return {
    check: vi.fn(async (): Promise<typeof invitation | null> => invitation),
    decide: vi.fn(async (_ticket: string, _session: string[] | null): Promise<string | null> => _session ? 'space-id' : null),
    visit: vi.fn(async (_id: string, _session: string) => true),
    open: vi.fn(async () => ({ openId: 'read-id', delivery: 'delivery-id', attachment: file('Shared text'), sessions: ['second'] })),
  };
}

function click(name: string) {
  fireEvent.click(screen.getByRole('button', { name }));
}

it.each([
  { filename: '../hidden.txt' }, { filename: 'NUL.txt' }, { media_type: 'text/plain;charset=utf8' },
  { size: 2 }, { version: 0 }, { base64: 'data:text/plain;base64,QQ==' },
])('rejects invalid metadata before offering an attachment %#', async patch => {
  const access = { ...login(), ask: vi.fn() };
  access.open.mockResolvedValue({ openId: 'read-id', delivery: 'delivery-id',
    attachment: { ...file('Report'), ...patch }, sessions: ['second'] });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByText('Attachment unavailable');
  expect(screen.queryByRole('button', { name: /^Attach to/ })).toBeNull();
});

it('opens an inline document and stages it without asking the model', async () => {
  const access = { ...login(), ask: vi.fn() };
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  fireEvent.click(await screen.findByRole('button', { name: 'Open Shared text.txt' }));
  await screen.findByText('Shared text');
  click('Close Shared text.txt');
  click('Attach to Second session');
  await screen.findByRole('button', { name: 'Remove Shared text.txt' });
  expect(access.ask).not.toHaveBeenCalled();
});

async function check() {
  click('Check invitations');
  await screen.findByRole('button', { name: 'Join Council' });
}

function choose() {
  fireEvent.click(screen.getByRole('checkbox', { name: 'Second session' }));
}

async function join() {
  await check();
  choose();
  click('Join Council');
  fireEvent.click(await screen.findByRole('button', { name: 'Shared Space Report' }));
  await screen.findByRole('button', { name: 'Open shared attachment' });
}

it('checks the same membership through both links and clears stale content on denial', async () => {
  const access = login();
  render(<CouncilAttachments access={access} />);
  await join();
  expect(access.visit).toHaveBeenCalledWith('space-id', 'second');
  click('Back to sessions');
  expect(screen.queryByText('First session')).toBeNull();
  click('Spaces');
  click('Open Report from session');
  await screen.findByText('Open shared attachment');
  expect(access.visit).toHaveBeenLastCalledWith('space-id', 'second');
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Back to sessions');
  expect(screen.queryByRole('button', { name: 'Open Shared text.txt' })).toBeNull();
  expect(screen.getByRole('button', { name: 'Spaces', expanded: false })).toBeTruthy();
  click('Spaces');
  access.visit.mockResolvedValueOnce(false);
  click('Shared Space Report');
  await screen.findByText('Space unavailable');
  expect(screen.queryByText('Report')).toBeNull();
  expect(screen.queryByText('Second session')).toBeNull();
  expect(access.open).toHaveBeenCalledTimes(1);
});

it('shows who invited this session and waits for both consent and a read request', async () => {
  const access = login();
  render(<CouncilAttachments access={access} />);
  expect(access.check).not.toHaveBeenCalled();
  await check();
  expect(screen.getByText(/Bob/)).toBeTruthy();
  expect(screen.getByText('Report')).toBeTruthy();
  expect(screen.getByRole('button', { name: 'Join Council' }).hasAttribute('disabled')).toBe(true);
  click('Join Council');
  expect(screen.getByText(/prior history/)).toBeTruthy();
  expect(screen.queryByText(/private-ticket/)).toBeNull();
  expect(access.decide).not.toHaveBeenCalled();
  click('Decline');
  await screen.findByText('Invitation declined');
  expect(access.decide).toHaveBeenCalledWith(invitation.ticket, null);
  expect(screen.queryByText(/Bob/)).toBeNull();
  await join();
  expect(access.decide).toHaveBeenLastCalledWith(invitation.ticket, ['second']);
  expect(access.open).not.toHaveBeenCalled();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  expect(access.open).toHaveBeenCalledTimes(1);
  expect(screen.queryByRole('button', { name: 'Attach to Second session' })).toBeNull();
});

function typeQuestion(value: string) {
  const editor = screen.getByRole('textbox', { name: 'Message to agent' });
  editor.textContent = value;
  fireEvent.input(editor);
}

async function reopen() {
  click('Back to sessions');
  click('Shared Space Report');
  await screen.findByText('Open shared attachment');
  expect(screen.queryByRole('button', { name: /^(Resume|View reply)/ })).toBeNull();
  click('Open shared attachment');
}

it('keeps independent drafts and replies only for the same delivery and eligible sessions', async () => {
  const access = { ...login(), ask: vi.fn(async () => 'Answer') };
  const note = { openId: 'read-id', delivery: 'delivery-id', attachment: file('Result'), sessions: ['first', 'second'] };
  access.open.mockResolvedValue(note);
  render(<CouncilAttachments access={access} />);
  await check();
  choose();
  fireEvent.click(screen.getByRole('checkbox', { name: 'First session' }));
  click('Join Council');
  fireEvent.click(await screen.findByRole('button', { name: 'Shared Space Report' }));
  await screen.findByText('Open shared attachment');
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Result.txt' });
  click('Attach to First session');
  typeQuestion('First draft');
  click('Back to attachment');
  click('Attach to Second session');
  typeQuestion('Second draft');
  access.open.mockResolvedValueOnce({ ...note, openId: 'fresh' });
  await reopen();
  await screen.findByText('Resume Second session');
  click('Resume First session');
  expect(screen.getByText('First draft')).toBeTruthy();
  fireEvent.click(screen.getByRole('button', { name: /^Remove .*\.txt$/ }));
  click('Attach to First session');
  expect(screen.queryByText('First draft')).toBeNull();
  typeQuestion('Replacement');
  click('Back to attachment');
  click('Resume Second session');
  expect(screen.getByText('Second draft')).toBeTruthy();
  expect(access.ask).not.toHaveBeenCalled();
  click('Send to agent');
  await screen.findByText('Answer');
  expect(access.ask).toHaveBeenCalledWith('second', 'Second draft', note.delivery, 'fresh');
  click('Back to attachment');
  access.open.mockResolvedValueOnce({ ...note, sessions: ['second'] });
  await reopen();
  await screen.findByText('View reply in Second session');
  expect(screen.queryByText('Resume First session')).toBeNull();
  click('View reply in Second session');
  expect(screen.getByText('Answer')).toBeTruthy();
  await reopen();
  await screen.findByText('Attach to First session');
  expect(access.ask).toHaveBeenCalledTimes(1);
  access.open.mockResolvedValueOnce({ ...note, delivery: 'other' });
  await reopen();
  await screen.findByText('Attach to Second session');
});

it('drops pending submissions and late answers when reopening from the session list', async () => {
  let resolve!: (value: string) => void;
  const ask = vi.fn(() => new Promise<string>(done => { resolve = done; }));
  const access = { ...login(), ask };
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Second session');
  typeQuestion('Submitted');
  click('Send to agent');
  access.open.mockResolvedValueOnce({ delivery: 'delivery-id', openId: 'fresh', attachment: file('Shared text'), sessions: ['second'] });
  await reopen();
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  await act(async () => resolve('Late answer'));
  click('Attach to Second session');
  expect(screen.queryByText('Submitted')).toBeNull();
  expect(screen.queryByText('Late answer')).toBeNull();
  expect(ask).toHaveBeenCalledTimes(1);
});

it('forgets drafts after a denied read', async () => {
  const access = { ...login(), ask: vi.fn(async () => 'Unused') };
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Second session');
  typeQuestion('Private draft');
  access.open.mockRejectedValueOnce(new Error());
  await reopen();
  await screen.findByText('Attachment unavailable');
  await reopen();
  await screen.findByText('Attach to Second session');
  click('Attach to Second session');
  expect(screen.queryByText('Private draft')).toBeNull();
});

it('links both sessions but sends only to the explicitly chosen destination', async () => {
  const access = { ...login(), ask: vi.fn(async () => 'Answer') };
  access.open.mockResolvedValue({ openId: 'read-id', delivery: 'delivery-id', attachment: file('Result'), sessions: ['first', 'second'] });
  render(<CouncilAttachments access={access} />);
  await check();
  choose();
  fireEvent.click(screen.getByRole('checkbox', { name: 'First session' }));
  click('Join Council');
  await screen.findByRole('group', { name: 'First session' });
  expect(access.decide).toHaveBeenCalledWith(invitation.ticket, ['first', 'second']);
  const shortcut = (name: string) => within(screen.getByRole('group', { name }))
    .getByRole('button', { name: 'Open Report from session' });
  fireEvent.click(shortcut('First session'));
  await screen.findByText('Open shared attachment');
  expect(access.visit).toHaveBeenLastCalledWith('space-id', 'first');
  click('Back to sessions');
  fireEvent.click(shortcut('Second session'));
  await screen.findByText('Open shared attachment');
  expect(access.visit).toHaveBeenLastCalledWith('space-id', 'second');
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Result.txt' });
  expect(screen.queryByRole('textbox')).toBeNull();
  click('Attach to Second session');
  typeQuestion('Second draft');
  fireEvent.click(screen.getByRole('button', { name: /^Remove .*\.txt$/ }));
  click('Attach to First session');
  expect(screen.queryByText('Second draft')).toBeNull();
  expect(access.ask).not.toHaveBeenCalled();
  typeQuestion('For the first session');
  click('Send to agent');
  await screen.findByText('Answer');
  expect(access.ask).toHaveBeenCalledTimes(1);
  expect(access.ask).toHaveBeenCalledWith('first', 'For the first session', 'delivery-id', 'read-id');
});

it.each([
  { sessions: ['first'], expected: 'Attachment unavailable' },
  { sessions: ['second', 'unknown'], expected: 'Attachment unavailable' },
  { sessions: ['second', 'second'], expected: 'Attachment unavailable' },
  { sessions: [], expected: 'Read only' },
])('never attaches to an unlinked, stale or absent target %#', async ({ sessions, expected }) => {
  const access = { ...login(), ask: vi.fn(async () => 'Unused') };
  access.open.mockResolvedValue({ openId: 'read-id', delivery: 'delivery-id', attachment: file('Read only'), sessions });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  if (expected === 'Read only') await screen.findByRole('button', { name: 'Open Read only.txt' });
  else await screen.findByText(expected);
  expect(screen.queryByRole('button', { name: /^Attach to/ })).toBeNull();
  expect(access.ask).not.toHaveBeenCalled();
});

it('discards local drafts on attachment removal and login changes without inference', async () => {
  const ask = vi.fn(async () => 'Unused');
  const view = render(<CouncilAttachments access={{ ...login(), ask }} />);
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Second session');
  typeQuestion('Private draft');
  fireEvent.click(screen.getByRole('button', { name: /^Remove .*\.txt$/ }));
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(screen.queryByRole('button', { name: 'Send to agent' })).toBeNull();
  click('Attach to Second session');
  expect(screen.queryByText('Private draft')).toBeNull();
  typeQuestion('New draft');
  view.rerender(<CouncilAttachments access={{ ...login(), ask }} />);
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(ask).not.toHaveBeenCalled();
});

it('sends the opened note only on request and shows the reply as text', async () => {
  const ask = vi.fn(async () => '<b>Agent reply</b>');
  render(<CouncilAttachments access={{ ...login(), ask }} />);
  await join();
  expect(screen.queryByRole('button', { name: 'Attach to Second session' })).toBeNull();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Second session');
  const send = screen.getByRole('button', { name: 'Send to agent' });
  expect(send.hasAttribute('disabled')).toBe(true);
  for (const invalid of ['   ', 'x'.repeat(2001)]) {
    typeQuestion(invalid);
    expect(send.hasAttribute('disabled')).toBe(true);
    fireEvent.click(send);
  }
  typeQuestion('Check this result');
  expect(ask).not.toHaveBeenCalled();
  click('Send to agent');
  await screen.findByText('<b>Agent reply</b>');
  expect(ask).toHaveBeenCalledTimes(1);
  expect(ask).toHaveBeenCalledWith('second', 'Check this result', 'delivery-id', 'read-id');
  expect(screen.getByRole('button', { name: 'Open Shared text.txt' })).toBeTruthy();
});

it('blocks repeat requests and drops late agent replies on session replacement', async () => {
  let resolve!: (value: string) => void;
  const ask = vi.fn(() => new Promise<string>(done => { resolve = done; }));
  const view = render(<CouncilAttachments access={{ ...login(), ask }} />);
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Second session');
  typeQuestion('Check this result');
  click('Send to agent');
  click('Send to agent');
  expect(ask).toHaveBeenCalledTimes(1);
  view.rerender(<CouncilAttachments access={login()} />);
  await act(async () => resolve('Private reply'));
  expect(screen.queryByText('Private reply')).toBeNull();
  expect(screen.queryByRole('button', { name: 'Open Shared text.txt' })).toBeNull();
});

it('never offers an unavailable note and keeps agent errors private', async () => {
  const error = new Error('/private/path');
  const ask = vi.fn<() => Promise<string>>().mockRejectedValue(error);
  const denied = login();
  denied.open.mockRejectedValueOnce(error);
  const view = render(<CouncilAttachments access={{ ...denied, ask }} />);
  await join();
  click('Open shared attachment');
  await screen.findByText('Attachment unavailable');
  expect(screen.queryByRole('button', { name: 'Attach to Second session' })).toBeNull();
  expect(ask).not.toHaveBeenCalled();
  view.rerender(<CouncilAttachments access={{ ...login(), ask }} />);
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Second session');
  typeQuestion('Check this result');
  click('Send to agent');
  await screen.findByText('Agent unavailable');
  expect(screen.queryByText('/private/path')).toBeNull();
  expect(screen.getByRole('button', { name: 'Open Shared text.txt' })).toBeTruthy();
  expect(ask).toHaveBeenCalledTimes(1);
});

it('resets consent and ignores late replies after login changes', async () => {
  let resolve!: (note: { openId: string; delivery: string; attachment: ReturnType<typeof file>; sessions: string[] }) => void;
  const first = login();
  first.open.mockImplementation(() => new Promise<{ openId: string; delivery: string; attachment: ReturnType<typeof file>; sessions: string[] }>(done => { resolve = done; }));
  const view = render(<CouncilAttachments access={first} />);
  await join();
  click('Open shared attachment');
  click('Open shared attachment');
  expect(first.open).toHaveBeenCalledTimes(1);
  const next = login();
  view.rerender(<CouncilAttachments access={next} />);
  await act(async () => resolve({ openId: 'read-id', delivery: 'delivery-id', attachment: file('Old note'), sessions: ['second'] }));
  expect(screen.queryByRole('button', { name: 'Open Old note.txt' })).toBeNull();
  expect(screen.queryByText('Open shared attachment')).toBeNull();
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  view.rerender(<CouncilAttachments access={login()} />);
  expect(screen.queryByRole('button', { name: 'Open Shared text.txt' })).toBeNull();
});

it('blocks duplicate decisions and ignores a late acceptance after login changes', async () => {
  const access = login();
  let resolve!: () => void;
  access.decide.mockImplementation(() => new Promise<string>(done => { resolve = () => done('space-id'); }));
  const view = render(<CouncilAttachments access={access} />);
  await check();
  choose();
  click('Join Council');
  click('Decline');
  expect(access.decide).toHaveBeenCalledTimes(1);
  view.rerender(<CouncilAttachments access={login()} />);
  await act(async () => resolve());
  expect(screen.queryByText('Open shared attachment')).toBeNull();
  expect(screen.queryByText(/Bob/)).toBeNull();
  expect(access.open).not.toHaveBeenCalled();
});

it('allows rechecking after empty or failed checks and never exposes error details', async () => {
  const access = login();
  const error = new Error('/private/path');
  access.check.mockResolvedValueOnce(null).mockRejectedValueOnce(error);
  access.decide.mockRejectedValueOnce(error);
  access.open.mockRejectedValueOnce(error);
  render(<CouncilAttachments access={access} />);
  click('Check invitations');
  await screen.findByText('No pending invitations');
  click('Check invitations');
  await screen.findByText('Could not check invitations');
  await check();
  choose();
  click('Join Council');
  await screen.findByText('Could not confirm your choice');
  expect(access.open).not.toHaveBeenCalled();
  expect(screen.queryByText('Open shared attachment')).toBeNull();
  await join();
  click('Open shared attachment');
  await screen.findByText('Attachment unavailable');
  expect(screen.queryByText('/private/path')).toBeNull();
});

it('drops invitations fetched under an earlier login', async () => {
  const access = login();
  let resolve!: (value: typeof invitation) => void;
  access.check.mockImplementation(() => new Promise<typeof invitation>(done => { resolve = done; }));
  const view = render(<CouncilAttachments access={access} />);
  click('Check invitations');
  click('Check invitations');
  expect(access.check).toHaveBeenCalledTimes(1);
  view.rerender(<CouncilAttachments access={login()} />);
  await act(async () => resolve(invitation));
  expect(screen.queryByText(/Bob/)).toBeNull();
  expect(screen.queryByText('Join Council')).toBeNull();
  expect(access.decide).not.toHaveBeenCalled();
});

it('requires a new choice after switching logins even for a single session', async () => {
  const view = render(<CouncilAttachments access={login()} />);
  await check();
  choose();
  const next = login();
  next.check.mockResolvedValueOnce({ ...invitation, sessions: invitation.sessions.slice(1) });
  view.rerender(<CouncilAttachments access={next} />);
  await check();
  expect(screen.getByRole('checkbox', { checked: false })).toBeTruthy();
  click('Join Council');
  expect(next.decide).not.toHaveBeenCalled();
  choose();
  click('Join Council');
  fireEvent.click(await screen.findByRole('button', { name: 'Shared Space Report' }));
  await screen.findByRole('button', { name: 'Open shared attachment' });
  expect(next.decide).toHaveBeenCalledWith(invitation.ticket, ['second']);
});

it('allows declining without a session', async () => {
  const access = login();
  access.check.mockResolvedValueOnce({ ...invitation, sessions: [] });
  render(<CouncilAttachments access={access} />);
  await check();
  expect(screen.getByText('No eligible sessions available.')).toBeVisible();
  expect(screen.queryByRole('checkbox')).toBeNull();
  click('Join Council');
  expect(access.decide).not.toHaveBeenCalled();
  click('Decline');
  await screen.findByText('Invitation declined');
  expect(access.decide).toHaveBeenCalledWith(invitation.ticket, null);
});

it('distinguishes sessions with the same title', async () => {
  const access = { ...login(), ask: vi.fn(async () => 'Answer') };
  access.check.mockResolvedValueOnce({ ...invitation, sessions: invitation.sessions.map(s => ({ ...s, name: 'Report' })) });
  render(<CouncilAttachments access={access} />);
  await check();
  fireEvent.click(screen.getByRole('checkbox', { name: 'Report (second)' }));
  click('Join Council');
  fireEvent.click(await screen.findByRole('button', { name: 'Shared Space Report' }));
  await screen.findByRole('button', { name: 'Open shared attachment' });
  expect(access.decide).toHaveBeenCalledWith(invitation.ticket, ['second']);
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Report (second)');
  typeQuestion('Why?');
  click('Send to agent');
  await screen.findByText('Answer');
  expect(access.ask).toHaveBeenCalledWith('second', 'Why?', 'delivery-id', 'read-id');
});

it.each([

  { sessions: [{ id: ' ', name: 'Blank ID' }] },
  { sessions: [{ id: 'first', name: ' ' }] },
  { sessions: [{ id: 'first', name: 'One' }, { id: 'first', name: 'Two' }] },
])('blocks joining with an invalid session list %#', async ({ sessions }) => {
  const access = login();
  access.check.mockResolvedValueOnce({ ...invitation, sessions });
  render(<CouncilAttachments access={access} />);
  click('Check invitations');
  await screen.findByText('Could not check invitations');
  expect(screen.queryByText('Join Council')).toBeNull();
  expect(access.decide).not.toHaveBeenCalled();
  expect(access.open).not.toHaveBeenCalled();
});

function managedLogin() {
  return {
    ...login(),
    ask: vi.fn(async () => 'Answer'),
    manage: vi.fn(async (_space: string) => ({
      ticket: 'manage-ticket', sessions: invitation.sessions, linked: ['second'],
    })),
    replace: vi.fn(async (_ticket: string, _sessions: string[]) => true),
  };
}

async function manage() {
  click('Manage sessions');
  await screen.findByText('Save sessions');
}

async function saveSessions() {
  click('Save sessions');
  await screen.findByRole('button', { name: 'Manage sessions' });
}

it('keeps unchanged drafts, checks note eligibility and forgets detached drafts even after relinking', async () => {
  const access = managedLogin();
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Second session');
  typeQuestion('Kept');
  click('Back to sessions');
  await manage();
  expect(access.manage).toHaveBeenCalledWith('space-id');
  expect(screen.getByRole('checkbox', { name: 'Second session', checked: true })).toBeTruthy();
  fireEvent.click(screen.getByRole('checkbox', { name: 'First session', checked: false }));
  await saveSessions();
  expect(access.replace).toHaveBeenCalledWith('manage-ticket', ['second', 'first']);
  click('Shared Space Report');
  await screen.findByText('Open shared attachment');
  expect(screen.queryByRole('button', { name: 'Open Shared text.txt' })).toBeNull();
  click('Open shared attachment');
  await screen.findByText('Resume Second session');
  expect(screen.queryByText('Attach to First session')).toBeNull();
  click('Resume Second session');
  expect(screen.getByText('Kept')).toBeTruthy();
  click('Back to sessions');
  access.manage.mockResolvedValueOnce({ ticket: 'drop', sessions: invitation.sessions, linked: ['first', 'second'] });
  await manage();
  fireEvent.click(screen.getByRole('checkbox', { name: 'First session' }));
  choose();
  await saveSessions();
  expect(access.replace).toHaveBeenLastCalledWith('drop', []);
  expect(screen.getByText('No sessions linked')).toBeTruthy();
  expect(screen.queryByRole('button', { name: 'Shared Space Report' })).toBeNull();
  access.manage.mockResolvedValueOnce({ ticket: 'restore', sessions: invitation.sessions, linked: [] });
  await manage();
  choose();
  await saveSessions();
  expect(access.replace).toHaveBeenLastCalledWith('restore', ['second']);
  click('Open Report from session');
  await screen.findByText('Open shared attachment');
  click('Open shared attachment');
  await screen.findByText('Attach to Second session');
  expect(access.ask).not.toHaveBeenCalled();
});

it('allows a fresh check of linked sessions after a stale shortcut is denied', async () => {
  const access = managedLogin();
  render(<CouncilAttachments access={access} />);
  await join();
  click('Back to sessions');
  access.visit.mockResolvedValueOnce(false);
  click('Shared Space Report');
  await screen.findByText('Space unavailable');
  expect(screen.queryByText('Second session')).toBeNull();
  access.manage.mockResolvedValueOnce({ ticket: 'new', sessions: invitation.sessions, linked: [] });
  await manage();
  click('Cancel');
  expect(screen.getByText('No sessions linked')).toBeTruthy();
  expect(access.open).not.toHaveBeenCalled();
});

it('cancels unsaved choices and refreshes the actual links', async () => {
  const access = managedLogin();
  access.manage.mockResolvedValueOnce({ ticket: 'current', sessions: invitation.sessions, linked: ['first'] });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Back to sessions');
  await manage();
  choose();
  click('Cancel');
  expect(screen.getByRole('group', { name: 'First session' })).toBeTruthy();
  expect(screen.queryByRole('group', { name: 'Second session' })).toBeNull();
  expect(access.replace).not.toHaveBeenCalled();
});

it.each([
  { linked: ['unknown'] },
  { linked: ['second', 'second'] },
  { ticket: ' ' },
  { sessions: [invitation.sessions[1], invitation.sessions[1]] },
])('closes stale links on invalid management response %#', async invalid => {
  const access = managedLogin();
  access.manage.mockResolvedValueOnce({ ticket: 'ticket', sessions: invitation.sessions, linked: ['second'], ...invalid });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Back to sessions');
  click('Manage sessions');
  await screen.findByText('Sessions unavailable');
  expect(screen.queryByRole('button', { name: 'Shared Space Report' })).toBeNull();
  expect(screen.queryByRole('checkbox')).toBeNull();
  expect(access.replace).not.toHaveBeenCalled();
});

it('blocks repeat updates and requires a fresh list after failed management or save', async () => {
  const access = managedLogin();
  access.manage.mockRejectedValueOnce(new Error('secret'));
  access.replace.mockResolvedValueOnce(false);
  render(<CouncilAttachments access={access} />);
  await join();
  click('Back to sessions');
  click('Manage sessions');
  click('Manage sessions');
  await screen.findByText('Sessions unavailable');
  expect(access.manage).toHaveBeenCalledTimes(1);
  expect(screen.queryByText('secret')).toBeNull();
  await manage();
  choose();
  click('Save sessions');
  click('Save sessions');
  await screen.findByText('Sessions unavailable');
  expect(access.replace).toHaveBeenCalledTimes(1);
  expect(screen.queryByRole('button', { name: 'Open Report from session' })).toBeNull();
});

it('keeps the message after a failed send and sends it again only after a new read', async () => {
  const ask = vi.fn<() => Promise<string>>().mockRejectedValueOnce(new Error()).mockResolvedValue('Answer');
  const access = { ...login(), ask };
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Second session');
  typeQuestion('Do not lose this');
  click('Send to agent');
  await screen.findByText('Agent unavailable');
  expect(screen.getByRole('textbox')).toHaveValue('Do not lose this');
  expect(screen.getByRole('button', { name: 'Send to agent' })).toBeDisabled();
  click('Back to attachment');
  click('Resume Second session');
  expect(screen.getByRole('button', { name: 'Send to agent' })).toBeDisabled();
  access.open.mockResolvedValueOnce({ openId: 'fresh', delivery: 'delivery-id', attachment: file('Shared text'), sessions: ['second'] });
  await reopen();
  await screen.findByText('Resume Second session');
  click('Resume Second session');
  expect(screen.getByRole('textbox')).toHaveValue('Do not lose this');
  expect(ask).toHaveBeenCalledTimes(1);
  click('Send to agent');
  await screen.findByText('Answer');
  expect(ask).toHaveBeenLastCalledWith('second', 'Do not lose this', 'delivery-id', 'fresh');
});

it('does not allow a second send by removing and attaching again', async () => {
  const ask = vi.fn<() => Promise<string>>().mockRejectedValue(new Error());
  render(<CouncilAttachments access={{ ...login(), ask }} />);
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Attach to Second session');
  typeQuestion('First');
  click('Send to agent');
  await screen.findByText('Agent unavailable');
  click('Remove Shared text.txt');
  click('Attach to Second session');
  typeQuestion('Second');
  expect(screen.getByRole('button', { name: 'Send to agent' })).toBeDisabled();
  expect(ask).toHaveBeenCalledOnce();
});

it('does not reattach a draft to another version of the same delivery', async () => {
  const access = { ...login(), ask: vi.fn() };
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByText('Attach to Second session');
  click('Attach to Second session');
  typeQuestion('For version one');
  access.open.mockResolvedValueOnce({
    openId: 'new-read', delivery: 'delivery-id', sessions: ['second'],
    attachment: { ...file('Shared text'), version: 2 },
  });
  await reopen();
  await screen.findByText('Version 2');
  expect(screen.queryByText('Resume Second session')).toBeNull();
  click('Attach to Second session');
  expect(screen.getByRole('textbox')).toHaveValue('');
  expect(access.ask).not.toHaveBeenCalled();
});

it.each([
  ['plot.png', 'image/png', 'image', '[data-image]'],
  ['report.csv', 'text/csv', 'Name,Value\nTotal,17', 'button[aria-label="Open report.csv"]'],
  ['memo.m4a', 'audio/mp4', 'audio', 'audio'],
  ['clip.mp4', 'video/mp4', 'video', 'video'],
  ['result.zip', 'application/zip', 'zip', 'button[aria-label="Download result.zip"]'],
])('uses the conversation control for %s and clears it on denial', async (filename, media_type, content, selector) => {
  const access = { ...login(), ask: vi.fn() };
  access.open.mockResolvedValueOnce({
    openId: 'read-id', delivery: 'delivery-id', sessions: ['second'],
    attachment: { filename, media_type, version: 1, size: content.length, base64: btoa(content) },
  });
  const { container } = render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByText('Version 1');
  expect(container.querySelector(selector)).toBeInTheDocument();
  expect(screen.queryByRole('button', { name: /^Attach to/ })).toBeNull();
  expect(screen.getByText('Preview only. This format cannot be sent to the agent.')).toBeVisible();
  access.open.mockRejectedValueOnce(new Error('Denied'));
  await reopen();
  await screen.findByText('Attachment unavailable');
  expect(container.querySelector(selector)).toBeNull();
  expect(screen.queryByText('Attach to Second session')).toBeNull();
  expect(access.ask).not.toHaveBeenCalled();
});

it.each([btoa('a\0b'), '/w=='])('rejects invalid text bytes before preview or dispatch %s', async base64 => {
  const access = { ...login(), ask: vi.fn() };
  access.open.mockResolvedValueOnce({
    openId: 'read-id', delivery: 'delivery-id', sessions: ['second'],
    attachment: { ...file('Report'), size: atob(base64).length, base64 },
  });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByText('Attachment unavailable');
  expect(screen.queryByRole('button', { name: /^Attach to/ })).toBeNull();
  expect(access.ask).not.toHaveBeenCalled();
});

function grant() {
  return {
    provider: 'Report tools',
    expires_at: Date.now() + 30000,
    run: vi.fn(async () => ({ activations: 42, model_calls: 0 })),
  };
}

async function opened(check?: ReturnType<typeof grant> & { revoke?: () => Promise<boolean> }) {
  const account = login();
  const access = { ...account, ask: vi.fn(), open: async () => ({ ...await account.open(), check }) };
  const view = render(<CouncilAttachments access={access} />);
  await join();
  expect(screen.queryByText('Report tools')).toBeNull();
  click('Open shared attachment');
  await screen.findByText('Version 1');
  return { ...view, access };
}

it('checks only the open attachment on demand and keeps the private draft separate', async () => {
  const check = grant();
  const { access } = await opened(check);
  expect(screen.getByText('Report tools')).toBeVisible();
  expect(screen.getByText('Only Shared text.txt')).toBeVisible();
  expect(document.querySelector('time')).toHaveAttribute('datetime', new Date(check.expires_at).toISOString());
  expect(screen.queryByRole('button', { name: 'Revoke access' })).toBeNull();
  click('Attach to Second session');
  typeQuestion('Private draft');
  expect(check.run).not.toHaveBeenCalled();
  click('Check result');
  expect(screen.getByText('Checking result…')).toBeVisible();
  expect(screen.getByRole('button', { name: 'Check result' })).toBeDisabled();
  await screen.findByText('Check complete');
  expect(check.run).toHaveBeenCalledExactlyOnceWith();
  expect(screen.queryByText('42 activations')).toBeNull();
  click('Activity');
  expect(screen.getByText('42 activations')).toBeVisible();
  expect(screen.getByText('0 model calls')).toBeVisible();
  click('Activity');
  expect(screen.queryByText('42 activations')).toBeNull();
  expect(screen.getByText('Private draft')).toBeVisible();
  expect(access.ask).not.toHaveBeenCalled();
});

it('hides the action and receipt after an explicit revoke', async () => {
  const revoke = vi.fn(async () => true);
  await opened({ ...grant(), revoke });
  click('Check result');
  await screen.findByText('Check complete');
  click('Activity');
  click('Revoke access');
  await screen.findByText('Access revoked');
  expect(revoke).toHaveBeenCalledTimes(1);
  expect(screen.queryByText('42 activations')).toBeNull();
  expect(screen.queryByText('Report tools')).toBeNull();
  expect(screen.queryByText('Check result')).toBeNull();
  expect(screen.getByText('Attach to Second session')).toBeVisible();
});

it.each([undefined, { ...grant(), expires_at: 1 }, { ...grant(), expires_at: NaN }, { ...grant(), provider: '  ' }])(
  'hides unavailable grants without hiding the attachment %#', async check => {
    await opened(check);
    expect(screen.queryByText('Check result')).toBeNull();
    expect(screen.getByRole('button', { name: 'Open Shared text.txt' })).toBeVisible();
  },
);

it('checks expiry on click even when the timer is late', async () => {
  const check = grant();
  await opened(check);
  vi.useFakeTimers({ toFake: ['Date'] });
  try {
    vi.setSystemTime(check.expires_at);
    click('Check result');
    expect(check.run).not.toHaveBeenCalled();
    expect(screen.queryByText('Report tools')).toBeNull();
  } finally {
    vi.useRealTimers();
  }
});

it('drops late results after switching accounts', async () => {
  const check = grant();
  let resolve!: (value: { activations: number; model_calls: number }) => void;
  check.run.mockImplementation(() => new Promise(done => { resolve = done; }));
  const view = await opened(check);
  click('Check result');
  view.rerender(<CouncilAttachments access={login()} />);
  await act(async () => resolve({ activations: 42, model_calls: 0 }));
  expect(screen.queryByText('Activity')).toBeNull();
  expect(screen.queryByText('Report tools')).toBeNull();
});

it.each([{ activations: -1, model_calls: 0 }, { activations: 42, model_calls: 1 }, null])(
  'rejects invalid receipts and hides error details %#', async result => {
    const check = grant();
    if (result) check.run.mockResolvedValue(result);
    else check.run.mockRejectedValue(new Error('private details'));
    await opened(check);
    click('Check result');
    await screen.findByText('Check unavailable');
    expect(screen.queryByText('Activity')).toBeNull();
    expect(screen.queryByText('private details')).toBeNull();
    expect(screen.queryByText('Check result')).toBeNull();
  },
);

it('hides the check on expiry even when the response arrives later', async () => {
  const check = grant();
  let resolve!: (value: { activations: number; model_calls: number }) => void;
  check.run.mockImplementation(() => new Promise(done => { resolve = done; }));
  vi.useFakeTimers({ toFake: ['Date', 'setTimeout', 'clearTimeout'] });
  try {
    const access = login();
    render(<CouncilAttachments access={{ ...access, open: async () => ({ ...await access.open(), check }) }} />);
    await act(async () => click('Check invitations'));
    choose();
    await act(async () => click('Join Council'));
    await act(async () => click('Shared Space Report'));
    await act(async () => click('Open shared attachment'));
    click('Check result');
    expect(screen.getByText('Checking result…')).toBeVisible();
    act(() => vi.advanceTimersByTime(31000));
    expect(screen.queryByText('Report tools')).toBeNull();
    await act(async () => resolve({ activations: 42, model_calls: 0 }));
    expect(screen.queryByText('Activity')).toBeNull();
    expect(screen.queryByText('Check result')).toBeNull();
  } finally {
    vi.useRealTimers();
  }
});

it('does not claim that a failed revoke succeeded or keep the stale action', async () => {
  const check = grant();
  await opened({ ...check, revoke: async () => false });
  click('Revoke access');
  await screen.findByText('Could not confirm revocation');
  expect(screen.queryByText('Access revoked')).toBeNull();
  expect(screen.queryByText('Check result')).toBeNull();
  expect(check.run).not.toHaveBeenCalled();
});

it('opens the chosen private transcript alongside the protected composer only after selection', async () => {
  const history = vi.fn(async () => ({ title: 'Second session', messages: [
    { turn_id: 'turn1', question: 'Private question', answer: 'Earlier answer' },
  ] }));
  const access = { ...login(), history, ask: vi.fn(async () => 'New answer') };
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByText('Attach to Second session');
  expect(history).not.toHaveBeenCalled();
  expect(screen.getByRole('list', { name: 'Your linked sessions' })).toBeVisible();
  click('Attach to Second session');
  const pane = await screen.findByRole('region', { name: 'Second session' });
  expect(await within(pane).findByText('Earlier answer')).toBeVisible();
  expect(history).toHaveBeenCalledExactlyOnceWith('second');
  expect(within(pane).getByRole('textbox')).toHaveAttribute('contenteditable');
  typeQuestion('Check now');
  expect(access.ask).not.toHaveBeenCalled();
  click('Send to agent');
  const answer = await within(pane).findByText('New answer');
  expect(answer.closest('[data-turn-id]')).toHaveTextContent('Check now');
  click('Back to attachment');
  expect(screen.queryByText('Private question')).toBeNull();
});

it('does not present a composer when the selected private session has disappeared', async () => {
  const access = { ...login(), history: async () => { throw new Error('private'); }, ask: vi.fn() };
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  fireEvent.click(await screen.findByText('Attach to Second session'));
  await screen.findByText('Session unavailable');
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(access.ask).not.toHaveBeenCalled();
});
