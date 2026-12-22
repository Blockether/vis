// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { PersonalNotes, type NoteAccess } from './PersonalNotes';

afterEach(cleanup);

function access(): NoteAccess {
  return {
    personal: 'home',
    save: vi.fn().mockResolvedValue('result.txt'),
    shared: { project: 'shared', name: 'Analytics', path: 'report' },
    preview: vi.fn().mockResolvedValue('private result'),
  };
}

const note = () => screen.getByRole('textbox') as HTMLTextAreaElement;
const click = (name: string) => fireEvent.click(screen.getByRole('button', { name }));

it('checks shared projects on request without sending or losing the draft', async () => {
  const discover = vi.fn().mockResolvedValueOnce(null).mockRejectedValueOnce(new Error('/private/path'))
    .mockResolvedValue(access().shared);
  const host = { ...access(), shared: undefined, discover };
  render(<PersonalNotes access={host} />);
  fireEvent.change(note(), { target: { value: 'private draft' } });
  expect(discover).not.toHaveBeenCalled();
  click('Check shared projects');
  await screen.findByText('No shared projects');
  expect(note().value).toBe('private draft');
  click('Check shared projects');
  await screen.findByText('Project unavailable');
  expect(screen.queryByText('/private/path')).toBeNull();
  expect(note().value).toBe('private draft');
  click('Check shared projects');
  await screen.findByText('Analytics / report');
  expect(screen.queryByText('Check shared projects')).toBeNull();
  expect(discover.mock.calls).toEqual([[], [], []]);
  expect(host.save).not.toHaveBeenCalled();
  expect(host.preview).not.toHaveBeenCalled();
  expect(note().value).toBe('private draft');
  vi.mocked(host.preview).mockRejectedValueOnce(new Error('denied'));
  click('Analytics / report');
  await screen.findByText('Project unavailable');
  expect(host.preview).toHaveBeenCalledWith('shared', 'report');
  expect(screen.queryByText('Analytics / report')).toBeNull();
  expect(note().value).toBe('private draft');
  click('Check shared projects');
  await screen.findByText('Analytics / report');
});

it('blocks duplicate checks and discards late project names after login changes', async () => {
  type Result = NonNullable<NoteAccess['shared']> | null;
  let resolve!: (file: Result) => void;
  const discover = vi.fn(() => new Promise<Result>(done => { resolve = done; }));
  const host = { ...access(), shared: undefined, discover };
  const view = render(<PersonalNotes access={host} />);
  click('Check shared projects');
  click('Check shared projects');
  expect(discover).toHaveBeenCalledTimes(1);
  expect(note().disabled).toBe(true);
  view.rerender(<PersonalNotes access={{ ...host }} />);
  await act(async () => resolve(access().shared ?? null));
  expect(note().disabled).toBe(false);
  expect(screen.queryByText('Analytics / report')).toBeNull();
});

it('drops drafts, file names and late replies on login replacement', async () => {
  const first = access();
  let resolve!: (value: string) => void;
  first.preview = () => new Promise(done => { resolve = done; });
  const view = render(<PersonalNotes access={first} />);
  fireEvent.change(note(), { target: { value: 'draft' } });
  click('Save note');
  await screen.findByText('Note saved');
  fireEvent.change(note(), { target: { value: 'secret' } });
  click('Analytics / report');
  view.rerender(<PersonalNotes access={{ ...access(), shared: undefined }} />);
  await act(async () => resolve('old report'));
  expect(note().value).toBe('');
  expect(screen.queryByText('old report')).toBeNull();
  expect(screen.queryByText('Analytics / report')).toBeNull();
  expect(screen.queryByText('Open saved note')).toBeNull();
});

it('keeps Personal usable after a shared preview is denied', async () => {
  const host = access();
  vi.mocked(host.preview).mockRejectedValueOnce(new Error('/private/path'));
  render(<PersonalNotes access={host} />);
  fireEvent.change(note(), { target: { value: 'result' } });
  click('Save note');
  await screen.findByText('Note saved');
  click('Analytics / report');
  await screen.findByText('Project unavailable');
  expect(screen.queryByText('Analytics / report')).toBeNull();
  expect(screen.queryByText('/private/path')).toBeNull();
  click('Open saved note');
  await screen.findByText('private result');
  expect(host.preview).toHaveBeenLastCalledWith('home', 'result.txt');
});

function sharing() {
  return {
    recipient: 'Alice',
    invite: vi.fn().mockResolvedValue(undefined),
    status: vi.fn().mockResolvedValue('joined'),
    review: vi.fn().mockResolvedValue({ ticket: 'once', text: 'Saved bytes' }),
    cancel: vi.fn().mockResolvedValue(undefined),
    send: vi.fn().mockRejectedValueOnce(new Error('/private/path')).mockResolvedValue(undefined),
  };
}

async function save(text: string) {
  fireEvent.change(note(), { target: { value: text } });
  click('Save note');
  await screen.findByText('Note saved');
}

it('keeps notes private and usable while the invitation is pending or declined', async () => {
  const council = sharing();
  council.invite.mockRejectedValueOnce(new Error('/private/path'));
  council.status.mockRejectedValueOnce(new Error('/private/path'))
    .mockResolvedValueOnce('pending').mockResolvedValueOnce('declined');
  render(<PersonalNotes access={{ ...access(), council }} />);
  await save('draft');
  expect(council.invite).not.toHaveBeenCalled();
  expect(screen.queryByText('Review for Alice')).toBeNull();
  click('Invite Alice to Council');
  await screen.findByText('Sharing unavailable');
  expect(screen.queryByText('/private/path')).toBeNull();
  click('Invite Alice to Council');
  await screen.findByText('Check invitation');
  click('Check invitation');
  await screen.findByText('Sharing unavailable');
  expect(screen.queryByText('Review for Alice')).toBeNull();
  click('Check invitation');
  await screen.findByText('Invitation pending');
  await save('revised');
  click('Open saved note');
  await screen.findByText('private result');
  click('Check invitation');
  await screen.findByText('Invitation declined');
  expect(screen.queryByText('Check invitation')).toBeNull();
  expect(screen.queryByText('Review for Alice')).toBeNull();
  click('Invite Alice to Council');
  await screen.findByText('Check invitation');
  click('Check invitation');
  await screen.findByText('Review for Alice');
  expect(council.review).not.toHaveBeenCalled();
  expect(council.send).not.toHaveBeenCalled();
});

it('requires a fresh review after cancellation, edits and a denied send', async () => {
  const council = sharing();
  const view = render(<PersonalNotes access={{ ...access(), council }} />);
  await save('draft');
  click('Invite Alice to Council');
  await screen.findByText('Check invitation');
  click('Check invitation');
  await screen.findByText('Review for Alice');
  const review = async () => {
    click('Review for Alice');
    await screen.findByText('Saved bytes');
    expect(council.review).toHaveBeenCalledWith('result.txt');
  };
  await review();
  expect(note().disabled).toBe(true);
  click('Cancel');
  expect(screen.queryByText('Saved bytes')).toBeNull();
  expect(council.cancel).toHaveBeenCalledWith('once');
  await act(async () => {});
  fireEvent.change(note(), { target: { value: 'new draft' } });
  expect(screen.queryByText('Send to Alice')).toBeNull();
  fireEvent.change(note(), { target: { value: '' } });
  await review();
  expect(council.send).not.toHaveBeenCalled();
  click('Send to Alice');
  await screen.findByText('Sharing unavailable');
  expect(screen.queryByText('Send to Alice')).toBeNull();
  expect(council.send).toHaveBeenCalledWith('once');
  await review();
  const confirm = screen.getByRole('button', { name: 'Send to Alice' });
  fireEvent.click(confirm);
  fireEvent.click(confirm);
  await screen.findByText('Sent to Alice');
  expect(council.send).toHaveBeenCalledTimes(2);
  await review();
  view.rerender(<PersonalNotes access={{ ...access(), council }} />);
  expect(screen.queryByText('Saved bytes')).toBeNull();
  expect(screen.queryByText('Send to Alice')).toBeNull();
  await save('private');
  expect(screen.queryByText('Review for Alice')).toBeNull();
  expect(screen.getByText('Invite Alice to Council')).toBeTruthy();
});

function reports() {
  const grant = { provider: 'Report tools', expires_at: Date.now() + 30000 };
  const council = {
    ...sharing(),
    review: vi.fn().mockResolvedValue({ ticket: 'original', text: 'Saved bytes', check: grant }),
    send: vi.fn().mockResolvedValue(undefined),
    revokeCheck: vi.fn().mockResolvedValue(true),
  };
  return { grant, council };
}

async function startReview(council: NonNullable<NoteAccess['council']>) {
  const view = render(<PersonalNotes access={{ ...access(), council }} />);
  await save('draft');
  click('Invite Alice to Council');
  await screen.findByText('Check invitation');
  click('Check invitation');
  await screen.findByText('Review for Alice');
  click('Review for Alice');
  await screen.findByText('Saved bytes');
  return view;
}

const permission = () => screen.getByRole('checkbox', { name: 'Allow one report check' });

it('keeps sending separate from permission and resets consent after cancellation', async () => {
  const { grant, council } = reports();
  await startReview(council);
  expect(permission()).not.toBeChecked();
  expect(screen.getByText('Report tools')).toBeVisible();
  expect(screen.getByText(/Alice can check this attachment once/)).toBeVisible();
  expect(document.querySelector('time')).toHaveAttribute('datetime', new Date(grant.expires_at).toISOString());
  fireEvent.click(permission());
  click('Cancel');
  await screen.findByText('Review for Alice');
  click('Review for Alice');
  await screen.findByText('Saved bytes');
  expect(permission()).not.toBeChecked();
  click('Send to Alice');
  await screen.findByText('Sent to Alice');
  expect(council.send).toHaveBeenCalledExactlyOnceWith('original', false);
  expect(screen.queryByText('Revoke report check')).toBeNull();
});

it('revokes only the reviewed ticket while keeping the next draft', async () => {
  const { council } = reports();
  await startReview(council);
  fireEvent.click(permission());
  click('Send to Alice');
  await screen.findByText('Sent to Alice');
  expect(council.send).toHaveBeenCalledExactlyOnceWith('original', true);
  await save('new version');
  fireEvent.change(note(), { target: { value: 'private draft' } });
  const button = screen.getByRole('button', { name: 'Revoke report check' });
  fireEvent.click(button);
  fireEvent.click(button);
  await screen.findByText('Report check revoked');
  expect(council.revokeCheck).toHaveBeenCalledExactlyOnceWith('original');
  expect(note()).toHaveValue('private draft');
  expect(screen.queryByText('Revoke report check')).toBeNull();
});

it('does not claim a revoke succeeded after denial and drops it on login change', async () => {
  const { council } = reports();
  council.revokeCheck.mockResolvedValue(false);
  const view = await startReview(council);
  fireEvent.click(permission());
  click('Send to Alice');
  await screen.findByText('Sent to Alice');
  click('Revoke report check');
  await screen.findByText('Could not confirm revocation');
  expect(screen.queryByText('Report check revoked')).toBeNull();
  view.rerender(<PersonalNotes access={access()} />);
  expect(screen.queryByText('Revoke report check')).toBeNull();
});

it('rejects a stale opt-in before the expiry timer runs', async () => {
  const { grant, council } = reports();
  await startReview(council);
  fireEvent.click(permission());
  vi.useFakeTimers({ toFake: ['Date'] });
  try {
    vi.setSystemTime(grant.expires_at);
    click('Send to Alice');
    expect(council.send).not.toHaveBeenCalled();
    expect(screen.queryByText('Revoke report check')).toBeNull();
  } finally {
    vi.useRealTimers();
  }
});

it.each([{ expires_at: 1 }, { provider: '  ' }, { provider: 'A\u202eB' }])(
  'never offers invalid report grants %#', async patch => {
    const { council, grant } = reports();
    council.review.mockResolvedValue({ ticket: 'ticket', text: 'Saved bytes', check: { ...grant, ...patch } });
    await startReview(council);
    expect(screen.queryByRole('checkbox')).toBeNull();
    click('Send to Alice');
    await screen.findByText('Sent to Alice');
    expect(council.send).toHaveBeenCalledExactlyOnceWith('ticket', false);
  },
);

it('requires fresh consent after a failed send and works without revoke authority', async () => {
  const { council } = reports();
  council.send.mockRejectedValueOnce(new Error('private'));
  await startReview({ ...council, revokeCheck: undefined });
  fireEvent.click(permission());
  click('Send to Alice');
  await screen.findByText('Sharing unavailable');
  expect(screen.queryByText('private')).toBeNull();
  click('Review for Alice');
  await screen.findByText('Saved bytes');
  expect(permission()).not.toBeChecked();
  fireEvent.click(permission());
  click('Send to Alice');
  await screen.findByText('Sent to Alice');
  expect(council.send).toHaveBeenLastCalledWith('original', true);
  expect(screen.queryByText('Revoke report check')).toBeNull();
});

it('never sends on the trailing mouse click that opens a review', async () => {
  const { council } = reports();
  render(<PersonalNotes access={{ ...access(), council }} />);
  await save('draft');
  click('Invite Alice to Council');
  await screen.findByText('Check invitation');
  click('Check invitation');
  const review = await screen.findByRole('button', { name: 'Review for Alice' });
  const mouse = { pointerType: 'mouse', button: 0, clientX: 0, clientY: 0 };
  fireEvent.pointerDown(review, mouse);
  fireEvent.pointerUp(review, mouse);
  await act(async () => {});
  fireEvent.click(review, { detail: 1 });
  await screen.findByText('Saved bytes');
  expect(council.review).toHaveBeenCalledTimes(1);
  expect(council.send).not.toHaveBeenCalled();
});
