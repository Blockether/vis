// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import * as artifacts from '../lib/artifact-share';
import { afterEach, expect, it, vi } from 'vitest';
import { PersonalAttachments, type GuestAttachmentAccess, type PersonalAttachmentAccess } from './PersonalAttachments';

afterEach(cleanup);

function payload(value: string, filename = 'result.txt', media_type = 'text/plain') {
  return { filename, media_type, version: 1, size: value.length, base64: btoa(value) };
}

async function readText(value: string) {
  fireEvent.click(await screen.findByRole('button', { name: 'Open result.txt' }));
  await screen.findByText(value);
  click('Close result.txt');
}

function access(): PersonalAttachmentAccess {
  return {
    personal: 'home',
    save: vi.fn().mockResolvedValue('result.txt'),
    shared: { project: 'shared', name: 'Analytics', paths: ['report'], owner: 'Alice', selection: 'first-listing' },
    preview: vi.fn().mockResolvedValue(payload('private result')),
  };
}

const editor = () => screen.getByRole('textbox', { name: 'Markdown' }) as HTMLTextAreaElement;
const click = (name: string) => fireEvent.click(screen.getByRole('button', { name }));

function createMarkdown() {
  click('Attach');
  click('Markdown');
}

it('checks shared projects on request without sending or losing the draft', async () => {
  const discover = vi.fn().mockResolvedValueOnce(null).mockRejectedValueOnce(new Error('/private/path'))
    .mockResolvedValue(access().shared);
  const host = { ...access(), shared: undefined, discover };
  render(<PersonalAttachments access={host} />);
  createMarkdown();
  fireEvent.change(editor(), { target: { value: 'private draft' } });
  expect(discover).not.toHaveBeenCalled();
  click('Check shared projects');
  await screen.findByText('No shared projects');
  expect(editor().value).toBe('private draft');
  click('Check shared projects');
  await screen.findByText('Project unavailable');
  expect(screen.queryByText('/private/path')).toBeNull();
  expect(editor().value).toBe('private draft');
  click('Check shared projects');
  await screen.findByText('Analytics / report');
  expect(screen.queryByText('Check shared projects')).toBeNull();
  expect(discover.mock.calls).toEqual([[], [], []]);
  expect(host.save).not.toHaveBeenCalled();
  expect(host.preview).not.toHaveBeenCalled();
  expect(editor().value).toBe('private draft');
  vi.mocked(host.preview).mockRejectedValueOnce(new Error('denied'));
  click('Analytics / report');
  await screen.findByText('Project unavailable');
  expect(host.preview).toHaveBeenCalledWith('shared', 'report', 'first-listing');
  expect(screen.queryByText('Analytics / report')).toBeNull();
  expect(editor().value).toBe('private draft');
  click('Check shared projects');
  await screen.findByText('Analytics / report');
});

it('blocks duplicate checks and discards late project names after login changes', async () => {
  type Result = NonNullable<PersonalAttachmentAccess['shared']> | null;
  let resolve!: (file: Result) => void;
  const discover = vi.fn(() => new Promise<Result>(done => { resolve = done; }));
  const host = { ...access(), shared: undefined, discover };
  const view = render(<PersonalAttachments access={host} />);
  click('Check shared projects');
  click('Check shared projects');
  expect(discover).toHaveBeenCalledTimes(1);
  expect(screen.getByRole('button', { name: 'Attach' })).toBeDisabled();
  view.rerender(<PersonalAttachments access={{ ...host }} />);
  await act(async () => resolve(access().shared ?? null));
  expect(screen.getByRole('button', { name: 'Attach' })).toBeEnabled();
  expect(screen.queryByText('Analytics / report')).toBeNull();
});

it('drops drafts, file names and late replies on login replacement', async () => {
  const first = access();
  let resolve!: (value: ReturnType<typeof payload>) => void;
  first.preview = () => new Promise(done => { resolve = done; });
  const view = render(<PersonalAttachments access={first} />);
  createMarkdown();
  fireEvent.change(editor(), { target: { value: 'draft' } });
  click('Save Markdown attachment');
  await screen.findByText('Attachment saved');
  createMarkdown();
  fireEvent.change(editor(), { target: { value: 'secret' } });
  click('Analytics / report');
  view.rerender(<PersonalAttachments access={{ ...access(), shared: undefined }} />);
  await act(async () => resolve(payload('old report', 'old.txt')));
  expect(screen.queryByRole('textbox')).toBeNull();
  createMarkdown();
  expect(editor().value).toBe('');
  expect(screen.queryByRole('button', { name: 'Open old.txt' })).toBeNull();
  expect(screen.queryByText('Analytics / report')).toBeNull();
  expect(screen.queryByText('Open saved attachment')).toBeNull();
});

it('keeps Personal usable after a shared preview is denied', async () => {
  const host = access();
  vi.mocked(host.preview).mockRejectedValueOnce(new Error('/private/path'));
  render(<PersonalAttachments access={host} />);
  createMarkdown();
  fireEvent.change(editor(), { target: { value: 'result' } });
  click('Save Markdown attachment');
  await screen.findByText('Attachment saved');
  click('Analytics / report');
  await screen.findByText('Project unavailable');
  expect(screen.queryByText('Analytics / report')).toBeNull();
  expect(screen.queryByText('/private/path')).toBeNull();
  click('Open saved attachment');
  await readText('private result');
  expect(host.preview).toHaveBeenLastCalledWith('home', 'result.txt');
});

function sharing() {
  return {
    recipient: 'Alice',
    invite: vi.fn().mockResolvedValue(undefined),
    status: vi.fn().mockResolvedValue('joined'),
    review: vi.fn().mockResolvedValue({ ticket: 'once', attachment: payload('Saved bytes') }),
    cancel: vi.fn().mockResolvedValue(undefined),
    send: vi.fn().mockRejectedValueOnce(new Error('/private/path')).mockResolvedValue(undefined),
  };
}

async function save(text: string) {
  createMarkdown();
  fireEvent.change(editor(), { target: { value: text } });
  click('Save Markdown attachment');
  await screen.findByText('Attachment saved');
}

it('keeps attachments private and usable while the invitation is pending or declined', async () => {
  const council = sharing();
  council.invite.mockRejectedValueOnce(new Error('/private/path'));
  council.status.mockRejectedValueOnce(new Error('/private/path'))
    .mockResolvedValueOnce('pending').mockResolvedValueOnce('declined');
  render(<PersonalAttachments access={{ ...access(), council }} />);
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
  click('Open saved attachment');
  await readText('private result');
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
  const view = render(<PersonalAttachments access={{ ...access(), council }} />);
  await save('draft');
  click('Invite Alice to Council');
  await screen.findByText('Check invitation');
  click('Check invitation');
  await screen.findByText('Review for Alice');
  const review = async () => {
    click('Review for Alice');
    await screen.findByRole('button', { name: 'Open result.txt' });
    await readText('Saved bytes');
    expect(council.review).toHaveBeenCalledWith('result.txt');
  };
  await review();
  expect(screen.getByRole('button', { name: 'Attach' })).toBeDisabled();
  click('Cancel');
  expect(screen.queryByRole('button', { name: 'Open result.txt' })).toBeNull();
  expect(council.cancel).toHaveBeenCalledWith('once');
  await act(async () => {});
  createMarkdown();
  fireEvent.change(editor(), { target: { value: 'new draft' } });
  expect(screen.queryByText('Send to Alice')).toBeNull();
  click('Cancel');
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
  view.rerender(<PersonalAttachments access={{ ...access(), council }} />);
  expect(screen.queryByRole('button', { name: 'Open result.txt' })).toBeNull();
  expect(screen.queryByText('Send to Alice')).toBeNull();
  await save('private');
  expect(screen.queryByText('Review for Alice')).toBeNull();
  expect(screen.getByText('Invite Alice to Council')).toBeTruthy();
});

function reports() {
  const grant = { provider: 'Report tools', expires_at: Date.now() + 30000 };
  const council = {
    ...sharing(),
    review: vi.fn().mockResolvedValue({ ticket: 'original', attachment: payload('Saved bytes'), check: grant }),
    send: vi.fn().mockResolvedValue(undefined),
    revokeCheck: vi.fn().mockResolvedValue(true),
  };
  return { grant, council };
}

async function startReview(council: NonNullable<PersonalAttachmentAccess['council']>) {
  const view = render(<PersonalAttachments access={{ ...access(), council }} />);
  await save('draft');
  click('Invite Alice to Council');
  await screen.findByText('Check invitation');
  click('Check invitation');
  await screen.findByText('Review for Alice');
  click('Review for Alice');
  await screen.findByRole('button', { name: 'Open result.txt' });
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
  await screen.findByRole('button', { name: 'Open result.txt' });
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
  createMarkdown();
  fireEvent.change(editor(), { target: { value: 'private draft' } });
  const button = screen.getByRole('button', { name: 'Revoke report check' });
  fireEvent.click(button);
  fireEvent.click(button);
  await screen.findByText('Report check revoked');
  expect(council.revokeCheck).toHaveBeenCalledExactlyOnceWith('original');
  expect(editor()).toHaveValue('private draft');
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
  view.rerender(<PersonalAttachments access={access()} />);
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
    council.review.mockResolvedValue({ ticket: 'ticket', attachment: payload('Saved bytes'), check: { ...grant, ...patch } });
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
  await screen.findByRole('button', { name: 'Open result.txt' });
  expect(permission()).not.toBeChecked();
  fireEvent.click(permission());
  click('Send to Alice');
  await screen.findByText('Sent to Alice');
  expect(council.send).toHaveBeenLastCalledWith('original', true);
  expect(screen.queryByText('Revoke report check')).toBeNull();
});

it('never sends on the trailing mouse click that opens a review', async () => {
  const { council } = reports();
  render(<PersonalAttachments access={{ ...access(), council }} />);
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
  await screen.findByRole('button', { name: 'Open result.txt' });
  expect(council.review).toHaveBeenCalledTimes(1);
  expect(council.send).not.toHaveBeenCalled();
});

it('uses the conversation image viewer for a project attachment', async () => {
  const host = access();
  vi.mocked(host.preview).mockResolvedValue(payload('image', 'plot.png', 'image/png'));
  render(<PersonalAttachments access={host} />);
  expect(screen.getByRole('region', { name: 'Personal attachments' })).toBeVisible();
  click('Analytics / report');
  fireEvent.click(await screen.findByText('Image #1'));
  expect(screen.getByAltText('plot.png')).toHaveAttribute('src', 'data:image/png;base64,aW1hZ2U=');
});

it.each([true, false])('validates a non-text attachment before sharing, valid=%s', async valid => {
  const { council } = reports();
  const attachment = payload('zip', valid ? 'result.zip' : '../result.zip', 'application/zip');
  council.review.mockResolvedValue({ ticket: 'archive', attachment });
  render(<PersonalAttachments access={{ ...access(), council }} />);
  await save('draft');
  click('Invite Alice to Council');
  await screen.findByText('Check invitation');
  click('Check invitation');
  await screen.findByText('Review for Alice');
  click('Review for Alice');
  if (valid) {
    expect(await screen.findByRole('button', { name: 'Download result.zip' })).toBeVisible();
    expect(council.send).not.toHaveBeenCalled();
    click('Send to Alice');
    await screen.findByText('Sent to Alice');
    expect(council.send).toHaveBeenCalledExactlyOnceWith('archive');
  } else {
    await screen.findByText('Sharing unavailable');
    expect(screen.queryByText('Send to Alice')).toBeNull();
    expect(council.send).not.toHaveBeenCalled();
    expect(screen.queryByText(/result.zip/)).toBeNull();
  }
});

it('offers Markdown creation and text file import and discards cancelled edits', () => {
  const host = access();
  render(<PersonalAttachments access={host} />);
  expect(screen.queryByRole('textbox')).toBeNull();
  click('Attach');
  expect(screen.getByRole('button', { name: 'Text file' })).toBeVisible();
  expect(screen.queryByText('Audio')).toBeNull();
  click('Markdown');
  fireEvent.change(editor(), { target: { value: 'discard' } });
  click('Cancel');
  expect(screen.queryByRole('textbox')).toBeNull();
  createMarkdown();
  expect(editor()).toHaveValue('');
  expect(host.save).not.toHaveBeenCalled();
});

function selectFile(file: File) {
  click('Attach');
  click('Text file');
  const input = screen.getByLabelText('Choose text file');
  expect(input).toHaveAttribute('accept', '.txt');
  fireEvent.change(input, { target: { files: [file] } });
}

it('previews imported UTF-8 before saving through the same private action', async () => {
  const host = access();
  render(<PersonalAttachments access={host} />);
  selectFile(new File(['Łódź'], 'raport.TXT', { type: 'text/plain' }));
  expect(await screen.findByRole('textbox', { name: 'Text' })).toHaveValue('Łódź');
  expect(host.save).not.toHaveBeenCalled();
  click('Save text attachment');
  await screen.findByText('Attachment saved');
  expect(host.save).toHaveBeenCalledExactlyOnceWith('Łódź', 'text');
  expect(screen.queryByRole('textbox')).toBeNull();
});

it.each([
  new File(['report'], 'report.csv'),
  new File([new Uint8Array([0xc3, 0x28])], 'invalid.txt'),
  new File(['nul\0text'], 'invalid.txt'),
  new File([new Uint8Array(2 * 1024 * 1024 + 1).fill(65)], 'large.txt'),
  new File([], 'empty.txt'),
])('does not save invalid text files %#', async file => {
  const host = access();
  render(<PersonalAttachments access={host} />);
  selectFile(file);
  await screen.findByRole('alert');
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(host.save).not.toHaveBeenCalled();
});

it('blocks sharing a previous attachment while reading a replacement', async () => {
  const council = sharing();
  render(<PersonalAttachments access={{ ...access(), council }} />);
  await save('previous');
  selectFile(new File(['replacement'], 'new.txt'));
  expect(screen.getByRole('button', { name: 'Invite Alice to Council' })).toBeDisabled();
  expect(await screen.findByRole('textbox', { name: 'Text' })).toHaveValue('replacement');
  expect(screen.queryByText('Invite Alice to Council')).toBeNull();
  expect(council.invite).not.toHaveBeenCalled();
});

it('saves Markdown by default and offers a separate one-use check on the reviewed attachment', async () => {
  const { council, grant } = reports();
  const host = { ...access(), council };
  const markdown = '# Report';
  vi.mocked(host.save).mockResolvedValue('report.md');
  council.review.mockResolvedValue({
    ticket: 'markdown-review', attachment: payload(markdown, 'report.md', 'text/markdown'), check: grant,
  });
  render(<PersonalAttachments access={host} />);
  await save(markdown);
  expect(host.save).toHaveBeenCalledExactlyOnceWith(markdown, 'markdown');
  click('Invite Alice to Council');
  await screen.findByText('Check invitation');
  click('Check invitation');
  await screen.findByText('Review for Alice');
  click('Review for Alice');
  fireEvent.click(await screen.findByRole('button', { name: 'Open report.md' }));
  expect(council.review).toHaveBeenCalledExactlyOnceWith('report.md');
  click('Close report.md');
  expect(council.send).not.toHaveBeenCalled();
  expect(permission()).not.toBeChecked();
  fireEvent.click(permission());
  click('Send to Alice');
  await screen.findByText('Sent to Alice');
  expect(council.send).toHaveBeenCalledExactlyOnceWith('markdown-review', true);
});

it('drops the shared preview on denial and returns to the private draft and saved attachment', async () => {
  const host = access();
  vi.mocked(host.preview)
    .mockResolvedValueOnce(payload('Shared report', 'review.txt'))
    .mockRejectedValueOnce(Object.assign(new Error('/private/path'), { status: 403 }));
  render(<PersonalAttachments access={host} />);
  await save('saved');
  createMarkdown();
  fireEvent.change(editor(), { target: { value: 'private draft' } });
  expect(screen.getByText('Owner · Alice · Read only')).toBeVisible();
  click('Analytics / report');
  await screen.findByRole('button', { name: 'Open review.txt' });
  click('Analytics / report');
  await screen.findByText('Shared project access lost');
  expect(screen.queryByText(/Analytics|Alice|review.txt|private\/path/)).toBeNull();
  click('Return to Personal');
  expect(editor()).toHaveFocus();
  expect(editor()).toHaveValue('private draft');
  expect(screen.queryByText('Shared project access lost')).toBeNull();
  click('Open saved attachment');
  await readText('private result');
  expect(host.preview).toHaveBeenLastCalledWith('home', 'result.txt');
  expect(editor()).toHaveValue('private draft');
});

it('does not report a withdrawn grant on connection errors', async () => {
  const host = access();
  vi.mocked(host.preview).mockRejectedValueOnce(new TypeError('Network failure'));
  render(<PersonalAttachments access={host} />);
  click('Analytics / report');
  await screen.findByText('Project unavailable');
  expect(screen.queryByText('Shared project access lost')).toBeNull();
  expect(screen.queryByText('Return to Personal')).toBeNull();
  expect(screen.queryByText(/Analytics|Alice|Network failure/)).toBeNull();
});

it('requires a new listing after withdrawal even when the path returns', async () => {
  const host = access();
  const fresh = { ...host.shared!, selection: 'new-listing' };
  const discover = vi.fn(async () => fresh);
  vi.mocked(host.preview).mockRejectedValueOnce(Object.assign(new Error('Denied'), { status: 403 }));
  render(<PersonalAttachments access={{ ...host, discover }} />);
  click('Analytics / report');
  await screen.findByText('Shared project access lost');
  expect(host.preview).toHaveBeenCalledWith('shared', 'report', 'first-listing');
  expect(discover).not.toHaveBeenCalled();
  click('Check shared projects');
  await screen.findByText('Analytics / report');
  click('Analytics / report');
  await readText('private result');
  expect(host.preview).toHaveBeenLastCalledWith('shared', 'report', 'new-listing');
});

it('never refreshes a missing selection implicitly', async () => {
  const host = access();
  const shared = { ...host.shared!, selection: '' };
  render(<PersonalAttachments access={{ ...host, shared }} />);
  click('Analytics / report');
  await screen.findByText('Project unavailable');
  expect(host.preview).not.toHaveBeenCalled();
});

it('filters only listed paths locally and opens the exact nested result with its listing', async () => {
  const host = access();
  const shared = { ...host.shared!, paths: ['report.txt', 'weekly/Overview.md'] };
  const discover = vi.fn(async () => shared);
  render(<PersonalAttachments access={{ ...host, shared: undefined, discover }} />);
  click('Check shared projects');
  await screen.findByText('Analytics / report.txt');
  expect(screen.getByText('Analytics / weekly/Overview.md')).toBeVisible();
  expect(screen.getAllByText('Owner · Alice · Read only')).toHaveLength(1);
  const filter = screen.getByRole('textbox', { name: 'Filter shared files' });
  fireEvent.change(filter, { target: { value: 'absent' } });
  expect(screen.getByText('No matching files')).toBeVisible();
  expect(screen.queryByText(/Analytics \//)).toBeNull();
  fireEvent.change(filter, { target: { value: 'overVIEW' } });
  expect(screen.queryByText('Analytics / report.txt')).toBeNull();
  expect(discover).toHaveBeenCalledTimes(1);
  expect(host.preview).not.toHaveBeenCalled();
  click('Analytics / weekly/Overview.md');
  await readText('private result');
  expect(host.preview).toHaveBeenCalledExactlyOnceWith('shared', 'weekly/Overview.md', 'first-listing');
});

it('drops all paths and filter on denial and starts the next listing unfiltered', async () => {
  const host = access();
  const shared = { ...host.shared!, paths: ['report.txt', 'plans.md'] };
  const discover = vi.fn(async () => ({ ...shared, selection: 'fresh' }));
  vi.mocked(host.preview).mockRejectedValueOnce(Object.assign(new Error('Denied'), { status: 403 }));
  render(<PersonalAttachments access={{ ...host, shared, discover }} />);
  const filter = () => screen.getByRole('textbox', { name: 'Filter shared files' });
  fireEvent.change(filter(), { target: { value: 'plans' } });
  click('Analytics / plans.md');
  await screen.findByText('Shared project access lost');
  expect(screen.queryByRole('textbox', { name: 'Filter shared files' })).toBeNull();
  expect(screen.queryByText(/Analytics|Alice|plans|report/)).toBeNull();
  click('Check shared projects');
  await screen.findByText('Analytics / report.txt');
  expect(filter()).toHaveValue('');
  expect(screen.getByText('Analytics / plans.md')).toBeVisible();
});

it('never offers unsafe paths and deduplicates authorized file names', () => {
  const host = access();
  const paths = ['ok.txt', 'ok.txt', '', '.', '..', '/private', 'a/../b', 'a/./b', 'a//b', 'a/',
    'C:x', 'a\\b', 'a\0b', 'a\tb', 'a/.VIS-NOTE-temp', 'a\u202eb', 'ą'.repeat(2049)];
  render(<PersonalAttachments access={{ ...host, shared: { ...host.shared!, paths } }} />);
  const buttons = screen.getAllByRole('button', { name: /^Analytics/ });
  expect(buttons).toHaveLength(1);
  expect(buttons[0]).toHaveTextContent('Analytics / ok.txt');
  expect(host.preview).not.toHaveBeenCalled();
});

function pendingDownload() {
  let resolve!: (blob: Blob) => void;
  const download = vi.fn(() => new Promise<Blob>(done => { resolve = done; }));
  const host = access();
  const shared = { ...host.shared!, paths: ['report.txt', 'weekly/notes.txt'] };
  const saveFile = vi.spyOn(artifacts, 'downloadArtifact').mockReturnValue('File downloaded.');
  return { host: { ...host, shared, download }, saveFile, finish: () => resolve(new Blob(['data'])) };
}

afterEach(() => { vi.restoreAllMocks(); });

it('shows guests only discovered files and clears withdrawn access without a Personal destination', async () => {
  const guest: GuestAttachmentAccess = {
    personal: null,
    discover: vi.fn().mockResolvedValueOnce(null).mockResolvedValueOnce(access().shared),
    preview: vi.fn().mockResolvedValueOnce(payload('Shared report', 'review.txt'))
      .mockRejectedValueOnce(Object.assign(new Error('/private/path'), { status: 403 })),
  };
  const view = render(<PersonalAttachments access={access()} />);
  createMarkdown();
  fireEvent.change(editor(), { target: { value: 'private draft' } });
  view.rerender(<PersonalAttachments access={guest} />);
  expect(screen.queryByRole('region', { name: /Personal/ })).toBeNull();
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(screen.getAllByRole('button')).toHaveLength(1);
  click('Check shared projects');
  await screen.findByText('No shared projects');
  expect(screen.queryByText(/Analytics|Alice/)).toBeNull();
  click('Check shared projects');
  await screen.findByText('Owner · Alice · Read only');
  expect(screen.queryByRole('button', { name: /^Download / })).toBeNull();
  click('Analytics / report');
  await screen.findByRole('button', { name: 'Open review.txt' });
  expect(guest.preview).toHaveBeenCalledExactlyOnceWith('shared', 'report', 'first-listing');
  click('Analytics / report');
  await screen.findByText('Shared project access lost');
  expect(screen.queryByText(/Personal|Analytics|Alice|review.txt|private\/path/)).toBeNull();
  expect(screen.getAllByRole('button')).toHaveLength(1);
  expect(screen.getByText('Check shared projects')).toBeEnabled();
});

it('permits guest downloads only through the granted selection without creation controls', async () => {
  const { host, saveFile, finish } = pendingDownload();
  const guest: GuestAttachmentAccess = {
    personal: null, shared: host.shared, preview: host.preview, download: host.download,
  };
  render(<PersonalAttachments access={guest} />);
  expect(screen.queryByRole('button', { name: 'Attach' })).toBeNull();
  click('Download weekly/notes.txt');
  expect(host.download).toHaveBeenCalledExactlyOnceWith('shared', 'weekly/notes.txt', 'first-listing');
  await act(async () => finish());
  expect(saveFile).toHaveBeenCalledExactlyOnceWith(expect.any(Blob), 'notes.txt');
});

it('only offers download with explicit access and saves one requested file using its basename', async () => {
  const { host, saveFile, finish } = pendingDownload();
  const page = render(<PersonalAttachments access={access()} />);
  expect(screen.queryByRole('button', { name: /^Download / })).toBeNull();
  page.rerender(<PersonalAttachments access={host} />);
  expect(host.download).not.toHaveBeenCalled();
  click('Download weekly/notes.txt');
  expect(screen.getByRole('button', { name: 'Download report.txt' })).toBeDisabled();
  click('Download weekly/notes.txt');
  expect(host.download).toHaveBeenCalledExactlyOnceWith('shared', 'weekly/notes.txt', 'first-listing');
  expect(host.preview).not.toHaveBeenCalled();
  expect(saveFile).not.toHaveBeenCalled();
  await act(async () => finish());
  expect(saveFile).toHaveBeenCalledExactlyOnceWith(await host.download.mock.results[0].value, 'notes.txt');
});

it.each(['switch', 'logout'])('discards late downloaded bytes after %s', async operation => {
  const { host, saveFile, finish } = pendingDownload();
  const page = render(<PersonalAttachments access={host} />);
  click('Download report.txt');
  if (operation === 'logout') page.unmount();
  else page.rerender(<PersonalAttachments access={access()} />);
  await act(async () => finish());
  expect(host.download).toHaveBeenCalledTimes(1);
  expect(saveFile).not.toHaveBeenCalled();
});

it('clears names, preview and filter after denied download while retaining the private draft', async () => {
  const { host, saveFile } = pendingDownload();
  host.download.mockRejectedValueOnce(Object.assign(new Error('/private/path'), { status: 403 }));
  render(<PersonalAttachments access={host} />);
  createMarkdown();
  fireEvent.change(editor(), { target: { value: 'local draft' } });
  click('Analytics / report.txt');
  await screen.findByRole('button', { name: 'Open result.txt' });
  click('Download report.txt');
  await screen.findByText('Shared project access lost');
  expect(screen.queryByText(/Analytics|Alice|result.txt|private\/path/)).toBeNull();
  expect(screen.queryByRole('textbox', { name: 'Filter shared files' })).toBeNull();
  expect(screen.queryByRole('button', { name: /^Download / })).toBeNull();
  expect(saveFile).not.toHaveBeenCalled();
  click('Return to Personal');
  expect(editor()).toHaveValue('local draft');
});

it('never downloads through an invalid listing selection', async () => {
  const { host, saveFile } = pendingDownload();
  host.shared.selection = '';
  render(<PersonalAttachments access={host} />);
  click('Download report.txt');
  await screen.findByText('Project unavailable');
  expect(host.download).not.toHaveBeenCalled();
  expect(saveFile).not.toHaveBeenCalled();
});
