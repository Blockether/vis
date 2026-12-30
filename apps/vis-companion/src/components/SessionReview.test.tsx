// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import type { GatewayClient } from '../lib/gateway';
import { SessionActive } from '../lib/session-active';
import { SessionReview } from './SessionReview';

afterEach(cleanup);

const files = [
  { path: 'a.txt', diff: '--- a/a.txt\n+++ b/a.txt\n@@ -1 +8 @@\n-old\n+new', added: 1, removed: 1 },
  { path: 'b.txt', diff: '--- a/b.txt\n+++ b/b.txt\n@@ -5 +5 @@\n-before\n+after', added: 1, removed: 1 },
];
const snapshot = { revision: 'now', checkpoints: [], files, git: { branch: 'main', ahead: 2, behind: 0 } };

async function viewOptions() {
  fireEvent.click(await screen.findByRole('button', { name: 'View options' }));
  return within(screen.getByRole('menu', { name: 'View options' }));
}

it('keeps scope, visible totals, fold and view options in one row outside the diff', async () => {
  const test = { ...files[1], path: 'src/b.test.ts', diff: files[1].diff.replaceAll('b.txt', 'src/b.test.ts') };
  const sessionReview = vi.fn(async () => ({ ...snapshot, files: [files[0], test] }));
  render(<SessionReview client={{ base: 'test', sessionReview }} sid="one-bar" onPrompt={vi.fn()} />);
  const bar = await screen.findByRole('toolbar', { name: 'Diff display' });
  expect(bar.closest('[data-app-surface]')).toBeNull();
  expect(within(bar).getByRole('button', { name: 'Uncommitted' })).toBeVisible();
  expect(bar).toHaveTextContent('main ↑2');
  expect(bar).not.toHaveTextContent('↓0');
  expect(bar.querySelector('.diff-stat')).toHaveTextContent('+2-2');
  expect(screen.queryByText('All files')).toBeNull();
  expect(screen.queryByRole('button', { name: 'Split' })).toBeNull();
  expect(screen.getByText('b.test.ts')).toBeVisible();
  expect(screen.getByText('src')).toBeVisible();
  fireEvent.click(within(bar).getByRole('button', { name: 'Collapse all' }));
  expect(await screen.findByRole('button', { name: 'Unfold a.txt' })).toBeVisible();
  fireEvent.click(within(bar).getByRole('button', { name: 'Expand all' }));
  fireEvent.click(within(bar).getByRole('button', { name: 'View options' }));
  const menu = within(screen.getByRole('menu', { name: 'View options' }));
  expect(menu.getByRole('menuitemradio', { name: 'Unified' })).toBeChecked();
  for (const name of ['Full context', 'File tree', 'Ignore whitespace']) {
    expect(menu.getByRole('menuitemcheckbox', { name })).toBeVisible();
  }
  const wrap = menu.getByRole('menuitemcheckbox', { name: 'Wrap lines' });
  expect(wrap).toBeChecked();
  fireEvent.click(wrap);
  expect(screen.getByRole('region', { name: 'File differences' })).toHaveAttribute('data-wrap', 'false');
  fireEvent.click((await viewOptions()).getByRole('menuitemcheckbox', { name: 'Hide tests' }));
  expect(screen.queryByRole('region', { name: test.path })).toBeNull();
  expect(bar.querySelector('.diff-stat')).toHaveTextContent('+1-1');
  fireEvent.click((await viewOptions()).getByRole('menuitemcheckbox', { name: 'Full context' }));
  await waitFor(() => expect(sessionReview).toHaveBeenLastCalledWith('one-bar', { action: 'read', scope: 'head', full: true }, expect.any(AbortSignal)));
  expect(sessionReview).toHaveBeenCalledTimes(2);
});

function addedLines(revision: string, lines: string[]) {
  const diff = ['--- /dev/null', '+++ b/main.ts', `@@ -0,0 +1,${lines.length} @@`, ...lines.map((text) => `+${text}`)].join('\n');
  return { ...snapshot, revision, files: [{ path: 'main.ts', diff, added: lines.length, removed: 0 }] };
}

it.each(['before', 'during'])('follows a comment written %s a refresh that inserts ten lines above it', async (when) => {
  const original = ['function total() {', '  return sum();', '}'];
  const extra = Array.from({ length: 10 }, (_, n) => `// extra ${n}`);
  const sessionReview = vi.fn<GatewayClient['sessionReview']>()
    .mockResolvedValueOnce(addedLines('first', original))
    .mockResolvedValue(addedLines('next', [...extra, ...original]));
  const props = { client: { base: 'test', sessionReview }, sid: `move-${when}`, onPrompt: vi.fn() };
  const view = render(<SessionReview {...props} />);
  const name = 'Comment on main.ts line 2';
  fireEvent.click(await screen.findByRole('button', { name }));
  fireEvent.click(await screen.findByRole('button', { name: 'Add comment' }));
  fireEvent.change(screen.getByRole('textbox', { name }), { target: { value: 'Count tax too' } });
  const update = () => act(async () => view.rerender(<SessionReview {...props} lastSettledTurnId="next" />));
  if (when === 'during') await update();
  fireEvent.click(screen.getByRole('button', { name: 'Comment' }));
  await screen.findByText('Count tax too');
  if (when === 'before') await update();
  expect(screen.getByRole('region', { name: 'Thread on main.ts line 12' })).toHaveTextContent('Count tax too');
  expect(screen.queryByRole('region', { name: 'Thread on main.ts line 2' })).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Add to prompt' }));
  expect(props.onPrompt).toHaveBeenCalledWith(expect.stringContaining('main.ts (new line 12)\nCount tax too'));
  expect(sessionReview).toHaveBeenCalledTimes(2);
});

it('keeps an ambiguous comment off the code and marks the original location in the prompt', async () => {
  const sessionReview = vi.fn<GatewayClient['sessionReview']>()
    .mockResolvedValueOnce(addedLines('first', ['call();']))
    .mockResolvedValue(addedLines('next', ['call();', 'call();']));
  const props = { client: { base: 'test', sessionReview }, sid: 'ambiguous', onPrompt: vi.fn() };
  const view = render(<SessionReview {...props} />);
  const name = 'Comment on main.ts line 1';
  fireEvent.click(await screen.findByRole('button', { name }));
  fireEvent.click(await screen.findByRole('button', { name: 'Add comment' }));
  fireEvent.change(screen.getByRole('textbox', { name }), { target: { value: 'Check the caller' } });
  fireEvent.click(screen.getByRole('button', { name: 'Comment' }));
  await screen.findByText('Check the caller');
  await act(async () => view.rerender(<SessionReview {...props} lastSettledTurnId="next" />));
  expect(screen.getByText('Check the caller').closest('.diff-file')).toBeNull();
  expect(screen.getByText(/Unplaced.*main.ts.*new line 1/)).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Add to prompt' }));
  expect(props.onPrompt).toHaveBeenCalledWith(expect.stringMatching(/main\.ts.*original new line 1.*call\(\);.*Check the caller/s));
});

it('reads on demand, retries a failure and refreshes the Git diff', async () => {
  const sessionReview = vi.fn().mockRejectedValueOnce(new Error('No repository'))
    .mockResolvedValueOnce(snapshot).mockResolvedValue({ ...snapshot, files: [] });
  render(<SessionReview client={{ base: 'test', sessionReview }} sid="retry" onPrompt={vi.fn()} />);
  expect(await screen.findByRole('alert')).toHaveTextContent('No repository');
  expect(screen.queryByRole('toolbar', { name: 'Diff display' })).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Reload review' }));
  expect(await screen.findByRole('toolbar', { name: 'Diff display' })).toBeVisible();
  expect(screen.getByRole('button', { name: 'Comment on a.txt line 8' })).toBeVisible();
  expect(screen.getByRole('button', { name: 'Comment on b.txt line 5' })).toBeVisible();
  expect(screen.getByRole('button', { name: 'View options' })).toBeVisible();
  expect(screen.queryByRole('alert')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Refresh' }));
  expect(await screen.findByText(/No net changes/)).toBeVisible();
  expect(sessionReview).toHaveBeenCalledTimes(3);
});

it('cancels the read on close', () => {
  const sessionReview = vi.fn<GatewayClient['sessionReview']>(() => new Promise<never>(() => {}));
  const view = render(<SessionReview client={{ base: 'test', sessionReview }} sid="cancel" onPrompt={vi.fn()} />);
  expect(sessionReview).toHaveBeenCalledWith('cancel', { action: 'read', scope: 'head' }, expect.any(AbortSignal));
  const signal = vi.mocked(sessionReview).mock.calls[0][2];
  view.unmount();
  expect(signal?.aborted).toBe(true);
});

it('replaces an older read after a turn and catches up once when the session returns', async () => {
  let release!: (value: typeof snapshot) => void;
  const pending = new Promise<typeof snapshot>((resolve) => { release = resolve; });
  const sessionReview = vi.fn<GatewayClient['sessionReview']>()
    .mockReturnValueOnce(pending)
    .mockResolvedValueOnce({ ...snapshot, files: [files[0]] })
    .mockResolvedValue(snapshot);
  const client = { base: 'test', sessionReview };
  const panel = (active: boolean, lastSettledTurnId?: string) => (
    <SessionActive value={active}>
      <SessionReview client={client} sid="catch-up" lastSettledTurnId={lastSettledTurnId} onPrompt={vi.fn()} />
    </SessionActive>
  );
  const view = render(panel(true));
  view.rerender(panel(true, 'first'));
  expect(sessionReview.mock.calls[0][2]?.aborted).toBe(true);
  expect(await screen.findByRole('region', { name: 'a.txt' })).toBeVisible();
  await act(async () => release({ ...snapshot, files: [] }));
  expect(screen.getByRole('region', { name: 'a.txt' })).toBeVisible();
  view.rerender(panel(false, 'second'));
  view.rerender(panel(false, 'third'));
  expect(sessionReview).toHaveBeenCalledTimes(2);
  view.rerender(panel(true, 'third'));
  expect(await screen.findByRole('region', { name: 'b.txt' })).toBeVisible();
  expect(sessionReview).toHaveBeenCalledTimes(3);
});

it('holds the visible file in place when a turn adds a file above it and keeps folds', async () => {
  const extra = { ...files[0], path: '0.txt', diff: files[0].diff.replaceAll('a.txt', '0.txt') };
  const sessionReview = vi.fn<GatewayClient['sessionReview']>()
    .mockResolvedValueOnce(snapshot)
    .mockResolvedValue({ ...snapshot, revision: 'more', files: [extra, ...files] });
  const props = { client: { base: 'test', sessionReview }, sid: 'reading', onPrompt: vi.fn() };
  const view = render(<SessionReview {...props} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Fold a.txt' }));
  const file = screen.getByRole('region', { name: 'b.txt' });
  const surface = file.closest<HTMLElement>('[data-app-surface]')!;
  // The reader is 30 pixels into b.txt. The new file adds 140 pixels above it.
  fireEvent.scroll(surface, { target: { scrollTop: 230 } });
  surface.getBoundingClientRect = () => new DOMRect(0, 0, 400, 200);
  file.getBoundingClientRect = () => new DOMRect(0,
    (surface.querySelector('[aria-label="0.txt"]') ? 340 : 200) - surface.scrollTop, 400, 700);
  view.rerender(<SessionReview {...props} lastSettledTurnId="more" />);
  await screen.findByRole('region', { name: '0.txt' });
  expect(screen.getByRole('button', { name: 'Unfold a.txt' })).toBeVisible();
  expect(file.getBoundingClientRect().top).toBe(-30);
});

it('keeps the editor and caret until the comment is saved even if the line disappears', async () => {
  const sessionReview = vi.fn<GatewayClient['sessionReview']>()
    .mockResolvedValueOnce(snapshot)
    .mockResolvedValueOnce({ ...snapshot, revision: 'removed', files: [files[0]] })
    .mockResolvedValue({ ...snapshot, revision: 'clean', files: [] });
  const props = { client: { base: 'test', sessionReview }, sid: 'writing', onPrompt: vi.fn() };
  const view = render(<SessionReview {...props} />);
  const name = 'Comment on b.txt line 5';
  fireEvent.click(await screen.findByRole('button', { name }));
  fireEvent.click(await screen.findByRole('button', { name: 'Add comment' }));
  const field = screen.getByRole<HTMLTextAreaElement>('textbox', { name });
  fireEvent.change(field, { target: { value: 'Keep my note' } });
  field.setSelectionRange(5, 7);
  for (const id of ['removed', 'clean']) {
    await act(async () => view.rerender(<SessionReview {...props} lastSettledTurnId={id} />));
    expect(field).toHaveFocus();
    expect(field).toHaveValue('Keep my note');
    expect([field.selectionStart, field.selectionEnd]).toEqual([5, 7]);
  }
  fireEvent.click(screen.getByRole('button', { name: 'Comment' }));
  await screen.findByText(/No net changes/);
  expect(screen.getByText('Keep my note')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Add to prompt' }));
  expect(props.onPrompt).toHaveBeenCalledWith(expect.stringMatching(/b\.txt.*5.*Keep my note/s));
  expect(sessionReview).toHaveBeenCalledTimes(3);
});

it('keeps the last diff when a turn refresh fails and retries on the next turn', async () => {
  const sessionReview = vi.fn<GatewayClient['sessionReview']>()
    .mockResolvedValueOnce(snapshot).mockRejectedValueOnce(new Error('Read failed'))
    .mockResolvedValue({ ...snapshot, revision: 'clean', files: [] });
  const props = { client: { base: 'test', sessionReview }, sid: 'retry-turn', onPrompt: vi.fn() };
  const view = render(<SessionReview {...props} />);
  const file = await screen.findByRole('region', { name: 'b.txt' });
  view.rerender(<SessionReview {...props} lastSettledTurnId="failed" />);
  expect(await screen.findByRole('alert')).toHaveTextContent('Read failed');
  expect(file).toBeVisible();
  view.rerender(<SessionReview {...props} lastSettledTurnId="ok" />);
  expect(await screen.findByText(/No net changes/)).toBeVisible();
  expect(screen.queryByRole('alert')).toBeNull();
});

it('keeps inline comments across tab changes and adds them to the composer without sending', async () => {
  const sessionReview = vi.fn(async () => snapshot);
  const onPrompt = vi.fn();
  const review = <SessionReview client={{ base: 'test', sessionReview }} sid="notes" onPrompt={onPrompt} />;
  const first = render(review);
  fireEvent.click(await screen.findByRole('button', { name: 'Comment on a.txt line 8' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Add comment' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Comment on a.txt line 8' }), { target: { value: 'Explain this' } });
  fireEvent.click(screen.getByRole('button', { name: 'Comment' }));
  await screen.findByText('Explain this');
  expect(screen.queryByText(/in the next message/i)).toBeNull();
  first.unmount();
  render(review);
  await screen.findByText('Explain this');
  fireEvent.click(screen.getByRole('button', { name: 'Add to prompt' }));
  expect(onPrompt).toHaveBeenCalledWith(expect.stringMatching(/a\.txt.*8.*Explain this/s));
  await waitFor(() => expect(screen.queryByText('Explain this')).toBeNull());
  expect(sessionReview).toHaveBeenCalledTimes(2);
});

it('switches Git scopes, restores their layout and requests full context only on demand', async () => {
  const sessionReview = vi.fn<GatewayClient['sessionReview']>(async () => snapshot);
  const review = <SessionReview client={{ base: 'test', sessionReview }} sid="scopes" onPrompt={vi.fn()} />;
  const first = render(review);
  const panel = screen.getByRole('region', { name: 'Review changes' });
  fireEvent.click((await viewOptions()).getByRole('menuitemradio', { name: 'Split' }));
  const surface = panel.querySelector<HTMLElement>('[data-app-surface]')!;
  fireEvent.scroll(surface, { target: { scrollTop: 246 } });
  fireEvent.click(screen.getByRole('button', { name: 'Uncommitted' }));
  fireEvent.click(await screen.findByText('Unstaged'));
  expect((await viewOptions()).getByRole('menuitemradio', { name: 'Split' })).not.toBeChecked();
  fireEvent.keyDown(screen.getByRole('menu'), { key: 'Escape' });
  fireEvent.keyDown(panel, { key: 'f' });
  await screen.findByRole('button', { name: 'View options' });
  fireEvent.keyDown(panel, { key: '3' });
  await screen.findByRole('button', { name: 'Staged' });
  fireEvent.keyDown(panel, { key: '1' });
  expect((await viewOptions()).getByRole('menuitemradio', { name: 'Split' })).toBeChecked();
  expect(panel.querySelector<HTMLElement>('[data-app-surface]')?.scrollTop).toBe(246);
  expect(sessionReview.mock.calls.map(([, request]) => request)).toEqual([
    { action: 'read', scope: 'head' },
    { action: 'read', scope: 'unstaged' },
    { action: 'read', scope: 'unstaged', full: true },
    { action: 'read', scope: 'staged' },
    { action: 'read', scope: 'head' },
  ]);
  first.unmount();
  render(review);
  expect((await viewOptions()).getByRole('menuitemradio', { name: 'Split' })).toBeChecked();
});

it('lists binary and mode-only changes even without text hunks', async () => {
  const sessionReview = vi.fn(async () => ({ ...snapshot, files: [
    { path: 'image.png', added: 0, removed: 0, diff: 'diff --git a/image.png b/image.png\nBinary files a/image.png and b/image.png differ', preview_note: 'Preview too large' },
    { path: 'run.sh', added: 0, removed: 0, diff: 'diff --git a/run.sh b/run.sh\nold mode 100644\nnew mode 100755' },
  ] }));
  render(<SessionReview client={{ base: 'test', sessionReview }} sid="binary" onPrompt={vi.fn()} />);
  expect(await screen.findByRole('region', { name: 'image.png' })).toBeVisible();
  expect(screen.getByRole('region', { name: 'run.sh' })).toBeVisible();
  expect(screen.getByText(/Preview too large/)).toBeVisible();
});

it('shows the gateway message outside a repository without reporting a clean tree', async () => {
  const message = 'Review requires a Git working tree.';
  const sessionReview = vi.fn(async () => ({ revision: '', files: [], checkpoints: [], message }));
  render(<SessionReview client={{ base: 'test', sessionReview }} sid="outside" onPrompt={vi.fn()} />);
  expect(await screen.findByText(message)).toBeVisible();
  expect(screen.queryByText(/No net changes/)).toBeNull();
  expect(screen.getByRole('button', { name: 'Reload review' })).toBeVisible();
});

it('ignores a late reply from another scope and opens the file tree locally', async () => {
  let reply!: (value: typeof snapshot) => void;
  const pending = new Promise<typeof snapshot>((resolve) => { reply = resolve; });
  const sessionReview = vi.fn<GatewayClient['sessionReview']>()
    .mockReturnValueOnce(pending).mockResolvedValue(snapshot);
  render(<SessionReview client={{ base: 'test', sessionReview }} sid="race" onPrompt={vi.fn()} />);
  const panel = screen.getByRole('region', { name: 'Review changes' });
  fireEvent.keyDown(panel, { key: '2' });
  fireEvent.click((await viewOptions()).getByRole('menuitemcheckbox', { name: 'File tree' }));
  fireEvent.click(screen.getByRole('button', { name: 'Open b.txt' }));
  await act(async () => reply({ ...snapshot, files: [] }));
  expect(sessionReview.mock.calls[0][2]?.aborted).toBe(true);
  expect(screen.getByRole('button', { name: 'Unstaged' })).toBeVisible();
  expect(screen.getByRole('button', { name: 'Open b.txt' })).toHaveAttribute('aria-current', 'true');
  expect(screen.getByRole('region', { name: 'a.txt' })).toBeVisible();
  expect(screen.getByRole('region', { name: 'b.txt' })).toBeVisible();
  expect(sessionReview).toHaveBeenCalledTimes(2);
});

it('reads fresh changes when another activity opens a file in the current Review', async () => {
  const sessionReview = vi.fn<GatewayClient['sessionReview']>()
    .mockResolvedValueOnce({ ...snapshot, files: [files[0]] })
    .mockResolvedValue(snapshot);
  const props = { sid: 'target', client: { base: 'test', sessionReview }, onPrompt: vi.fn() };
  const handled = vi.fn();
  const view = render(<SessionReview {...props} />);
  await screen.findByRole('region', { name: 'a.txt' });
  view.rerender(<SessionReview {...props} target={{ path: 'b.txt', handled }} />);
  expect(handled).toHaveBeenCalledOnce();
  view.rerender(<SessionReview {...props} />);
  expect(sessionReview).toHaveBeenCalledTimes(2);
  expect(await screen.findByRole('region', { name: 'b.txt' })).toBeVisible();
  expect(screen.queryByRole('region', { name: 'a.txt' })).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Back to changes' }));
  expect(screen.getByRole('region', { name: 'a.txt' })).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Back to changes' })).toBeNull();
  expect(sessionReview).toHaveBeenCalledTimes(2);
});
