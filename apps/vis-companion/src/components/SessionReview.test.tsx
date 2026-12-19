// @vitest-environment jsdom
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { SessionReview } from './SessionReview';

it('shows only a retry on initial failure, then renders the snapshot', async () => {
  const sessionReview = vi.fn().mockRejectedValueOnce(new Error('no such route'))
    .mockResolvedValueOnce({ revision: 'now', checkpoints: [], files: [] });
  render(<SessionReview client={{ base: 'test', sessionReview }} sid="retry" />);
  expect(await screen.findByRole('alert')).toHaveTextContent('Update the gateway');
  expect(screen.getByLabelText('Review changes')).toHaveClass('sidebar-scroll');
  expect(screen.queryByRole('toolbar', { name: 'Diff display' })).toBeNull();
  expect(screen.queryByText(/No net changes|No Git work tree/)).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Reload review' }));
  expect(await screen.findByText(/No net changes/)).toBeVisible();
  expect(screen.getByText(/No net changes/).closest('[data-app-surface]')).toHaveClass('sidebar-scroll');
  expect(screen.queryByRole('alert')).toBeNull();
});

it('keeps comments across tab changes and sends them on the new side of the diff', async () => {
  const sessionReview = vi.fn(async () => ({
    revision: 'now', checkpoints: [],
    files: [{ path: 'a.txt', diff: '--- a/a.txt\n+++ b/a.txt\n@@ -1 +8 @@\n-old\n+new', added: 1, removed: 1 }],
  }));
  const client = { base: 'test', sessionReview };
  const review = <SessionReview client={client} sid="notes" />;
  const first = render(review);
  expect(await screen.findByRole('toolbar', { name: 'Diff display' })).toBeVisible();
  const layout = screen.getByRole('group', { name: 'Diff layout' });
  expect(layout).toHaveClass('diff-layout');
  for (const token of ['rounded-md', 'border', 'divide-x', 'divide-field-edge', 'bg-input']) {
    expect(layout).not.toHaveClass(token);
  }
  expect(screen.getByRole('button', { name: 'Split' })).toBeVisible();
  expect(screen.getByRole('button', { name: 'Wrap' })).toBeVisible();
  expect(screen.queryByText('Run checks')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'More actions' }));
  fireEvent.click(await screen.findByText('Run checks'));
  await waitFor(() => expect(sessionReview).toHaveBeenLastCalledWith('notes', expect.objectContaining({
    action: 'checks', revision: 'now',
  }), expect.any(AbortSignal)));
  fireEvent.click(screen.getByRole('button', { name: 'Comment on a.txt line 8' }));
  fireEvent.click(screen.getByRole('button', { name: 'Add comment' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Comment on a.txt line 8' }), { target: { value: 'Explain this' } });
  fireEvent.click(screen.getByRole('button', { name: 'Comment' }));
  first.unmount();
  render(review);
  await screen.findByText('Explain this');
  fireEvent.click(screen.getByRole('button', { name: 'Send review' }));
  await waitFor(() => expect(sessionReview).toHaveBeenLastCalledWith('notes', expect.objectContaining({
    revision: 'now', action: 'send', threads: [{ path: 'a.txt', line: 8, body: 'Explain this' }],
  }), expect.any(AbortSignal)));
  expect(screen.queryByText('Explain this')).toBeNull();
});
