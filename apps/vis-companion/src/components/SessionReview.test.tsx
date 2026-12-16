// @vitest-environment jsdom
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { SessionReview } from './SessionReview';

it('keeps comments across tab changes and sends them on the new side of the diff', async () => {
  const sessionReview = vi.fn(async () => ({
    revision: 'now', checkpoints: [],
    files: [{ path: 'a.txt', diff: '@@ -1 +8 @@\n-old\n+new', added: 1, removed: 1 }],
  }));
  const client = { base: 'test', sessionReview };
  const review = <SessionReview client={client} sid="notes" />;
  const first = render(review);
  fireEvent.click(await screen.findByRole('button', { name: 'Comment on a.txt line 8' }));
  fireEvent.change(screen.getByLabelText('Line comment'), { target: { value: 'Explain this' } });
  fireEvent.click(screen.getByText('Save comment'));
  first.unmount();
  render(review);
  await screen.findByText('Explain this');
  fireEvent.click(screen.getByRole('button', { name: 'Send review' }));
  await waitFor(() => expect(sessionReview).toHaveBeenLastCalledWith('notes', expect.objectContaining({
    revision: 'now', action: 'send', threads: [{ path: 'a.txt', line: 8, body: 'Explain this' }],
  }), expect.any(AbortSignal)));
  expect(screen.queryByText('Explain this')).toBeNull();
});
