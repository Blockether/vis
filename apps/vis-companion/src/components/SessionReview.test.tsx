// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { SessionReview } from './SessionReview';

it('shows only the Review placeholder without requesting a snapshot', () => {
  const sessionReview = vi.fn(async () => ({ revision: 'r', checkpoints: [], files: [] }));
  const handled = vi.fn();
  const client = { base: 'test', sessionReview };
  const { rerender } = render(<SessionReview client={client} sid="notes" />);
  expect(screen.getByRole('region', { name: 'Review changes' })).toHaveTextContent(/^do poprawki$/);
  expect(screen.getByText('do poprawki')).toBeVisible();
  expect(screen.queryByRole('button')).toBeNull();
  rerender(<SessionReview client={client} sid="notes" target={{ path: 'a.txt', handled }} />);
  expect(handled).toHaveBeenCalledOnce();
  expect(sessionReview).not.toHaveBeenCalled();
});
