// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { CouncilFiles } from './CouncilFiles';

afterEach(cleanup);

it('lists both directions and opens the exact file', async () => {
  const call = vi.fn(async (operation: string, body: { file?: number }) => operation === 'council/files'
    ? { files: [
      { id: 2, name: 'result.md', sent_at: 2, mine: false }, { id: 1, name: 'note.md', sent_at: 1, mine: true },
    ] }
    : { file: { name: 'result.md', text: `copy ${body.file}` } });
  render(<CouncilFiles call={call} session="s1" />);
  const received = await screen.findByRole('button', { name: /^Received .* result\.md$/ });
  expect(screen.getByRole('button', { name: /^Sent .* note\.md$/ })).toBeVisible();
  fireEvent.click(received);
  expect(await screen.findByLabelText('result.md')).toHaveTextContent('copy 2');
  expect(call).toHaveBeenLastCalledWith('council/open', { session: 's1', file: 2 });
});
