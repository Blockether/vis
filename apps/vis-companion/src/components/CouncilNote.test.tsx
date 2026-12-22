// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { CouncilNote } from './CouncilNote';

afterEach(cleanup);

it('only reads on demand and drops late replies when the attachment changes', async () => {
  let resolve!: (text: string) => void;
  const first = { open: vi.fn(() => new Promise<string>(done => { resolve = done; })) };
  const view = render(<CouncilNote attachment={first} />);
  expect(first.open).not.toHaveBeenCalled();
  const button = screen.getByRole('button', { name: 'Open shared note' });
  fireEvent.click(button);
  fireEvent.click(button);
  expect(first.open).toHaveBeenCalledTimes(1);
  view.rerender(<CouncilNote attachment={{ open: async () => 'Second note' }} />);
  await act(async () => resolve('Old note'));
  expect(screen.queryByText('Old note')).toBeNull();
  fireEvent.click(screen.getByRole('button'));
  await screen.findByText('Second note');
  view.rerender(<CouncilNote attachment={{ open: vi.fn().mockRejectedValue(new Error('/private/path')) }} />);
  expect(screen.queryByText('Second note')).toBeNull();
  fireEvent.click(screen.getByRole('button'));
  await screen.findByText('Note unavailable');
  expect(screen.queryByText('/private/path')).toBeNull();
});
