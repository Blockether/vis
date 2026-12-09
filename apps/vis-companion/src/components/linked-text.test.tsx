// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { linkedText, WebLink } from './linked-text';

afterEach(cleanup);

it('keeps a bare GitHub URL in plain text whole, with the GitHub mark', () => {
  render(<p>{linkedText('See https://github.com/blockether/vis/pull/412 now', null)}</p>);
  const link = screen.getByRole('link', { name: 'https://github.com/blockether/vis/pull/412' });
  expect(link.querySelector('svg')).not.toBeNull();
});

it('shows a GitHub link that only repeats its URL by its short name', () => {
  render(<p><WebLink href="https://github.com/blockether/vis/pull/412" label="https://github.com/blockether/vis/pull/412" /></p>);
  const link = screen.getByRole('link', { name: 'blockether/vis#412' });
  expect(link).toHaveAttribute('href', 'https://github.com/blockether/vis/pull/412');
  expect(link).toHaveAttribute('title', 'https://github.com/blockether/vis/pull/412');
});

it('keeps a label that the writer chose, and other sites as they are', () => {
  render(
    <p>
      <WebLink href="https://github.com/blockether/vis" label="the repo" />
      <WebLink href="https://example.com/a" label="https://example.com/a" />
    </p>,
  );
  expect(screen.getByRole('link', { name: 'the repo' }).querySelector('svg')).not.toBeNull();
  expect(screen.getByRole('link', { name: 'https://example.com/a' }).querySelector('svg')).toBeNull();
});
