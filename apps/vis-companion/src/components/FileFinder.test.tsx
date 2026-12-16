// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { FileFinder } from './FileFinder';

afterEach(cleanup);

function setup(hasFiles = false) {
  const onOpen = vi.fn();
  const suggestFiles = vi.fn(async (_sid: string, query: string) =>
    (query ? ['src/lib/path.ts'] : ['README.md', 'src/lib/path.ts', 'src/app.ts'])
      .map((name) => ({ name, size: '1KB', status: 'clean', age: '1d' })),
  );
  render(<FileFinder client={{ suggestFiles }} sid="s1" hasFiles={hasFiles} onOpen={onOpen} />);
  return { onOpen, suggestFiles };
}

it('groups paths under closed folders and opens the full nested path', async () => {
  const { onOpen } = setup();
  fireEvent.click(await screen.findByText('src'));
  expect(screen.queryByText('path.ts')).toBeNull();
  fireEvent.click(screen.getByText('lib'));
  fireEvent.click(screen.getByText('path.ts'));
  expect(onOpen).toHaveBeenCalledWith('src/lib/path.ts');
});

it('keeps the expanded tree in place until the refreshed files arrive', async () => {
  const { suggestFiles } = setup();
  fireEvent.click(await screen.findByText('src'));
  const file = screen.getByText('app.ts');
  suggestFiles.mockResolvedValueOnce([{ name: 'src/new.ts', size: '1KB', status: 'clean', age: 'now' }]);
  fireEvent.click(screen.getByLabelText('Refresh files'));
  expect(screen.queryByText('Loading files…')).toBeNull();
  expect(file).toBeVisible();
  expect(await screen.findByText('new.ts')).toBeVisible();
  expect(file).not.toBeInTheDocument();
});

it('marks the file browser toggle while the tree is visible', async () => {
  setup(true);
  const toggle = screen.getByLabelText('Browse files');
  fireEvent.click(toggle);
  await screen.findByText('src');
  expect(toggle).toHaveAttribute('aria-expanded', 'true');
  expect(toggle).toHaveClass('aria-expanded:bg-accent');
  fireEvent.click(toggle);
  expect(toggle).toHaveAttribute('aria-expanded', 'false');
});

it('toggles hidden paths by button and keyboard without losing the query', async () => {
  const { suggestFiles } = setup();
  await screen.findByText('src');
  const toggle = screen.getByLabelText('Show hidden files');
  expect(toggle).toHaveAttribute('aria-pressed', 'false');
  fireEvent.click(toggle);
  await waitFor(() => expect(suggestFiles).toHaveBeenLastCalledWith('s1', '', expect.anything(), 1000, true));
  const field = screen.getByLabelText('Find files');
  fireEvent.change(field, { target: { value: 'path' } });
  fireEvent.keyDown(field, { metaKey: true, shiftKey: true, code: 'Period' });
  await waitFor(() => expect(suggestFiles).toHaveBeenLastCalledWith('s1', 'path', expect.anything(), undefined, false));
  fireEvent.keyDown(field, { ctrlKey: true, shiftKey: true, key: '>' });
  await waitFor(() => expect(suggestFiles).toHaveBeenLastCalledWith('s1', 'path', expect.anything(), undefined, true));
  expect(toggle).toHaveAttribute('aria-pressed', 'true');
});

it('expands, collapses and refreshes the indexed tree', async () => {
  const { suggestFiles } = setup();
  await screen.findByText('README.md');
  fireEvent.click(screen.getByLabelText('Expand all folders'));
  expect(screen.getByText('path.ts')).toBeVisible();
  expect(screen.getByLabelText('Collapse all folders')).toHaveClass('aria-expanded:bg-accent');
  fireEvent.click(screen.getByLabelText('Collapse all folders'));
  expect(screen.queryByText('path.ts')).toBeNull();
  fireEvent.click(screen.getByLabelText('Refresh files'));
  await waitFor(() => expect(suggestFiles).toHaveBeenCalledTimes(2));
});

it('shows ranked search hits with their parent path even inside closed folders', async () => {
  setup();
  await screen.findByText('src');
  fireEvent.change(screen.getByLabelText('Find files'), { target: { value: 'path' } });
  expect(await screen.findByText('path.ts')).toBeVisible();
  expect(screen.getByText('src/lib/')).toBeVisible();
});
