// @vitest-environment jsdom
import { readFileSync } from 'node:fs';
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import { fileFolders } from '@/lib/file-folders';
import type { FileSuggestion } from '@/lib/wire.generated';
import { FileFinder } from './FileFinder';

afterEach(cleanup);

it('marks Git status on the right in folders and search results', async () => {
  const suggestFiles = async (): Promise<FileSuggestion[]> => [
    { name: 'new.ts', size: '', age: '', status: 'untracked' },
    { name: 'cache/', size: '', age: '', status: 'ignored' },
    { name: 'main.ts', size: '', age: '', status: 'modified' },
  ];
  render(<FileFinder client={{ suggestFiles }} sid="s1" hasFiles={false} onOpen={vi.fn()} />);
  expect(await screen.findByTitle('Untracked')).toHaveTextContent('U');
  expect(screen.getByTitle('Ignored')).toBeVisible();
  fireEvent.change(screen.getByLabelText('Find files'), { target: { value: 'main' } });
  expect(await screen.findByTitle('Modified')).toHaveTextContent('M');
});

function setup(hasFiles = false) {
  const onOpen = vi.fn();
  const suggestFiles = vi.fn(async (_sid: string, query: string, _signal?: AbortSignal, _limit?: number, hidden = false, folder?: string): Promise<FileSuggestion[]> =>
    (query ? ['src/lib/path.ts'] : folder === 'src/' ? ['src/lib/', 'src/app.ts']
      : folder === 'src/lib/' ? ['src/lib/path.ts'] : ['README.md', 'src/', 'scripts/', ...(hidden ? ['.github/', '.gitignore'] : [])])
      .map((name) => ({ name, size: '1KB', status: 'clean', age: '1d' })),
  );
  render(<FileFinder client={{ suggestFiles }} sid="s1" hasFiles={hasFiles} onOpen={onOpen} />);
  return { onOpen, suggestFiles };
}

// User report: the file search had no field of its own, unlike the model search.
it('gives the file search the same field as the model search, without a focus band', async () => {
  setup();
  await screen.findByText('src');
  expect(screen.getByLabelText('Find files').closest('[data-slot="search-input"]')).toHaveClass('picker-height', 'search-band', 'm-(--layout-search-margin)', 'border-field-edge');
  expect(readFileSync('src/components/SearchInput/SearchInput.tsx', 'utf8')).toMatch(/const searchRow = '.*search-band/);
  const rule = readFileSync('src/layout.css', 'utf8').split('@utility search-band {')[1]?.split('@utility ')[0];
  expect(rule).not.toContain('border-block:');
  const height = readFileSync('src/layout.css', 'utf8').split('@utility picker-height {')[1]?.split('@utility ')[0];
  expect(height).toContain('height: var(--layout-compact-height)');
  expect(readFileSync('src/tokens.css', 'utf8').split('@variant pointer-fine')[1]).toContain('--height-md: var(--_desktop-md);');
  expect(rule).not.toContain('focus');
});

it('reads only a newly expanded folder and reuses it on reopen', async () => {
  const { suggestFiles } = setup();
  const src = await screen.findByText('src');
  fireEvent.click(src);
  await screen.findByText('app.ts');
  fireEvent.click(src);
  fireEvent.click(src);
  await screen.findByText('app.ts');
  expect(suggestFiles.mock.calls.map((call) => call[5])).toEqual(['.', 'src/']);
});

it('reloads a missing result once and reuses a refresh already in flight', async () => {
  const row: FileSuggestion = { name: 'first.ts', size: '', age: '', status: '' };
  const suggestFiles = vi.fn(async () => [row]);
  const client = { base: 'gateway', suggestFiles };
  const visit = () => render(<FileFinder client={client} sid="eviction" hasFiles={false} onOpen={vi.fn()} />);
  const first = visit();
  await screen.findByText('first.ts');
  suggestFiles.mockResolvedValueOnce([{ ...row, name: 'second.ts' }, { ...row, name: 'src/' }]);
  first.unmount();
  fileFolders(client).forget('eviction');
  const second = visit();
  await screen.findByText('second.ts');
  expect(suggestFiles).toHaveBeenCalledTimes(2);

  let fail!: (error: Error) => void;
  suggestFiles.mockReturnValueOnce(new Promise((_, reject) => { fail = reject; }));
  fireEvent.click(screen.getByLabelText('Refresh files'));
  await waitFor(() => expect(suggestFiles).toHaveBeenCalledTimes(3));
  second.unmount();
  visit();
  expect(screen.getByText('second.ts')).toBeVisible();
  await act(() => new Promise<void>((resolve) => setTimeout(resolve, 0)));
  fail(new Error('Offline'));
  expect(await screen.findByRole('alert')).toHaveTextContent('Offline');
  expect(screen.queryByText('Loading files…')).toBeNull();
  expect(suggestFiles).toHaveBeenCalledTimes(3);
});

it('shows the last tree immediately on return while checking for changes', async () => {
  const row: FileSuggestion = { name: 'before.ts', size: '', age: '', status: '' };
  const suggestFiles = vi.fn(async () => [row]);
  const client = { base: 'gateway', suggestFiles };
  const visit = (sid: string) => render(
    <FileFinder client={client} sid={sid} hasFiles={false} onOpen={vi.fn()} />,
  );
  const now = Date.now();
  using clock = vi.spyOn(Date, 'now').mockReturnValue(now);
  const first = visit('a');
  await screen.findByText('before.ts');
  const tree = screen.getByLabelText('Project files');
  expect(tree).toHaveClass('sidebar-scroll');
  tree.scrollTop = 90;
  fireEvent.scroll(tree);
  first.unmount();
  const other = visit('b');
  expect(screen.queryByText('before.ts')).toBeNull();
  other.unmount();
  suggestFiles.mockResolvedValue([{ ...row, name: 'after.ts' }]);
  clock.mockReturnValue(now + 20_000);
  visit('a');
  expect(screen.getByText('before.ts')).toBeVisible();
  expect(screen.getByLabelText('Project files').scrollTop).toBe(90);
  expect(await screen.findByText('after.ts')).toBeVisible();
});

it('groups paths under closed folders and opens the full nested path', async () => {
  const { onOpen } = setup();
  const folder = await screen.findByRole('button', { name: 'src' });
  expect(folder.querySelector('.lucide-folder')).toBeInTheDocument();
  fireEvent.click(folder);
  expect(folder.querySelector('.lucide-folder-open')).toBeInTheDocument();
  expect(screen.queryByText('path.ts')).toBeNull();
  fireEvent.click(await screen.findByText('lib'));
  fireEvent.click(await screen.findByText('path.ts'));
  expect(onOpen).toHaveBeenCalledWith('src/lib/path.ts');
});

it('keeps the expanded tree and scroll position when opening a preview', async () => {
  const { suggestFiles } = setup();
  fireEvent.click(await screen.findByText('src'));
  const file = await screen.findByText('app.ts');
  const tree = screen.getByLabelText('Project files');
  tree.scrollTop = 90;
  fireEvent.scroll(tree);
  suggestFiles.mockImplementation(() => new Promise(() => {}));
  fireEvent.click(file);
  expect(screen.queryByText('Loading files…')).toBeNull();
  expect(file).toBeVisible();
  expect(tree.scrollTop).toBe(90);
});

it('keeps the expanded tree in place until the refreshed files arrive', async () => {
  const { suggestFiles } = setup();
  fireEvent.click(await screen.findByText('src'));
  const file = await screen.findByText('app.ts');
  suggestFiles.mockResolvedValueOnce([{ name: 'src/', size: '', status: '', age: '' }]).mockResolvedValueOnce([{ name: 'src/new.ts', size: '1KB', status: 'clean', age: 'now' }]);
  fireEvent.click(screen.getByLabelText('Refresh files'));
  expect(screen.queryByText('Loading files…')).toBeNull();
  expect(file).toBeVisible();
  expect(await screen.findByText('new.ts')).toBeVisible();
  expect(file).not.toBeInTheDocument();
});

it('keeps the tree open beside file tabs until manually collapsed', async () => {
  const { onOpen } = setup(true);
  const toggle = await screen.findByLabelText('Browse files');
  expect(toggle).toHaveAttribute('aria-expanded', 'true');
  fireEvent.click(await screen.findByText('README.md'));
  expect(onOpen).toHaveBeenCalledWith('README.md');
  expect(screen.getByText('src')).toBeVisible();
  expect(toggle).toHaveAttribute('aria-expanded', 'true');
  expect(toggle).toHaveClass('aria-expanded:text-accent-ink');
  fireEvent.click(toggle);
  expect(toggle).toHaveAttribute('aria-expanded', 'false');
  expect(screen.queryByLabelText('Project files')).toBeNull();
  fireEvent.click(toggle);
  expect(screen.getByText('src')).toBeVisible();
});

it('toggles hidden paths by button and keyboard without losing the query', async () => {
  const { suggestFiles } = setup();
  await screen.findByText('src');
  const toggle = screen.getByLabelText('Show hidden files');
  expect(toggle).toHaveAttribute('aria-pressed', 'false');
  fireEvent.click(toggle);
  await waitFor(() => expect(suggestFiles).toHaveBeenLastCalledWith('s1', '', expect.anything(), 1000, true, '.'));
  expect(await screen.findByText('.github')).toBeVisible();
  expect(screen.getByText('.gitignore')).toBeVisible();
  fireEvent.click(toggle);
  await waitFor(() => expect(screen.queryByText('.github')).toBeNull());
  expect(screen.getByText('scripts')).toBeVisible();
  fireEvent.click(toggle);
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
  fireEvent.click(screen.getByLabelText('Expand visible folders'));
  expect(await screen.findByText('app.ts')).toBeVisible();
  expect(screen.getByLabelText('Collapse all folders')).toHaveClass('aria-expanded:text-accent-ink');
  fireEvent.click(screen.getByLabelText('Collapse all folders'));
  expect(screen.queryByText('path.ts')).toBeNull();
  fireEvent.click(screen.getByLabelText('Refresh files'));
  await waitFor(() => expect(suggestFiles).toHaveBeenCalledTimes(4));
});

it('shows ranked search hits with their parent path even inside closed folders', async () => {
  setup();
  await screen.findByText('src');
  fireEvent.change(screen.getByLabelText('Find files'), { target: { value: 'path' } });
  expect(await screen.findByText('path.ts')).toBeVisible();
  expect(screen.getByText('src/lib/')).toBeVisible();
});

// User report: Backspace on the last letter unmounted the field and lost the keyboard.
it.each(['Backspace', 'Clear query'])('keeps the focus in the field when %s empties it', async (way) => {
  const user = userEvent.setup();
  const { suggestFiles } = setup();
  await screen.findByText('src');
  const field = screen.getByLabelText('Find files');
  await user.type(field, 'p');
  expect(await screen.findByText('path.ts')).toBeVisible();
  let answer!: (rows: FileSuggestion[]) => void;
  suggestFiles.mockReturnValueOnce(new Promise((resolve) => { answer = resolve; }));
  await user.click(field);
  if (way === 'Backspace') await user.keyboard('{Backspace}');
  else await user.click(screen.getByLabelText(way));
  expect(field).toHaveFocus();
  await act(async () => answer([{ name: 'flat.ts', size: '', age: '', status: '' }]));
  expect(field).toBeInTheDocument();
  expect(field).toHaveFocus();
  await user.keyboard('a');
  expect(field).toHaveValue('a');
});

it('shows only files when the root has no folders', async () => {
  const suggestFiles = vi.fn(async (): Promise<FileSuggestion[]> => [{ name: 'sample.log', size: '', age: '', status: '' }]);
  const onOpen = vi.fn();
  render(<FileFinder client={{ suggestFiles }} sid="flat" hasFiles={false} onOpen={onOpen} />);
  fireEvent.click(await screen.findByText('sample.log'));
  expect(onOpen).toHaveBeenCalledWith('sample.log');
  for (const label of ['Find files', 'Refresh files', 'Show hidden files', 'Expand visible folders']) {
    expect(screen.queryByLabelText(label)).toBeNull();
  }
});

it('keeps search available to clear empty results', async () => {
  const { suggestFiles } = setup();
  await screen.findByText('src');
  suggestFiles.mockResolvedValueOnce([]);
  fireEvent.change(screen.getByLabelText('Find files'), { target: { value: 'absent' } });
  await screen.findByText('No matching files.');
  fireEvent.click(screen.getByLabelText('Clear query'));
  expect(await screen.findByText('src')).toBeVisible();
});
