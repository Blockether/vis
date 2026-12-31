import { afterEach, expect, it, vi } from 'vitest';
import { mkdir, mkdtemp, rm, symlink, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { manualAsset, manualWatcher, replaceRows, updateManual } from './manual-preview.ts';
import { referenceSource } from './design-server.ts';

afterEach(() => vi.useRealTimers());

it('shares a cold build and publishes only the latest complete save', async () => {
  vi.useFakeTimers();
  const next = Promise.withResolvers();
  const build = vi.fn().mockResolvedValueOnce('initial').mockReturnValueOnce(next.promise).mockResolvedValue('latest');
  const notify = vi.fn();
  const source = referenceSource(build, notify, error => { throw error; });
  source.change();
  await vi.runAllTimersAsync();
  expect(build).not.toHaveBeenCalled();
  expect(await Promise.all([source.read(), source.read()])).toEqual(['initial', 'initial']);
  expect(build).toHaveBeenCalledTimes(1);
  source.change();
  source.change();
  await vi.runAllTimersAsync();
  expect(build).toHaveBeenCalledTimes(2);
  expect(await source.read()).toBe('initial');
  source.change();
  next.resolve('stale');
  await vi.runAllTimersAsync();
  expect(await source.read()).toBe('latest');
  expect(notify).toHaveBeenCalledTimes(1);
});

it('keeps the previous page after a failed edit and recovers on save', async () => {
  vi.useFakeTimers();
  const build = vi.fn().mockResolvedValueOnce('first').mockRejectedValueOnce(Error('partial edit')).mockResolvedValue('fixed');
  const notify = vi.fn();
  const report = vi.fn();
  const source = referenceSource(build, notify, report);
  expect(await source.read()).toBe('first');
  source.change();
  await vi.runAllTimersAsync();
  expect(report).toHaveBeenCalledOnce();
  expect(notify).not.toHaveBeenCalled();
  expect(await source.read()).toBe('first');
  source.change();
  await vi.runAllTimersAsync();
  expect(notify).toHaveBeenCalledOnce();
  expect(await source.read()).toBe('fixed');
});

it('includes every dirty file when a second save overtakes an incremental render', async () => {
  vi.useFakeTimers();
  const next = Promise.withResolvers();
  const build = vi.fn().mockResolvedValueOnce('initial').mockReturnValueOnce(next.promise).mockResolvedValue('both');
  const notify = vi.fn();
  const source = referenceSource(build, notify, error => { throw error; });
  await source.read();
  source.change('a.md');
  await vi.advanceTimersByTimeAsync(25);
  expect(build).toHaveBeenLastCalledWith('initial', ['a.md']);
  source.change('b.md');
  next.resolve('stale');
  await vi.runAllTimersAsync();
  expect(build).toHaveBeenLastCalledWith('initial', ['a.md', 'b.md']);
  expect(await source.read()).toBe('both');
  expect(notify).toHaveBeenCalledOnce();
});

it('resets the cache after a save during a failed cold build', async () => {
  vi.useFakeTimers();
  const next = Promise.withResolvers();
  const build = vi.fn().mockReturnValueOnce(next.promise).mockResolvedValue('fixed');
  const source = referenceSource(build, vi.fn(), vi.fn());
  const first = source.read();
  source.change('a.md');
  next.reject(Error('incomplete'));
  await expect(first).rejects.toThrow('incomplete');
  await vi.runAllTimersAsync();
  expect(await source.read()).toBe('fixed');
});

it('patches just one article in the search index and keeps the original order', () => {
  const row = href => ({ href, text: 'manual' });
  const index = Buffer.from(JSON.stringify({ pages: ['a.html', 'b.html', 'b.html#one', 'bb.html'].map(row) }));
  const rows = ['b.html', 'b.html#two', 'b.html#three'].map(row);
  expect(JSON.parse(replaceRows(index, 'b.html', rows).toString()).pages)
    .toEqual([row('a.html'), ...rows, row('bb.html')]);
});

it('updates the scoped stylesheet without running the renderer or touching the previous build', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'docs-test-'));
  const root = join(dir, 'resources/vis-docs/assets');
  const old = { files: new Map(), navigation: '', updates: [] };
  try {
    await mkdir(root, { recursive: true });
    await writeFile(join(root, 'theme.css'), ':root { color: inherit; }');
    const next = await updateManual(dir, 'no-renderer', old, ['assets/theme.css']);
    expect(next.files.get('assets/article.css').toString()).toContain(':scope { color: inherit; }');
    expect(next.updates).toEqual(['assets/article.css']);
    expect(old.files.size).toBe(0);
    expect(await updateManual(dir, 'no-renderer', old, ['site.json'])).toBeUndefined();
    await writeFile(join(root, '../index.md'), 'manual');
    expect(await updateManual(dir, 'no-renderer', old, ['assets/../index.md'])).toBeUndefined();
  } finally {
    await rm(dir, { force: true, recursive: true });
  }
});

it('runs one renderer during a burst and collects edits while it is busy', async () => {
  vi.useFakeTimers();
  const next = Promise.withResolvers();
  const build = vi.fn().mockResolvedValueOnce('initial').mockReturnValueOnce(next.promise).mockResolvedValue('latest');
  const notify = vi.fn();
  const source = referenceSource(build, notify, error => { throw error; });
  await source.read();
  source.change('a.md');
  await vi.advanceTimersByTimeAsync(30);
  source.change('b.md');
  await vi.advanceTimersByTimeAsync(30);
  source.change('c.md');
  await vi.advanceTimersByTimeAsync(30);
  expect(build).toHaveBeenCalledTimes(2);
  next.resolve('stale');
  await vi.runAllTimersAsync();
  expect(build).toHaveBeenLastCalledWith('initial', ['a.md', 'b.md', 'c.md']);
  expect(notify).toHaveBeenCalledExactlyOnceWith('latest');
});

it('ignores late responses and file events after the dev server closes', () => {
  const change = vi.fn();
  const watcher = manualWatcher(tmpdir(), change, vi.fn());
  watcher.close();
  watcher.open('index.html');
  watcher.changed(join(tmpdir(), 'index.md'));
  expect(change).not.toHaveBeenCalled();
});

it('serves a new asset on its first request even before the watcher reports it', async () => {
  const root = await mkdtemp(join(tmpdir(), 'docs-assets-'));
  try {
    await mkdir(join(root, 'assets/images'), { recursive: true });
    const name = 'assets/images/new.svg';
    expect(await manualAsset(root, name)).toBeUndefined();
    await writeFile(join(root, name), 'first');
    expect((await manualAsset(root, name)).toString()).toBe('first');
    await writeFile(join(root, name), 'second');
    expect((await manualAsset(root, name)).toString()).toBe('second');
    await writeFile(join(root, 'private.txt'), 'private');
    expect(await manualAsset(root, 'assets/../private.txt')).toBeUndefined();
    await writeFile(join(root, 'assets/docs.js'), 'gateway');
    expect(await manualAsset(root, 'assets/docs.js')).toBeUndefined();
    if (process.platform !== 'win32') {
      await symlink(root, join(root, 'assets/link'));
      expect(await manualAsset(root, 'assets/link/private.txt')).toBeUndefined();
    }
  } finally {
    await rm(root, { force: true, recursive: true });
  }
});
