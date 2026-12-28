import { expect, it, vi } from 'vitest';
import { fileFolders } from './file-folders';
import type { FileSuggestion } from './wire.generated';

const row: FileSuggestion = { name: 'file.ts', size: '', status: '', age: '' };

it('joins a prefetch, isolates clients, sessions and hidden files, and retries failures', async () => {
  const suggestFiles = vi.fn(async () => [row]);
  const cache = fileFolders({ suggestFiles });
  const first = cache.read('one', false, '.');
  expect(cache.read('one', false, '.')).toBe(first);
  await first;
  await cache.read('one', false, '.');
  expect(suggestFiles).toHaveBeenCalledTimes(1);
  await cache.read('two', false, '.');
  await cache.read('one', true, '.');
  await fileFolders({ suggestFiles }).read('one', false, '.');
  expect(suggestFiles).toHaveBeenCalledTimes(4);
  suggestFiles.mockRejectedValueOnce(new Error('Denied'));
  await expect(cache.read('one', false, '.', true)).rejects.toThrow('Denied');
  expect(cache.peek('one', false, '.')).toBeUndefined();
  await cache.read('one', false, '.');
  expect(suggestFiles).toHaveBeenCalledTimes(6);
});

it('isolates a changed working folder even when the session id stays the same', async () => {
  let root = '/one';
  const cache = fileFolders({
    cachedSession: () => ({ root }),
    suggestFiles: async () => [row],
  });
  await cache.read('s', false, '.');
  const pending = cache.read('s', false, 'child/');
  root = '/two';
  expect(cache.peek('s', false, '.')).toBeUndefined();
  await expect(pending).rejects.toThrow('Session folder changed');
});

it('does not restore forgotten rows when the transport ignores cancellation', async () => {
  const cache = fileFolders({ suggestFiles: async () => [row] });
  const pending = cache.read('gone', false, '.');
  cache.forget('gone');
  await expect(pending).rejects.toThrow();
  expect(cache.peek('gone', false, '.')).toBeUndefined();
});

it('bounds folders by count and estimated bytes and keeps the most recently used', async () => {
  const suggestFiles = vi.fn(async () => [row]);
  const cache = fileFolders({ suggestFiles });
  for (let i = 0; i < 64; i++) await cache.read('s', false, `${i}/`);
  await cache.read('s', false, '0/');
  await cache.read('s', false, '64/');
  expect(cache.peek('s', false, '0/')).toBeDefined();
  expect(cache.peek('s', false, '1/')).toBeUndefined();
  const large = Array.from({ length: 1000 }, (_, i) => ({ ...row, name: 'a'.repeat(220) + i }));
  suggestFiles.mockResolvedValue(large);
  await cache.read('s', false, 'large/');
  await cache.read('s', false, 'next/');
  expect(cache.peek('s', false, 'large/')).toBeUndefined();
  expect(cache.peek('s', false, 'next/')).toBe(large);
  expect([...cache.memoryCells()].reduce((sum, cell) => sum + cell.bytes, 0)).toBeLessThanOrEqual(1024 * 1024);
});
