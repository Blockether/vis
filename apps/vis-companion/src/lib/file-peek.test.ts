import { expect, it, vi } from 'vitest';

import { iterationAttachment } from '../test-wire';
import { isLog, logPeek, readFilePeek, versionDiff } from './file-peek';
import type { GatewayClient } from './gateway';
import { turnFiles } from './turn-files';
import { storedZip } from './zip-harness';

const encode = (text: string) => new TextEncoder().encode(text);
/** Read the newest of these versions, given from the oldest. */
function peek(filename: string, media_type: string, ...bodies: (Blob | string | null)[]) {
  const files = turnFiles(bodies.map((_, index) => iterationAttachment({
    filename, media_type, index, iteration_id: 'i1', attachment_id: `id-${index}`, size: 1, version: index + 1,
  })));
  const attachmentBlob = vi.fn(async (_sid: string, _step: string, index: number) => {
    const body = bodies[index];
    if (body === null) throw new Error('gone');
    return typeof body === 'string' ? new Blob([body]) : body;
  });
  return readFilePeek({ client: { attachmentBlob } as unknown as GatewayClient, sid: 's1', file: files[0], at: 0 });
}
const swap = (lines: string[], at: number, text: string) => lines.map((line, index) => (index === at ? text : line));
const numbered = (n: number) => Array.from({ length: n }, (_, at) => `line ${at + 1}`);

it('names the one line that changed and keeps the lines round it', () => {
  const before = numbered(20);
  const change = versionDiff(before, swap(before, 6, 'line 7 changed'), 'v4');
  expect(change?.says).toBe('Line 7 changed since v4');
  expect(change?.diff.lines.map(({ kind, text }) => [kind, text])).toEqual([
    ['hunk', '@@ -5,5 +5,5 @@'], ['context', 'line 5'], ['context', 'line 6'], ['deletion', 'line 7'],
    ['addition', 'line 7 changed'], ['context', 'line 8'], ['context', 'line 9'],
  ]);
});

it('gives each distant change its own hunk', () => {
  const before = numbered(30);
  const change = versionDiff(before, swap(swap(before, 2, 'a'), 24, 'b'), 'v1');
  expect(change?.diff.lines.filter((line) => line.kind === 'hunk').map((line) => line.text)).toEqual(['@@ -1,5 +1,5 @@', '@@ -23,5 +23,5 @@']);
  expect(change?.says).toBe('2 lines added, 2 removed since v1');
});

it('reports only additions, a new start and no change', () => {
  expect(versionDiff(['a'], ['a', 'b'], 'v1')?.says).toBe('1 line added since v1');
  expect(versionDiff([], ['a'], 'v1')?.diff.lines[0].text).toBe('@@ -0,0 +1,1 @@');
  expect(versionDiff(['a'], ['a'], 'v1')).toBeNull();
});

it('compares two large versions without a table of all lines', () => {
  const change = versionDiff(numbered(2_000), numbered(2_000).map((line) => `${line}!`), 'v1');
  expect(change?.diff).toMatchObject({ additions: 2_000, deletions: 2_000, is_truncated: true });
});

it('shows the change of a text, and its start when the older version cannot be read', async () => {
  expect(await peek('a.txt', 'text/plain', 'one\ntwo\n', 'one\nthree\n')).toMatchObject({ kind: 'diff', says: 'Line 2 changed since v1' });
  expect(await peek('a.txt', 'text/plain', null, 'one\nthree\n')).toMatchObject({ kind: 'lines', says: '2 lines', text: 'one\nthree' });
});

it('finds the last error of a log and its place in time', () => {
  const lines = Array.from({ length: 20 }, (_, at) => `2026-12-29 14:${String(at).padStart(2, '0')}:00 ${at === 9 ? 'ERROR lost' : 'ok, 0 errors'}`);
  const log = logPeek(lines, true);
  expect(log.says).toBe('1 error at 14:09 in 20 lines');
  if (log.kind !== 'log') throw new Error('expected a log');
  expect(log.pulse).toMatchObject({ from: '14:00', to: '14:19' });
  expect(log.pulse?.bars.reduce((sum, bar) => sum + bar, 0)).toBe(20);
  expect(log.rows.filter((row) => row.isError)).toHaveLength(1);
});

it('keeps the order of a log that passes midnight, and draws no time without one', () => {
  const night = ['23:58:00', '23:59:00', '00:00:00', '00:01:00', '00:02:00', '00:03:00', '00:04:00', '00:05:00'].map((time) => `${time} ok`);
  expect(logPeek(night, true)).toMatchObject({ says: '8 lines', pulse: { from: '23:58', to: '00:05' } });
  expect(logPeek(['start', 'failed to read'], true)).toMatchObject({ says: '1 error in 2 lines', pulse: null });
});

it('takes a text for a log by its name or its times', () => {
  expect(isLog('run.log', ['x'])).toBe(true);
  expect(isLog('a.txt', numbered(20))).toBe(false);
  expect(isLog('a.txt', numbered(20).map((line) => `[14:00:01] ${line}`))).toBe(true);
});

it('counts a table and scales only columns of numbers', async () => {
  expect(await peek('cost.csv', 'text/csv', 'model,cost\nopus,12\nsonnet,4\n')).toMatchObject({
    kind: 'table', says: '2 rows, 2 columns', head: ['model', 'cost'], rows: [['opus', '12'], ['sonnet', '4']], most: [null, 12],
  });
});

it('shows the keys of JSON, and its text when it is broken', async () => {
  expect(await peek('a.json', 'application/json', '{"name":"vis","limits":{"steps":3}}')).toMatchObject({
    kind: 'json', says: '2 keys in 2 levels',
    rows: [{ key: 'name', value: 'vis', type: 'string' }, { key: 'limits', value: '1 key', type: 'group' }, { key: 'steps', value: '3', type: 'number', isNested: true }],
  });
  expect(await peek('a.json', 'application/json', '{"name":')).toMatchObject({ kind: 'lines' });
});

it('lists the largest files of an archive first', async () => {
  const zip = storedZip([{ name: 'a.txt', data: encode('a') }, { name: 'b.txt', data: encode('bbbb') }]);
  expect(await peek('out.zip', 'application/zip', zip)).toMatchObject({ kind: 'files', says: '2 files, 5B unpacked', files: [{ name: 'b.txt', size: 4 }, { name: 'a.txt', size: 1 }] });
});

it('counts Markdown outside its code and loads no picture', async () => {
  const text = '# One\n\n- a\n- b\n\n```\n# not a heading\n```\n![seen](https://example.test/x.png)\n';
  const read = await peek('a.md', 'text/markdown', text);
  expect(read.says).toBe('1 heading, 2 points');
  expect(JSON.stringify(read)).not.toContain('example.test');
});

it('says when a file is empty, and fails when it cannot be read', async () => {
  expect(await peek('a.txt', 'text/plain', '')).toEqual({ kind: 'none', says: 'Empty file' });
  await expect(peek('a.txt', 'text/plain', null)).rejects.toThrow('gone');
});
