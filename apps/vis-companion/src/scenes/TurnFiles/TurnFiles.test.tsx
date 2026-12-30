// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';

import type { GatewayClient } from '@/lib/gateway';
import { mentionedFiles, turnFiles } from '@/lib/turn-files';
import type { IterationAttachment } from '@/lib/wire.generated';
import { storyTrace } from '@/test-data/steps';
import { storedZip } from '@/lib/zip-harness';
import { iterationAttachment } from '@/test-wire';
import { AssistantMessage, AttachmentRail } from '@/scenes/ChatContent/ChatContent';

const ID = '11111111-2222-4333-8444-555555555555';
const OLD_ID = '11111111-2222-4333-8444-666666666666';
const file = (filename: string, index: number, more: Partial<IterationAttachment> = {}) => iterationAttachment({
  filename, index, iteration_id: 'i1', attachment_id: `id-${index}`, media_type: 'text/plain', size: 6_293, version: 1, ...more,
});
const attachmentBlob = vi.fn(async () => new Blob(['line 1 needle\nline 2 needle\n']));
const attachmentUrl = vi.fn(async () => 'blob:file');
const client = { attachmentBlob, attachmentUrl, retainAttachment: () => () => {} } as unknown as GatewayClient;

function answer(markdown: string, attachments: IterationAttachment[]) {
  const trace = storyTrace([{ attachments }] as unknown as Parameters<typeof storyTrace>[0]);
  const turn = {
    turn_id: 't1', position: 1, status: 'done', created_at: 0,
    content: markdown ? [{ id: 'answer', type: 'prose', markdown }] : [], ...trace,
  } as unknown as Parameters<typeof AssistantMessage>[0]['turn'];
  return render(<AssistantMessage turn={turn} client={client} sid="s1" />);
}
const line = () => document.querySelector<HTMLElement>('[data-files-line]');
const link = (name: string) => screen.getByRole('button', { name });
/** The keyboard reaches the link. jsdom does not know `:focus-visible`. */
const tabTo = (name: string) => {
  const target = link(name);
  const matches = target.matches.bind(target);
  vi.spyOn(target, 'matches').mockImplementation((selector: string) => selector === ':focus-visible' || matches(selector));
  act(() => target.focus());
  return target;
};
const hover = (name: string) => {
  const trigger = link(name).closest('[data-slot="tooltip-trigger"]')!;
  fireEvent(trigger, new MouseEvent('pointerover', { bubbles: true }));
  return trigger;
};

beforeEach(() => { attachmentBlob.mockClear(); attachmentUrl.mockClear(); });
afterEach(() => { cleanup(); vi.useRealTimers(); vi.unstubAllGlobals(); });

it.each([
  ['a link', 'The data is in [a.txt](a.txt).'],
  ['a link by id', `The data is in [a.txt](attachment://${ID}).`],
  ['inline code', 'The data is in `a.txt`.'],
])('shows a file that the answer names by %s once, in its sentence', (_case, markdown) => {
  answer(markdown, [file('a.txt', 0, { attachment_id: ID })]);
  expect(link('a.txt').closest('p')).toHaveTextContent('The data is in a.txt.');
  expect(line()).toBeNull();
  expect(attachmentBlob).not.toHaveBeenCalled();
  expect(attachmentUrl).not.toHaveBeenCalled();
});

it('lists the files that the answer does not name under a rule', () => {
  answer('Read `a.txt` first.', [file('a.txt', 0), file('b.txt', 1), file('c.pdf', 2, { media_type: 'application/pdf' })]);
  expect(line()).toHaveTextContent('Also attached: b.txt, c.pdf');
  expect(line()).toHaveClass('border-t');
});

it('says Attached when the answer names no file, and draws no rule without an answer', () => {
  const view = answer('Done.', [file('a.txt', 0)]);
  expect(line()).toHaveTextContent(/^Attached: a\.txt$/);
  expect(line()).toHaveClass('border-t');
  view.unmount();
  answer('', [file('a.txt', 0)]);
  expect(line()).not.toHaveClass('border-t');
});

it('leaves code in a web link and a path on disk alone', () => {
  answer('See [`a.txt`](https://example.com/a.txt) and `src/a.txt`.', [file('a.txt', 0)]);
  expect(line()).toHaveTextContent('Attached: a.txt');
  expect(screen.getAllByRole('button', { name: 'a.txt' })).toHaveLength(1);
});

it('opens the document on a press', async () => {
  answer('Read `a.txt`.', [file('a.txt', 0)]);
  fireEvent.click(link('a.txt'));
  await waitFor(() => expect(screen.getByRole('dialog', { name: 'a.txt' })).toBeInTheDocument());
  expect(attachmentUrl).toHaveBeenCalledWith('s1', 'i1', 0);
});

it('opens the version that the link names', async () => {
  answer(`Compare [the first cut](attachment://${OLD_ID}).`, [
    file('a.txt', 0, { attachment_id: OLD_ID }), file('a.txt', 1, { attachment_id: ID, version: 2 }),
  ]);
  fireEvent.click(link('the first cut'));
  await waitFor(() => expect(within(screen.getByRole('dialog', { name: 'a.txt' })).getByText('v1 of 2')).toBeInTheDocument());
  expect(attachmentUrl).toHaveBeenCalledWith('s1', 'i1', 0);
});

it('previews the first lines for the keyboard and closes on Escape', async () => {
  answer('Read `a.txt`.', [file('a.txt', 0, { version: 4 })]);
  tabTo('a.txt');
  const note = await screen.findByRole('tooltip');
  await waitFor(() => expect(note).toHaveTextContent('line 2 needle'));
  expect(note).toHaveTextContent('Text · v4 · 6.1KB');
  expect(note).toHaveTextContent('2 lines');
  fireEvent.keyDown(document, { key: 'Escape' });
  expect(screen.queryByRole('tooltip')).toBeNull();
});

it.each([
  ['an empty file', async () => new Blob([]), 'Empty file'],
  ['a failed read', async () => { throw new Error('gone'); }, 'Cannot load this document.'],
])('names %s in the preview', async (_case, read, words) => {
  attachmentBlob.mockImplementationOnce(read);
  answer('Read `a.txt`.', [file('a.txt', 0)]);
  tabTo('a.txt');
  await waitFor(() => expect(screen.getByRole('tooltip')).toHaveTextContent(words));
});

it('closes the preview when Enter opens the file', async () => {
  answer('Read `a.txt`.', [file('a.txt', 0)]);
  const target = tabTo('a.txt');
  expect(await screen.findByRole('tooltip')).toBeInTheDocument();
  fireEvent.click(target);
  await waitFor(() => expect(screen.getByRole('dialog', { name: 'a.txt' })).toBeInTheDocument());
  expect(screen.queryByRole('tooltip')).toBeNull();
});

it('drops a waiting preview when the file is pressed', () => {
  vi.useFakeTimers();
  answer('Read `a.txt`.', [file('a.txt', 0)]);
  const trigger = hover('a.txt');
  fireEvent.pointerDown(trigger);
  act(() => { vi.advanceTimersByTime(1_000); });
  expect(screen.queryByRole('tooltip')).toBeNull();
});

it('keeps a file of a step that the turn does not hold as a link', () => {
  render(<AttachmentRail client={client} sid="s1" attachments={[file('a.txt', 0)]} />);
  expect(line()).toHaveTextContent('Attached: a.txt');
});

it('reads names from links and inline code, not from a code block', () => {
  const files = turnFiles([file('a.txt', 0), file('my notes.md', 1), file('c.txt', 2)]);
  expect([...mentionedFiles(files, '```\n`a.txt`\n```\n[n](<my notes.md>) [m](my%20notes.md) ./c.txt')]).toEqual(['my notes.md']);
  expect([...mentionedFiles(files, '[c](./c.txt) and `/tmp/a.txt`')]).toEqual(['c.txt']);
});

/** Give the opened document these bytes. */
// jsdom's Blob is not a body that Response can read.
const serve = (body: ArrayBuffer | string) => vi.stubGlobal('fetch', vi.fn(async () => new Response(body)));

it('opens a ZIP archive in the archive reader, not in a frame', async () => {
  serve(await storedZip([{ name: 'logs/run.txt', data: new TextEncoder().encode('one line') }]).arrayBuffer());
  answer('Read `out.zip`.', [file('out.zip', 0, { media_type: 'application/zip' })]);
  fireEvent.click(link('out.zip'));
  const reader = await screen.findByRole('dialog', { name: 'out.zip' });
  expect(await within(reader).findByRole('list', { name: 'Files in out.zip' })).toHaveTextContent('run.txt');
  expect(document.querySelector('iframe')).toBeNull();
});

it('opens a CSV file as a table, not in a frame', async () => {
  serve('model,cost\nopus,12\nsonnet,4\n');
  answer('Read `cost.csv`.', [file('cost.csv', 0, { media_type: 'text/csv' })]);
  fireEvent.click(link('cost.csv'));
  const reader = await screen.findByRole('dialog', { name: 'cost.csv' });
  expect(await within(reader).findByRole('grid', { name: 'cost.csv' })).toHaveTextContent('sonnet');
  expect(document.querySelector('iframe')).toBeNull();
});
