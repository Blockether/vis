// @vitest-environment jsdom
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { Reading, wordsAfter } from './dictation-preview';
import { TextReveal } from './text-reveal';

let frames: FrameRequestCallback[] = [];
let clock = 0;
let highlights: Map<string, Set<Range>>;
let reading: Reading;
let editor: HTMLElement;
let reveal: TextReveal;

const run = async (count: number) => {
  // The mutation observer reports before the next frame.
  await Promise.resolve();
  for (let i = 0; i < count; i += 1) {
    clock += 16;
    frames.splice(0).forEach((frame) => frame(clock));
  }
};
const hidden = () => [...(highlights.get('reveal-hidden') ?? [])].map(String).join('');

beforeEach(() => {
  clock += 10_000;
  highlights = new Map();
  vi.spyOn(performance, 'now').mockImplementation(() => clock);
  vi.stubGlobal('CSS', { highlights });
  vi.stubGlobal('Highlight', class extends Set<Range> {
    constructor(...ranges: Range[]) { super(ranges); }
  });
  vi.stubGlobal('requestAnimationFrame', (frame: FrameRequestCallback) => frames.push(frame));
  vi.stubGlobal('cancelAnimationFrame', () => { frames = []; });
  reading = new Reading();
  editor = document.createElement('div');
  editor.append('Draft.');
  document.body.append(editor);
  reveal = new TextReveal(editor, { live: true });
  editor.append(reading.host);
});
afterEach(() => {
  reveal.stop();
  editor.remove();
  frames = [];
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

it('writes in the words of a phrase like an answer', async () => {
  reading.paint(' Dobra, słu');
  await run(0);
  expect(hidden()).toBe(' Dobra, słu');
  await run(40);
  expect(highlights.size).toBe(0);
  reading.paint(' Dobra, słuchaj teraz mnie');
  await run(0);
  expect(hidden()).toBe('chaj teraz mnie');
  await run(40);
  expect(highlights.size).toBe(0);
});

it('corrects a word in place, without a flash of the words after it', async () => {
  reading.paint(' Dobra jest teraz');
  await run(40);
  reading.paint(' Dobre jest teraz');
  await run(0);
  expect(reading.host.textContent).toBe(' Dobre jest teraz');
  expect(highlights.size).toBe(0);
});

it('writes in only the new words of a confirmed phrase', async () => {
  reading.paint(' Dobra jest');
  await run(40);
  reading.remove();
  editor.append(' Dobra jest teraz.');
  await run(0);
  expect(hidden()).toBe(' teraz.');
  await run(40);
  expect(highlights.size).toBe(0);
});

it('finds the words after the confirmed phrase', () => {
  expect(wordsAfter('raz dwa trzy  cztery', 'Raz, dwa.')).toBe('trzy cztery');
  expect(wordsAfter('raz', 'Raz, dwa.')).toBe('');
});

it('leaves nothing behind when the phrase is confirmed', async () => {
  reading.paint(' Dobra');
  reading.remove();
  await run(1);
  expect(highlights.size).toBe(0);
  expect(document.querySelector('[data-dictation-reading]')).toBeNull();
});
