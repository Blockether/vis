// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { clearTranscriptHit, holdTranscriptHit, revealRenderedHit, transcriptHitRanges } from './transcript-hit';

function row(markup: string): HTMLElement {
  const element = document.createElement('div');
  element.innerHTML = markup;
  return element;
}

describe('rendered transcript hits', () => {
  it('matches a case-insensitive literal across inline markdown without touching the DOM', () => {
    const turn = row('<article data-search-side="reply" data-search-text><p>before SOME <b>text: x</b> after</p></article>');
    const before = turn.innerHTML;
    const matches = transcriptHitRanges(turn, { turnId: 'old', side: 'reply', terms: ['some text: x'] });
    expect(matches.map(String)).toEqual(['SOME text: x']);
    expect(turn.innerHTML).toBe(before);
  });

  it('obeys part and side and does not find closed details or offscreen-only labels', () => {
    const turn = row(`<article data-search-side="request" data-search-text>needle</article>
      <article data-search-side="reply" data-search-text><section data-search-parts="x"><p>needle</p></section>
        <section data-search-parts="y"><span class="sr-only">needle</span>
        <details><summary>Open</summary><p>needle</p></details>
        <div data-search-side="thinking">needle here</div></section></article>`);
    expect(transcriptHitRanges(turn, { turnId: 'old', side: 'reply', part: 'y', terms: ['needle'] })).toHaveLength(0);
    expect(transcriptHitRanges(turn, { turnId: 'old', side: 'thinking', part: 'y', terms: ['needle'] }).map(String)).toEqual(['needle']);
  });

  it('opens the nested part and returns the rendered match, but not a same-text sibling', async () => {
    const turn = row(`<article data-search-side="reply" data-search-text><section data-search-parts="other"><p>needle</p></section>
      <details data-search-parts="target"><summary>Output</summary><p>needle</p></details></article>`);
    document.body.append(turn);
    const geometry = vi.spyOn(document, 'createRange');
    const createRange = Document.prototype.createRange;
    geometry.mockImplementation(() => Object.assign(createRange.call(document), {
      getBoundingClientRect: () => ({ top: 10, bottom: 20, height: 10 }),
    }));
    try {
      const ranges = await revealRenderedHit(turn, { turnId: 'old', side: 'reply', part: 'target', terms: ['needle'] },
        new AbortController().signal);
      expect(ranges.map(String)).toEqual(['needle']);
      expect(turn.querySelector('details')?.open).toBe(true);
      expect(turn.querySelector('details')?.contains(ranges[0].startContainer)).toBe(true);
      expect((await revealRenderedHit(turn, { turnId: 'old', side: 'reply', part: 'target', terms: ['absent'] },
        new AbortController().signal))).toEqual([]);
    } finally {
      geometry.mockRestore();
      turn.remove();
    }
  });

  it('finds text of messages and answers, not the tool output beside it', () => {
    const turn = row(`<article data-search-side="reply"><section data-search-parts="step">
      <div data-search-text><p>needle in prose</p></div><pre>needle in stdout</pre></section></article>`);
    expect(transcriptHitRanges(turn, { turnId: 't', side: 'reply', part: 'step', terms: ['needle'] })
      .map((range) => range.startContainer.textContent)).toEqual(['needle in prose']);
  });
});

describe('the painted hit', () => {
  const sets = new Map<string, Range[]>();
  beforeEach(() => {
    sets.clear();
    vi.stubGlobal('Highlight', class extends Array<Range> {});
    vi.stubGlobal('CSS', { highlights: {
      set: (name: string, ranges: Range[]) => sets.set(name, [...ranges]),
      delete: (name: string) => sets.delete(name),
    } });
  });
  afterEach(() => {
    clearTranscriptHit();
    vi.unstubAllGlobals();
  });
  const painted = () => Object.fromEntries([...sets].map(([name, ranges]) => [name, ranges.map((range) =>
    `${range.startContainer.textContent}@${range.startOffset}`)]));

  it('paints the match the counter names apart from the other matches', () => {
    const turn = row('<article data-search-side="reply" data-search-text><p>one needle, two needle, three needle</p></article>');
    holdTranscriptHit(turn, { turnId: 't', side: 'reply', occurrence: 1, terms: ['needle'] });
    const text = 'one needle, two needle, three needle';
    expect(painted()).toEqual({
      'transcript-hit': [`${text}@4`, `${text}@30`],
      'transcript-hit-active': [`${text}@16`],
    });
  });

  it('paints again when a paragraph replaces its text, as justified prose with inline code does', async () => {
    const turn = row('<article data-search-side="reply" data-search-text><p>use <code>needle</code> here</p></article>');
    document.body.append(turn);
    try {
      holdTranscriptHit(turn, { turnId: 't', side: 'reply', terms: ['needle'] });
      // Justified prose swaps its native text for one span per line once the paragraph nears the screen.
      turn.querySelector('p')!.innerHTML = '<span>use <code>needle</code></span> <span>here</span>';
      expect(String(sets.get('transcript-hit-active')?.[0])).toBe('');
      await vi.waitFor(() => expect(String(sets.get('transcript-hit-active')?.[0])).toBe('needle'));
      expect(painted()).toEqual({ 'transcript-hit-active': ['use @4'] });
    } finally {
      turn.remove();
    }
  });
});
