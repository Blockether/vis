// @vitest-environment jsdom
import { describe, expect, it, vi } from 'vitest';
import { revealRenderedHit, transcriptHitRanges } from './transcript-hit';

function row(markup: string): HTMLElement {
  const element = document.createElement('div');
  element.innerHTML = markup;
  return element;
}

describe('rendered transcript hits', () => {
  it('matches a case-insensitive literal across inline markdown without touching the DOM', () => {
    const turn = row('<article data-search-side="reply"><p>before SOME <b>text: x</b> after</p></article>');
    const before = turn.innerHTML;
    const matches = transcriptHitRanges(turn, { turnId: 'old', side: 'reply', terms: ['some text: x'] });
    expect(matches.map(String)).toEqual(['SOME text: x']);
    expect(turn.innerHTML).toBe(before);
  });

  it('obeys part and side and does not find closed details or offscreen-only labels', () => {
    const turn = row(`<article data-search-side="request">needle</article>
      <article data-search-side="reply"><section data-search-parts="x"><p>needle</p></section>
        <section data-search-parts="y"><span class="sr-only">needle</span>
        <details><summary>Open</summary><p>needle</p></details>
        <div data-search-side="thinking">needle here</div></section></article>`);
    expect(transcriptHitRanges(turn, { turnId: 'old', side: 'reply', part: 'y', terms: ['needle'] })).toHaveLength(0);
    expect(transcriptHitRanges(turn, { turnId: 'old', side: 'thinking', part: 'y', terms: ['needle'] }).map(String)).toEqual(['needle']);
  });

  it('skips the name and stamp above a message', () => {
    const turn = row(`<article data-search-side="reply"><div data-search-chrome><span>Vis</span><span>T7</span></div>
      <p>Review 7: done</p></article>`);
    expect(transcriptHitRanges(turn, { turnId: 't7', side: 'reply', terms: ['review', '7'] }).map(String)).toEqual(['Review', '7']);
  });

  it('opens the nested part and returns the rendered match, but not a same-text sibling', async () => {
    const turn = row(`<article data-search-side="reply"><section data-search-parts="other"><p>needle</p></section>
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

});
