import { flushSync } from 'react-dom';

export type TranscriptHit = {
  turnId: string;
  turnPosition?: number;
  side: 'request' | 'reply' | 'thinking';
  part?: string;
  terms: readonly string[];
};

const BLOCK = 'p,pre,li,td,th,h1,h2,h3,h4,h5,h6,div,section,article';
// The name and stamp above a message are chrome too: `T7` is not the text of turn 7.
const CHROME = '[hidden],[inert],[aria-hidden=true],.sr-only,button,summary,footer,[data-search-chrome]';
const HIGHLIGHT = 'transcript-hit';

function scopeFor(row: HTMLElement, part?: string): HTMLElement | null {
  if (!part) return null;
  return Array.from(row.querySelectorAll<HTMLElement>('[data-search-parts]')).find((partNode) =>
    partNode.dataset.searchParts?.split(' ').includes(part)) ?? null;
}

/** Find literal text, including across inline markup. The Range does not change DOM or selection. */
export function transcriptHitRanges(row: HTMLElement, hit: TranscriptHit): Range[] {
  const scope = scopeFor(row, hit.part) ?? row;
  const walker = row.ownerDocument.createTreeWalker(scope, NodeFilter.SHOW_TEXT);
  const terms = hit.terms.filter(Boolean).map((term) => new RegExp(term.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'), 'giu'));
  const ranges: Range[] = [];
  let block: Element | null = null;
  let nodes: Text[] = [];
  const collect = () => {
    if (!nodes.length) return;
    const text = nodes.map((node) => node.data).join('');
    const endpoint = (index: number): [Text, number] => {
      for (const node of nodes) {
        if (index <= node.length) return [node, index];
        index -= node.length;
      }
      const last = nodes[nodes.length - 1];
      return [last, last.length];
    };
    const matches = terms.flatMap((term) => Array.from(text.matchAll(term)));
    matches.sort((a, b) => a.index - b.index);
    for (const match of matches) {
      const range = row.ownerDocument.createRange();
      range.setStart(...endpoint(match.index));
      range.setEnd(...endpoint(match.index + match[0].length));
      ranges.push(range);
    }
    nodes = [];
  };
  while (walker.nextNode()) {
    const text = walker.currentNode as Text;
    const parent = text.parentElement;
    const side = parent?.closest<HTMLElement>('[data-search-side]');
    if (!parent || side?.dataset.searchSide !== hit.side || parent.closest(CHROME) || parent.closest('details:not([open])')) continue;
    const nextBlock = parent.closest(BLOCK);
    if (block !== nextBlock) collect();
    block = nextBlock;
    nodes.push(text);
  }
  collect();
  return ranges;
}

export function paintTranscriptHit(ranges: Range[] = []): void {
  if (!globalThis.CSS?.highlights) return;
  if (!ranges.length || typeof Highlight === 'undefined') CSS.highlights.delete(HIGHLIGHT);
  else CSS.highlights.set(HIGHLIGHT, new Highlight(...ranges));
}

function readable(range: Range): boolean {
  const box = range.getBoundingClientRect();
  if (!box.height) return false;
  let node = range.startContainer.parentElement;
  while (node && !node.hasAttribute('data-turn-id')) {
    if (node.hasAttribute('data-search-peek') && box.bottom > node.getBoundingClientRect().bottom + 1) return false;
    node = node.parentElement;
  }
  return true;
}

/** Open one layer at a time so an already visible hit leaves other disclosures alone. */
export async function revealRenderedHit(row: HTMLElement, hit: TranscriptHit, signal: AbortSignal): Promise<Range[]> {
  const tried = new Set<Element>();
  const deadline = performance.now() + 10_000;
  const nextFrame = () => new Promise<void>((done) => requestAnimationFrame(() => done()));
  while (row.isConnected && !signal.aborted) {
    const ranges = transcriptHitRanges(row, hit);
    if (ranges.length && readable(ranges[0])) return ranges;
    const scope = scopeFor(row, hit.part) ?? (hit.side === 'request'
      ? row.querySelector('[data-search-side=request]') : row.querySelector('[data-search-side=reply]'));
    const openers = scope?.querySelectorAll<HTMLElement>(
      '[data-step-digest][aria-expanded=false], [data-search-toggle][aria-expanded=false], details:not([open]) > summary',
    );
    const controls = [...(openers ?? [])];
    if (scope?.matches('details:not([open])')) {
      const summary = scope.querySelector<HTMLElement>(':scope > summary');
      if (summary) controls.unshift(summary);
    }
    const next = controls.find((item) => !tried.has(item));
    if (!next) {
      if (performance.now() > deadline || !row.querySelector('[data-search-wait], [data-trace-ramping]')) return [];
      await nextFrame();
      continue;
    }
    tried.add(next);
    flushSync(() => next.click());
    // Native details delivers toggle separately, and a disclosure can create its
    // opening animation at layout. Wait for that commit, then display it whole.
    await nextFrame();
    if (signal.aborted || !row.isConnected) break;
    for (const animation of scope?.getAnimations?.({ subtree: true }) ?? []) {
      if (animation.playState === 'running' && animation.effect?.getTiming().iterations === 1) animation.finish();
    }
  }
  return [];
}
