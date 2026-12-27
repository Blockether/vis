import { flushSync } from 'react-dom';
import type { FindMode } from './gateway';
import type { TranscriptSearch } from './wire.generated';

export type TranscriptHit = {
  turnId: string;
  turnPosition?: number;
  side: TranscriptSearch['hits'][number]['side'];
  part?: string;
  /** Which match of its part the hit names, from 0. */
  occurrence?: number;
  terms: readonly string[];
  mode?: FindMode;
};

/**
 * The pattern of one find term, or null when it does not compile. A regex reads as in
 * VS Code find: JavaScript syntax with the `u` and `m` flags, as the gateway reads it.
 */
export function findPattern(term: string, mode?: FindMode): RegExp | null {
  const source = mode?.regex ? term : term.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
  try {
    return new RegExp(source, `g${mode?.matchCase ? '' : 'i'}mu`);
  } catch {
    return null;
  }
}

/** Where a pattern matches `text`, without empty matches, which mark nothing. */
export function patternMatches(text: string, pattern: RegExp): RegExpExecArray[] {
  return Array.from(text.matchAll(pattern)).filter((match) => match[0].length > 0);
}

const BLOCK = 'p,pre,li,td,th,h1,h2,h3,h4,h5,h6,div,section,article';
const CHROME = '[hidden],[inert],[aria-hidden=true],.sr-only,button,summary,footer';
const HIGHLIGHT = 'transcript-hit';
const ACTIVE = 'transcript-hit-active';

function partScope(row: HTMLElement, part?: string): HTMLElement | null {
  if (!part) return null;
  return Array.from(row.querySelectorAll<HTMLElement>('[data-search-parts]')).find((partNode) =>
    partNode.dataset.searchParts?.split(' ').includes(part)) ?? null;
}

/** The element that holds a hit: its part, else the request or the reply of the row. */
function scopeFor(row: HTMLElement, hit: TranscriptHit): HTMLElement | null {
  return partScope(row, hit.part) ??
    row.querySelector<HTMLElement>(`[data-search-side=${hit.side === 'request' ? 'request' : 'reply'}]`);
}

/** The match a hit names among the matches of its part. */
export function activeRange(ranges: readonly Range[], hit: TranscriptHit): Range | undefined {
  return ranges[Math.min(hit.occurrence ?? 0, ranges.length - 1)];
}

/**
 * Find literal text, including across inline markup. Only text marked `data-search-text`
 * counts: messages and answers, not tool output. The Range does not change DOM or selection.
 */
export function transcriptHitRanges(row: HTMLElement, hit: TranscriptHit): Range[] {
  const scope = scopeFor(row, hit) ?? row;
  const walker = row.ownerDocument.createTreeWalker(scope, NodeFilter.SHOW_TEXT);
  const terms = hit.terms.filter(Boolean).flatMap((term) => findPattern(term, hit.mode) ?? []);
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
    const matches = terms.flatMap((term) => patternMatches(text, term));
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
    if (!parent || side?.dataset.searchSide !== hit.side || !parent.closest('[data-search-text]') ||
      parent.closest(CHROME) || parent.closest('details:not([open])')) continue;
    const nextBlock = parent.closest(BLOCK);
    if (block !== nextBlock) collect();
    block = nextBlock;
    nodes.push(text);
  }
  collect();
  return ranges;
}

function paint(ranges: readonly Range[], active?: Range): void {
  if (!globalThis.CSS?.highlights) return;
  const others = ranges.filter((range) => range !== active);
  if (!others.length || typeof Highlight === 'undefined') CSS.highlights.delete(HIGHLIGHT);
  else CSS.highlights.set(HIGHLIGHT, new Highlight(...others));
  if (!active || typeof Highlight === 'undefined') CSS.highlights.delete(ACTIVE);
  else CSS.highlights.set(ACTIVE, new Highlight(active));
}

let held: { observer: MutationObserver; frame: number } | null = null;

/** Clear the painted hit and stop following its row. */
export function clearTranscriptHit(): void {
  if (held) {
    held.observer.disconnect();
    cancelAnimationFrame(held.frame);
    held = null;
  }
  paint([]);
}

/**
 * Paint every match of the hit's part and the one it names in its own color. A paragraph
 * can replace its text nodes after the paint (justified prose composes its lines once it
 * nears the screen), which empties the ranges, so the row is searched again after each
 * change. Returns the named match.
 */
export function holdTranscriptHit(row: HTMLElement, hit: TranscriptHit, ranges = transcriptHitRanges(row, hit)): Range | undefined {
  clearTranscriptHit();
  const active = activeRange(ranges, hit);
  paint(ranges, active);
  if (typeof MutationObserver === 'undefined') return active;
  const state = { frame: 0, observer: new MutationObserver(() => {
    if (state.frame) return;
    state.frame = requestAnimationFrame(() => {
      state.frame = 0;
      if (held !== state) return;
      const next = transcriptHitRanges(row, hit);
      paint(next, activeRange(next, hit));
    });
  }) };
  state.observer.observe(row, { childList: true, subtree: true, characterData: true });
  held = state;
  return active;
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
    const active = activeRange(ranges, hit);
    if (active && readable(active)) return ranges;
    const scope = scopeFor(row, hit);
    const openers = scope?.querySelectorAll<HTMLElement>(
      '[data-step-digest][aria-expanded=false], [data-search-toggle][aria-expanded=false], details:not([open]) > summary',
    );
    const controls = [...(openers ?? [])];
    if (hit.side === 'thinking') {
      const thinking = scope?.querySelector<HTMLElement>('[data-tab-id="thinking"][aria-selected=false]');
      if (thinking) controls.unshift(thinking);
    }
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
