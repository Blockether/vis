import { createContext } from 'react';
import { isViewportRotating, onViewportRotation } from '../lib/viewport';
import type { ContentBlock } from '../lib/types';

// Height measurement batched across the whole transcript: THINKING bands
// deciding what they hide, and finished turns sizing their own paint skip. One
// shared observer and one animation-frame flush prevent a long session from
// doing N independent layout reads on rotation.
//
// A measure READS, and returns the write it wants performed (or nothing). Every
// read in a flush therefore happens before every write: a callback that
// measured and then restyled its own box would invalidate layout for the next
// box in the same flush, and a transcript would lay itself out once per turn.
const boxMeasures = new WeakMap<Element, () => (() => void) | void>();
const observedBoxes = new Set<Element>();
const pendingBoxes = new Set<Element>();
/**
 * Boxes whose chunk or turn is out of the band: the observer drops them, and nothing
 * measures them, until `unparkBox`. Then the observer's first answer measures them again.
 */
const parkedBoxes = new Set<Element>();
let boxFrame: number | null = null;
let boxObserver: ResizeObserver | null = null;

function flushBoxes() {
  boxFrame = null;
  if (isViewportRotating()) return;
  const targets = [...pendingBoxes];
  pendingBoxes.clear();
  const writes: Array<() => void> = [];
  for (const box of targets) {
    // A parked box lies in a skipped chunk: measuring it would lay the chunk out.
    if (parkedBoxes.has(box)) continue;
    const write = boxMeasures.get(box)?.();
    if (write) writes.push(write);
  }
  for (const write of writes) write();
}

export function scheduleBoxes(boxes: Iterable<Element>) {
  for (const box of boxes) pendingBoxes.add(box);
  if (boxFrame !== null || typeof window === 'undefined') return;
  boxFrame = window.requestAnimationFrame(flushBoxes);
}

/**
 * The one observer every box shares, and its rotation hook. Both live as long as the
 * page, so they are created here, in a scope that holds no box: closures made inside
 * `observeBox` would share its context and keep the first box it saw alive, with that
 * box's whole screen, long after the screen was gone.
 */
function sharedBoxObserver(): ResizeObserver {
  if (!boxObserver) {
    boxObserver = new ResizeObserver((entries) =>
      scheduleBoxes(entries.map((entry) => entry.target)),
    );
    onViewportRotation((phase) => {
      if (phase === 'end') scheduleBoxes(observedBoxes);
    });
  }
  return boxObserver;
}

export function observeBox(box: Element, measure: () => (() => void) | void): () => void {
  boxMeasures.set(box, measure);
  observedBoxes.add(box);
  if (typeof ResizeObserver !== 'undefined') sharedBoxObserver().observe(box);
  return () => {
    boxObserver?.unobserve(box);
    parkedBoxes.delete(box);
    observedBoxes.delete(box);
    pendingBoxes.delete(box);
    boxMeasures.delete(box);
  };
}

/**
 * Stop resizing reports for a box out of the band. Measured on 2 000 turns, the observer
 * walked every turn in every frame of a stream. The box's chunk or turn reports for it.
 */
export function parkBox(box: Element): void {
  if (!observedBoxes.has(box) || parkedBoxes.has(box)) return;
  parkedBoxes.add(box);
  boxObserver?.unobserve(box);
}

export function unparkBox(box: Element): void {
  if (!parkedBoxes.delete(box)) return;
  boxObserver?.observe(box);
}

/** Settled prose strings that are actually painted as the answer. */
export function answeredProse(
  blocks: readonly ContentBlock[] | undefined,
  promoted = '',
): ReadonlySet<string> {
  const answered = new Set<string>();
  for (const block of blocks ?? []) {
    if (!['prose', 'visual', 'conversation'].includes(block.type)) continue;
    const markdown = (block.type === 'conversation' ? block.text : block.markdown)?.trim();
    if (markdown) answered.add(markdown);
  }
  const promotedAnswer = promoted.trim();
  if (promotedAnswer) answered.add(promotedAnswer);
  return answered;
}

export const ProviderSettingsContext = createContext<((providerId?: string) => void) | undefined>(undefined);

/**
 * Whether a windowed turn in the scroller's view still waits for its earlier steps.
 * They land above the turn's newest steps, so all content above them in view moves.
 */
export function earlierStepsPendingInView(scroller: Element): boolean {
  const view = scroller.getBoundingClientRect();
  return Array.from(scroller.querySelectorAll('[data-earlier-steps]')).some((mark) => {
    const { top } = mark.getBoundingClientRect();
    return top > view.top && top < view.bottom;
  });
}
