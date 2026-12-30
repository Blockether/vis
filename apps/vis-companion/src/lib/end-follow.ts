import { bottomOf, followEnd } from './reading-position';

/** About how far the view is behind an end that moves at an even speed. */
const FOLLOW_MS = 160;
const LONGEST_FRAME_MS = 50;
// A late animation frame must not skip a whole line of streamed text.
const MAX_STEP_PX = 16;

/** A position that follows `end`, and its speed in pixels per millisecond. */
export type Follow = { at: number; speed: number };

/**
 * One frame of a critically damped spring. It starts and stops gently, never passes the
 * end, and keeps its speed when the end moves again: a stream of lines is one motion.
 */
export function nextFollow({ at, speed }: Follow, end: number, elapsed: number): Follow {
  const stiffness = 2 / FOLLOW_MS;
  const decay = Math.exp(-stiffness * elapsed);
  const gap = at - end;
  const pull = (speed + stiffness * gap) * elapsed;
  const next = end + (gap + pull) * decay;
  if (next >= end - 0.5) return { at: end, speed: 0 };
  return { at: next, speed: (speed - stiffness * pull) * decay };
}

type EndFollowPorts = {
  /** The follow still owns the scroller: no gesture, no rotation, no other movement. */
  isAllowed: () => boolean;
  /** The follow wrote a new position. */
  onMove: (viewport: HTMLElement) => void;
};

/**
 * Keeps the end of a running turn in view without a jump.
 *
 * Growth on screen or below it moves the view smoothly. Growth above the screen, such
 * as earlier steps, is not motion: it is billed at once, so the lines on screen stay.
 */
export class EndFollow {
  private frame = 0;
  private last = 0;
  /** The exact position. A browser can round `scrollTop`. */
  private at = 0;
  private speed = 0;
  private viewport: HTMLElement | null = null;
  private mark: { element: Element; top: number } | null = null;
  private readonly ports: EndFollowPorts;

  constructor(ports: EndFollowPorts) {
    this.ports = ports;
  }

  /** Follow the end of `viewport`. `live` is the running turn, or null to go there at once. */
  grow(viewport: HTMLElement, live: Element | null): void {
    this.viewport = viewport;
    const { mark } = this;
    const shift = live && mark?.element.isConnected ? this.topOf(mark.element) - mark.top : null;
    this.mark = live ? this.markOf(live, viewport) : null;
    if (shift === null) {
      this.stop();
      if (followEnd(viewport)) this.ports.onMove(viewport);
      this.at = viewport.scrollTop;
      return;
    }
    const end = bottomOf(viewport);
    // Another write, such as the pin of an opening session, has already met the growth.
    const isHeld = Math.abs(viewport.scrollTop - this.at) <= 1.5;
    const held = isHeld ? this.at + shift : viewport.scrollTop;
    // The last screen moves; a longer way is not readable in motion.
    const from = Math.min(end, Math.max(held, end - viewport.clientHeight));
    if (Math.abs(from - viewport.scrollTop) > 1) this.write(from);
    else if (!isHeld) this.at = viewport.scrollTop;
    if (end - this.at < 1 || this.frame) return;
    this.speed = 0;
    this.last = performance.now();
    this.frame = requestAnimationFrame(this.tick);
  }

  /** The view is on its way to the end. */
  isMoving(): boolean {
    return this.frame !== 0;
  }

  stop(): void {
    cancelAnimationFrame(this.frame);
    this.frame = 0;
  }

  private readonly tick = (now: number) => {
    this.frame = 0;
    const { viewport } = this;
    if (!viewport?.isConnected || !this.ports.isAllowed()) return;
    // Something else moved the scroller, such as a clamp. Continue from there.
    if (Math.abs(viewport.scrollTop - this.at) > 1.5) {
      this.at = viewport.scrollTop;
      this.speed = 0;
    }
    const elapsed = Math.min(Math.max(now - this.last, 0), LONGEST_FRAME_MS);
    this.last = now;
    const end = bottomOf(viewport);
    const next = nextFollow({ at: this.at, speed: this.speed }, end, elapsed);
    this.speed = next.speed;
    this.write(Math.min(next.at, this.at + MAX_STEP_PX));
    if (this.at < end) this.frame = requestAnimationFrame(this.tick);
  };

  private write(top: number): void {
    const { viewport } = this;
    if (!viewport) return;
    viewport.scrollTop = top;
    this.at = top;
    this.ports.onMove(viewport);
  }

  /** The part of the running turn at the top edge of the view, or the turn itself. */
  private markOf(live: Element, viewport: HTMLElement): { element: Element; top: number } {
    const parts = live.querySelectorAll('[data-transcript-part]');
    for (let index = parts.length - 1; index >= 0; index -= 1) {
      const element = parts.item(index);
      const top = this.topOf(element);
      if (top <= viewport.scrollTop) return { element, top };
    }
    return { element: live, top: this.topOf(live) };
  }

  /** The top edge of `element` in the layout. A box shows also its entrance motion. */
  private topOf(element: Element): number {
    let top = 0;
    let part = element instanceof HTMLElement ? element : null;
    while (part && part !== this.viewport) {
      top += part.offsetTop;
      part = part.offsetParent instanceof HTMLElement ? part.offsetParent : null;
    }
    return top;
  }
}
