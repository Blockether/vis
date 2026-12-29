import { wantsLiveMotion } from './live-motion';

/**
 * Text that streams in is written letter by letter at an even pace, and each letter
 * fades in from transparent to its own color.
 *
 * A flush brings a whole line or more every 150 ms. React renders it at once, so a word
 * has its final place from its first letter and nothing moves. The CSS Custom Highlight
 * API paints the letters that do not show yet transparent. It adds no element: React
 * owns the text nodes, and a wrapped letter would break its next update.
 *
 * A browser without highlights shows the text as it arrives.
 */

/** The slowest pace, in characters per second. */
const LEAST_PACE = 480;
/** The pace shows what waits in about this time, so the text stays close to the stream. */
const CATCH_UP_MS = 180;
/** The pace follows a burst quickly and slows down gently. */
const RISING_MS = 40;
const FALLING_MS = 150;
/** How long one letter fades in. */
export const REVEAL_FADE_MS = 140;
/** A frame after a pause moves no further than this. */
const LONGEST_FRAME_MS = 100;
/** A text that moves to another row in this time continues there. */
const MOVE_MS = 1_000;

const HIDDEN = 'reveal-hidden';
/** The steps of the fade, newest letters first. Colors: `::highlight(reveal-*)`. */
const FADES = ['reveal-1', 'reveal-2', 'reveal-3', 'reveal-4', 'reveal-5'];

/** The attribute of an element with letters that fade in or wait: only these take the colors of the fade. */
const REVEAL = 'data-reveal';
/** The attribute of an element that waits for its first letter. */
const WAIT = 'data-reveal-wait';
/** Highlights color letters only. These also paint a marker, a line, a tint or a picture. */
const PAINTED = new Set(['LI', 'HR', 'IMG', 'svg', 'PRE', 'TABLE', 'BLOCKQUOTE', 'CODE', 'A', 'BUTTON']);

type Mark = { element: Element; start: number; isBox: boolean };

/** The pace after `elapsed` ms with `behind` characters that do not show yet. */
export function nextPace(pace: number, behind: number, elapsed: number): number {
  const target = Math.max(LEAST_PACE, (behind * 1_000) / CATCH_UP_MS);
  const smoothing = target > pace ? RISING_MS : FALLING_MS;
  return Math.max(LEAST_PACE, pace + (target - pace) * (1 - Math.exp(-elapsed / smoothing)));
}

function sharedPrefix(a: string, b: string): number {
  const end = Math.min(a.length, b.length);
  let at = 0;
  while (at < end && a.charCodeAt(at) === b.charCodeAt(at)) at += 1;
  return at;
}

function setHighlight(name: string, range: Range, isOn: boolean): void {
  const highlight = CSS.highlights.get(name);
  if (isOn) {
    if (highlight) highlight.add(range);
    else CSS.highlights.set(name, new Highlight(range));
    return;
  }
  highlight?.delete(range);
  if (highlight?.size === 0) CSS.highlights.delete(name);
}

const mounted = new Set<TextReveal>();
let moved: { text: string; until: number }[] = [];

/**
 * How much of `text` the reader has seen in another row. The prose of a step becomes
 * the answer, and a finished turn becomes a stored row: both mount the same text again.
 */
function seenElsewhere(text: string): number | undefined {
  if (!mounted.size && !moved.length) return undefined;
  const now = performance.now();
  moved = moved.filter((entry) => entry.until > now);
  let seen: number | undefined;
  for (const shown of [...moved.map((entry) => entry.text), ...[...mounted].map((entry) => entry.shownText())]) {
    if (shown && text.startsWith(shown)) seen = Math.max(seen ?? 0, shown.length);
  }
  return seen;
}

export type RevealOptions = {
  /** The text is new to the reader: write it from its first letter. A restored text shows at once. */
  enters?: boolean;
  /** More text can come. */
  live: boolean;
  /** A label that changes in place: write it again from the first letter that differs. */
  rewrites?: boolean;
};

export class TextReveal {
  private texts: Text[] = [];
  private starts: number[] = [];
  private marks: Mark[] = [];
  private text = '';
  private cursor = 0;
  private pace = LEAST_PACE;
  private frame = 0;
  private last = 0;
  private isPainted = false;
  private isDone = false;
  /** Where the reveal was in the last fade, oldest first. */
  private trail: { time: number; point: number }[] = [];
  private readonly shownMarks = new WeakSet<Element>();
  private readonly tinted = new Set<HTMLElement>();
  private readonly written = new Set<Element>();
  private readonly hidden = document.createRange();
  private readonly fades = FADES.map(() => document.createRange());
  private readonly observer = new MutationObserver(() => this.changed());
  private readonly root: HTMLElement;
  private readonly options: RevealOptions;

  constructor(root: HTMLElement, options: RevealOptions) {
    this.root = root;
    this.options = options;
    this.index();
    const seen = seenElsewhere(this.text);
    this.cursor = wantsLiveMotion() ? (seen ?? (options.enters ? 0 : this.text.length)) : this.text.length;
    if (!options.live && this.cursor >= this.text.length) {
      this.isDone = true;
      return;
    }
    mounted.add(this);
    this.observer.observe(root, { subtree: true, childList: true, characterData: true });
    document.addEventListener('visibilitychange', this.showAll);
    // Before the browser paints: new text never shows for one frame.
    this.paint(performance.now());
    this.schedule();
  }

  shownText(): string {
    return this.text.slice(0, this.point());
  }

  /** No more text comes. The rest is still written. */
  complete(): void {
    if (!this.options.live) return;
    this.options.live = false;
    this.schedule();
  }

  stop(): void {
    if (this.isDone) return;
    moved.push({ text: this.shownText(), until: performance.now() + MOVE_MS });
    this.end();
  }

  private readonly showAll = () => {
    this.cursor = this.text.length;
    this.trail = [];
    this.paint(performance.now());
  };

  private changed(): void {
    const before = this.text;
    this.index();
    if (this.options.rewrites && this.text !== before) {
      this.cursor = Math.min(this.cursor, sharedPrefix(before, this.text));
      this.trail = [];
    }
    this.cursor = Math.min(this.cursor, this.text.length);
    if (!wantsLiveMotion()) this.cursor = this.text.length;
    this.paint(performance.now());
    this.schedule();
  }

  private index(): void {
    this.texts = [];
    this.starts = [];
    this.marks = [];
    const parts: string[] = [];
    let offset = 0;
    let box: Element | null = null;
    const walker = document.createTreeWalker(this.root, NodeFilter.SHOW_ELEMENT | NodeFilter.SHOW_TEXT);
    for (let node = walker.nextNode(); node; node = walker.nextNode()) {
      if (node instanceof Text) {
        if (!node.length) continue;
        this.texts.push(node);
        this.starts.push(offset);
        parts.push(node.data);
        offset += node.length;
        continue;
      }
      const element = node as Element;
      if (box?.contains(element)) continue;
      // A block that is not a paragraph or a list: code, a table, a diagram.
      const isBox = element.tagName === 'DIV' && !!element.parentElement?.closest('[data-markdown]');
      if (isBox) box = element;
      if (isBox || PAINTED.has(element.tagName)) this.marks.push({ element, start: offset, isBox });
    }
    this.text = parts.join('');
  }

  /** The first character that does not show. Never between the halves of an emoji. */
  private point(): number {
    const at = Math.floor(this.cursor);
    const code = this.text.charCodeAt(at);
    return code >= 0xdc00 && code <= 0xdfff ? at + 1 : at;
  }

  private schedule(): void {
    if (this.frame || this.isDone) return;
    this.last = performance.now();
    this.frame = requestAnimationFrame(this.tick);
  }

  private readonly tick = (now: number) => {
    this.frame = 0;
    const elapsed = Math.min(Math.max(now - this.last, 0), LONGEST_FRAME_MS);
    this.last = now;
    const behind = this.text.length - this.cursor;
    this.pace = nextPace(this.pace, behind, elapsed);
    this.cursor = Math.min(this.text.length, this.cursor + (this.pace * elapsed) / 1_000);
    this.paint(now);
    if (this.isPainted) this.frame = requestAnimationFrame(this.tick);
    else if (!this.options.live) this.end();
  };

  private paint(now: number): void {
    const point = this.point();
    if (this.trail.at(-1)?.point !== point) this.trail.push({ time: now, point });
    while (this.trail.length > 1 && this.trail[1].time <= now - REVEAL_FADE_MS) this.trail.shift();
    this.showMarks(point);
    const isFading = this.trail.length > 1;
    if (point >= this.text.length && !isFading) {
      this.release();
      return;
    }
    this.write(this.trail[0].point);
    this.place(this.hidden, point, this.text.length);
    const step = REVEAL_FADE_MS / FADES.length;
    this.fades.forEach((range, index) =>
      this.place(range, this.pointAt(now - (index + 1) * step), this.pointAt(now - index * step)));
    if (isFading) this.tint(this.trail[0].point, point);
    if (this.isPainted) return;
    this.isPainted = true;
    setHighlight(HIDDEN, this.hidden, true);
    FADES.forEach((name, index) => setHighlight(name, this.fades[index], true));
  }

  private showMarks(point: number): void {
    for (const { element, start, isBox } of this.marks) {
      if (this.shownMarks.has(element)) continue;
      // An element with text waits for its first letter; one at the end has none after it.
      const waits = point < this.text.length && point <= start;
      if (waits) {
        element.setAttribute(WAIT, '');
        continue;
      }
      this.shownMarks.add(element);
      if (!element.hasAttribute(WAIT)) continue;
      element.removeAttribute(WAIT);
      if (isBox) element.animate?.([{ opacity: 0 }, { opacity: 1 }], { duration: REVEAL_FADE_MS, easing: 'ease-out' });
    }
  }

  /** Where the reveal was at `time`. */
  private pointAt(time: number): number {
    let point = this.trail[0].point;
    for (const entry of this.trail) {
      if (entry.time > time) break;
      point = entry.point;
    }
    return Math.min(point, this.text.length);
  }

  private place(range: Range, from: number, to: number): void {
    if (from >= to || !this.texts.length) {
      range.setStart(this.root, 0);
      range.collapse(true);
      return;
    }
    const start = this.nodeAt(from);
    range.setStart(this.texts[start], from - this.starts[start]);
    const end = this.nodeAt(to - 1);
    range.setEnd(this.texts[end], to - this.starts[end]);
  }

  private nodeAt(offset: number): number {
    let low = 0;
    let high = this.starts.length - 1;
    while (low < high) {
      const middle = (low + high + 1) >> 1;
      if (this.starts[middle] <= offset) low = middle;
      else high = middle - 1;
    }
    return low;
  }

  /** Let the elements of the letters after `from` take the colors of the fade. */
  private write(from: number): void {
    for (let index = this.nodeAt(from); index < this.texts.length; index += 1) {
      const element = this.texts[index].parentElement;
      if (!element || element.hasAttribute(REVEAL)) continue;
      element.setAttribute(REVEAL, '');
      this.written.add(element);
    }
  }

  /** In a highlight, `currentColor` is not the color of the text. Give each element its own. */
  private tint(from: number, to: number): void {
    if (from >= to) return;
    const fresh = new Map<HTMLElement, string>();
    for (let index = this.nodeAt(from); index < this.texts.length && this.starts[index] < to; index += 1) {
      const element = this.texts[index].parentElement;
      if (element && !this.tinted.has(element) && !fresh.has(element)) fresh.set(element, getComputedStyle(element).color);
    }
    for (const [element, color] of fresh) {
      element.style.setProperty('--reveal-ink', color);
      this.tinted.add(element);
    }
  }

  private release(): void {
    for (const element of this.tinted) element.style.removeProperty('--reveal-ink');
    this.tinted.clear();
    for (const element of this.written) element.removeAttribute(REVEAL);
    this.written.clear();
    if (!this.isPainted) return;
    this.isPainted = false;
    setHighlight(HIDDEN, this.hidden, false);
    FADES.forEach((name, index) => setHighlight(name, this.fades[index], false));
  }

  private end(): void {
    this.isDone = true;
    cancelAnimationFrame(this.frame);
    this.frame = 0;
    this.observer.disconnect();
    document.removeEventListener('visibilitychange', this.showAll);
    mounted.delete(this);
    for (const { element } of this.marks) element.removeAttribute(WAIT);
    this.release();
  }
}

/** Whether this browser can hide letters without a change to the page's elements. */
export function canRevealText(): boolean {
  return !!globalThis.CSS?.highlights && typeof Highlight !== 'undefined';
}
