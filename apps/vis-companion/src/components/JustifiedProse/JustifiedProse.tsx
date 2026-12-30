import {
  Children,
  cloneElement,
  Fragment,
  isValidElement,
  useContext,
  useEffectEvent,
  useLayoutEffect,
  useMemo,
  useRef,
  useState,
  type ReactNode,
} from 'react';
import { watchTypography } from '@/lib/typography';
import { clearGlyphWidths, proseLines, textRects, type ProseLine } from '@/lib/prose-lines';
import { ProseLanguage } from '@/lib/text-language';
import { flushSync } from 'react-dom';

type InlineProps = { children?: ReactNode; node?: { tagName?: string } };
type InlineContent = {
  children: ReactNode;
  text: string;
  /** The text with the spaces inside atomic boxes made non-breaking, at the same offsets. */
  measured: string;
  /** Atomic boxes (code, buttons) as `[start, end)` text ranges, measured as one word each. */
  atomic: [start: number, end: number][];
  /**
   * The text and the markup that decides how it measures. A render that repeats it
   * keeps its lines, even though every child element is new.
   */
  signature: string;
};
const INLINE_TAGS = new Set(['a', 'strong', 'em', 'del', 's', 'code', 'span', 'button']);
const ATOMIC_TAGS = new Set(['code', 'button']);
/** Attributes that may change how inline markup measures; callbacks and parser nodes cannot. */
function shapeOf(props: object): string {
  let shape = '';
  for (const [key, value] of Object.entries(props)) {
    if (key === 'children') continue;
    if (key === 'style' || ['string', 'number', 'boolean'].includes(typeof value))
      shape += ` ${key}=${JSON.stringify(value)}`;
  }
  return shape;
}

/** Only inline prose participates; block structure and hard breaks remain native. */
function inlineContent(children: ReactNode): InlineContent | null {
  let text = '';
  let measured = '';
  let shape = '';
  let boxed = false;
  const atomic: [number, number][] = [];
  const visit = (value: ReactNode, literal = false): boolean =>
    Children.toArray(value).every((part) => {
      if (typeof part === 'string' || typeof part === 'number') {
        const source = String(part);
        text += source;
        shape += `#${source.length}`;
        measured += literal ? source.replace(/[ \t\r\n\f]/g, '\u00a0') : source;
        return true;
      }
      if (!isValidElement<InlineProps>(part)) return false;
      const tag = typeof part.type === 'string' ? part.type : part.props.node?.tagName;
      if (part.type !== Fragment && (!tag || !INLINE_TAGS.has(tag))) return false;
      const box = !literal && !!tag && ATOMIC_TAGS.has(tag);
      const start = text.length;
      shape += `<${tag ?? ''}${shapeOf(part.props)}>`;
      if (!visit(part.props.children, literal || box)) return false;
      shape += '</>';
      if (box) {
        boxed = true;
        atomic.push([start, text.length]);
      }
      return true;
    });
  if (!visit(children)) return null;
  const words = [...measured.matchAll(/[^ \t\r\n\f]+/g)];
  if (
    !text ||
    text !== text.trim() ||
    text.length > 16_384 ||
    /[\u00a0\u200e\u200f\u202a-\u202e\u2066-\u2069]/u.test(text) ||
    words.length > 400 ||
    // One word has no gap to stretch.
    (!boxed && words.length < 2)
  )
    return null;
  return {
    children,
    text,
    measured,
    atomic,
    signature: `${shape}\u0000${text}`,
  };
}

/** A path, file name, address or ID: it has a separator inside, and no word of prose does. */
const PATH_TOKEN = /[^ \t\r\n\f]{12,}/g;
const PATH_SHAPE = /[/_][^/]|\.[\p{L}\d]|\d[\p{L}\d]*-|-[\p{L}-]*\d/u;
/** After a separator, with enough of the token on both sides. A short extension stays on its name. */
const PATH_BREAK = /(?<=[^ ]{2}[/_-])(?=[^/_-][^ ]{3})|(?<=[^ ]{3}\.)(?=[^ ]{6})/u;

/** A phone line has few gaps to stretch, so there a long part of a path also breaks inside. */
const PHONE_BREAK = /(?<=^(?:.{4})+)(?=[\p{L}\d].{3})/u;

/**
 * Let the browser break each path at its separators. Without this it moves the path down
 * whole or hyphenates it, and the line beside it ends short of the column.
 * Links and code break by their own rules. `<wbr>` adds nothing to the text or to a copy.
 */
function withPathBreaks(value: ReactNode): ReactNode {
  return Children.map(value, (part) => {
    if (typeof part === 'string') {
      const out: ReactNode[] = [];
      let from = 0;
      for (const { 0: token, index } of part.matchAll(PATH_TOKEN)) {
        if (!PATH_SHAPE.test(token)) continue;
        const pieces = token.split(PATH_BREAK);
        let at = index;
        out.push(
          part.slice(from, index),
          <span key={index} className="hyphens-none">
            {pieces.map((piece, order) => piece.split(PHONE_BREAK).map((part, inner) => {
              const key = at;
              at += part.length;
              const isBreak = order > 0 || inner > 0;
              return (
                <Fragment key={key}>
                  {isBreak && <wbr className={inner > 0 ? 'sm:hidden' : undefined} />}
                  {part}
                </Fragment>
              );
            }))}
          </span>,
        );
        from = index + token.length;
      }
      return from ? <>{out}{part.slice(from)}</> : part;
    }
    if (!isValidElement<InlineProps>(part)) return part;
    const tag = typeof part.type === 'string' ? part.type : part.props.node?.tagName;
    if (part.type !== Fragment && !(tag && ['strong', 'em', 'del', 's'].includes(tag))) return part;
    return cloneElement(part, undefined, withPathBreaks(part.props.children));
  });
}

/** Slice the React-owned inline tree, retaining links, styles and event handlers. */
function inlineSlice(content: InlineContent, start: number, end: number): ReactNode {
  let offset = 0;
  const visit = (value: ReactNode): ReactNode =>
    Children.map(value, (part) => {
      if (typeof part === 'string' || typeof part === 'number') {
        const source = String(part);
        const from = offset;
        offset += source.length;
        return source.slice(Math.max(0, start - from), Math.max(0, end - from));
      }
      if (!isValidElement<InlineProps>(part)) return null;
      const from = offset;
      const children = visit(part.props.children);
      if (offset <= start || from >= end) return null;
      return cloneElement(part, undefined, children);
    });
  return visit(content.children);
}

/**
 * Lines stay valid for every render that repeats the signature they were composed for.
 * Each composition mounts its own line nodes: Chrome can keep a space collapsed after
 * the text around it is rewritten in place, leaving a justified line short of its column.
 */
type Composition = { id: number; signature: string; lines: ProseLine[] };

/**
 * A width arrives as a BURST — the desk rail riding off its seam, a window dragged by
 * its corner. While it moves, native justified lines fit every frame; the lines are
 * read again once the width has rested this long.
 */
const SETTLE_MS = 80;

/**
 * Prose is checked while it is still this many scroller heights away, so its lines are
 * already in place when it scrolls into view.
 */
const LOOKAHEAD = 1;

/** Prose that is not on screen yet never takes more than this from one frame. */
const FRAME_BUDGET_MS = 6;

type Paragraph = {
  element: HTMLElement;
  /** The scroller whose view decides nearness, or `null` for the page. */
  root: Element | null;
  /** Within the look-ahead, as the placement or the observer last saw it. */
  near: boolean;
  /** Its width or fonts may have changed since its lines were last read. */
  stale: boolean;
  observed: boolean;
  disposed: boolean;
  /** False when its lines already stand for its current width and fonts. */
  due: () => boolean;
  /** Back to the native flow, so its lines can be read again. */
  revert: () => void;
  /** Read the native lines; the returned call commits them. */
  read: (width: number) => () => void;
  /** A step reads the new lines. A drag keeps native lines until the width settles. */
  resized: (width: number) => 'step' | 'ride' | null;
  fontsChanged: () => void;
  isSelected: () => boolean;
};

type View = { top: number; bottom: number };

const paragraphs = new Map<Element, Paragraph>();
/** Registered by the current commit, placed after all of its layout effects. */
const placing = new Set<Paragraph>();
/** Keep the last width actually reported, even if a theme change runs before the frame. */
const resized = new Map<Paragraph, number>();
/** Near and stale: read by `pump`, nearest to the reader first. */
const waiting = new Set<Paragraph>();
/** Left as they stand while a native selection covers them. */
const held = new Set<Paragraph>();
const scrollers = new WeakMap<Element, Element | null>();
const observers = new Map<Element | null, { observer: IntersectionObserver; size: number }>();
let stopWatchingType: (() => void) | undefined;
let fontSet: FontFaceSet | null = null;
let awaitedFonts: FontFaceSet | null = null;
let placementQueued = false;
let frame = 0;
let compositions = 0;
let sizes: ResizeObserver | null = null;
let windowMovedAt = Number.NEGATIVE_INFINITY;
let windowSettle = 0;

/**
 * The nearest vertical scroller. Each ancestor that the walk passes remembers the answer,
 * so the paragraphs of one turn share one walk. Measured on a 3 900-step session: with one
 * entry per parent, each paragraph read the style of all its ancestors again, and the walks
 * took more of a flick through history than React did.
 */
function scrollerOf(element: Element): Element | null {
  const parent = element.parentElement;
  if (!parent) return null;
  const passed: Element[] = [];
  let scroller: Element | null = null;
  for (let node: Element | null = parent; node; node = node.parentElement) {
    const known = scrollers.get(node);
    if (known !== undefined) {
      scroller = known;
      break;
    }
    passed.push(node);
    const overflow = getComputedStyle(node).overflowY;
    if (overflow === 'auto' || overflow === 'scroll') {
      scroller = node;
      break;
    }
  }
  // "No scroller" stays with the parent that asked: an ancestor can get a scroller later.
  if (scroller) for (const node of passed) scrollers.set(node, scroller);
  else scrollers.set(parent, null);
  return scroller;
}

/** A paragraph's gap to what the reader sees of its scroller (0 while any of it is inside). */
function distanceOf(paragraph: Paragraph, views: Map<Element | null, View>): [number, number] {
  // Without an observer nothing could wake a distant paragraph: treat all as visible.
  if (typeof IntersectionObserver !== 'function') return [0, 0];
  try {
    const rect = paragraph.element.getBoundingClientRect();
    let view = views.get(paragraph.root);
    if (!view) {
      const bounds = paragraph.root?.getBoundingClientRect();
      view = bounds
        ? { top: bounds.top, bottom: bounds.bottom }
        : { top: 0, bottom: window.innerHeight };
      views.set(paragraph.root, view);
    }
    if (![rect.top, rect.bottom, view.top, view.bottom].every(Number.isFinite)) return [0, 0];
    const reach = (view.bottom - view.top) * LOOKAHEAD;
    return [Math.max(0, view.top - rect.bottom, rect.top - view.bottom), reach];
  } catch {
    return [0, 0];
  }
}

/**
 * Read and commit the lines of each paragraph that needs it, nearest first. Lines keep
 * the native breaks, so nothing above, below or inside the paragraph moves vertically:
 * this can run at any time, also above the reader while a gesture owns the scroll. The
 * first `required` paragraphs are always read; the rest stop at `budget` milliseconds
 * and wait for the next frame.
 */
function compose(list: Paragraph[], required = list.length, budget = Number.POSITIVE_INFINITY) {
  const due = list.filter((paragraph) => {
    waiting.delete(paragraph);
    return !paragraph.disposed && paragraph.due();
  });
  if (!due.length) return;
  flushSync(() => {
    for (const paragraph of due) paragraph.revert();
  });
  // Reads change nothing: every paragraph here shares the one layout after the revert.
  const started = performance.now();
  const commits: (() => void)[] = [];
  for (const [index, paragraph] of due.entries()) {
    if (index >= required && commits.length && performance.now() - started > budget) {
      for (const later of due.slice(index)) request(later);
      break;
    }
    commits.push(paragraph.read(paragraph.element.getBoundingClientRect().width));
  }
  flushSync(() => {
    for (const commit of commits) commit();
  });
}

/**
 * Runs once after each commit that mounts or changes prose, after every layout effect
 * and still before paint. Prose on screen is read here; `pump` reads the prose near it.
 */
function place() {
  placementQueued = false;
  const views = new Map<Element | null, View>();
  const visible: Paragraph[] = [];
  for (const paragraph of placing) {
    if (paragraph.disposed) continue;
    paragraph.root = scrollerOf(paragraph.element);
    observe(paragraph);
    const [distance, reach] = distanceOf(paragraph, views);
    paragraph.near = distance <= reach;
    if (distance === 0) visible.push(paragraph);
    else if (paragraph.near) waiting.add(paragraph);
  }
  placing.clear();
  compose(visible);
  if (waiting.size) schedulePump();
}

/** One observer per scroller follows every paragraph in and out of its look-ahead. */
function observe(paragraph: Paragraph) {
  if (paragraph.observed) return;
  if (typeof IntersectionObserver !== 'function') {
    paragraph.near = true;
    return;
  }
  let entry = observers.get(paragraph.root);
  if (!entry) {
    // Inside a scroller the page viewport cannot see ahead: the scroller clips its
    // children, so only the scroller itself can be the root of the look-ahead.
    const observer = new IntersectionObserver(nearby, {
      root: paragraph.root,
      rootMargin: `${LOOKAHEAD * 100}% 0px`,
    });
    entry = { observer, size: 0 };
    observers.set(paragraph.root, entry);
  }
  entry.size++;
  entry.observer.observe(paragraph.element);
  paragraph.observed = true;
}

function nearby(entries: IntersectionObserverEntry[]) {
  for (const entry of entries) {
    const paragraph = paragraphs.get(entry.target);
    if (!paragraph) continue;
    paragraph.near = entry.isIntersecting;
    if (paragraph.near && paragraph.stale) waiting.add(paragraph);
  }
  if (waiting.size) schedulePump();
}

/** Ask for a reading; a paragraph out of reach waits until it comes near. */
function request(paragraph: Paragraph) {
  if (paragraph.disposed) return;
  paragraph.stale = true;
  if (!paragraph.near) return;
  waiting.add(paragraph);
  schedulePump();
}

function schedulePump() {
  if (!frame) frame = requestAnimationFrame(pump);
}

/** Read waiting prose nearest to the reader first, within one frame's budget. */
function pump() {
  // Width checks can add to `waiting`. Keep this frame scheduled until they finish.
  if (resized.size) flushResizes();
  frame = 0;
  if (!waiting.size) return;
  const views = new Map<Element | null, View>();
  const ready: [paragraph: Paragraph, distance: number][] = [];
  for (const paragraph of waiting) {
    if (paragraph.disposed || !paragraph.near || !paragraph.stale) {
      waiting.delete(paragraph);
      continue;
    }
    ready.push([paragraph, distanceOf(paragraph, views)[0]]);
  }
  ready.sort((a, b) => a[1] - b[1]);
  // Prose on screen is never deferred; the rest shares one frame's budget.
  const visible = ready.filter(([, distance]) => distance === 0).length;
  compose(
    ready.map(([paragraph]) => paragraph),
    visible,
    FRAME_BUDGET_MS,
  );
}

// Replacing line spans can resize both the paragraph and its observed parent.
// Only collect here. Writing during delivery would skip their next notifications.
function resizedAll(entries: ResizeObserverEntry[]) {
  for (const entry of entries) {
    const paragraph = paragraphs.get(entry.target);
    if (paragraph) resized.set(paragraph, parseFloat(getComputedStyle(entry.target).width) || 0);
  }
  if (resized.size) schedulePump();
}

function flushResizes() {
  const steps: Paragraph[] = [];
  const rides: Paragraph[] = [];
  for (const [paragraph, width] of resized) {
    const change = paragraph.resized(width);
    if (change === 'step') steps.push(paragraph);
    else if (change === 'ride') rides.push(paragraph);
  }
  resized.clear();
  if (rides.length)
    flushSync(() => {
      for (const paragraph of rides) paragraph.revert();
    });
  compose(steps);
}

function requestAll() {
  for (const paragraph of paragraphs.values()) request(paragraph);
}

/**
 * A window resize can change fonts without a box size, as a zoom does. The first resize is
 * read at once. A burst, such as a window drag, is read once where it comes to rest: each
 * width change in it still reaches `resizedAll`, and a check of every paragraph in each
 * frame of the drag found nothing new.
 */
function windowResized() {
  const now = performance.now();
  const burst = now - windowMovedAt < SETTLE_MS;
  windowMovedAt = now;
  window.clearTimeout(windowSettle);
  if (burst) windowSettle = window.setTimeout(requestAll, SETTLE_MS);
  else requestAll();
}

/** Only paragraphs a selection held are read again, once it no longer covers them. */
function selectionChanged() {
  for (const paragraph of held) {
    if (paragraph.isSelected()) continue;
    held.delete(paragraph);
    request(paragraph);
  }
}

function fontsLoaded() {
  clearGlyphWidths();
  for (const paragraph of paragraphs.values()) paragraph.fontsChanged();
}

function watchFonts() {
  const set = document.fonts ?? null;
  if (set !== fontSet) {
    fontSet?.removeEventListener('loadingdone', fontsLoaded);
    set?.addEventListener('loadingdone', fontsLoaded);
    fontSet = set;
  }
  // A resolved ready promise does not mean the already-loaded face changed.
  if (!set || set.status === 'loaded' || awaitedFonts === set) return;
  awaitedFonts = set;
  void set.ready.then(() => {
    if (awaitedFonts !== set) return;
    awaitedFonts = null;
    fontsLoaded();
  });
}

function register(paragraph: Paragraph): () => void {
  if (!paragraphs.size) {
    stopWatchingType = watchTypography(fontsLoaded);
    window.addEventListener('resize', windowResized);
    document.addEventListener('selectionchange', selectionChanged);
  }
  paragraphs.set(paragraph.element, paragraph);
  sizes ??= typeof ResizeObserver === 'function' ? new ResizeObserver(resizedAll) : null;
  sizes?.observe(paragraph.element);
  watchFonts();
  placing.add(paragraph);
  if (!placementQueued) {
    placementQueued = true;
    queueMicrotask(place);
  }
  return () => unregister(paragraph);
}

function unregister(paragraph: Paragraph) {
  paragraph.disposed = true;
  if (paragraphs.get(paragraph.element) === paragraph) paragraphs.delete(paragraph.element);
  placing.delete(paragraph);
  resized.delete(paragraph);
  waiting.delete(paragraph);
  held.delete(paragraph);
  sizes?.unobserve(paragraph.element);
  const entry = paragraph.observed ? observers.get(paragraph.root) : undefined;
  if (entry) {
    entry.observer.unobserve(paragraph.element);
    if (--entry.size === 0) {
      entry.observer.disconnect();
      observers.delete(paragraph.root);
    }
  }
  if (paragraphs.size) return;
  stopWatchingType?.();
  stopWatchingType = undefined;
  window.removeEventListener('resize', windowResized);
  document.removeEventListener('selectionchange', selectionChanged);
  fontSet?.removeEventListener('loadingdone', fontsLoaded);
  fontSet = null;
  awaitedFonts = null;
  cancelAnimationFrame(frame);
  frame = 0;
  window.clearTimeout(windowSettle);
  sizes?.disconnect();
  sizes = null;
}

/**
 * Justified prose that never reflows. The browser breaks and justifies every line, as
 * the `PROSE` classes ask. Only a line whose justified gaps would open wider than
 * `MAX_GAP` spaces keeps natural spacing, on the same break, the way the terminal client
 * justifies. React keeps ownership of all visible text.
 */
export function JustifiedProse({
  as: Tag = 'p',
  children,
  className,
  enabled = true,
  value,
}: {
  /** `span` serves phrasing-only parents, such as a button; give it a block class. */
  as?: 'p' | 'li' | 'span';
  children: ReactNode;
  className?: string;
  enabled?: boolean;
  /** The number of an item of a numbered list. */
  value?: number;
}) {
  const ref = useRef<HTMLParagraphElement & HTMLLIElement & HTMLSpanElement>(null);
  const content = useMemo(() => (enabled ? inlineContent(children) : null), [children, enabled]);
  // Another language splits words at other places, so its lines are not the same lines.
  const language = useContext(ProseLanguage);
  const native = useMemo(() => (content ? withPathBreaks(content.children) : children), [content, children]);
  const signature = content && `${language ?? ''}\u0000${content.signature}`;
  const [composition, setComposition] = useState<Composition | null>(null);

  // Keyed by the signature: a parent render that repeats the same prose with new
  // elements keeps its lines instead of reading them again.
  // Equal signatures share line breaks even when React recreates the children.
  const readContent = useEffectEvent(() => content);
  useLayoutEffect(() => {
    const content = readContent();
    const element = ref.current;
    if (!element || content === null || signature === null) return;
    /** Width and fonts the standing lines were read for; empty until the first read. */
    let readFor = '';
    let composed = false;
    let seenWidth = 0;
    let movedAt = Number.NEGATIVE_INFINITY;
    let riding = false;
    let settleTimer = 0;

    /** Replacing line nodes during a native selection would discard the range. */
    const isSelected = () => {
      const selection = window.getSelection();
      return !!selection && !selection.isCollapsed && selection.containsNode(element, true);
    };
    const shape = (style = getComputedStyle(element)) => {
      return [
        style.width,
        style.fontFamily,
        style.fontSize,
        style.fontWeight,
        style.fontStyle,
        style.fontStretch,
        style.fontFeatureSettings,
        style.fontVariationSettings,
        style.letterSpacing,
        style.wordSpacing,
      ].join('|');
    };
    const paragraph: Paragraph = {
      element,
      root: null,
      near: false,
      stale: true,
      observed: false,
      disposed: false,
      due: () => {
        paragraph.stale = false;
        if (riding) return false;
        if (isSelected()) {
          held.add(paragraph);
          return false;
        }
        return shape() !== readFor;
      },
      revert: () => {
        if (!composed) return;
        composed = false;
        setComposition(null);
      },
      read: (width) => {
        let lines: ProseLine[] | null = null;
        // Measurement may be unavailable in an embedded or hidden document.
        try {
          if (width > 0) {
            const native = textRects(element, content.text.length);
            lines = native && proseLines({ element, ...content, ...native });
            // The theme can change an inset before the observer reports the new width.
            // Count this reading once, so the next resize is still a single step.
            const style = getComputedStyle(element);
            seenWidth = parseFloat(style.width) || 0;
            readFor = shape(style);
          }
        } catch {
          lines = null;
        }
        if (!lines) return () => {};
        compositions += 1;
        const id = compositions;
        const read = lines;
        return () => {
          composed = true;
          setComposition({ id, signature, lines: read });
        };
      },
      /**
       * A single step of the column is read in the next frame. During a burst the
       * paragraph rides on its native lines, which fit every frame, and is read again
       * where the width comes to rest.
       */
      resized: (width) => {
        if (width === seenWidth) {
          // A delivery that keeps the width may still bring a new font size or style.
          request(paragraph);
          return null;
        }
        const first = !seenWidth;
        seenWidth = width;
        // The first delivery reports the width that the placement already read.
        if (first) return null;
        const now = performance.now();
        const burst = now - movedAt < SETTLE_MS;
        movedAt = now;
        if (isSelected()) {
          held.add(paragraph);
          return null;
        }
        if (burst || riding) {
          riding = true;
          window.clearTimeout(settleTimer);
          settleTimer = window.setTimeout(() => {
            riding = false;
            request(paragraph);
          }, SETTLE_MS);
          return 'ride';
        }
        paragraph.stale = true;
        return paragraph.near || composed ? 'step' : null;
      },
      fontsChanged: () => {
        readFor = '';
        request(paragraph);
      },
      isSelected,
    };
    const release = register(paragraph);
    return () => {
      window.clearTimeout(settleTimer);
      release();
      // The next signature reads native markup, even one that repeats an old one.
      setComposition(null);
    };
  }, [signature]);

  const lines = composition?.signature === signature ? composition?.lines : null;
  return (
    <Tag ref={ref} className={className} {...(value !== undefined && { value })} data-justified-lines={lines ? '' : undefined}>
      {lines && content
        ? lines.map((line, index) => (
            <Fragment key={`${composition!.id}:${index}`}>
              <span
                style={{
                  display: 'inline-block',
                  width: '100%',
                  whiteSpace: 'normal',
                  overflowWrap: 'anywhere',
                  textAlignLast: line.ragged || index === lines.length - 1 ? 'start' : 'justify',
                  letterSpacing: line.tracking ? `${line.tracking}px` : undefined,
                }}
              >
                {inlineSlice(content, line.start, line.end)}
                {line.hyphen ? (
                  <span aria-hidden="true" className="select-none after:content-['-']" />
                ) : null}
              </span>
              {line.separator}
            </Fragment>
          ))
        : native}
    </Tag>
  );
}
