import {
  useCallback,
  useEffect,
  useLayoutEffect,
  useRef,
  useState,
  type ButtonHTMLAttributes,
  type ReactNode,
} from 'react';
import { ChevronIcon } from '../icons';
import { BAND_NAME } from './classes';

/**
 * A TRACE ROW YOU EXPAND, and there is only one of it.
 *
 * A tool step's header, the THINKING band and an attachment rail's summary all
 * ask the same question — "show me the rest of this" — and each spelled its own
 * answer: three chevrons (one of them a rotated `›`), three heights, three
 * hovers, and only two of them tagged `data-disclosure-toggle`, which is what
 * the transcript uses to keep the scroll anchored when a row opens.
 *
 * `tone` is the ink of the thing it opens, because that is the only difference —
 * ink INCLUDING the slant: the reasoning a thinking band opens is set in italic,
 * so that band's own name is italic, and bold with it. Its size is the size of
 * `BandLabel`: THINKING, CODE and ACTIVITY head one trace at one text size, as the
 * TUI paints all three through the same bold band label.
 *
 * `chronology` is the odd one because what it opens is not a band at all: it is
 * one step of a run, a sentence in the transcript's own result ink, so the row
 * keeps the weight it is read at and only the chevron says it opens.
 *
 * A `caption` also stops at its own words (`w-auto`): every other tone fills the row
 * it shares, but a caption owns the space above a block, and a press target running
 * the whole width of that block would open the text from empty paper.
 * `caption` is the name of a block that stands OUTSIDE it, over its top-left
 * corner: caps at chip size in hint ink, the caption this app already writes over
 * a field. A framed transport is the loud thing on that row, so its own name steps
 * off the frame instead of competing inside it.
 *
 * Execution and Thinking rows keep the chevron immediately after the NAME, never in a
 * reserved leading column and never at a row edge: what the row adds to that name — a
 * count, a summary, an elapsed time — follows the chevron in `tally`, so the mark that
 * opens the row stands where its words begin. Execution bands are 36px on touch, with
 * invisible reach to 44px, and 28px with a pointer.
 * Compact operation rows use a 24px face with invisible reach to those targets.
 * Place compact rows in an isolated container: the reach stays behind visible
 * controls and content, so adjacent rows never intercept each other's faces.
 * Other bands retain their existing 32px / 24px rhythm.
 */
export function Disclosure({
  isOpen,
  tone = 'muted',
  bleed = false,
  inlineChevron = false,
  alignsWithMarks = false,
  tally,
  density = 'default',
  className = '',
  children,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  isOpen: boolean;
  tone?: 'step' | 'thinking' | 'muted' | 'caption' | 'branch' | 'chronology' | 'execution';
  /**
   * Gives the row's own gutter back: the chevron lines its ink up with the card's
   * leading edge while the press target keeps the padding a finger needs. It is
   * the row's spacing, so it belongs to the row rather than to a `-ml-2 px-2`
   * pair spelled at a call site, where the two halves can drift apart.
   *
   * The paper reaches LEFT and stays flush RIGHT, so the width grows back exactly
   * what the margin took: a fill that began at the chevron's own ink read as a
   * row with nothing in front of it, and one that then stopped eight pixels short
   * of the column it sits in read as a row missing its last eight pixels.
   */
  bleed?: boolean;
  /** Keep the chevron immediately after the label, not at either row edge. */
  inlineChevron?: boolean;
  /**
   * Puts the label on the words column of rows that start with a 12px mark and an 8px
   * gap. The chevron then keeps that 20px step, not its own 18px step, so a live table
   * can show heads and rows in one column.
   */
  alignsWithMarks?: boolean;
  /** Optional metadata after the chevron, so hiding it never shifts the label or icon. */
  tally?: ReactNode;
  /** Compact operation rows or comfortable 44px touch / 28px mouse controls. */
  density?: 'default' | 'compact' | 'comfortable';
}) {
  const ink =
    tone === 'step'
      ? `${BAND_NAME} text-white enabled:hover:text-accent-ink`
      : tone === 'thinking'
        ? 'font-bold italic tracking-[0.07em] text-thinking enabled:hover:text-dialog-hint-key'
        : tone === 'caption'
          ? 'uppercase tracking-[0.08em] text-dialog-hint enabled:hover:text-accent-ink'
          : tone === 'branch'
            ? 'font-bold text-white enabled:hover:text-accent-ink'
            : tone === 'chronology' || tone === 'execution'
              ? 'text-code-result enabled:hover:text-accent-ink'
              : 'text-footer-muted enabled:hover:text-accent-ink';
  const size =
    density === 'compact'
      ? 'relative min-h-6 text-ui mouse:text-meta after:absolute after:inset-x-0 after:-inset-y-2.5 after:-z-10 after:content-[""] mouse:after:-inset-y-0.5'
      : density === 'comfortable'
        ? 'min-h-11 text-ui mouse:min-h-7'
        : tone === 'execution'
          ? 'relative min-h-9 text-ui mouse:min-h-7 after:absolute after:inset-x-0 after:-inset-y-1 after:-z-10 after:content-[""] mouse:after:inset-y-0'
          : `min-h-8 mouse:min-h-6 ${tone === 'step' || tone === 'branch' || tone === 'thinking' ? 'text-ui' : 'text-chip'}`;
  return (
    <button
      type="button"
      data-disclosure-toggle
      aria-expanded={isOpen}
      className={`flex min-w-0 cursor-pointer select-none items-center ${alignsWithMarks ? 'gap-2' : 'gap-1.5'} text-left font-mono ${size} transition-colors duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 motion-reduce:transition-none ${tone === 'caption' ? 'w-auto' : bleed ? 'w-[calc(100%_+_0.5rem)]' : 'w-full'} ${bleed ? '-ml-2 px-2' : ''} ${ink} ${className}`}
      {...props}
    >
      {!inlineChevron && tone !== 'execution' && tone !== 'thinking' && (
        <ChevronIcon open={isOpen} className="size-3 shrink-0 opacity-70" />
      )}
      {children}
      {(inlineChevron || tone === 'execution' || tone === 'thinking') && (
        <ChevronIcon open={isOpen} className="size-3 shrink-0" />
      )}
      {tally}
    </button>
  );
}

/**
 * THE ONE MOTION OF A FOLD. A chevron's body grows from its top and shrinks back, so a
 * press shows motion, not a jump. The body mounts at its open and leaves when the close
 * motion ends; while it closes it is inert. `isKept` holds a closed body mounted and
 * hides it at once: a machine that goes offline keeps its running sign-in. `onOpened`
 * runs when the open motion ends.
 *
 * The height is an animation, not a transition of the layout, so rows that arrive while
 * it runs (a project's first page, a team's agents) cannot make it jump: the motion turns
 * toward the new height from where it stands. Rows that arrive within `FOLD_SETTLE_MS` of
 * the open grow the same way. Later growth, such as streamed output, is not delayed.
 */
const FOLD_MS = 200;

const FOLD_EASE = 'cubic-bezier(0.22,0.61,0.36,1)';

const FOLD_SETTLE_MS = 1000;

export function Fold({ isOpen, id, isKept = false, className = '', onOpened, children }: {
  isOpen: boolean; id?: string; isKept?: boolean; className?: string; onOpened?: () => void;
  /** A function renders only while the body is mounted. */
  children: ReactNode | (() => ReactNode);
}) {
  const ref = useRef<HTMLDivElement>(null);
  const bodyRef = useRef<HTMLDivElement>(null);
  const motion = useRef<Animation | null>(null);
  const wasOpen = useRef(isOpen);
  const [isMounted, setMounted] = useState(isOpen);
  if (isOpen && !isMounted) setMounted(true);
  // The latest callback, so a new one each render does not restart the motion or its window.
  const opened = useRef(onOpened);
  useLayoutEffect(() => {
    opened.current = onOpened;
  });
  // Moves the fold from the height on screen to `to`, and ends where the layout says.
  const move = useCallback((start: number, end: number, isOpening: boolean) => {
    const fold = ref.current;
    motion.current?.cancel();
    motion.current = null;
    if (!fold || typeof fold.animate !== 'function') return false;
    // Only the part on screen moves. A tall body under the window edge snaps there unseen,
    // so its visible rows take the whole motion instead of one frame.
    const seen = Math.max(0, (fold.ownerDocument.defaultView?.innerHeight ?? Infinity) - fold.getBoundingClientRect().top);
    const from = Math.min(start, seen);
    const to = Math.min(end, seen);
    if (Math.abs(to - from) < 1) return false;
    if (fold.ownerDocument.defaultView?.matchMedia?.('(prefers-reduced-motion: reduce)').matches) return false;
    const animation = fold.animate([{ height: `${from}px` }, { height: `${to}px` }], { duration: FOLD_MS, easing: FOLD_EASE });
    motion.current = animation;
    animation.addEventListener('finish', () => {
      if (motion.current !== animation) return;
      motion.current = null;
      if (isOpening) opened.current?.();
      else setMounted(false);
    });
    return true;
  }, []);
  useLayoutEffect(() => {
    const fold = ref.current;
    const body = bodyRef.current;
    if (!fold || !body || wasOpen.current === isOpen) return;
    wasOpen.current = isOpen;
    const full = body.getBoundingClientRect().height;
    // A running motion holds the height on screen; without one, the fold was at rest.
    const from = motion.current ? fold.getBoundingClientRect().height : isOpen ? 0 : full;
    if (!move(from, isOpen ? full : 0, isOpen)) {
      if (isOpen) opened.current?.();
      else setMounted(false);
    }
  }, [isOpen, move]);
  useEffect(() => {
    const fold = ref.current;
    const body = bodyRef.current;
    if (!isOpen || !fold || !body || typeof ResizeObserver === 'undefined') return;
    const openedAt = performance.now();
    let height = body.getBoundingClientRect().height;
    const observer = new ResizeObserver(() => {
      const next = body.getBoundingClientRect().height;
      const isSettling = performance.now() - openedAt < FOLD_SETTLE_MS;
      if (Math.abs(next - height) >= 1 && (motion.current || (isSettling && next > height))) {
        move(fold.getBoundingClientRect().height, next, true);
      }
      height = next;
    });
    observer.observe(body);
    return () => observer.disconnect();
  }, [isOpen, move]);
  const isShown = isMounted || isKept;
  return (
    <div
      ref={ref}
      id={id}
      aria-hidden={!isOpen}
      inert={!isOpen}
      hidden={!isOpen && isKept}
      // `clip`, not `hidden`: a sticky heading inside still sticks to the page's scroller.
      className={`overflow-clip ${isOpen ? '' : 'h-0'}`}
    >
      <div ref={bodyRef} className={className}>{isShown && (typeof children === 'function' ? children() : children)}</div>
    </div>
  );
}
