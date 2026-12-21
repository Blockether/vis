import { useLayoutEffect, useRef, useState, type RefObject } from 'react';
import { flushSync } from 'react-dom';

/** How long a body takes to open or close, in milliseconds. */
export const CLAMP_MOTION_MS = 200;

/** The class that measures the first four lines on a hidden copy. */
export const CLAMP_CLASS = 'line-clamp-4';

// The ease of the transcript's own entry motion (`--animate-transcript-*` in index.css).
const EASE = 'cubic-bezier(0.22, 0.61, 0.36, 1)';

/** Does this reader want the motion at all? */
function wantsMotion(view: Window | null): boolean {
  return !view?.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
}

/**
 * Open and close a body that shows its first four lines, with its height in motion.
 *
 * A bare class swap changed the height in one frame, so "Show more" and "Show less"
 * made everything under the body jump. Now the body slides from its old height to the
 * new one. A closing body keeps all its text until the slide ends, then it takes the
 * clamp: a clamp at the start would cut the text above empty paper. A second press
 * during a slide continues from the height on screen. Reduced motion swaps at once.
 */
export function useClampMotion(
  body: RefObject<HTMLElement | null>,
  content: RefObject<HTMLElement | null>,
): {
  isOpen: boolean;
  isClamped: boolean;
  toggle: () => void;
} {
  const [isOpen, setOpen] = useState(false);
  const [isClamped, setClamped] = useState(true);
  const slide = useRef<{ start: number; closedHeight?: number } | null>(null);
  const motion = useRef<Animation | null>(null);

  useLayoutEffect(() => {
    const element = body.current;
    const inner = content.current;
    const pending = slide.current;
    slide.current = null;
    if (!element || !inner || !pending) return;
    const { start, closedHeight } = pending;
    const end = closedHeight ?? element.getBoundingClientRect().height;
    if (Math.abs(end - start) < 1) return;
    const animation = element.animate(
      [
        { height: `${start}px`, overflow: 'hidden' },
        { height: `${end}px`, overflow: 'hidden' },
      ],
      // The end height holds until the clamp lands; without it the full text showed for a frame.
      { duration: CLAMP_MOTION_MS, easing: EASE, fill: 'forwards' },
    );
    motion.current = animation;
    const finish = () => {
      if (motion.current !== animation) return;
      motion.current = null;
      if (!isOpen) flushSync(() => setClamped(true));
      animation.cancel();
    };
    animation.addEventListener('finish', finish);
    return () => animation.removeEventListener('finish', finish);
  }, [body, content, isOpen]);

  useLayoutEffect(() => () => motion.current?.cancel(), []);

  return {
    isOpen,
    isClamped,
    toggle: () => {
      const element = body.current;
      if (!element) return;
      // The height on screen, a running slide included.
      const start = element.getBoundingClientRect().height;
      motion.current?.cancel();
      motion.current = null;
      const inner = content.current;
      const canMove = inner && typeof element.animate === 'function' && wantsMotion(element.ownerDocument.defaultView);
      const closedHeight = canMove && isOpen ? measureClamped(inner).height : undefined;
      const moves = canMove && (closedHeight === undefined || Math.abs(closedHeight - start) >= 1);
      slide.current = moves ? { start, closedHeight } : null;
      setOpen(!isOpen);
      setClamped(isOpen && !moves);
    },
  };
}

/**
 * The box of this element with the clamp, measured without a change to the element itself.
 *
 * A clamp on an open body made the page shorter for one layout. Near the end of the
 * transcript the browser then moved the scroll position up, and a running turn pinned it
 * back one frame later: the session flickered after "Show full message". So an open body
 * is measured on a hidden copy out of the flow, which changes no height around it.
 */
export function measureClamped(element: HTMLElement): { height: number; overflows: boolean } {
  const read = (box: HTMLElement) => ({
    height: box.getBoundingClientRect().height,
    overflows: box.scrollHeight > box.clientHeight + 1,
  });
  const copy = element.cloneNode(true) as HTMLElement;
  copy.removeAttribute('id');
  copy.setAttribute('aria-hidden', 'true');
  copy.classList.add(CLAMP_CLASS);
  Object.assign(copy.style, {
    position: 'absolute',
    visibility: 'hidden',
    pointerEvents: 'none',
    width: `${element.getBoundingClientRect().width}px`,
  });
  element.after(copy);
  try {
    return read(copy);
  } finally {
    copy.remove();
  }
}

/**
 * The element whose place a scroller keeps while a disclosure opens or closes.
 *
 * It is the body that the toggle controls while the top of that body is in view, so
 * the body opens and closes downward and nothing above it moves. A body that starts
 * above the view keeps the toggle in place instead: "Show less" at the end of a long
 * body then stays under the finger.
 */
export function disclosureAnchor(viewport: Element, toggle: Element): Element {
  // A sibling may still be opening above this toggle. Hold the list through both slides.
  const group = toggle.closest('[data-disclosure-group]');
  if (group && viewport.contains(group)) return group;
  const id = toggle.getAttribute('aria-controls');
  const controlled = id ? toggle.ownerDocument.getElementById(id) : null;
  if (!controlled || !viewport.contains(controlled)) return toggle;
  const top = controlled.getBoundingClientRect().top;
  return top >= viewport.getBoundingClientRect().top ? controlled : toggle;
}

/** Is the body that this toggle controls still in motion? */
export function isDisclosureMoving(toggle: Element): boolean {
  const id = toggle.getAttribute('aria-controls');
  const controlled = id ? toggle.ownerDocument.getElementById(id) : null;
  return (controlled?.getAnimations?.() ?? []).some((animation) => animation.playState === 'running');
}
