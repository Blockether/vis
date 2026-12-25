import { useEffect, type RefObject } from 'react';

/** Movement below this is a click, in CSS pixels. */
const DRAG_START = 5;
/** How far a released strip still travels, as milliseconds at its last speed. One view at most. */
const THROW_MS = 200;
/** No scroll event for this long means that the strip stands still. */
const SETTLED_MS = 150;

/** The scroll position at which each item of a row starts. Items can differ in width. */
export function itemStarts(strip: HTMLElement): number[] {
  const items = [...strip.children] as HTMLElement[];
  return items.map((item) => item.offsetLeft - items[0].offsetLeft);
}

/**
 * Drag a snapping row sideways with the mouse. Touch and trackpad already scroll it.
 *
 * On release the row glides to the start of an item, and the click that ends a drag
 * does not reach the item under the pointer. Listeners are native because an item can
 * open a dialog: React would send the pointer events of that dialog here too.
 */
export function useDragScroll(ref: RefObject<HTMLElement | null>) {
  useEffect(() => {
    const strip = ref.current;
    if (!strip) return;
    let drag: { id: number; x: number; left: number; lastX: number; lastAt: number; speed: number; isMoving: boolean } | null = null;
    let settle = 0;
    let isClickBlocked = false;

    // Snapping stays off until the glide ends, or the browser would jump to a snap point.
    const settleSoon = () => {
      if (drag?.isMoving || !strip.style.scrollSnapType) return;
      window.clearTimeout(settle);
      settle = window.setTimeout(() => { strip.style.scrollSnapType = ''; }, SETTLED_MS);
    };
    const end = () => {
      const ended = drag;
      drag = null;
      if (!ended?.isMoving) return;
      strip.style.cursor = '';
      strip.style.scrollBehavior = '';
      // A pointer that rested before the release throws nothing.
      const speed = performance.now() - ended.lastAt < 80 ? ended.speed : 0;
      const view = strip.clientWidth;
      const target = strip.scrollLeft + Math.min(view, Math.max(-view, -speed * THROW_MS));
      // The end of the row is a stop too: the last items cannot reach the left edge.
      const last = strip.scrollWidth - view;
      const stops = [...itemStarts(strip).filter((start) => start < last), last];
      strip.scrollTo({ left: stops.reduce((best, stop) => (Math.abs(stop - target) < Math.abs(best - target) ? stop : best)) });
      settleSoon();
    };
    const down = (event: PointerEvent) => {
      isClickBlocked = false;
      if (event.pointerType !== 'mouse' || event.button !== 0) return;
      if (event.target instanceof Element && event.target.closest('dialog')) return;
      if (strip.scrollWidth <= strip.clientWidth) return;
      drag = { id: event.pointerId, x: event.clientX, left: strip.scrollLeft, lastX: event.clientX, lastAt: performance.now(), speed: 0, isMoving: false };
    };
    const move = (event: PointerEvent) => {
      if (!drag || event.pointerId !== drag.id) return;
      // The button was released outside the row, before the row held the pointer.
      if (!(event.buttons & 1)) return end();
      if (!drag.isMoving) {
        if (Math.abs(event.clientX - drag.x) < DRAG_START) return;
        drag.isMoving = true;
        isClickBlocked = true;
        window.clearTimeout(settle);
        strip.setPointerCapture(event.pointerId);
        strip.style.cursor = 'grabbing';
        strip.style.scrollSnapType = 'none';
        strip.style.scrollBehavior = 'auto';
      }
      const now = performance.now();
      if (now > drag.lastAt) drag.speed = (event.clientX - drag.lastX) / (now - drag.lastAt);
      drag.lastX = event.clientX;
      drag.lastAt = now;
      strip.scrollLeft = drag.left - (event.clientX - drag.x);
    };
    const click = (event: MouseEvent) => {
      // A drag can end without a click. The keyboard sends one with no detail.
      if (!isClickBlocked || event.detail === 0) return;
      isClickBlocked = false;
      event.preventDefault();
      event.stopPropagation();
    };
    // The browser would drag the picture file instead of the row.
    const nativeDrag = (event: DragEvent) => event.preventDefault();

    strip.addEventListener('pointerdown', down);
    strip.addEventListener('pointermove', move);
    strip.addEventListener('pointerup', end);
    strip.addEventListener('pointercancel', end);
    strip.addEventListener('click', click, true);
    strip.addEventListener('dragstart', nativeDrag);
    strip.addEventListener('scroll', settleSoon);
    return () => {
      window.clearTimeout(settle);
      strip.removeEventListener('pointerdown', down);
      strip.removeEventListener('pointermove', move);
      strip.removeEventListener('pointerup', end);
      strip.removeEventListener('pointercancel', end);
      strip.removeEventListener('click', click, true);
      strip.removeEventListener('dragstart', nativeDrag);
      strip.removeEventListener('scroll', settleSoon);
    };
  }, [ref]);
}
