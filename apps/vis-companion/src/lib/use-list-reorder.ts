import { useLayoutEffect, useRef, type KeyboardEvent, type PointerEvent, type RefObject } from 'react';
import { MOTION_KEY, useListMotion } from './list-motion';
import { edgePull } from './session-drag';

/** Kept outside the hook: React Compiler rejects a function that refers to itself, like `tick`. */
function startDrag({ event, list, from, count, onStop, onDrop }: {
  event: PointerEvent<HTMLElement>;
  list: HTMLElement;
  from: number;
  count: number;
  onStop: () => void;
  onDrop: (to: number) => void;
}): (() => void) | null {
  const handle: HTMLElement = event.currentTarget;
  const { pointerId, clientY: start } = event;
  const rows = Array.from(list.querySelectorAll<HTMLElement>(`[${MOTION_KEY}]`));
  if (rows.length !== count || !rows[from]) return null;
  const boxes = rows.map(row => row.getBoundingClientRect());
  const origin = boxes[from];
  const scroll = list.scrollTop;
  let y = start;
  let to = from;
  let frame = 0;
  let dragging = false;
  const controller = new AbortController();
  const options = { signal: controller.signal };
  const paint = () => {
    const dy = y - start + list.scrollTop - scroll;
    const center = origin.top + origin.height / 2 + dy;
    to = boxes.findIndex(box => center < box.bottom);
    if (to < 0) to = boxes.length - 1;
    rows.forEach((row, i) => {
      const shift = i === from ? dy : i > from && i <= to ? -origin.height
        : i < from && i >= to ? origin.height : 0;
      row.style.translate = `0 ${shift}px`;
    });
  };
  const tick = () => {
    frame = 0;
    const before = list.scrollTop;
    list.scrollTop += edgePull(y, list.getBoundingClientRect());
    paint();
    if (list.scrollTop !== before) frame = requestAnimationFrame(tick);
  };
  const stop = () => {
    controller.abort();
    cancelAnimationFrame(frame);
    onStop();
    if (handle.hasPointerCapture(pointerId)) handle.releasePointerCapture(pointerId);
    if (!dragging) return;
    rows.forEach(row => row.style.removeProperty('translate'));
    delete rows[from].dataset.dragging;
  };
  handle.setPointerCapture(pointerId);
  handle.addEventListener('pointermove', e => {
    if (e.pointerId !== pointerId) return;
    y = e.clientY;
    if (!dragging && Math.abs(y - start) < 4) return;
    dragging = true;
    rows[from].dataset.dragging = '';
    if (!frame) frame = requestAnimationFrame(tick);
  }, options);
  handle.addEventListener('pointerup', e => {
    if (e.pointerId !== pointerId) return;
    y = e.clientY;
    if (dragging) paint();
    stop();
    if (to !== from) onDrop(to);
  }, options);
  for (const type of ['pointercancel', 'lostpointercapture'] as const) {
    handle.addEventListener(type, e => { if (e.pointerId === pointerId) stop(); }, options);
  }
  window.addEventListener('keydown', e => { if (e.key === 'Escape') stop(); }, options);
  window.addEventListener('blur', stop, options);
  return stop;
}

/** Vertical list with stable MOTION_KEY rows. Only the handle owns touch gestures.
 * Positions are zero based. The caller owns the order and commits the drop. */
export function useListReorder(
  container: RefObject<HTMLElement | null>,
  keys: readonly string[],
  move: (from: number, to: number) => void,
  disabled = false,
) {
  const resetMotion = useListMotion(container, keys);
  const cancel = useRef<(() => void) | null>(null);
  const order = JSON.stringify(keys);
  // A remote reorder or removal invalidates both the geometry and the target.
  useLayoutEffect(() => () => cancel.current?.(), [order, disabled]);

  return (from: number) => ({
    disabled,
    'aria-keyshortcuts': 'ArrowUp ArrowDown',
    onKeyDown(event: KeyboardEvent<HTMLElement>) {
      if (disabled || cancel.current || !['ArrowUp', 'ArrowDown'].includes(event.key)) return;
      event.preventDefault();
      const to = from + (event.key === 'ArrowUp' ? -1 : 1);
      if (to >= 0 && to < keys.length) move(from, to);
    },
    onPointerDown(event: PointerEvent<HTMLElement>) {
      const list = container.current;
      if (!list || disabled || event.button !== 0 || cancel.current) return;
      cancel.current = startDrag({
        event, list, from, count: keys.length,
        onStop: () => { cancel.current = null; },
        onDrop: to => {
          resetMotion();
          move(from, to);
        },
      });
    },
  });
}
