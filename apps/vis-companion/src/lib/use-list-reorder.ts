import { useLayoutEffect, useRef, type KeyboardEvent, type PointerEvent, type RefObject } from 'react';
import { MOTION_KEY, useListMotion } from './list-motion';
import { edgePull, LIFT_DELAY_MS, movedBeyond } from './session-drag';
import { createTimer } from './timers';
import { holdPageSelection } from './use-tap-press';

const DRAG_SLOP_PX = 4;

/** The mark in the gap that takes the dragged row. Each entry of the list needs it, also a line between the rows. */
export const dropMarkClass = 'relative '
  + 'data-drop:after:pointer-events-none data-drop:after:absolute data-drop:after:inset-x-(--layout-gutter) data-drop:after:z-10 '
  + 'data-drop:after:h-0.5 data-drop:after:bg-drop-line data-drop:after:content-[""] '
  + 'data-[drop=before]:after:-top-px data-[drop=after]:after:-bottom-px';

/** The look of a row in a reorderable list. The dragged row dims in place. */
export const reorderRowClass = `${dropMarkClass} data-dragging:bg-hover data-dragging:opacity-(--vis-drag-opacity)`;

/** Drop the click that ends a drag, so the control under the pointer stays unpressed. */
function swallowClick() {
  const controller = new AbortController();
  const options = { capture: true, signal: controller.signal };
  window.addEventListener('click', event => {
    controller.abort();
    if (!event.detail) return;
    event.preventDefault();
    event.stopImmediatePropagation();
  }, options);
  window.addEventListener('pointerdown', () => controller.abort(), options);
}

/** A line between the rows, without a height. It stops at entry `min`. */
type DragLine = { min: number };

function startDrag({ event, list, from, count, held, line, onTarget, onStop, onDrop }: {
  event: PointerEvent<HTMLElement>;
  list: HTMLElement;
  from: number;
  count: number;
  /** A touch must rest before it lifts the row. A quick swipe stays with the scroller. */
  held: boolean;
  /** The dragged entry is a line that moves from gap to gap under the pointer. */
  line?: DragLine;
  onTarget?: (drag: { from: number; to: number } | null) => void;
  onStop: () => void;
  onDrop: (to: number) => void;
}): (() => void) | null {
  const rows = Array.from(list.querySelectorAll<HTMLElement>(`[${MOTION_KEY}]`));
  if (rows.length !== count || !rows[from]) return null;
  const source: HTMLElement = event.currentTarget;
  const { pointerId, clientX: x, clientY: start } = event;
  const boxes = rows.map(row => row.getBoundingClientRect());
  const scroll = list.scrollTop;
  const controller = new AbortController();
  const options = { signal: controller.signal };
  const hold = createTimer();
  let y = start;
  let to = from;
  let frame = 0;
  let dragging = false;

  // The rows stay in place. A line marks the gap that takes the dragged row.
  function paint() {
    const at = y + list.scrollTop - scroll;
    const gap = boxes.filter(box => box.top + box.height / 2 < at).length;
    const before = to;
    to = Math.max(line?.min ?? 0, gap > from ? gap - 1 : gap);
    if (to !== before) onTarget?.({ from, to });
    clearLine();
    if (to === from) return;
    if (line) {
      const passed = to > from ? [from + 1, to + 1] : [to, from];
      const way = boxes.slice(...passed).reduce((sum, box) => sum + box.height, 0);
      rows[from].style.translate = `0 ${to > from ? way : -way}px`;
      return;
    }
    if (gap < rows.length) rows[gap].dataset.drop = 'before';
    else rows[gap - 1].dataset.drop = 'after';
  }
  function clearLine() {
    rows.forEach(row => {
      delete row.dataset.drop;
      row.style.translate = '';
    });
  }
  function tick() {
    frame = 0;
    const before = list.scrollTop;
    list.scrollTop += edgePull(y, list.getBoundingClientRect());
    paint();
    if (list.scrollTop !== before) frame = requestAnimationFrame(tick);
  }
  function lift() {
    dragging = true;
    source.setPointerCapture(pointerId);
    rows[from].dataset.dragging = '';
  }
  function stop() {
    controller.abort();
    hold.cancel();
    cancelAnimationFrame(frame);
    onStop();
    if (!dragging) return;
    onTarget?.(null);
    if (source.hasPointerCapture(pointerId)) source.releasePointerCapture(pointerId);
    clearLine();
    delete rows[from].dataset.dragging;
  }

  if (held) hold.schedule(lift, LIFT_DELAY_MS);
  window.addEventListener('pointermove', e => {
    if (e.pointerId !== pointerId) return;
    y = e.clientY;
    if (!dragging) {
      if (held) {
        if (movedBeyond({ x, y: start }, { x: e.clientX, y })) stop();
        return;
      }
      if (Math.abs(y - start) < DRAG_SLOP_PX) return;
      lift();
    }
    if (!frame) frame = requestAnimationFrame(tick);
  }, options);
  window.addEventListener('pointerup', e => {
    if (e.pointerId !== pointerId) return;
    y = e.clientY;
    const dropped = dragging;
    if (dropped) {
      paint();
      swallowClick();
    }
    stop();
    if (dropped && to !== from) onDrop(to);
  }, options);
  window.addEventListener('pointercancel', e => { if (e.pointerId === pointerId) stop(); }, options);
  // A lift takes the capture from the pressed button. Only the row's own loss ends the drag.
  source.addEventListener('lostpointercapture', e => {
    if (e.pointerId === pointerId && e.target === source) stop();
  }, options);
  // A non-passive listener keeps the scroller still under a lifted row.
  list.addEventListener('touchmove', e => { if (dragging && e.cancelable) e.preventDefault(); },
    { ...options, passive: false });
  window.addEventListener('contextmenu', e => { if (dragging) e.preventDefault(); }, options);
  // Taken before the screen sees it: there, Escape stops the running turn.
  window.addEventListener('keydown', e => {
    if (e.key !== 'Escape') return;
    if (dragging) {
      e.preventDefault();
      e.stopImmediatePropagation();
    }
    stop();
  }, { ...options, capture: true });
  window.addEventListener('blur', stop, options);
  return stop;
}

/** Vertical list with stable MOTION_KEY rows. A row drags with a mouse, or after a held touch.
 * `data-reorder-ignore` marks the parts that do not drag. Arrow keys move the focused row.
 * Positions are zero based. The caller owns the order and commits the drop. */
export function useListReorder(
  container: RefObject<HTMLElement | null>,
  keys: readonly string[],
  move: (from: number, to: number) => void,
  disabled = false,
  /** The entry that moves and its place under the pointer, for a preview of the drop. */
  onTarget?: (drag: { from: number; to: number } | null) => void,
) {
  const skipMotion = useListMotion(container, keys);
  const cancel = useRef<(() => void) | null>(null);
  const order = JSON.stringify(keys);
  // A remote reorder or removal invalidates both the geometry and the target.
  useLayoutEffect(() => () => cancel.current?.(), [order, disabled]);
  // A move disables the pressed control, and the browser then drops its focus. Give it back,
  // so the next arrow key moves the same row.
  const moved = useRef<string | null>(null);
  useLayoutEffect(() => {
    if (disabled || !moved.current) return;
    const row = Array.from(container.current?.querySelectorAll<HTMLElement>(`[${MOTION_KEY}]`) ?? [])
      .find(node => node.getAttribute(MOTION_KEY) === moved.current);
    moved.current = null;
    if (document.activeElement === document.body) row?.querySelector<HTMLElement>('[aria-keyshortcuts]')?.focus();
  }, [container, order, disabled]);

  return {
    /** Pointer props of the whole row. A line between the rows needs no held touch. */
    row: (from: number, line?: DragLine) => ({
      onPointerDown(event: PointerEvent<HTMLElement>) {
        const list = container.current;
        const target = event.target as Element;
        if (!list || disabled || keys.length < 2 || event.button !== 0 || cancel.current) return;
        // React also sends events from a popover that a chip in the row opened.
        if (!event.currentTarget.contains(target) || target.closest('[data-reorder-ignore]')) return;
        const held = !line && event.pointerType !== 'mouse';
        if (held) holdPageSelection(event);
        cancel.current = startDrag({
          event, list, from, held, line, onTarget, count: keys.length,
          onStop: () => { cancel.current = null; },
          onDrop: to => {
            if (line) skipMotion();
            move(from, to);
          },
        });
      },
    }),
    /** Keyboard props of the main control in the row. */
    rowKeys: (from: number) => ({
      'aria-keyshortcuts': 'ArrowUp ArrowDown',
      onKeyDown(event: KeyboardEvent<HTMLElement>) {
        if (disabled || cancel.current || !['ArrowUp', 'ArrowDown'].includes(event.key)) return;
        event.preventDefault();
        const to = from + (event.key === 'ArrowUp' ? -1 : 1);
        if (to < 0 || to >= keys.length) return;
        moved.current = keys[from];
        move(from, to);
      },
    }),
  };
}
