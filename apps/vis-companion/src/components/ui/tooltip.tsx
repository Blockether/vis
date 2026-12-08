import {
  useEffect,
  useId,
  useLayoutEffect,
  useRef,
  useState,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';
import { EDGE_MARGIN, menuPosition, spanningPosition } from '../../lib/anchored-menu';

/** How long a mouse rests on a trigger before its note shows. A desktop tooltip waits this long too. */
const HOVER_NOTE_DELAY = 500;

/** A note that closed this recently makes the next one show at once, like desktop tooltips. */
const HOVER_NOTE_WARM = 400;

/** When the last note closed. One mouse shows one note at a time, so the page shares it. */
let hoverNoteClosedAt = -Infinity;

/** The controls that a note spans when its label sits inside one, and rows marked `data-hover-note-frame`. */
const HOVER_NOTE_FRAME = 'button, a[href], [role="button"], [data-hover-note-frame]';

/** The area that holds a note, such as a session. Without one, the note uses the window. */
const HOVER_NOTE_BOUNDS = '[data-hover-note-bounds]';

/** The room for a note: its area below the own header of that area, else the window. */
function hoverNoteArea(trigger: HTMLElement): DOMRect {
  const bounds = trigger.closest(HOVER_NOTE_BOUNDS);
  if (!bounds) return new DOMRect(0, 0, window.innerWidth, window.innerHeight);
  const area = bounds.getBoundingClientRect();
  const head = bounds.querySelector(':scope > header')?.getBoundingClientRect();
  const top = head ? Math.max(area.top, head.bottom) : area.top;
  return new DOMRect(area.left, top, area.width, Math.max(area.bottom - top, 0));
}

/**
 * THE LONG TEXT BEHIND A SHORT LABEL, shown when a mouse rests on the label.
 *
 * Use it instead of `title`. The system paints a `title` as its own grey box in a system
 * font, at any size: a long subagent task covered most of the window. This note uses the
 * floating surface of the app. Inside a control, such as a table row, the note spans that
 * control, or a row marked `data-hover-note-frame`, and shows its whole text under or over it, as tall as its area allows: the
 * nearest `data-hover-note-bounds` below its own `header`, such as a session, else the
 * window. Outside a control, the note starts at the label. A note that its area cannot hold fades at its foot. A text note keeps its own line breaks. Only a mouse opens it: a finger has no hover, and its press opens the row.
 * A press, a scroll, Escape or leaving the window closes it. It never takes the pointer
 * or the focus, so the control under it works as before.
 *
 * `className` places the trigger, for example a grid cell. Its child carries the paint.
 *
 * Cut a long label with `line-clamp-1`, not `truncate`. WebKit shows its own grey tooltip over
 * text that `text-overflow: ellipsis` cuts, so a note opened over it showed two boxes.
 */
export function HoverNote({ note, children, className = '' }: { note: ReactNode; children: ReactNode; className?: string }) {
  const [isOpen, setOpen] = useState(false);
  const triggerRef = useRef<HTMLSpanElement>(null);
  const panelRef = useRef<HTMLDivElement>(null);
  const bodyRef = useRef<HTMLDivElement>(null);
  const timerRef = useRef(0);
  const id = useId();

  useEffect(() => () => window.clearTimeout(timerRef.current), []);

  useLayoutEffect(() => {
    const trigger = triggerRef.current;
    const panel = panelRef.current;
    const body = bodyRef.current;
    if (!isOpen || !trigger || !panel || !body) return;
    // Place the note before its first paint. A note in a control takes the full width of
    // that control first, so its measured height decides the side.
    const control = trigger.closest<HTMLElement>(HOVER_NOTE_FRAME);
    let at;
    if (control) {
      const box = control.getBoundingClientRect();
      const area = hoverNoteArea(trigger);
      panel.style.maxWidth = 'none';
      panel.style.maxHeight = 'none';
      panel.style.width = `${Math.min(box.width, area.width - 2 * EDGE_MARGIN)}px`;
      // Place the note in the coordinates of its area, then move it back to the window.
      const local = spanningPosition(
        { top: box.top - area.top, bottom: box.bottom - area.top },
        { left: box.left - area.left, width: box.width },
        { width: area.width, height: area.height },
        panel.offsetHeight,
      );
      at = {
        ...local,
        left: local.left + area.left,
        top: local.top === undefined ? undefined : local.top + area.top,
        bottom: local.bottom === undefined ? undefined : local.bottom + window.innerHeight - area.bottom,
      };
    } else {
      // `menuPosition` aligns right edges. This right edge starts the note where its label starts.
      const anchor = trigger.getBoundingClientRect();
      const width = panel.offsetWidth;
      at = menuPosition({ top: anchor.top, bottom: anchor.bottom, right: anchor.left + width }, width, undefined, panel.offsetHeight);
    }
    if (at) {
      panel.style.left = `${at.left}px`;
      panel.style.top = at.top === undefined ? 'auto' : `${at.top}px`;
      panel.style.bottom = at.bottom === undefined ? 'auto' : `${at.bottom}px`;
      if (at.maxHeight !== undefined) panel.style.maxHeight = `${at.maxHeight}px`;
    }
    body.dataset.cut = String(body.scrollHeight > body.clientHeight);
    const shut = () => setOpen(false);
    const onKey = (event: globalThis.KeyboardEvent) => {
      if (event.key === 'Escape') shut();
    };
    document.addEventListener('pointerdown', shut, true);
    document.addEventListener('scroll', shut, true);
    document.addEventListener('keydown', onKey, true);
    window.addEventListener('blur', shut);
    return () => {
      document.removeEventListener('pointerdown', shut, true);
      document.removeEventListener('scroll', shut, true);
      document.removeEventListener('keydown', onKey, true);
      window.removeEventListener('blur', shut);
      hoverNoteClosedAt = performance.now();
    };
  }, [isOpen]);

  return (
    <span
      ref={triggerRef}
      className={className}
      aria-describedby={isOpen ? id : undefined}
      onPointerEnter={(event) => {
        if (note === null || note === undefined || note === '' || event.pointerType !== 'mouse' || event.buttons !== 0) return;
        window.clearTimeout(timerRef.current);
        const isWarm = performance.now() - hoverNoteClosedAt < HOVER_NOTE_WARM;
        timerRef.current = window.setTimeout(() => setOpen(true), isWarm ? 0 : HOVER_NOTE_DELAY);
      }}
      onPointerLeave={() => {
        window.clearTimeout(timerRef.current);
        setOpen(false);
      }}
    >
      {children}
      {isOpen &&
        createPortal(
          <div
            ref={panelRef}
            id={id}
            role="tooltip"
            className="pointer-events-none fixed left-0 top-0 z-[70] flex max-h-[70vh] w-max max-w-[min(30rem,calc(100vw-1.5rem))] flex-col rounded-none border border-dialog-edge bg-panel px-3 py-2 text-left font-mono text-ui font-normal normal-case text-white no-underline shadow-float transition-opacity duration-150 starting:opacity-0 motion-reduce:transition-none"
          >
            <div
              ref={bodyRef}
              className={`min-h-0 overflow-hidden [overflow-wrap:anywhere] data-[cut=true]:[mask-image:linear-gradient(to_bottom,black_calc(100%_-_2rem),transparent)] ${typeof note === 'string' ? 'whitespace-pre-wrap' : ''}`}
            >
              {note}
            </div>
          </div>,
          document.body,
        )}
    </span>
  );
}
