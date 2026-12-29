import { Slot, Slottable } from '@radix-ui/react-slot';
import {
  forwardRef,
  useCallback,
  useEffect,
  useId,
  useLayoutEffect,
  useRef,
  useState,
  type ComponentPropsWithoutRef,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';
import { cn } from '@/lib/utils';
import { EDGE_MARGIN, menuPosition, spanningPosition } from '../../lib/anchored-menu';

/** How long a mouse rests on a trigger before its note shows. A desktop tooltip waits this long too. */
const TOOLTIP_DELAY = 500;

/** A note that closed this recently makes the next one show at once, like desktop tooltips. */
const TOOLTIP_WARM = 400;

/** When the last note closed. One mouse shows one note at a time, so the page shares it. */
let tooltipClosedAt = -Infinity;

/** The controls that a note spans when its label sits inside one, and rows marked `data-hover-note-frame`. */
const TOOLTIP_FRAME = 'button, a[href], [role="button"], [data-hover-note-frame]';

/** The area that holds a note, such as a session. Without one, the note uses the window. */
const TOOLTIP_BOUNDS = '[data-hover-note-bounds]';

/** The room for a note: its area below the own header of that area, else the window. */
function tooltipArea(trigger: HTMLElement): DOMRect {
  const bounds = trigger.closest(TOOLTIP_BOUNDS);
  if (!bounds) return new DOMRect(0, 0, window.innerWidth, window.innerHeight);
  const area = bounds.getBoundingClientRect();
  const head = bounds.querySelector(':scope > header')?.getBoundingClientRect();
  const top = head ? Math.max(area.top, head.bottom) : area.top;
  return new DOMRect(area.left, top, area.width, Math.max(area.bottom - top, 0));
}

type TooltipProps = Omit<ComponentPropsWithoutRef<'span'>, 'content'> & {
  content: ReactNode;
  asChild?: boolean;
  /** Show the note also when the keyboard reaches the control inside. */
  opensOnFocus?: boolean;
};

/**
 * Show the full label on mouse hover. The browser's title box can cover much of the
 * window for long text. This tooltip uses the app's floating surface and spans the
 * nearest control or marked row. Its area starts below the nearest marked header.
 * When space is short, the bottom fades. Text keeps its line breaks.
 *
 * A press, scroll, Escape or window blur closes the tooltip. The tooltip takes
 * neither the pointer nor focus. Touch still opens the control under the label.
 *
 * Use className to place the trigger and style its child for the label. Use
 * line-clamp-1 on long labels so WebKit does not also show its own tooltip.
 */
export const Tooltip = forwardRef<HTMLSpanElement, TooltipProps>(function Tooltip({
  content,
  children,
  asChild = false,
  opensOnFocus = false,
  className,
  'aria-describedby': describedBy,
  onPointerEnter,
  onPointerLeave,
  onPointerDownCapture,
  onClickCapture,
  onFocus,
  onBlur,
  ...props
}, ref) {
  const Trigger = asChild ? Slot : 'span';
  const [isOpen, setOpen] = useState(false);
  const triggerRef = useRef<HTMLSpanElement>(null);
  const setTrigger = useCallback((element: HTMLSpanElement | null) => {
    triggerRef.current = element;
    if (typeof ref === 'function') {
      const cleanup: unknown = ref(element);
      return () => {
        triggerRef.current = null;
        if (typeof cleanup === 'function') cleanup();
        else ref(null);
      };
    }
    if (ref) ref.current = element;
  }, [ref]);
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
    const control = trigger.closest<HTMLElement>(TOOLTIP_FRAME);
    let at;
    if (control) {
      const box = control.getBoundingClientRect();
      const area = tooltipArea(trigger);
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
      tooltipClosedAt = performance.now();
    };
  }, [isOpen]);

  return (
    <Trigger
      {...props}
      ref={setTrigger}
      data-slot="tooltip-trigger"
      className={cn(className)}
      aria-describedby={isOpen ? [describedBy, id].filter(Boolean).join(' ') : describedBy}
      onPointerEnter={(event) => {
        onPointerEnter?.(event);
        if (event.defaultPrevented || content === null || content === undefined || content === '' || event.pointerType !== 'mouse' || event.buttons !== 0) return;
        window.clearTimeout(timerRef.current);
        const isWarm = performance.now() - tooltipClosedAt < TOOLTIP_WARM;
        timerRef.current = window.setTimeout(() => setOpen(true), isWarm ? 0 : TOOLTIP_DELAY);
      }}
      onPointerLeave={(event) => {
        onPointerLeave?.(event);
        window.clearTimeout(timerRef.current);
        setOpen(false);
      }}
      onPointerDownCapture={(event) => {
        onPointerDownCapture?.(event);
        // A press before the delay ends opens the control, not the note.
        window.clearTimeout(timerRef.current);
      }}
      onClickCapture={(event) => {
        onClickCapture?.(event);
        // Enter and Space press the control without a pointer. The note must not cover what opens.
        window.clearTimeout(timerRef.current);
        setOpen(false);
      }}
      onFocus={(event) => {
        onFocus?.(event);
        if (opensOnFocus && event.target.matches(':focus-visible')) setOpen(true);
      }}
      onBlur={(event) => {
        onBlur?.(event);
        if (opensOnFocus) setOpen(false);
      }}
    >
      {asChild ? <Slottable>{children}</Slottable> : children}
      {isOpen &&
        createPortal(
          <div
            ref={panelRef}
            id={id}
            role="tooltip"
            data-slot="tooltip-content"
            className="pointer-events-none fixed left-0 top-0 z-[70] flex max-h-[70dvh] w-max max-w-[min(30rem,calc(100vw-1.5rem))] flex-col border border-dialog-edge bg-panel px-(--layout-md) py-(--layout-sm) text-left face-app type-control-detail emphasis-regular casing-original text-white no-underline shadow-float has-[[data-file-preview]]:border-edge-strong has-[[data-file-preview]]:p-0 transition-opacity starting:opacity-0 motion-reduce:transition-none"
          >
            <div
              ref={bodyRef}
              className={cn(
                'min-h-0 overflow-hidden [overflow-wrap:anywhere] data-[cut=true]:[mask-image:linear-gradient(to_bottom,black_calc(100%_-_2rem),transparent)]',
                typeof content === 'string' && 'whitespace-pre-wrap',
              )}
            >
              {content}
            </div>
          </div>,
          document.body,
        )}
    </Trigger>
  );
});
Tooltip.displayName = 'Tooltip';
