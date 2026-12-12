import {
  useEffect,
  useRef,
  useState,
  type KeyboardEvent as ReactKeyboardEvent,
  type PointerEvent as ReactPointerEvent,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';

import { useMediaMatch } from '../../lib/fit-rows';
import { cn } from '../../lib/utils';
import { CloseButton } from './button';
import { floatingWindowBarVariants, floatingWindowVariants } from './floating-window-variants';
import { sessionLayer } from './layers';
import { Text } from './text';

/** There is room for a window over the page, not only for the page itself: `sm:` in `index.css`. */
const ROOM = '(width >= 40rem)';
/** A window keeps a header and a strip of its body on screen, however far it is dragged. */
const REACH_X = 240;
const REACH_Y = 120;
const MIN_W = 420;
const MIN_H = 320;

/** Where the window stands and how big it is, in CSS pixels of the pane it floats in. */
type Box = { x: number; y: number; w: number; h: number };

function openingBox(): Box {
  const w = Math.min(1_040, Math.max(MIN_W, Math.round(window.innerWidth * 0.78)));
  const h = Math.min(780, Math.max(MIN_H, Math.round(window.innerHeight * 0.78)));
  return {
    x: Math.max(8, Math.round((window.innerWidth - w) / 2)),
    y: Math.max(8, Math.round((window.innerHeight - h) / 2)),
    w,
    h,
  };
}

/** Keep the window inside the pane: the bar and a strip of the body stay reachable. */
function inside(box: Box, edge: { w: number; h: number }): Box {
  return {
    ...box,
    x: Math.min(Math.max(0, box.x), Math.max(0, edge.w - REACH_X)),
    y: Math.min(Math.max(0, box.y), Math.max(0, edge.h - REACH_Y)),
  };
}

/**
 * A floating popup: on a desk a window that the person drags by its bar and resizes at its
 * corner, on a phone the whole pane. Escape and the close mark put it away. It mounts in the
 * session pane, so the shell that follows the keyboard keeps carrying it.
 */
export function FloatingWindow({
  title,
  label,
  onClose,
  actions,
  children,
}: {
  title: string;
  /** The accessible name of the window, when it says more than its title. */
  label?: string;
  onClose: () => void;
  /** Controls that ride the title bar, before the close mark. */
  actions?: ReactNode;
  children: ReactNode;
}) {
  const { host, position } = sessionLayer();
  const room = useMediaMatch(ROOM);
  const [box, setBox] = useState<Box | null>(null);
  const frame = useRef<HTMLDivElement>(null);
  // A window that is dragged keeps what the person gave it; until then it opens centred.
  const shown = box ?? (room ? openingBox() : null);
  const mode = shown ? 'float' : 'pane';

  useEffect(() => {
    frame.current?.focus();
  }, []);

  useEffect(() => {
    const close = (event: globalThis.KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.stopPropagation();
      onClose();
    };
    document.addEventListener('keydown', close);
    return () => document.removeEventListener('keydown', close);
  }, [onClose]);

  /** A pointer drag on the bar moves the window; the pointer may leave the bar. */
  const move = (event: ReactPointerEvent<HTMLElement>) => {
    if (!shown || (event.target as HTMLElement).closest('button')) return;
    event.preventDefault();
    const start = { x: event.clientX, y: event.clientY, box: shown };
    const edge = { w: frame.current?.parentElement?.clientWidth ?? window.innerWidth,
      h: frame.current?.parentElement?.clientHeight ?? window.innerHeight };
    const follow = (pointer: PointerEvent) =>
      setBox(inside({ ...start.box, x: start.box.x + pointer.clientX - start.x,
        y: start.box.y + pointer.clientY - start.y }, edge));
    const stop = () => {
      window.removeEventListener('pointermove', follow);
      window.removeEventListener('pointerup', stop);
      window.removeEventListener('pointercancel', stop);
    };
    window.addEventListener('pointermove', follow);
    window.addEventListener('pointerup', stop);
    window.addEventListener('pointercancel', stop);
  };

  /** Drag the corner to resize; the arrows do the same with the keyboard. */
  const size = (event: ReactPointerEvent<HTMLElement>) => {
    if (!shown) return;
    event.preventDefault();
    const start = { x: event.clientX, y: event.clientY, box: shown };
    const follow = (pointer: PointerEvent) =>
      setBox({ ...start.box, w: Math.max(MIN_W, start.box.w + pointer.clientX - start.x),
        h: Math.max(MIN_H, start.box.h + pointer.clientY - start.y) });
    const stop = () => {
      window.removeEventListener('pointermove', follow);
      window.removeEventListener('pointerup', stop);
      window.removeEventListener('pointercancel', stop);
    };
    window.addEventListener('pointermove', follow);
    window.addEventListener('pointerup', stop);
    window.addEventListener('pointercancel', stop);
  };

  const sizeByKey = (event: ReactKeyboardEvent<HTMLElement>) => {
    if (!shown) return;
    const step = event.shiftKey ? 64 : 16;
    const wider = event.key === 'ArrowRight' ? step : event.key === 'ArrowLeft' ? -step : 0;
    const taller = event.key === 'ArrowDown' ? step : event.key === 'ArrowUp' ? -step : 0;
    if (!wider && !taller) return;
    event.preventDefault();
    setBox({ ...shown, w: Math.max(MIN_W, shown.w + wider), h: Math.max(MIN_H, shown.h + taller) });
  };

  return createPortal(
    <div className={cn('flex min-h-0', position === 'absolute' ? 'absolute inset-0' : 'fixed inset-0')}>
      <div
        ref={frame}
        role="dialog"
        aria-label={label ?? title}
        tabIndex={-1}
        data-slot="floating-window"
        data-mode={mode}
        style={shown ? { left: shown.x, top: shown.y, width: shown.w, height: shown.h } : undefined}
        className={cn(
          'absolute outline-none focus-visible:outline-none',
          position === 'absolute' ? null : 'fixed',
          floatingWindowVariants({ mode }),
        )}
      >
        <div
          data-slot="floating-window-bar"
          className={floatingWindowBarVariants({ mode })}
          onPointerDown={move}
        >
          <Text variant="section" as="span" className="min-w-0 flex-1 truncate self-center pl-3">
            {title}
          </Text>
          {actions}
          <CloseButton
            aria-label={`Close ${title.toLowerCase()}`}
            className="mr-1 self-center"
            onClick={onClose}
          />
        </div>
        <div className="flex min-h-0 flex-1 flex-col">{children}</div>
        {mode === 'float' && (
          <div
            role="separator"
            aria-label="Resize window"
            aria-orientation="horizontal"
            tabIndex={0}
            className="absolute right-0 bottom-0 size-4 cursor-nwse-resize touch-none text-dialog-hint focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent"
            onPointerDown={size}
            onKeyDown={sizeByKey}
          >
            <svg viewBox="0 0 16 16" aria-hidden className="size-full p-0.5" fill="none" stroke="currentColor">
              <path d="M15 6 6 15M15 10l-5 5M15 14l-1 1" strokeWidth="1.5" />
            </svg>
          </div>
        )}
      </div>
    </div>,
    host,
  );
}
