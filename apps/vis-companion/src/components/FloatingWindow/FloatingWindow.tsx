import {
  useCallback,
  useEffect,
  useRef,
  useState,
  useSyncExternalStore,
  type KeyboardEvent as ReactKeyboardEvent,
  type PointerEvent as ReactPointerEvent,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';

import { useMediaMatch } from '@/lib/fit-rows';
import { canFloat, inside, openingBox, type Box, type Room } from '@/lib/floating-box';
import { cn } from '@/lib/utils';
import { Button } from '@/components/Button/Button';
import { floatingWindowBarVariants, floatingWindowVariants } from './floating-window-variants';
import { sessionLayer } from '@/lib/ui/layers';
import { Text } from '@/components/Text/Text';

/** There is room for a window over the page, not only for the page itself: `sm:` in `index.css`. */
const ROOM = '(width >= 40rem)';

/**
 * The size of the pane that the popup is mounted in. It is read from the portal host and not
 * from `window`: the host starts beside the session list, and a box measured from the whole
 * window hangs off its right edge.
 */
function useRoom(host: HTMLElement): Room {
  const subscribe = useCallback(
    (onChange: () => void) => {
      const watch = new ResizeObserver(onChange);
      watch.observe(host);
      window.addEventListener('resize', onChange);
      return () => {
        watch.disconnect();
        window.removeEventListener('resize', onChange);
      };
    },
    [host],
  );
  const w = useSyncExternalStore(subscribe, () => host.clientWidth, () => 0);
  const h = useSyncExternalStore(subscribe, () => host.clientHeight, () => 0);
  return { w, h };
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
  const desk = useMediaMatch(ROOM);
  const room = useRoom(host);
  const [box, setBox] = useState<Box | null>(null);
  const frame = useRef<HTMLDialogElement>(null);
  // A window that is dragged keeps what the person gave it; until then it opens centred.
  // Reading it back through `inside` clamps it on both paths — a drag past the edge and a
  // pane that shrank under the window end at the pane, and the footer stays in view.
  const shown = desk && canFloat(room) ? inside(box ?? openingBox(room), room) : null;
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
    const follow = (pointer: PointerEvent) =>
      setBox({ ...start.box, x: start.box.x + pointer.clientX - start.x,
        y: start.box.y + pointer.clientY - start.y });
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
      setBox({ ...start.box, w: start.box.w + pointer.clientX - start.x,
        h: start.box.h + pointer.clientY - start.y });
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
    setBox({ ...shown, w: shown.w + wider, h: shown.h + taller });
  };

  return createPortal(
    <div
      // The session footer and its jump button carry z-10 and z-20, so a popup that covers the
      // pane has to stand at z-30 or its own footer lands under the composer.
      className={cn('z-30 flex min-h-0', position === 'absolute' ? 'absolute inset-0' : 'fixed inset-0')}
    >
      <dialog open
        ref={frame}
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
        <header
          data-slot="floating-window-bar"
          className={floatingWindowBarVariants({ mode })}
          onPointerDown={move}
        >
          <Text variant="section" ink="inherit" as="span" className="min-w-0 flex-1 truncate self-center pl-(--layout-gutter)">
            {title}
          </Text>
          {actions}
          <Button variant="close"
            aria-label={`Close ${title.toLowerCase()}`}
            className="size-(--layout-touch-target) self-center"
            onClick={onClose}
          />
        </header>
        <div className="flex min-h-0 flex-1 flex-col">{children}</div>
        {mode === 'float' && (
          <div
            role="separator"
            aria-label="Resize window"
            aria-orientation="horizontal"
            tabIndex={0}
            className="absolute right-0 bottom-0 grid size-(--layout-touch-target) cursor-nwse-resize touch-none place-items-end text-dialog-hint focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-accent-edge"
            onPointerDown={size}
            onKeyDown={sizeByKey}
          >
            <svg viewBox="0 0 16 16" aria-hidden className="size-(--icon-action) p-(--layout-hairline)" fill="none" stroke="currentColor">
              <path d="M15 6 6 15M15 10l-5 5M15 14l-1 1" strokeWidth="1.5" />
            </svg>
          </div>
        )}
      </dialog>
    </div>,
    host,
  );
}
