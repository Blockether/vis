import { useContext, useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import { EDGE_EASING, isLayerUp, registerTitleSwipe } from '../lib/edge-back';
import { machineLabel, projectPath } from '../lib/fleet';
import { selectionHaptic } from '../lib/host';
import { RecentContext, type Recent } from '../lib/session-recents';

type Stroke = {
  x: number; y: number; time: number;
  dx: number; speed: number;
  next?: Recent;
};

export function SwipeTitle({ swipeKey, menuOpen, className, children }: {
  menuOpen: boolean;
  swipeKey?: string;
  className: string;
  children: ReactNode;
}) {
  const source = useContext(RecentContext);
  const zone = useRef<HTMLDivElement>(null);
  const title = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const offset = swipeKey && source?.current?.arrival(swipeKey);
    if (!offset || window.matchMedia?.('(prefers-reduced-motion: reduce)').matches) return;
    title.current?.animate?.([{ transform: `translateX(${offset}px)` }, { transform: 'none' }], {
      duration: 200, easing: EDGE_EASING,
    });
  }, [source, swipeKey]);

  const stroke = useRef<Stroke | null>(null);
  const [preview, setPreview] = useState<{ offset: number; next?: Recent } | null>(null);
  const [failed, setFailed] = useState(false);
  const suppressTap = useRef(false);

  function cancel() {
    stroke.current = null;
    setPreview(null);
  }
  function start(event: TouchEvent) {
    cancel();
    suppressTap.current = false;
    setFailed(false);
    if (!swipeKey || menuOpen || event.touches.length !== 1 || isLayerUp()) return;
    const { clientX: x, clientY: y } = event.touches[0];
    stroke.current = { x, y, time: event.timeStamp, dx: 0, speed: 0 };
  }
  function move(event: TouchEvent) {
    const drag = stroke.current;
    if (!drag || !swipeKey || event.touches.length !== 1) return cancel();
    const finger = event.touches[0];
    const dx = finger.clientX - drag.x;
    const dy = finger.clientY - drag.y;
    if (!drag.dx && Math.max(Math.abs(dx), Math.abs(dy)) < 10) return;
    if (Math.abs(dx) < 1.5 * Math.abs(dy)) return cancel();
    suppressTap.current = true;
    drag.speed = (dx - drag.dx) / Math.max(1, event.timeStamp - drag.time);
    drag.time = event.timeStamp;
    if (!drag.dx || Math.sign(dx) !== Math.sign(drag.dx)) {
      drag.next = source?.current?.neighbor(swipeKey, dx < 0 ? 1 : -1);
    }
    drag.dx = dx;
    const width = title.current?.clientWidth ?? 0;
    const offset = drag.next ? Math.sign(dx) * Math.min(width, Math.abs(dx)) : 18 * Math.tanh(dx / 90);
    setPreview({ offset, next: drag.next });
  }
  function release(event: TouchEvent) {
    const drag = stroke.current;
    cancel();
    if (!drag?.next || !swipeKey || menuOpen || event.touches.length || isLayerUp()) return;
    const distance = Math.abs(drag.dx);
    const flick = event.timeStamp - drag.time < 80 && drag.speed * Math.sign(drag.dx) >= 0.4;
    if (distance < 64 && !(distance >= 24 && flick)) return;
    const remaining = -Math.sign(drag.dx) * Math.max(0, (title.current?.clientWidth ?? 0) - distance);
    if (source?.current?.open(swipeKey, drag.next, remaining)) selectionHaptic();
    else setFailed(true);
  }

  useLayoutEffect(() => {
    if (zone.current) return registerTitleSwipe(zone.current, { start, move, release, cancel });
  });
  useLayoutEffect(() => { cancel(); }, [source, swipeKey, menuOpen]);

  if (!source || !swipeKey) return <div className={className}>{children}</div>;
  const next = preview?.next;
  return (
    <div
      className={`${className} touch-pan-y select-none overflow-hidden`}
      ref={zone}
      data-swipe-title
      onKeyDownCapture={() => { suppressTap.current = false; }}
      onClickCapture={(event) => {
        if (suppressTap.current && event.detail) {
          event.preventDefault();
          event.stopPropagation();
        }
      }}
    >
      <div className="overflow-hidden">
        <div
          ref={title}
          className={`relative motion-reduce:transform-none! ${preview ? '' : 'motion-safe:transition-transform duration-200'}`}
          style={{ transform: `translateX(${preview?.offset ?? 0}px)` }}
        >
          {children}
          {next && (
            <div aria-hidden="true" className={`absolute inset-y-0 w-full px-1 motion-reduce:hidden ${preview.offset < 0 ? 'left-full' : 'right-full'}`}>
              <div className="truncate text-title font-semibold text-white">{next.session.title || 'Untitled session'}</div>
              <div className="truncate font-mono text-ui text-dialog-hint">
                {machineLabel(next.conn)} · {next.session.project_name || projectPath(next.session)}
              </div>
            </div>
          )}
        </div>
      </div>
      {failed && <span role="status" className="text-ui">Session unavailable</span>}
    </div>
  );
}
