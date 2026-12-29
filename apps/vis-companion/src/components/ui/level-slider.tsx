import { useRef, useState, type CSSProperties, type KeyboardEvent, type PointerEvent, type ReactNode } from 'react';
import { selectionHaptic } from '@/lib/host';
import { useLiquid } from '@/lib/liquid';
import { cn } from '@/lib/utils';

/** A press this near the edge, in px, holds the edge. Farther away it asks for a change. */
const HOLD_PX = 14;
/** A finger that moves less than this, in px, taps. */
const TAP_PX = 5;

/** A press on the row: the place of the finger in levels, and the level it asks for. */
type Press = { from: number; top: number; at: number; level: number; isDrag: boolean };

/**
 * The level a finger at `at` asks for: the nearest one. When that is the saved level and the
 * finger is clear of its edge, the person wants the next one on that side.
 */
function aim(at: number, saved: number, hold: number): number {
  const nearest = Math.round(at);
  if (nearest !== saved || Math.abs(at - saved) <= hold) return nearest;
  return saved + Math.sign(at - saved);
}

/**
 * One value of an ordered list as a whole row that fills with liquid light. Each level owns an equal
 * share of the row, and the light ends where the share of the level ends. A tap needs no precise
 * place, a drag moves the edge with the finger, and the level saves once, when the finger leaves.
 */
export function LevelSlider({ label, icon, levels, value, name, hint, onPick, className }: {
  label: string;
  /** The mark before the level. */
  icon?: ReactNode;
  /** Every level, lightest first. */
  levels: readonly string[];
  value: string;
  /** The word for a level, when it differs from its value. */
  name?: (level: string) => string;
  /** What a level gives, in two or three words. */
  hint?: (level: string) => string | undefined;
  onPick: (value: string) => void;
  className?: string;
}) {
  const row = useRef<HTMLDivElement>(null);
  const [drag, setDrag] = useState<Press | null>(null);
  const last = levels.length - 1;
  const saved = levels.indexOf(value);
  const level = drag?.level ?? saved;
  const shown = levels[level] ?? value;
  const word = name?.(shown) ?? shown;
  const isLocked = last < 1;
  const at = ((drag?.isDrag ? drag.at : level) + 1) / levels.length;
  useLiquid(row, at);
  // The edge must not cross a word. Near the start it pushes the name to its right; near the
  // end the hint moves into the light, to its left.
  const end = (level + 1) / levels.length;
  const nameShift = end > 0 && end <= 1 / 3
    ? `calc(${end * 100}cqw - var(--layout-gutter) - var(--vis-icon-row))` : undefined;
  const hintShift = end > 0.7 && end < 1 ? `calc(${(1 - end) * 100}% + 8px)` : undefined;

  function read(event: PointerEvent): Press {
    const box = event.currentTarget.getBoundingClientRect();
    const share = box.width ? (event.clientX - box.left) / box.width : 0;
    // The edge of a level is at the end of its share, so the finger is on the edge it asks for.
    const at = Math.min(last, Math.max(0, share * levels.length - 1));
    const hold = box.width ? Math.min(0.3, (HOLD_PX / box.width) * levels.length) : 0;
    const from = drag?.from ?? event.clientX;
    return {
      from, top: drag?.top ?? event.clientY, at, level: aim(at, saved, hold),
      isDrag: drag?.isDrag || Math.abs(event.clientX - from) > TAP_PX,
    };
  }

  function isScroll(event: PointerEvent) {
    return drag && event.pointerType === 'touch' &&
      Math.abs(event.clientY - drag.top) > Math.max(TAP_PX, Math.abs(event.clientX - drag.from));
  }

  function move(event: PointerEvent) {
    if (isScroll(event)) return setDrag(null);
    const next = read(event);
    if (next.level !== level) selectionHaptic();
    setDrag(next);
  }

  function pick(next: number) {
    const picked = levels[Math.min(last, Math.max(0, next))];
    if (picked !== undefined && picked !== value) onPick(picked);
  }

  function onKeyDown(event: KeyboardEvent) {
    const next = {
      ArrowRight: saved + 1, ArrowUp: saved + 1, ArrowLeft: saved - 1, ArrowDown: saved - 1, Home: 0, End: last,
    }[event.key];
    if (next === undefined || isLocked) return;
    event.preventDefault();
    pick(next);
  }

  // Drawn twice: on the paper, and in ink inside the block, cut where the block ends.
  const words = (
    <span aria-hidden="true" className="level-slider-words type-composer-copy emphasis-strong">
      {icon}
      <span className="level-slider-word shrink-0 capitalize" data-shift-narrow={end > 0.2 || undefined}
        style={{ '--name-shift': nameShift } as CSSProperties}>{word}</span>
      <span className="level-slider-word level-slider-hint ml-auto truncate" style={{ marginRight: hintShift }}>{hint?.(shown)}</span>
    </span>
  );

  return (
    <div
      ref={row}
      role="slider"
      tabIndex={isLocked ? -1 : 0}
      aria-label={label}
      title={label}
      aria-disabled={isLocked || undefined}
      aria-valuemin={0}
      aria-valuemax={Math.max(0, last)}
      aria-valuenow={Math.max(0, level)}
      aria-valuetext={word}
      data-dragging={drag !== null || undefined}
      style={{ '--level-at': at } as CSSProperties}
      className={cn('level-slider app-focus-ring', className)}
      onKeyDown={onKeyDown}
      onMouseDown={(event) => {
        // The browser would start a text selection here, and WebKit extends it over the search
        // field while the slider holds the pointer. This also stops the focus, so take it here.
        event.preventDefault();
        if (!isLocked) event.currentTarget.focus({ preventScroll: true, focusVisible: false });
      }}
      onPointerDown={(event) => {
        if (isLocked || event.button !== 0) return;
        event.currentTarget.setPointerCapture?.(event.pointerId);
        move(event);
      }}
      onPointerMove={(event) => drag !== null && move(event)}
      onPointerUp={(event) => {
        if (drag === null) return;
        setDrag(null);
        if (!isScroll(event)) pick(read(event).level);
      }}
      onPointerCancel={() => setDrag(null)}
      onLostPointerCapture={() => setDrag(null)}
    >
      {words}
      {[2, 1, 0].map((depth) => (
        <span key={depth} aria-hidden="true" data-liquid={depth} className="level-slider-fill">{depth === 0 && words}</span>
      ))}
      {/* The edge stands on the tick of the chosen level. */}
      {levels.slice(1).map((next, index) => index !== level && (
        <span
          key={next}
          aria-hidden="true"
          data-lit={index < level || undefined}
          className="level-slider-stop"
          style={{ left: `${((index + 1) / levels.length) * 100}%` }}
        />
      ))}
      <span aria-hidden="true" data-liquid="edge" className="level-slider-edge" />
    </div>
  );
}
