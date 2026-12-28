import { useRef, useState, type CSSProperties, type KeyboardEvent, type PointerEvent, type ReactNode } from 'react';
import { selectionHaptic } from '@/lib/host';
import { useLiquid } from '@/lib/liquid';
import { cn } from '@/lib/utils';

/** Pull a position toward its nearest level: the edge rests on a level and leaves it with force. */
function magnet(at: number): number {
  const level = Math.round(at);
  const off = (at - level) * 2;
  return level + (Math.sign(off) * Math.abs(off) ** 2.2) / 2;
}

/**
 * One value of an ordered list as a whole row that fills with liquid light. Each level owns an equal
 * share of the row, and the light ends where the share of the level ends. The edge follows the
 * finger, sticks at each level, and saves once, when the finger leaves.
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
  const [drag, setDrag] = useState<number | null>(null);
  const last = levels.length - 1;
  const saved = levels.indexOf(value);
  const level = drag === null ? saved : Math.round(drag);
  const shown = levels[level] ?? value;
  const word = name?.(shown) ?? shown;
  const isLocked = last < 1;
  const at = ((drag === null ? saved : magnet(drag)) + 1) / levels.length;
  useLiquid(row, at);
  // The edge must not cross a word. Near the start it pushes the name to its right; near the
  // end the hint moves into the light, to its left.
  const end = (level + 1) / levels.length;
  const nameShift = end > 0 && end <= 0.2 ? `calc(${end * 100}% - 28px)` : undefined;
  const hintShift = end > 0.7 && end < 1 ? `calc(${(1 - end) * 100}% + 8px)` : undefined;

  function read(event: PointerEvent): number {
    const box = event.currentTarget.getBoundingClientRect();
    const share = box.width ? (event.clientX - box.left) / box.width : 0;
    return Math.min(last, Math.max(0, share * levels.length - 0.5));
  }

  function move(event: PointerEvent) {
    const next = read(event);
    if (Math.round(next) !== level) selectionHaptic();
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
      onPointerDown={(event) => {
        if (isLocked || event.button !== 0) return;
        event.currentTarget.setPointerCapture?.(event.pointerId);
        move(event);
      }}
      onPointerMove={(event) => drag !== null && move(event)}
      onPointerUp={(event) => {
        if (drag === null) return;
        setDrag(null);
        pick(Math.round(read(event)));
      }}
      onPointerCancel={() => setDrag(null)}
      onLostPointerCapture={() => setDrag(null)}
    >
      {[2, 1, 0].map((depth) => <span key={depth} aria-hidden="true" data-liquid={depth} className="level-slider-fill" />)}
      {/* The edge stands on the tick of the chosen level. */}
      {levels.slice(1).map((next, index) => index !== level && (
        <span
          key={next}
          aria-hidden="true"
          className="level-slider-stop"
          style={{ left: `${((index + 1) / levels.length) * 100}%` }}
        />
      ))}
      <span aria-hidden="true" data-liquid="edge" className="level-slider-edge" />
      <span aria-hidden="true" className="level-slider-words">
        {icon}
        <span className="level-slider-word shrink-0 capitalize type-composer-copy emphasis-label" style={{ marginLeft: nameShift }}>{word}</span>
        <span className="level-slider-word ml-auto truncate" style={{ marginRight: hintShift }}>{hint?.(shown)}</span>
      </span>
    </div>
  );
}
