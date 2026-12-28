import { useRef, useState, type CSSProperties, type KeyboardEvent, type PointerEvent } from 'react';
import { selectionHaptic } from '@/lib/host';
import { cn } from '@/lib/utils';

/** Pull a position toward its nearest level: the thumb rests on a level and leaves it with force. */
function magnet(at: number): number {
  const level = Math.round(at);
  const off = (at - level) * 2;
  return level + (Math.sign(off) * Math.abs(off) ** 2.2) / 2;
}

/**
 * One value of an ordered list, dragged along a rising ramp. The thumb follows the finger,
 * sticks at each level, and saves once, when the finger leaves.
 */
export function LevelSlider({ label, levels, value, disabled = false, onPick, className }: {
  label: string;
  /** Every level, lightest first. */
  levels: readonly string[];
  value: string;
  disabled?: boolean;
  onPick: (value: string) => void;
  className?: string;
}) {
  const track = useRef<HTMLDivElement>(null);
  const [drag, setDrag] = useState<number | null>(null);
  const last = levels.length - 1;
  const saved = levels.indexOf(value);
  const level = drag === null ? saved : Math.round(drag);
  const shown = levels[level] ?? value;
  const isLocked = disabled || last < 1;
  const at = last < 1 ? 1 : Math.max(0, drag === null ? saved : magnet(drag)) / last;

  function read(event: PointerEvent): number {
    const box = track.current!.getBoundingClientRect();
    const share = box.width ? (event.clientX - box.left) / box.width : 0;
    return Math.min(1, Math.max(0, share)) * last;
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
    <div className={cn('flex min-w-0 items-center gap-(--layout-md)', className)}>
      <div
        role="slider"
        tabIndex={isLocked ? -1 : 0}
        aria-label={label}
        aria-disabled={isLocked || undefined}
        aria-valuemin={0}
        aria-valuemax={Math.max(0, last)}
        aria-valuenow={Math.max(0, level)}
        aria-valuetext={shown}
        data-dragging={drag !== null || undefined}
        style={{ '--level-at': at } as CSSProperties}
        className="level-slider app-focus-ring"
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
        <div ref={track} className="level-slider-track">
          <div aria-hidden="true" className="level-slider-ramp"><div className="level-slider-fill" /></div>
          {levels.map((name, index) => (
            <span
              key={name}
              aria-hidden="true"
              data-reached={index <= level || undefined}
              className="level-slider-stop"
              style={{ left: `${last < 1 ? 100 : (index / last) * 100}%` }}
            />
          ))}
          <span aria-hidden="true" className="level-slider-thumb" />
        </div>
      </div>
      {/* The longest name keeps the width, so the track never moves under the finger. */}
      <span aria-hidden="true" className="grid shrink-0 text-right capitalize text-fg">
        {[...levels, value].map((name, index) => (
          <span key={index} className="invisible col-start-1 row-start-1">{name}</span>
        ))}
        <span className="col-start-1 row-start-1">{shown}</span>
      </span>
    </div>
  );
}
