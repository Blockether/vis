import viewSchema from '../../../../../contract/schema/view.json';

/** Shared frame vocabulary; the app and terminal use the same cadence. */
const SPINNER_FRAMES: Readonly<Record<string, readonly string[]>> = Object.fromEntries(
  viewSchema.$defs.spinner_variant.oneOf.map((variant) => [variant.const, variant['x-vis-frames']]),
);

// One LITERAL class per frame: Tailwind scans source text, so a computed
// `[animation-delay:-${i}00ms]` would never be emitted. The delay is negative
// so every frame is already mid-cycle on the first paint — a positive delay
// would show all ten glyphs stacked until their turn came round.
const SPINNER_DELAYS = [
  '[animation-delay:-1000ms]',
  '[animation-delay:-900ms]',
  '[animation-delay:-800ms]',
  '[animation-delay:-700ms]',
  '[animation-delay:-600ms]',
  '[animation-delay:-500ms]',
  '[animation-delay:-400ms]',
  '[animation-delay:-300ms]',
  '[animation-delay:-200ms]',
  '[animation-delay:-100ms]',
];

/**
 * The waiting spinner: ten frames stacked in one grid cell, cross-faded by the
 * `spinner-frame` keyframe (see `index.css`).
 *
 * It carries NO timer. The JS version this replaces re-rendered ten times a
 * second and, through the `absolute inset-0` shell, forced a whole-document
 * relayout on every frame — about a fifth of the WebKit main thread on an
 * otherwise idle iOS screen. Here the box is fixed and only `opacity` moves.
 */
export function Spinner({
  tone = 'inherit',
  variant = 'braille',
  className = '',
}: {
  /**
   * `accent` is the app's waiting ink: a spinner that reports work in the amber
   * the rest of the screen uses for it. `inherit` takes the ink of the line it
   * rides, which is what a spinner inside a sentence wants.
   */
  tone?: 'inherit' | 'accent';
  variant?: 'braille' | 'dots' | 'line' | 'pulse';
  /** Placement only; the frames' own face is fixed. */
  className?: string;
}) {
  const ink = tone === 'accent' ? 'text-accent-ink' : '';
  return (
    <span aria-hidden="true" className={`inline-grid ${ink} ${className}`}>
      {SPINNER_FRAMES[variant].map((frame, index) => (
        <span
          key={index}
          className={`col-start-1 row-start-1 animate-spinner-frame opacity-0 motion-reduce:hidden ${SPINNER_DELAYS[index]}`}
        >
          {frame}
        </span>
      ))}
      <span className="col-start-1 row-start-1 hidden motion-reduce:block">●</span>
    </span>
  );
}
