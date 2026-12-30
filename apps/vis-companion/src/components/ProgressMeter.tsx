/**
 * How far, as ONE track. A bar answers "how far", so it draws a fraction and no
 * count. It is drawn, not animated: only a declared spinner moves in a live view,
 * so the fill steps to each new value and needs no reduced-motion variant.
 */
export function ProgressMeter({ value, label }: { value: number; label: string }) {
  const clamped = Math.max(0, Math.min(1, value));
  return (
    <span
      role="progressbar"
      aria-label={label}
      aria-valuemin={0}
      aria-valuemax={100}
      aria-valuenow={Math.round(clamped * 100)}
      className="block h-1.5 w-full mouse:h-1"
    >
      <svg
        aria-hidden="true"
        viewBox="0 0 1000 1"
        preserveAspectRatio="none"
        className="block size-full"
      >
        <rect width="1000" height="1" className="meter-track fill-edge-strong" />
        <rect width={Math.round(clamped * 1000)} height="1" className="fill-accent" />
      </svg>
    </span>
  );
}

/** The same fraction as a ring, in the size of an icon in a row. Its button says the number. */
export function ProgressRing({ value }: { value?: number }) {
  const clamped = Math.max(0, Math.min(1, value ?? 0));
  return (
    <svg aria-hidden="true" viewBox="0 0 24 24" fill="none" strokeWidth="4" className="size-(--vis-icon-row) shrink-0 -rotate-90">
      <circle cx="12" cy="12" r="9" className="stroke-edge-strong" />
      {clamped > 0 && <circle cx="12" cy="12" r="9" pathLength="100" strokeDasharray={`${clamped * 100} 100`} className="stroke-current" />}
    </svg>
  );
}
