import { forwardRef, type ButtonHTMLAttributes } from 'react';

/**
 * A CHIP: one small word that is ON or OFF, and there is only one of it.
 *
 * A filter over the artifacts, a toggle's three choices, which transport an MCP
 * server speaks — the same question every time, and every screen used to answer
 * it in its own hand: the artifacts strip drew `min-h-7 … text-meta`, the
 * settings choices `min-h-8 … text-chip`, the transport row a third box with no
 * hover at all. Three sizes of the same control, on two screens a tap apart.
 *
 * Selection is the app's amber, exactly as `MachineTab` spells it, and OFF is
 * the frame every other resting control wears — `border-field-edge`, the same
 * edge as `Button`'s `secondary`, `Switch`, `Checkbox` and the fields. It reads at
 * 3:1 on each ground. `border-edge` and `border-edge-strong` are for structure. An
 * enum toggle's choices and the boolean toggle's switch stand one row apart in
 * the same settings list, so they carry one frame or they read as two ranks of
 * control. A chip that leads nowhere (a filter with nothing behind it) is
 * `disabled` and says so by fading, never by inventing a fourth face.
 */
export const Chip = forwardRef<
  HTMLButtonElement,
  ButtonHTMLAttributes<HTMLButtonElement> & { isOn?: boolean }
>(function Chip({ isOn = false, className = '', ...props }, ref) {
  return (
    <button
      ref={ref}
      type="button"
      aria-pressed={isOn}
      className={`relative inline-flex min-h-8 min-w-11 shrink-0 items-center justify-center gap-1.5 border px-2 font-mono text-ui font-bold transition-colors duration-150 after:absolute after:inset-x-0 after:-top-[7px] after:-bottom-[7px] after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 disabled:cursor-not-allowed disabled:opacity-40 motion-reduce:transition-none mouse:min-h-7 mouse:min-w-7 mouse:text-meta mouse:after:content-none ${
        isOn
          ? 'border-accent bg-accent text-accent-foreground'
          : 'border-field-edge bg-transparent text-dialog-hint enabled:hover:text-white'
      } ${className}`}
      {...props}
    />
  );
});
