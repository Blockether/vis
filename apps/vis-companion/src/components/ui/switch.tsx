import type { ButtonHTMLAttributes } from 'react';

/**
 * ON OR OFF, AND THE KNOB IS WHERE THE ANSWER IS.
 *
 * A feature toggle used to be a WORD — `ON`/`OFF` set in the same mono as the rest
 * of the app, amber when on. Reported over this dialog (paraphrased: these have to
 * be real toggles, the modern kind with the little circle in them, it is the most
 * natural thing there is): a switch is the one control a reader recognises before
 * reading it, and a settings column that spells its state out in type puts a second
 * mono word on every row to argue with the label it belongs to. So the state is
 * POSITION — knob left, knob right — and the colour only agrees with it, which is
 * also how it keeps its meaning without hue.
 *
 * 46x28 on touch and 40x24 under a pointer, with an invisible hit area providing
 * a 44px touch target and a 32px pointer target.
 *
 * Both states keep the theme foreground outline, so the accent fill never
 * hides the track boundary. The off knob uses the quieter hint foreground.
 *
 * It reports its own work — the knob pulses and `aria-busy` says so — because a
 * setting is a round trip to a gateway and a control that snaps back a second later
 * without saying why is a bug report. `role="switch"` and `aria-checked` are the
 * control's, not the caller's.
 */
export function Switch({
  label,
  isOn,
  isBusy,
  density = 'default',
  className = '',
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  /** A knob is not a name, so the name is not optional. */
  label: string;
  isOn: boolean;
  isBusy?: boolean;
  /** `compact` is 36x20 on touch and 32x18 under a pointer, for switches inside a form card. */
  density?: 'default' | 'compact';
}) {
  const isCompact = density === 'compact';
  const track = isCompact
    ? 'h-5 w-9 after:-top-3 after:-bottom-3 mouse:h-[1.125rem] mouse:w-8 mouse:after:-top-[7px] mouse:after:-bottom-[7px]'
    : 'h-7 w-[2.875rem] after:-top-2 after:-bottom-2 mouse:h-6 mouse:w-10 mouse:after:-top-1 mouse:after:-bottom-1';
  const knob = isCompact ? 'size-3.5 mouse:size-3' : 'size-[1.375rem] mouse:size-[1.125rem]';
  const onShift = isCompact
    ? 'translate-x-4 mouse:translate-x-3.5'
    : 'translate-x-[1.125rem] mouse:translate-x-4';
  return (
    <button
      type="button"
      role="switch"
      aria-label={`${label}: ${isOn ? 'on' : 'off'}`}
      aria-checked={isOn}
      aria-busy={isBusy}
      className={`relative inline-flex shrink-0 items-center rounded-none border p-0.5 transition-colors duration-150 ease-out after:absolute after:inset-x-0 after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 disabled:opacity-45 motion-reduce:transition-none ${track} ${
        isOn ? 'border-field-edge bg-accent' : 'border-field-edge bg-transparent'
      } ${className}`}
      {...props}
    >
      <span
        aria-hidden
        className={`rounded-none transition-transform duration-150 ease-out ${knob} ${
          isOn
            ? `${onShift} bg-accent-foreground`
            : 'translate-x-0 bg-dialog-hint'
        } ${isBusy ? 'animate-pulse motion-reduce:animate-none' : ''}`}
      />
    </button>
  );
}
