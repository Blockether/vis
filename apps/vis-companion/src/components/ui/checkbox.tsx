import type { ButtonHTMLAttributes } from 'react';
import { CheckIcon } from '../icons';
import { ChoiceRow } from './item';

/**
 * A checkbox with a visible square and wrapping label.
 *
 * The caller owns the selected value. This component exposes a checkbox role and
 * draws a filled, checked face without relying on color or terminal glyphs alone.
 */
export function Checkbox({
  isOn,
  className = '',
  children,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  isOn: boolean;
  /** `bare` is a checkbox that stands alone: no frame, only the square shows the state. */
  variant?: 'row' | 'bare';
}) {
  return (
    <ChoiceRow
      {...props}
      isOn={isOn}
      role="checkbox"
      aria-checked={isOn}
      className={className}
      mark={
        <span
          className={`grid size-4 shrink-0 place-items-center border transition-colors duration-150 motion-reduce:transition-none ${
            isOn
              ? 'border-accent bg-accent text-accent-foreground'
              : 'border-field-edge bg-transparent text-transparent'
          }`}
        >
          <CheckIcon
            className={`size-3 transition-transform duration-150 motion-reduce:transition-none ${
              isOn ? 'scale-100' : 'scale-75'
            }`}
          />
        </span>
      }
    >
      {children}
    </ChoiceRow>
  );
}
