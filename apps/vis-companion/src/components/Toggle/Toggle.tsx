import { forwardRef, useState, type ButtonHTMLAttributes } from 'react';
import { cn } from '@/lib/utils';
import { ButtonBase } from '@/components/Button/Button';
import { toggleVariants } from './toggle-variants';

/** The resting frame matches fields and switches. Amber marks the pressed state. */
export const Toggle = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
  pressed?: boolean;
  defaultPressed?: boolean;
  onPressedChange?: (pressed: boolean) => void;
  variant?: 'outline' | 'plain';
  size?: 'default';
}>(function Toggle({
  asChild = false,
  pressed,
  defaultPressed = false,
  onPressedChange,
  variant,
  size,
  className,
  disabled,
  onClick,
  ...props
}, ref) {
  const [uncontrolled, setUncontrolled] = useState(defaultPressed);
  const isPressed = pressed ?? uncontrolled;
  return (
    <ButtonBase
      asChild={asChild}
      ref={ref}
      type={asChild ? undefined : 'button'}
      data-slot="toggle"
      aria-checked={props.role === 'radio' ? isPressed : undefined}
      aria-pressed={props.role === 'radio' || props.role === 'tab' ? undefined : isPressed}
      disabled={disabled}
      className={cn(variant === 'plain' ? undefined : toggleVariants({ size, pressed: isPressed }), className)}
      onClick={(event) => {
        onClick?.(event);
        if (disabled || event.defaultPrevented) return;
        if (pressed === undefined) setUncontrolled(!isPressed);
        onPressedChange?.(!isPressed);
      }}
      {...props}
    />
  );
});
Toggle.displayName = 'Toggle';
