import { Slot } from '@radix-ui/react-slot';
import { forwardRef, useState, type ButtonHTMLAttributes } from 'react';
import { cn } from '@/lib/utils';
import { toggleVariants } from './toggle-variants';

/** The resting frame matches fields and switches. Amber marks the pressed state. */
export const Toggle = forwardRef<HTMLButtonElement, ButtonHTMLAttributes<HTMLButtonElement> & {
  asChild?: boolean;
  pressed?: boolean;
  defaultPressed?: boolean;
  onPressedChange?: (pressed: boolean) => void;
  variant?: 'outline';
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
  const Component = asChild ? Slot : 'button';
  return (
    <Component
      ref={ref}
      type={asChild ? undefined : 'button'}
      data-slot="toggle"
      aria-pressed={isPressed}
      disabled={disabled}
      className={cn(toggleVariants({ variant, size, pressed: isPressed }), className)}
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
