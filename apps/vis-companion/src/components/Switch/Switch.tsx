import { Slottable } from '@radix-ui/react-slot';
import * as SwitchPrimitive from '@radix-ui/react-switch';
import { forwardRef, type ComponentPropsWithoutRef } from 'react';
import { cn } from '@/lib/utils';
import { buttonControlClass } from '@/lib/ui/classes';
import { switchThumbVariants, switchVariants } from './switch-variants';

type SwitchProps = Omit<ComponentPropsWithoutRef<typeof SwitchPrimitive.Root>, 'defaultChecked'> & {
  label: string;
  checked: boolean;
  isBusy?: boolean;
};

// The thumb position shows the state in the same way in each theme.
// The extra hit area fits within a compact settings row.
// The thumb pulses during a save. The control reports the same status with aria-busy.
export const Switch = forwardRef<HTMLButtonElement, SwitchProps>(function Switch(
  { label, checked, isBusy, className, asChild, children, ...props },
  ref,
) {
  return (
    <SwitchPrimitive.Root
      ref={ref}
      asChild={asChild}
      data-slot="switch"
      checked={checked}
      aria-label={`${label}: ${checked ? 'on' : 'off'}`}
      aria-busy={isBusy}
      className={cn(buttonControlClass, switchVariants({ checked }), className)}
      {...props}
    >
      <SwitchPrimitive.Thumb
        data-slot="switch-thumb"
        aria-hidden
        className={cn(switchThumbVariants({ checked, busy: isBusy }))}
      />
      {asChild && <Slottable>{children}</Slottable>}
    </SwitchPrimitive.Root>
  );
});
Switch.displayName = 'Switch';
