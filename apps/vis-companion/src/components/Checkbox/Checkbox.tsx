import * as CheckboxPrimitive from '@radix-ui/react-checkbox';
import { Slottable } from '@radix-ui/react-slot';
import type { VariantProps } from 'class-variance-authority';
import { forwardRef, type ComponentPropsWithoutRef, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { buttonControlClass } from '@/lib/ui/classes';
import { CheckIcon, MinusIcon } from '@/components/Icons/Icons';
import { checkboxVariants } from './checkbox-variants';

type CheckboxProps = Omit<ComponentPropsWithoutRef<typeof CheckboxPrimitive.Root>, 'checked' | 'defaultChecked' | 'onCheckedChange'> & {
  checked: boolean | 'indeterminate';
  onCheckedChange?: (checked: boolean) => void;
  variant?: NonNullable<VariantProps<typeof checkboxVariants>['variant']>;
};

// Keep the full label in the touch target. Long labels wrap below the first line.
export const Checkbox = forwardRef<HTMLButtonElement, CheckboxProps>(function Checkbox(
  { asChild, checked, variant, className, children, onKeyDown, ...props },
  ref,
) {
  const content = (label: ReactNode) => (
    <span className="flex min-w-0 items-start gap-(--layout-gap)">
      <span aria-hidden="true" className="flex h-[1lh] shrink-0 items-center">
        <CheckboxPrimitive.Indicator
          forceMount
          className={cn(
            'grid size-(--choice-mark-size) shrink-0 place-items-center border transition-colors motion-reduce:transition-none',
            checked ? 'border-accent bg-accent text-accent-foreground' : 'border-field-edge bg-transparent text-transparent',
          )}
        >
          {checked === 'indeterminate' ? <MinusIcon className="size-(--icon-mark)" /> : (
            <CheckIcon className={cn('size-(--icon-mark) transition-transform motion-reduce:transition-none', checked ? 'scale-100' : 'scale-75')} />
          )}
        </CheckboxPrimitive.Indicator>
      </span>
      {label != null && <span className="min-w-0 whitespace-normal [overflow-wrap:anywhere]">{label}</span>}
    </span>
  );

  return (
    <CheckboxPrimitive.Root
      ref={ref}
      asChild={asChild}
      data-slot="checkbox"
      checked={checked}
      className={cn(buttonControlClass, checkboxVariants({ variant, checked: checked !== false }), className)}
      {...props}
      onKeyDown={(event) => {
        onKeyDown?.(event);
        // Radix cancels Enter. Keep the keyboard activation of the original row.
        if (event.key === 'Enter' && !event.defaultPrevented) {
          event.preventDefault();
          event.currentTarget.click();
        }
      }}
    >
      {asChild ? <Slottable child={children}>{content}</Slottable> : content(children)}
    </CheckboxPrimitive.Root>
  );
});
Checkbox.displayName = 'Checkbox';
