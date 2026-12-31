import * as CheckboxPrimitive from '@radix-ui/react-checkbox';
import { Slottable } from '@radix-ui/react-slot';
import { ChoiceLayout } from '@/components/Item/item-context';
import { forwardRef, useContext, type ComponentPropsWithoutRef, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { buttonControlClass } from '@/lib/ui/classes';
import { CheckIcon, MinusIcon } from '@/components/Icons/Icons';

type CheckboxProps = Omit<ComponentPropsWithoutRef<typeof CheckboxPrimitive.Root>, 'checked' | 'defaultChecked' | 'onCheckedChange'> & {
  checked: boolean | 'indeterminate';
  onCheckedChange?: (checked: boolean) => void;
};

// Keep the full label in the touch target. Long labels wrap below the first line.
export const Checkbox = forwardRef<HTMLButtonElement, CheckboxProps>(function Checkbox(
  { asChild, checked, className, children, onKeyDown, ...props },
  ref,
) {
  const row = useContext(ChoiceLayout);
  const mark = (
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
  );
  const content = (label: ReactNode) => row ? row.render(mark) : (
    <span className="flex min-w-0 items-start gap-(--layout-gap)">
      {mark}
      {label != null && <span className="min-w-0 whitespace-normal [overflow-wrap:anywhere]">{label}</span>}
    </span>
  );

  return (
    <CheckboxPrimitive.Root
      ref={ref}
      asChild={asChild}
      data-slot="checkbox"
      checked={checked}
      className={cn(buttonControlClass, row?.frame ?? [
        'relative flex min-h-(--layout-choice-height) min-w-0 items-center gap-(--layout-gap) border border-transparent text-left face-app type-ui transition-colors focus-visible:z-[2] focus-visible:border-accent-edge focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-accent-edge disabled:text-muted motion-reduce:transition-none mouse:min-h-(--layout-choice-height)',
        children == null ? 'w-8 shrink-0 justify-center self-center mouse:w-7'
          : '-ml-(--layout-pixel) w-fit max-w-full py-(--layout-xs) text-white enabled:hover:text-accent-ink',
      ], className)}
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
