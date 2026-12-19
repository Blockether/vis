import { Slot } from '@radix-ui/react-slot';
import { forwardRef, type ComponentPropsWithoutRef } from 'react';
import { cn } from '@/lib/utils';

export const Label = forwardRef<HTMLLabelElement, ComponentPropsWithoutRef<'label'> & { asChild?: boolean }>(
  function Label({ asChild, className, ...props }, ref) {
    const Component = asChild ? Slot : 'label';
    return (
      <Component
        ref={ref}
        data-slot="label"
        className={cn('face-app type-control-caption emphasis-label text-dialog-hint', className)}
        {...props}
      />
    );
  },
);
Label.displayName = 'Label';
