import { forwardRef, type ComponentPropsWithoutRef, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { Label } from './label';

/** Label one field with its visible name. */
export const Field = forwardRef<
  HTMLLabelElement,
  Omit<ComponentPropsWithoutRef<'label'>, 'children'> & { label: ReactNode; children: ReactNode }
>(function Field({ label, children, className, ...props }, ref) {
  return (
    <Label ref={ref} data-slot="field" className={cn('flex min-w-0 flex-col items-start gap-(--layout-xs)', className)} {...props}>
      <span>{label}</span>
      {children}
    </Label>
  );
});
Field.displayName = 'Field';
