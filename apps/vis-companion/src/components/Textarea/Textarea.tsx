import { Slot } from '@radix-ui/react-slot';
import { forwardRef, type TextareaHTMLAttributes } from 'react';
import { cn } from '@/lib/utils';
import { fieldClass } from '@/lib/ui/classes';

export const Textarea = forwardRef<HTMLTextAreaElement, TextareaHTMLAttributes<HTMLTextAreaElement> & { asChild?: boolean; autoGrow?: boolean }>(
  function Textarea({ asChild, autoGrow, className, ...props }, ref) {
    const Component = asChild ? Slot : 'textarea';
    return (
      <Component
        ref={ref}
        rows={autoGrow ? 1 : undefined}
        data-slot="textarea"
        className={cn(fieldClass, 'py-(--layout-sm)', autoGrow ? 'min-h-(--layout-textarea-min) max-h-[calc(10*var(--space-lg))] resize-none field-sizing-content' : 'min-h-(--layout-textarea-default) resize-y', className)}
        {...props}
      />
    );
  },
);
Textarea.displayName = 'Textarea';
