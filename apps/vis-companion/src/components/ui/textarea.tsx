import { Slot } from '@radix-ui/react-slot';
import { forwardRef, type TextareaHTMLAttributes } from 'react';
import { cn } from '@/lib/utils';
import { fieldClass } from './classes';

export const Textarea = forwardRef<HTMLTextAreaElement, TextareaHTMLAttributes<HTMLTextAreaElement> & { asChild?: boolean; autoGrow?: boolean }>(
  function Textarea({ asChild, autoGrow, className, ...props }, ref) {
    const Component = asChild ? Slot : 'textarea';
    return (
      <Component
        ref={ref}
        rows={autoGrow ? 1 : undefined}
        data-slot="textarea"
        className={cn(fieldClass, 'py-(--layout-sm)', autoGrow ? 'min-h-(--layout-textarea-min) max-h-(--vis-textarea-grow-max) resize-none field-sizing-content' : 'min-h-(--vis-textarea-height) resize-y', className)}
        {...props}
      />
    );
  },
);
Textarea.displayName = 'Textarea';
