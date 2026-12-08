import { Slot } from '@radix-ui/react-slot';
import { forwardRef, type TextareaHTMLAttributes } from 'react';
import { cn } from '@/lib/utils';
import { fieldClass } from './classes';

export const Textarea = forwardRef<HTMLTextAreaElement, TextareaHTMLAttributes<HTMLTextAreaElement> & { asChild?: boolean }>(
  function Textarea({ asChild, className, ...props }, ref) {
    const Component = asChild ? Slot : 'textarea';
    return (
      <Component
        ref={ref}
        data-slot="textarea"
        className={cn(fieldClass, 'min-h-20 resize-y p-2.5 text-base mouse:text-ui', className)}
        {...props}
      />
    );
  },
);
Textarea.displayName = 'Textarea';
