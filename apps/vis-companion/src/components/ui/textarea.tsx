import { forwardRef, type TextareaHTMLAttributes } from 'react';
import { fieldClass } from './classes';

export const TextArea = forwardRef<HTMLTextAreaElement, TextareaHTMLAttributes<HTMLTextAreaElement>>(
  function TextArea({ className = '', ...props }, ref) {
    return <textarea ref={ref} className={`${fieldClass} min-h-20 resize-y p-2.5 text-base mouse:text-ui ${className}`} {...props} />;
  },
);
