import { cva } from 'class-variance-authority';
import { fieldClass } from './classes';

const framedField = [fieldClass, 'py-0.5'];

// Size names change from compact to default and from form to lg.
export const inputVariants = cva('', {
  variants: {
    size: {
      default: [framedField, 'h-8 text-ui mouse:h-7'],
      lg: [framedField, 'h-11 text-base mouse:h-8 mouse:text-ui'],
      none: '',
    },
    hasIcon: { true: '', false: '' },
    hasAction: { true: '', false: '' },
  },
  compoundVariants: [
    { size: ['default', 'lg'], hasIcon: true, class: 'pl-8 sm:pl-9' },
    { size: ['default', 'lg'], hasIcon: false, class: 'pl-2.5 sm:pl-3' },
    { size: ['default', 'lg'], hasAction: true, class: 'pr-10 mouse:pr-8 [&::-webkit-search-cancel-button]:hidden' },
    { size: ['default', 'lg'], hasAction: false, class: 'pr-2.5 sm:pr-3' },
  ],
  defaultVariants: { size: 'default' },
});
