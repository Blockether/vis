import { cva } from 'class-variance-authority';
import { fieldClass } from './classes';

const field = [fieldClass, 'h-8 py-0.5'];

// Size names change from compact to default and from form to lg.
export const inputVariants = cva('', {
  variants: {
    size: {
      default: field,
      lg: [field, 'h-11 text-base mouse:h-8 mouse:text-ui'],
      none: '',
    },
    hasIcon: { true: '', false: '' },
    hasAction: { true: '', false: '' },
  },
  compoundVariants: [
    { size: ['default', 'lg'], hasIcon: true, class: 'pl-8 sm:pl-9' },
    { size: ['default', 'lg'], hasAction: true, class: 'pr-10 mouse:pr-8 [&::-webkit-search-cancel-button]:hidden' },
  ],
  defaultVariants: { size: 'default' },
});
