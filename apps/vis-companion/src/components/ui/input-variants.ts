import { cva } from 'class-variance-authority';
import { fieldClass } from './classes';

// Size names change from compact to default and from form to lg.
export const inputVariants = cva([fieldClass, 'py-0.5'], {
  variants: {
    size: {
      default: 'h-8 text-ui mouse:h-7',
      lg: 'h-11 text-base mouse:h-8 mouse:text-ui',
    },
    hasIcon: {
      true: 'pl-8 sm:pl-9',
      false: 'pl-2.5 sm:pl-3',
    },
    hasAction: {
      true: 'pr-10 mouse:pr-8 [&::-webkit-search-cancel-button]:hidden',
      false: 'pr-2.5 sm:pr-3',
    },
  },
  defaultVariants: { size: 'default' },
});
