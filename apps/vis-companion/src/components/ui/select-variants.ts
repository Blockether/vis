import { cva } from 'class-variance-authority';
import { dropdownTrigger } from './dropdown-menu-variants';

export const selectVariants = cva(
  'relative inline-flex min-w-11 max-w-full items-center justify-between gap-1.5 self-center px-2 after:absolute after:inset-x-0 focus-visible:outline-none disabled:text-muted',
  {
    variants: {
      variant: { default: dropdownTrigger },
      size: { default: 'h-8 after:-inset-y-1.5 after:content-[\'\'] mouse:h-7 mouse:after:content-none' },
    },
    defaultVariants: { variant: 'default', size: 'default' },
  },
);
