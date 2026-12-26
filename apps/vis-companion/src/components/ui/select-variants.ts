import { cva } from 'class-variance-authority';
import { dropdownTrigger } from './dropdown-menu-variants';

export const selectVariants = cva(
  'relative inline-flex min-w-11 max-w-full items-center justify-between gap-(--layout-compact) self-center px-(--layout-sm) after:absolute after:inset-x-0 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent-edge disabled:text-muted',
  {
    variants: {
      variant: { default: dropdownTrigger },
      size: { default: 'h-8 after:-inset-y-1.5 after:content-[\'\'] mouse:h-7 mouse:after:content-none' },
    },
    defaultVariants: { variant: 'default', size: 'default' },
  },
);
