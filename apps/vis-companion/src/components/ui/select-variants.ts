import { cva } from 'class-variance-authority';
import { dropdownTrigger } from './dropdown-menu-variants';

export const selectVariants = cva(
  'relative inline-flex min-w-11 max-w-full items-center justify-between gap-(--layout-picker-gap) self-center px-(--layout-picker-inset) after:absolute after:inset-x-0 focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge disabled:text-muted',
  {
    variants: {
      variant: { default: dropdownTrigger },
      size: { default: 'h-(--layout-select-height) after:-inset-y-1.5 after:content-[\'\'] mouse:h-(--layout-select-height) mouse:after:content-none' },
    },
    defaultVariants: { variant: 'default', size: 'default' },
  },
);
