import { cva } from 'class-variance-authority';

// The default size keeps its name. The compact size becomes sm.
export const switchVariants = cva(
  'relative inline-flex shrink-0 items-center rounded-none border border-field-edge p-0.5 transition-colors duration-150 ease-out after:absolute after:inset-x-0 after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 disabled:opacity-45 motion-reduce:transition-none',
  {
    variants: {
      size: {
        default: 'h-7 w-[2.875rem] after:-top-2 after:-bottom-2 mouse:h-6 mouse:w-10 mouse:after:-top-1 mouse:after:-bottom-1',
        sm: 'h-5 w-9 after:-top-3 after:-bottom-3 mouse:h-[1.125rem] mouse:w-8 mouse:after:-top-[7px] mouse:after:-bottom-[7px]',
      },
      checked: { true: 'bg-accent', false: 'bg-transparent' },
    },
    defaultVariants: { size: 'default' },
  },
);

// Thumb sizes follow the track sizes.
export const switchThumbVariants = cva('rounded-none transition-transform duration-150 ease-out', {
  variants: {
    size: {
      default: 'size-[1.375rem] mouse:size-[1.125rem]',
      sm: 'size-3.5 mouse:size-3',
    },
    checked: { true: 'bg-accent-foreground', false: 'translate-x-0 bg-dialog-hint' },
    busy: { true: 'animate-pulse motion-reduce:animate-none' },
  },
  compoundVariants: [
    { size: 'default', checked: true, class: 'translate-x-[1.125rem] mouse:translate-x-4' },
    { size: 'sm', checked: true, class: 'translate-x-4 mouse:translate-x-3.5' },
  ],
  defaultVariants: { size: 'default' },
});
