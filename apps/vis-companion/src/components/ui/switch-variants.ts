import { cva } from 'class-variance-authority';

// The default size keeps its name. The compact size becomes sm.
export const switchVariants = cva(
  'relative inline-flex shrink-0 items-center rounded-none border-0 p-(--layout-hairline) transition-colors duration-150 ease-out after:absolute after:inset-x-0 after:inset-y-[-8px] after:content-[""] focus-visible:outline-none focus-visible:[&>span]:scale-75 disabled:opacity-45 motion-reduce:transition-none',
  {
    variants: {
      size: {
        default: 'h-5 w-9',
        sm: 'h-4 w-7',
      },
      checked: { true: 'bg-accent', false: 'bg-dialog-hint/25' },
    },
    defaultVariants: { size: 'default' },
  },
);

// Thumb sizes follow the track sizes.
export const switchThumbVariants = cva('rounded-none transition-transform duration-150 ease-out', {
  variants: {
    size: {
      default: 'size-4',
      sm: 'size-3',
    },
    checked: { true: 'bg-accent-foreground', false: 'translate-x-0 bg-dialog-hint' },
    busy: { true: 'animate-pulse motion-reduce:animate-none' },
  },
  compoundVariants: [
    { size: 'default', checked: true, class: 'translate-x-4' },
    { size: 'sm', checked: true, class: 'translate-x-3' },
  ],
  defaultVariants: { size: 'default' },
});
