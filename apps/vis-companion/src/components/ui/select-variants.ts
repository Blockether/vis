import { cva } from 'class-variance-authority';

// The existing field is the default variant and size.
export const selectVariants = cva(
  'relative inline-flex min-w-11 max-w-full items-center justify-between gap-2 self-center rounded-md border px-2.5 font-mono text-ui after:absolute after:inset-x-0 sm:px-3 enabled:hover:text-accent-ink focus-visible:border-accent focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent/30 disabled:text-muted data-[state=open]:border-accent',
  {
    variants: {
      variant: { default: 'border-edge bg-input text-white enabled:hover:border-dialog-hint' },
      size: { default: 'h-8 after:-inset-y-1.5 after:content-[\'\'] mouse:h-7 mouse:after:content-none' },
    },
    defaultVariants: { variant: 'default', size: 'default' },
  },
);
